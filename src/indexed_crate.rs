use std::{borrow::Borrow, collections::hash_map::Entry, sync::Arc};

#[cfg(feature = "rayon")]
use rayon::{join, prelude::*};
use rustdoc_types::{Crate, Id, Impl, Item, ItemEnum, Stability, StabilityLevel};

#[allow(
    unused_imports,
    reason = "used when the `rustc-hash` feature is enabled"
)]
use crate::hashtables::HashMapExt as _;
use crate::{
    adapter::{abi_unwind, supported_item_kind},
    hashtables::{HashMap, HashSet, IndexMap},
    item_flags::{ItemFlag, initialize_flags, visit_reachability},
    sealed_trait,
    stability::PublicApiStabilityPolicy,
    type_privacy::TypePrivacy,
    visibility_tracker::VisibilityTracker,
};

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct DependencyKey(Arc<str>);

impl Borrow<str> for DependencyKey {
    fn borrow(&self) -> &str {
        &self.0
    }
}

impl Borrow<Arc<str>> for DependencyKey {
    fn borrow(&self) -> &Arc<str> {
        &self.0
    }
}

#[derive(Debug, Clone)]
pub(crate) struct PackageData {
    pub(crate) package: cargo_metadata::Package,

    features: HashMap<String, Vec<String>>,

    // (dependency, target selector), parallel to `package.dependencies`
    dependency_info: Vec<(cargo_toml::Dependency, Option<String>)>,
}

impl From<cargo_metadata::Package> for PackageData {
    fn from(value: cargo_metadata::Package) -> Self {
        let features = value
            .features
            .iter()
            .map(|(k, v)| (k.clone(), v.clone()))
            .collect();
        let dependency_info: Vec<_> = value
            .dependencies
            .iter()
            .map(|dep| {
                let dependency = if dep.features.is_empty() {
                    cargo_toml::Dependency::Simple(dep.req.clone())
                } else {
                    cargo_toml::Dependency::Detailed(Box::new(cargo_toml::DependencyDetail {
                        package: dep.rename.is_none().then(|| dep.name.clone()),
                        version: (dep.req != cargo_metadata::semver::VersionReq::STAR)
                            .then(|| dep.req.clone()),
                        features: dep.features.clone(),
                        default_features: dep.uses_default_features,
                        optional: dep.optional,
                        path: dep.path.as_ref().map(|p| p.to_string()),
                        ..Default::default()
                    }))
                };

                (dependency, dep.target.as_ref().map(|p| p.to_string()))
            })
            .collect();

        Self {
            package: value,
            features,
            dependency_info,
        }
    }
}

#[derive(Debug, Clone)]
pub struct PackageStorage {
    pub(crate) own_crate: Crate,
    pub(crate) package_data: Option<PackageData>,
    pub(crate) dependencies: HashMap<DependencyKey, Crate>,
}

impl PackageStorage {
    pub fn crate_version(&self) -> Option<&str> {
        self.own_crate.crate_version.as_deref()
    }

    pub fn from_rustdoc(own_crate: Crate) -> Self {
        Self {
            own_crate,
            package_data: None,
            dependencies: Default::default(),
        }
    }

    pub fn from_rustdoc_and_package(own_crate: Crate, package: cargo_metadata::Package) -> Self {
        Self {
            own_crate,
            package_data: Some(package.into()),
            dependencies: Default::default(),
        }
    }
}

#[non_exhaustive]
#[derive(Debug)]
pub struct PackageIndex<'a> {
    pub(crate) own_crate: IndexedCrate<'a>,
    pub(crate) features: Option<cargo_toml::features::Features<'a, 'a>>,
    #[allow(dead_code)]
    pub(crate) dependencies: HashMap<DependencyKey, IndexedCrate<'a>>,
}

impl<'a> PackageIndex<'a> {
    /// Create a new [`PackageIndex`] for a given crate, in order to query it with Trustfall.
    ///
    /// Prefer the [`PackageIndex::from_storage`] function when possible, since it makes features
    /// information available as well. Values constructed with the [`PackageIndex::from_crate`]
    /// function will appear to have no information on features or other manifest data.
    pub fn from_crate(crate_: &'a Crate) -> Self {
        Self {
            own_crate: IndexedCrate::new(crate_),
            features: None,
            dependencies: Default::default(),
        }
    }

    /// Create a new [`PackageIndex`] for Rust standard-library rustdoc JSON.
    ///
    /// This constructor treats rustdoc stability data as part of the public-API analysis.
    /// Use this for rustup-provided standard-library component crates such as `std`, `core`,
    /// `alloc`, `proc_macro`, `std_detect`, and `test`.
    pub fn from_rust_std_component_crate(crate_: &'a Crate) -> Self {
        Self {
            own_crate: IndexedCrate::new_with_stability_policy(
                crate_,
                PublicApiStabilityPolicy::RustStandardLibrary,
            ),
            features: None,
            dependencies: Default::default(),
        }
    }

    /// Create a new [`PackageIndex`] for a given crate, in order to query it with Trustfall.
    pub fn from_storage(storage: &'a PackageStorage) -> Self {
        Self {
            own_crate: IndexedCrate::new(&storage.own_crate),
            features: Self::features_from_storage(storage),
            dependencies: Self::dependencies_from_storage(storage),
        }
    }

    /// Create a new [`PackageIndex`] for Rust standard-library rustdoc JSON stored with metadata.
    ///
    /// This applies Rust standard-library stability rules only to `storage`'s own crate. Its
    /// dependency crates still use the default indexing mode.
    pub fn from_rust_std_component_storage(storage: &'a PackageStorage) -> Self {
        // TODO: future multi-std-component indexing should assign stability policies per component,
        // since `std` depends on `core` and `alloc` and can re-export their items.
        Self {
            own_crate: IndexedCrate::new_with_stability_policy(
                &storage.own_crate,
                PublicApiStabilityPolicy::RustStandardLibrary,
            ),
            features: Self::features_from_storage(storage),
            dependencies: Self::dependencies_from_storage(storage),
        }
    }

    fn features_from_storage(
        storage: &'a PackageStorage,
    ) -> Option<cargo_toml::features::Features<'a, 'a>> {
        storage.package_data.as_ref().map(|data| {
            let resolver = cargo_toml::features::Resolver::new();

            let dependencies = data
                .package
                .dependencies
                .iter()
                .zip(data.dependency_info.iter())
                .filter_map(|(dep, (dep_data, platform))| {
                    Some(cargo_toml::features::ParseDependency {
                        key: dep.rename.as_deref().unwrap_or(dep.name.as_ref()),
                        kind: match dep.kind {
                            cargo_metadata::DependencyKind::Normal => {
                                cargo_toml::features::Kind::Normal
                            }
                            cargo_metadata::DependencyKind::Development => {
                                cargo_toml::features::Kind::Dev
                            }
                            cargo_metadata::DependencyKind::Build => {
                                cargo_toml::features::Kind::Build
                            }
                            _ => return None,
                        },
                        target: platform.as_deref(),
                        dep: dep_data,
                    })
                });

            resolver.parse_custom(&data.features, dependencies)
        })
    }

    fn dependencies_from_storage(
        storage: &'a PackageStorage,
    ) -> HashMap<DependencyKey, IndexedCrate<'a>> {
        #[cfg(not(feature = "rayon"))]
        let dependencies_iter = storage.dependencies.iter();
        #[cfg(feature = "rayon")]
        let dependencies_iter = storage.dependencies.par_iter();

        dependencies_iter
            .map(|(k, v)| (k.clone(), IndexedCrate::new(v)))
            .collect()
    }
}

/// The rustdoc for a crate, together with associated indexed data to speed up common operations.
///
/// Besides the parsed rustdoc, it also contains some manually-inlined `rustdoc_types::Trait`s
/// of the most common built-in traits.
/// This is a temporary step, until we're able to combine rustdocs of multiple crates.
#[derive(Debug, Clone)]
pub struct IndexedCrate<'a> {
    pub(crate) inner: &'a Crate,

    /// Track which items are publicly visible and under which names.
    pub(crate) visibility_tracker: VisibilityTracker<'a>,

    /// Whether we should consider stability attributes (which are themselves unstable and only
    /// used by the standard library) when determining the public API.
    pub(crate) stability_policy: PublicApiStabilityPolicy,

    /// index: importable name (in any namespace) -> distinct supported items under that name
    pub(crate) imports_index: HashMap<Path<'a>, Vec<&'a Item>>,

    /// index: item ID -> bit flags recording yes-no indicators for various item states
    ///
    /// For manually inlined built-in traits absent from rustdoc's index, only sealing
    /// information is populated.
    pub(crate) flags: HashMap<Id, ItemFlag>,

    /// index: impl owner + impl'd method item name -> list of (impl itself, the named item));
    /// only holds associated function ("method") items!
    pub(crate) impl_method_index: HashMap<ImplEntry<'a>, Vec<(&'a Item, &'a Item)>>,

    /// index: impl owner ID -> inherent impls, including impls without methods
    pub(crate) inherent_impl_index: HashMap<Id, Vec<&'a Item>>,

    /// Whether any impl in [`Self::inherent_impl_index`] defines a function
    /// whose ABI has `unwind = false`. This includes functions without a receiver.
    pub(crate) has_inherent_methods_with_non_unwinding_abi: bool,

    /// Whether any impl in [`Self::inherent_impl_index`] defines a function
    /// with a `#[target_feature]` attribute. This includes functions without a receiver.
    pub(crate) has_inherent_methods_with_target_features: bool,

    /// index: impl ID -> ID of one owner that lists the impl
    ///
    /// Rustdoc can list the same impl under both its self type and a trait argument.
    /// For example, in `impl From<Source> for Destination`, `Destination` is the self type
    /// and `Source` is the type argument to `From`.
    ///
    /// `impl_method_index` records this impl's methods under every owner that lists it.
    /// A lookup by owner ID and method name can also find methods from other impls.
    /// When resolving `Impl.method`, the adapter filters those entries by the starting impl's ID,
    /// so either owner yields the same methods for that impl.
    pub(crate) impl_owner_index: HashMap<Id, Id>,

    /// index: export name -> function or static with that name.
    /// Export names come from `#[no_mangle]` or `#[export_name = "..."]`.
    /// During code generation, `rustc` rejects duplicate symbol names within a crate.
    pub(crate) export_name_index: HashMap<&'a str, &'a Item>,

    /// Whether any function in rustdoc's index is C-variadic, even if it has no export name.
    ///
    /// This is relatively esoteric functionality that most crates don't use.
    /// Having this flag allows us to quickly short-circuit lints for C-variadic functions
    /// in crates that have none of them.
    pub(crate) has_c_variadic_functions: bool,

    /// index: kind of top-level item with an importable path -> `IndexMap<Id, &'a Item>`
    ///
    /// Include items whose only paths are `#[doc(hidden)]`, because
    /// queries can require an `importable_path` without requiring that path to be public API.
    pub(crate) importable_item_kind_index: ImportableItemKindIndex<'a>,

    /// index: enum id + variant name -> variant, index of variant inside enum.
    pub(crate) variant_name_index: HashMap<(Id, &'a str), (&'a Item, usize)>,

    /// index: variant id -> owning enum, index of variant inside enum.
    pub(crate) variant_owner_index: HashMap<Id, (&'a Item, usize)>,

    /// IDs of associated functions, types, and constants from all traits
    /// and impls in rustdoc's index.
    ///
    /// Rustdoc uses [`ItemEnum::Function`] for both free and associated functions.
    /// If a function's ID is in this set, it's a method (i.e. an associated
    /// function). Otherwise, it's a free function.
    pub(crate) associated_item_ids: HashSet<Id>,

    /// Trait items defined in external crates are not present in the `inner: &Crate` field,
    /// even if they are implemented by a type in that crate. This also includes
    /// Rust's built-in traits like `Debug, Send, Eq` etc.
    ///
    /// This change is approximately as of rustdoc v23,
    /// in <https://github.com/rust-lang/rust/pull/105182>
    ///
    /// As a temporary workaround, we manually create the trait items
    /// for the most common Rust built-in traits and link to those items
    /// as if they were still part of the rustdoc JSON file.
    ///
    /// A more complete future solution may generate multiple crates' rustdoc JSON
    /// and link to the external crate's trait items as necessary.
    pub(crate) manually_inlined_builtin_traits: HashMap<Id, Item>,

    /// The ID of the built-in `core::marker::Sized` trait.
    /// Used for analyzing `?Sized` generic types.
    pub(crate) sized_trait: Id,

    /// Target feature information about our current target triple.
    pub(crate) target_features: HashMap<&'a str, &'a rustdoc_types::TargetFeature>,
}

#[derive(Debug, Clone)]
pub(crate) struct ImportableItemKindIndex<'a> {
    pub(crate) free_functions: IndexMap<Id, &'a Item>,
    pub(crate) structs: IndexMap<Id, &'a Item>,
    pub(crate) enums: IndexMap<Id, &'a Item>,
    pub(crate) unions: IndexMap<Id, &'a Item>,
    pub(crate) traits: IndexMap<Id, &'a Item>,
    pub(crate) modules: IndexMap<Id, &'a Item>,
    pub(crate) statics: IndexMap<Id, &'a Item>,
    pub(crate) free_consts: IndexMap<Id, &'a Item>,
    pub(crate) decl_macros: IndexMap<Id, &'a Item>,
    pub(crate) proc_macros: IndexMap<Id, &'a Item>,
}

impl<'a> ImportableItemKindIndex<'a> {
    fn with_capacity_hint(hint: usize) -> Self {
        let capacity = if hint < 128 * 128 { 128 } else { hint / 128 };
        Self {
            // Most top-level items in a crate are functions, structs, enums, or traits.
            // We want indexing to be fast, and it's okay if we waste a bit of memory.
            free_functions: IndexMap::with_capacity(capacity),
            structs: IndexMap::with_capacity(capacity),
            enums: IndexMap::with_capacity(capacity),
            traits: IndexMap::with_capacity(capacity),
            unions: IndexMap::new(),
            modules: IndexMap::with_capacity(64),
            statics: IndexMap::new(),
            free_consts: IndexMap::new(),
            decl_macros: IndexMap::new(),
            proc_macros: IndexMap::new(),
        }
    }

    /// `item` must have an importable path and belong to the crate being indexed.
    /// This method ignores item kinds without a dedicated index.
    fn insert(&mut self, item: &'a Item) {
        let by_id = match item.inner {
            ItemEnum::Module(..) => &mut self.modules,
            ItemEnum::Union(..) => &mut self.unions,
            ItemEnum::Enum(..) => &mut self.enums,
            ItemEnum::Struct(..) => &mut self.structs,
            // Rustdoc uses `Function` for both free functions and methods.
            // Methods have no importable paths, so this is a free function.
            ItemEnum::Function(..) => &mut self.free_functions,
            ItemEnum::Trait(..) => &mut self.traits,
            ItemEnum::Constant { .. } => &mut self.free_consts,
            ItemEnum::Static(..) => &mut self.statics,
            ItemEnum::Macro(..) => &mut self.decl_macros,
            ItemEnum::ProcMacro(..) => &mut self.proc_macros,
            _ => return,
        };
        by_id.insert(item.id, item);
    }
}

fn group_by_key<K: Eq + std::hash::Hash, V>(
    entries: impl Iterator<Item = (K, V)>,
    key_capacity: usize,
) -> HashMap<K, Vec<V>> {
    // Reserving based on `entries.size_hint()` gave no measurable speedup.
    let mut grouped: HashMap<K, Vec<V>> = HashMap::with_capacity(key_capacity);
    for (key, value) in entries {
        match grouped.entry(key) {
            Entry::Occupied(mut entry) => entry.get_mut().push(value),
            Entry::Vacant(entry) => {
                // Pushing onto an empty `Vec` allocates space for multiple elements.
                // Use `vec![value]` to avoid wasting memory on keys with only one value.
                entry.insert(vec![value]);
            }
        }
    }
    grouped
}

fn listed_impls(owner: &Item) -> &[Id] {
    match &owner.inner {
        ItemEnum::Struct(s) => &s.impls,
        ItemEnum::Enum(e) => &e.impls,
        ItemEnum::Union(u) => &u.impls,
        _ => &[],
    }
}

/// Build the impl index
fn build_impl_method_index<'a>(
    index: &'a HashMap<Id, Item>,
    stability_policy: PublicApiStabilityPolicy,
) -> HashMap<ImplEntry<'a>, Vec<(&'a Item, &'a Item)>> {
    let methods = |(id, item): (&'a Id, &'a Item)| {
        listed_impls(item)
            .iter()
            .filter_map(|impl_id| index.get(impl_id))
            .flat_map(move |impl_item| {
                let impl_inner = match &impl_item.inner {
                    ItemEnum::Impl(impl_inner) => impl_inner,
                    _ => unreachable!("expected impl but got another item type: {impl_item:?}"),
                };

                let impl_entries = impl_inner.items.iter().filter_map(move |item_id| {
                    let item = index.get(item_id)?;
                    let item_name = item.name.as_deref()?;

                    // The `impl_index` contains only methods, discard other item types.
                    if matches!(item.inner, ItemEnum::Function(..)) {
                        Some((ImplEntry::new(id, item_name), (impl_item, item)))
                    } else {
                        None
                    }
                });

                let trait_items = impl_inner
                    .trait_
                    .as_ref()
                    .filter(|_| !impl_inner.provided_trait_methods.is_empty())
                    .and_then(|path| index.get(&path.id))
                    .and_then(|item| match &item.inner {
                        ItemEnum::Trait(t) => Some(&t.items),
                        _ => None,
                    });

                let trait_provided_items = trait_items
                    .map(|items| {
                        let mut provided: HashSet<_> = impl_inner
                            .provided_trait_methods
                            .iter()
                            .map(String::as_str)
                            .collect();

                        // Rustdoc can include overridden methods in `provided_trait_methods`.
                        // Only explicit methods override defaults. An associated type
                        // can share a method's name.
                        for (key, _) in impl_entries.clone() {
                            provided.remove(key.item_name());
                        }

                        items.iter().filter_map(move |item_id| {
                            let item = index.get(item_id)?;
                            let ItemEnum::Function(function) = &item.inner else {
                                return None;
                            };
                            let name = item.name.as_deref()?;
                            (provided.contains(name)
                                && stability_policy.effective_function_has_body(function))
                            .then(|| (ImplEntry::new(id, name), (impl_item, item)))
                        })
                    })
                    .into_iter()
                    .flatten();

                impl_entries.chain(trait_provided_items)
            })
    };

    // Most impls have few methods, so split the work across owners.
    // Collect batches to build one map without repeatedly rehashing entries
    // as partial maps merge.
    #[cfg(feature = "rayon")]
    {
        let batches = index.par_iter().flat_map_iter(methods).collect_vec_list();

        // We can't rely on `flatten().size_hint()` for the total entry count.
        // Sum the batch lengths first so the map won't need to grow during insertion.
        //
        // Methods with the same owner and name share a key across impls,
        // so the map may reserve more slots than it needs.
        let capacity = batches.iter().map(Vec::len).sum();
        group_by_key(batches.into_iter().flatten(), capacity)
    }
    #[cfg(not(feature = "rayon"))]
    {
        group_by_key(index.iter().flat_map(methods), 0)
    }
}

#[cfg(not(feature = "rayon"))]
#[inline(always)]
fn join<A, B>(left: impl FnOnce() -> A, right: impl FnOnce() -> B) -> (A, B) {
    (left(), right())
}

/// Index imports by path and item kind, and record reachability and trait sealing in `flags`.
///
/// `tracker` must be built from `crate_` with `stability_policy` so that
/// import paths and child items follow the same stability rules.
///
/// `flags` must come from [`initialize_flags`] for this crate so that
/// sealing analysis can recognize compiler-provided size traits.
fn build_imports_and_flags<'a>(
    crate_: &'a Crate,
    tracker: &VisibilityTracker<'a>,
    flags: &mut HashMap<Id, ItemFlag>,
    stability_policy: PublicApiStabilityPolicy,
) -> (
    HashMap<Path<'a>, Vec<&'a Item>>,
    ImportableItemKindIndex<'a>,
) {
    let resolve = |(id, item): (&Id, &'a Item)| {
        // This filter feeds both import indexes and reachability analysis.
        // Leave the `paths_are_importable()` check to `import_entries()`.
        //
        // `collect_paths()` finds paths to an impl through its owners
        // even though the impl itself can't be imported.
        // Given `pub struct Foo;`, `impl Foo {}`, and `#[doc(hidden)] pub use Foo as Bar;`,
        // visiting `Foo` sets both reachability flags on the struct, but the impl
        // inherits only public API reachability. Skipping the impl here would
        // lose its non-public API reachability through `Bar`.
        if !supported_item_kind(item) {
            return None;
        }
        let paths = tracker.collect_paths(id.0);
        // Structs, enums, unions and traits need an import path to be reachable.
        // Visiting those owners also covers children with no paths of their own.
        (!paths.is_empty()).then_some((item, paths))
    };

    #[cfg(feature = "rayon")]
    {
        // Workers can reach the same impl or method through different owners.
        // Buffer their contributions so we can combine them without locking `flags`.
        let (imports, updates): (Vec<_>, Vec<_>) = crate_
            .index
            .par_iter()
            .filter_map(resolve)
            .fold(
                || (Vec::new(), Vec::new()),
                |(mut imports, mut updates), (item, paths)| {
                    visit_reachability(
                        &crate_.index,
                        item,
                        &paths,
                        stability_policy,
                        &mut |id, reachability| updates.push((id, reachability)),
                    );
                    imports.extend(import_entries(item, paths));
                    (imports, updates)
                },
            )
            .unzip();

        let (imports, ()) = join(
            || index_imports(imports.into_iter().flatten(), crate_.index.len()),
            || {
                // A required method can mention a type processed by another worker.
                // Apply every update before checking trait sealing.
                for (id, reachability) in updates.into_iter().flatten() {
                    flags
                        .get_mut(&id)
                        .expect("missing flag for item")
                        .record_reachability(reachability);
                }
                sealed_trait::compute_trait_flags(&crate_.index, flags, stability_policy);
            },
        );
        imports
    }
    #[cfg(not(feature = "rayon"))]
    {
        let imports = crate_
            .index
            .iter()
            .filter_map(resolve)
            .flat_map(|(item, paths)| {
                visit_reachability(
                    &crate_.index,
                    item,
                    &paths,
                    stability_policy,
                    &mut |id, reachability| {
                        flags
                            .get_mut(&id)
                            .expect("missing flag for item")
                            .record_reachability(reachability);
                    },
                );
                import_entries(item, paths)
            });
        let imports = index_imports(imports, crate_.index.len());
        sealed_trait::compute_trait_flags(&crate_.index, flags, stability_policy);
        imports
    }
}

/// Whether a downstream crate can use the paths from [`VisibilityTracker::collect_paths`]
/// to import this item. Returning `true` doesn't imply that any such paths exist.
fn paths_are_importable(item: &Item) -> bool {
    match item.inner {
        // Among functions with paths, only free functions have `Visibility::Public`.
        // Rustdoc gives trait methods `Visibility::Default` even on public traits.
        // A `pub` inherent method passes this check, but the tracker finds no paths
        // because it stops at the method's impl.
        ItemEnum::Function(_) => item.visibility == rustdoc_types::Visibility::Public,
        ItemEnum::Module(_)
        | ItemEnum::ExternCrate { .. }
        | ItemEnum::Union(_)
        | ItemEnum::Struct(_)
        | ItemEnum::Enum(_)
        | ItemEnum::Variant(_)
        | ItemEnum::Trait(_)
        | ItemEnum::TraitAlias(_)
        | ItemEnum::TypeAlias(_)
        | ItemEnum::Constant { .. }
        | ItemEnum::Static(_)
        | ItemEnum::ExternType
        | ItemEnum::Macro(_)
        | ItemEnum::ProcMacro(_) => true,
        ItemEnum::StructField(_)
        | ItemEnum::Impl(_)
        | ItemEnum::AssocConst { .. }
        | ItemEnum::AssocType { .. } => false,
        // In `pub use Foo as Bar;`, `Bar` names `Foo`. The declaration itself has no path.
        ItemEnum::Use(_) => false,
        // Rustdoc lists primitive documentation pages as public items at the crate root.
        // The page for tuples, for example, doesn't define a public item `core::tuple`.
        ItemEnum::Primitive(_) => false,
    }
}

fn import_entries<'a>(
    item: &'a Item,
    paths: Vec<ImportablePath<'a>>,
) -> impl Iterator<Item = (Path<'a>, &'a Item)> {
    let mut paths = if paths_are_importable(item) {
        paths
    } else {
        Vec::new()
    };

    // A public type alias can name a unit struct while a glob exports
    // its constructor under the same name. Both routes share an index key
    // even if only the alias is `#[doc(hidden)]`.
    //
    // Indexing both would make `Crate.item` return the struct twice
    // in a single-path lookup. `VisibilityTracker` still supplies both
    // paths to the `importable_path` edge, each with its own modifiers.
    paths.sort_unstable_by(|a, b| a.path.cmp(&b.path));
    paths.dedup_by(|a, b| a.path == b.path);
    paths.into_iter().map(move |p| (p.path, item))
}

/// Build the path and kind indexes from one crate's distinct `(path, item)` pairs.
/// Each item must pass [`supported_item_kind`], and a downstream crate must
/// be able to import the item at that path.
///
/// The path index keeps every entry, so repeating a pair would make a lookup
/// by that path return the same item twice. See [`import_entries`] for how
/// to exclude paths used only for reachability and deduplicate the rest.
fn index_imports<'a>(
    entries: impl Iterator<Item = (Path<'a>, &'a Item)>,
    crate_item_count: usize,
) -> (
    HashMap<Path<'a>, Vec<&'a Item>>,
    ImportableItemKindIndex<'a>,
) {
    let mut by_kind = ImportableItemKindIndex::with_capacity_hint(crate_item_count);

    // A single glob reexport can give thousands of items another path.
    // `import_entries()` effectively flattens items' paths producing them one a at a time,
    // so paths for the same item tend to arrive consecutively.
    // Checking `previous_id` can then save a hash lookup per extra path.
    // This is profitable from a perf perspective, for example,
    // for `core::arch::x86` and `core::arch::x86_64` which share thousands of items.
    // TODO: Perhaps we should change the signature to allow accepting bulk paths per item?
    //
    // The kind index deduplicates items by ID regardless of path order.
    let mut previous_id = None;
    let entries = entries.inspect(|(_, item)| {
        if previous_id != Some(item.id) {
            by_kind.insert(item);
            previous_id = Some(item.id);
        }
    });
    let by_path = group_by_key(entries, 0);
    (by_path, by_kind)
}

#[derive(Default)]
struct OwnerIndexes<'a> {
    impl_owner_index: HashMap<Id, Id>,
    inherent_impl_index: HashMap<Id, Vec<&'a Item>>,
    associated_item_ids: HashSet<Id>,
    has_inherent_methods_with_non_unwinding_abi: bool,
    has_inherent_methods_with_target_features: bool,
}

fn build_owner_indexes(index: &HashMap<Id, Item>) -> OwnerIndexes<'_> {
    let mut indexes = OwnerIndexes::default();
    for owner in index.values() {
        // If `Decode` is a trait in the current crate,
        // rustdoc can include `impl Decode for String` in its index without
        // listing it under any struct, enum, or union. Collect each impl's items
        // directly so we don't mistake its methods for free functions.
        match &owner.inner {
            ItemEnum::Trait(trait_) => indexes.associated_item_ids.extend(&trait_.items),
            ItemEnum::Impl(impl_) => indexes.associated_item_ids.extend(&impl_.items),
            _ => {}
        }

        for &impl_id in listed_impls(owner) {
            indexes.impl_owner_index.insert(impl_id, owner.id);

            // Resolve the impl block, if we can find it in the index.
            // In principle, this *should* always find a match, but we don't want to crash
            // if rustdoc happens to omit an item due to a bug.
            if let Some(item) = index.get(&impl_id)
                && let ItemEnum::Impl(impl_) = &item.inner
                && impl_.trait_.is_none()
            {
                // With `or_default()`, the first push would allocate several slots
                // even for a type with just one inherent impl. The "one impl" case is common,
                // so limit that allocation to save memory pressure.
                indexes
                    .inherent_impl_index
                    .entry(owner.id)
                    .or_insert_with(|| Vec::with_capacity(1))
                    .push(item);

                // If rustdoc omits a listed item's definition, `Impl.method`
                // skips it, so it cannot supply a match.
                for member in impl_.items.iter().filter_map(|id| index.get(id)) {
                    if let ItemEnum::Function(function) = &member.inner {
                        indexes.has_inherent_methods_with_non_unwinding_abi |=
                            abi_unwind(&function.header.abi) == Some(false);
                        indexes.has_inherent_methods_with_target_features |=
                            member.attrs.iter().any(|attr| {
                                matches!(attr, rustdoc_types::Attribute::TargetFeature { .. })
                            });
                    }
                }
            }
        }
    }
    indexes
}

impl<'a> IndexedCrate<'a> {
    pub fn new(crate_: &'a Crate) -> Self {
        Self::new_with_stability_policy(crate_, PublicApiStabilityPolicy::Ignore)
    }

    pub(crate) fn new_with_stability_policy(
        crate_: &'a Crate,
        stability_policy: PublicApiStabilityPolicy,
    ) -> Self {
        let build_public_api = || {
            // Flag initialization needs only rustdoc's items and canonical paths.
            // Reachability depends on resolved import paths, and sealing depends on reachability.
            let (visibility_tracker, mut flags) = join(
                || VisibilityTracker::from_crate(crate_, stability_policy),
                || initialize_flags(&crate_.index, &crate_.paths),
            );
            let (imports_index, importable_item_kind_index) =
                build_imports_and_flags(crate_, &visibility_tracker, &mut flags, stability_policy);
            (
                visibility_tracker,
                imports_index,
                importable_item_kind_index,
                flags,
            )
        };

        let build_variants = || {
            let variant_name_index = build_variant_name_index(&crate_.index);

            // Parallelizing here didn't seem to improve performance.
            let variant_owner_index = variant_name_index
                .iter()
                .map(|((enum_id, _), (variant, index))| {
                    (variant.id, (&crate_.index[enum_id], *index))
                })
                .collect();
            (variant_name_index, variant_owner_index)
        };

        // Run inexpensive scans sequentially alongside other index builders.
        // `rayon`'s `HashMap::par_iter()` first collects references into a vector.
        // Switching six such scans to sequential iteration had no measurable effect
        // on end-to-end `cargo-semver-checks` runtime on `aws-sdk-ec2`.
        // See https://github.com/obi1kenobi/trustfall-rustdoc-adapter/pull/1302
        let build_items = || join(|| build_owner_indexes(&crate_.index), build_variants);
        let build_methods = || build_impl_method_index(&crate_.index, stability_policy);
        let build_traits_and_exports = || {
            join(
                || create_manually_inlined_builtin_traits(crate_),
                || index_exports_and_check_c_variadics(&crate_.index),
            )
        };

        let ((api, items), (impl_method_index, traits_and_exports)) = join(
            || join(build_public_api, build_items),
            || join(build_methods, build_traits_and_exports),
        );
        let (visibility_tracker, imports_index, importable_item_kind_index, mut flags) = api;
        let (owners, variants) = items;
        let OwnerIndexes {
            impl_owner_index,
            inherent_impl_index,
            has_inherent_methods_with_non_unwinding_abi,
            has_inherent_methods_with_target_features,
            associated_item_ids,
        } = owners;
        let (variant_name_index, variant_owner_index) = variants;
        let ((manually_inlined_builtin_traits, sized_trait), exports) = traits_and_exports;
        let (export_name_index, has_c_variadic_functions) = exports;

        // Supply sealing metadata for built-in traits whose definitions are absent.
        // Full definitions, including compiler-provided size traits, were analyzed above.
        for id in manually_inlined_builtin_traits.keys() {
            flags.entry(*id).or_insert_with(|| {
                let mut flags = ItemFlag::default();
                if *id == sized_trait {
                    flags.set_unconditionally_sealed();
                }
                flags
            });
        }

        let target_features = crate_
            .target
            .target_features
            .iter()
            .map(|feat| (feat.name.as_str(), feat))
            .collect();

        Self {
            inner: crate_,
            visibility_tracker,
            stability_policy,
            manually_inlined_builtin_traits,
            sized_trait,
            flags,
            imports_index,
            impl_method_index,
            inherent_impl_index,
            has_inherent_methods_with_non_unwinding_abi,
            has_inherent_methods_with_target_features,
            impl_owner_index,
            associated_item_ids,
            export_name_index,
            has_c_variadic_functions,
            variant_name_index,
            variant_owner_index,
            target_features,
            importable_item_kind_index,
        }
    }

    /// Return all the paths with which the given item can be imported from this crate.
    pub fn publicly_importable_names(&self, id: &'a Id) -> Vec<ImportablePath<'a>> {
        if self.inner.index.get(id).is_some_and(paths_are_importable) {
            self.visibility_tracker.collect_paths(id.0)
        } else {
            Default::default()
        }
    }

    pub(crate) fn public_api_eligible(&self, item: &Item) -> bool {
        // RFC 2145 limits access to inherent associated items to the visibility
        // of the impl's self type, even when the items are `pub`.
        // If the self type is `Foo<Private>`, the privacy of the generic argument
        // means the self type is private as well, regardless of whether `Foo` is `pub`.
        // https://rust-lang.github.io/rfcs/2145-type-privacy.html#additional-restrictions-for-associated-items
        self.stability_policy.public_api_eligible(item)
            && !matches!(&item.inner, ItemEnum::Impl(impl_) if self.inherent_with_private_self_type(impl_))
    }

    pub(crate) fn inherent_with_private_self_type(&self, impl_: &Impl) -> bool {
        if impl_.trait_.is_some() {
            return false;
        }

        match TypePrivacy::of(&impl_.for_, self.inner) {
            TypePrivacy::ContainsPrivateType => true,
            // The property requires evidence that the self type contains a private type.
            TypePrivacy::NoPrivateType | TypePrivacy::Unknown => false,
        }
    }

    pub(crate) fn effective_function_constness(
        &self,
        item: &'a Item,
        function: &rustdoc_types::Function,
    ) -> bool {
        self.stability_policy
            .effective_constness(item, function.header.is_const)
    }

    pub(crate) fn effective_function_has_body(&self, function: &rustdoc_types::Function) -> bool {
        self.stability_policy.effective_function_has_body(function)
    }

    pub(crate) fn effective_assoc_type_has_default(&self, item: &'a Item) -> bool {
        self.stability_policy.effective_assoc_type_has_default(item)
    }

    pub(crate) fn effective_assoc_const_default<'b>(&self, item: &'b Item) -> Option<&'b str> {
        self.stability_policy.effective_assoc_const_default(item)
    }

    /// Returns the declared number of generic parameters on an implemented trait.
    /// If rustdoc omits the declaration, returns `Some(0)` for known nongeneric
    /// standard-library traits and `None` when the count is unknown.
    pub(crate) fn trait_generic_parameter_count(&self, id: &Id) -> Option<usize> {
        if let Some(item) = self.inner.index.get(id) {
            let rustdoc_types::ItemEnum::Trait(trait_) = &item.inner else {
                unreachable!("the implemented trait must resolve to a trait declaration");
            };
            return Some(trait_.generics.params.len());
        }

        let summary = self.inner.paths.get(id)?;

        // Manually inlined trait items have empty parameter lists even for `PartialEq`,
        // which declares `Rhs`. Use the `has_generic_parameters` field from the manual
        // trait metadata for these traits.
        if let Some(trait_) = ManualTraitItem::from_summary(summary) {
            return (!trait_.has_generic_parameters).then_some(0);
        }
        additional_nongeneric_trait(summary).map(|_| 0)
    }

    /// Return `true` if our analysis indicates the trait is sealed, and `false` otherwise.
    ///
    /// Our analysis is conservative: it has false-negatives but no false-positives.
    /// If this method returns `true`, the trait is *definitely* sealed or else you've found a bug.
    /// It may be possible to construct traits that *technically* are sealed for which our analysis
    /// returns `false`.
    ///
    /// The goal of this method is to reflect author intent, not technicalities.
    /// When Rustaceans seal traits on purpose, they do so with a limited number of techniques
    /// that are well-defined and immediately recognizable to readers in the community:
    /// <https://predr.ag/blog/definitive-guide-to-sealed-traits-in-rust/>
    ///
    /// The analysis here looks for such techniques, which are always applied at the type signature
    /// level. It does not inspect function bodies or do interprocedural analysis.
    ///
    /// Manually inlined built-in traits use their known implementation restrictions instead.
    /// Of these, only `Sized` is sealed: downstream crates cannot write its implementations,
    /// although the compiler automatically provides them for types with a known size.
    /// When full definitions are indexed, `Sized`, `MetaSized`, and `PointeeSized` use
    /// these implementation restrictions as well. They are sealed themselves, but their
    /// compiler-provided implementations allow downstream types to satisfy their bounds.
    ///
    /// ## Panics
    ///
    /// This method will panic if the provided `Id` is neither an item in this crate
    /// nor one of its manually inlined built-in traits.
    ///
    /// If the provided `Id` is not a trait, the result is sound but not specified.
    /// It could be any return value or a panic, but not undefined behavior.
    pub fn is_trait_sealed(&self, id: &'a Id) -> bool {
        self.flags[id].is_unconditionally_sealed()
    }

    /// Report whether our analysis indicates the trait cannot be implemented within public API.
    ///
    /// A trait can be implemented within public API if the trait is not sealed, and implementing it
    /// does not require using any non-public-API items in the `impl`. A non-public-API item is
    /// one that is `#[doc(hidden)]` but not `#[deprecated]`.
    ///
    /// Our analysis is conservative: it has false-negatives but no false-positives.
    /// If this method returns `true`, the trait is *definitely* not implementable within public API
    /// or else you've found a bug. It may be possible to construct traits that *technically*
    /// are not implementable within public API for which our analysis returns `false`.
    ///
    /// Our analysis does not inspect function bodies or do interprocedural analysis.
    /// The same caveats apply as for the [`Self::is_trait_sealed`] function above.
    ///
    /// ## Panics
    ///
    /// This method will panic if the provided `Id` is neither an item in this crate
    /// nor one of its manually inlined built-in traits.
    ///
    /// If the provided `Id` is not a trait, the result is sound but not specified.
    /// It could be any return value or a panic, but not undefined behavior.
    pub fn is_trait_public_api_sealed(&self, id: &'a Id) -> bool {
        !self.flags[id].is_pub_api_implementable()
    }
}

fn index_exports_and_check_c_variadics(index: &HashMap<Id, Item>) -> (HashMap<&str, &Item>, bool) {
    let mut exports = HashMap::new();
    let mut has_c_variadic_functions = false;
    for item in index.values() {
        match &item.inner {
            ItemEnum::Function(function) => has_c_variadic_functions |= function.sig.is_c_variadic,
            ItemEnum::Static(_) => {}
            _ => continue,
        }

        if let Some(name) = crate::exported_name::item_export_name(item) {
            exports.insert(name, item);
        }
    }
    (exports, has_c_variadic_functions)
}

fn build_variant_name_index(item_index: &HashMap<Id, Item>) -> HashMap<(Id, &str), (&Item, usize)> {
    item_index
        .values()
        .filter_map(|item| match &item.inner {
            rustdoc_types::ItemEnum::Enum(e) => Some((item.id, e)),
            _ => None,
        })
        .flat_map(|(enum_id, enum_item)| {
            // Since the variant index order needs to be deterministic, we don't
            // iterate over variants in parallel.
            enum_item
                .variants
                .iter()
                // Since bugs in rustdoc sometimes result in dangling ids, we filter out any
                // variants that are not part of the item index.
                .filter_map(|id| item_index.get(id))
                .enumerate()
                .map(move |(variant_index, variant_item)| {
                    let variant_name = variant_item
                        .name
                        .as_deref()
                        .expect("variant should have a name");

                    ((enum_id, variant_name), (variant_item, variant_index))
                })
        })
        .collect()
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct Path<'a> {
    pub(crate) components: Vec<&'a str>,
}

impl<'a> Path<'a> {
    fn new(components: Vec<&'a str>) -> Self {
        Self { components }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct Modifiers {
    pub(crate) doc_hidden: bool,
    pub(crate) deprecated: bool,
    pub(crate) unstable: bool,
}

impl Modifiers {
    pub(crate) fn public_api(&self) -> bool {
        !self.unstable && (self.deprecated || !self.doc_hidden)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[non_exhaustive]
pub struct ImportablePath<'a> {
    pub(crate) path: Path<'a>,
    pub(crate) modifiers: Modifiers,
}

impl<'a> ImportablePath<'a> {
    pub(crate) fn new(
        components: Vec<&'a str>,
        doc_hidden: bool,
        deprecated: bool,
        unstable: bool,
    ) -> Self {
        Self {
            path: Path::new(components),
            modifiers: Modifiers {
                doc_hidden,
                deprecated,
                unstable,
            },
        }
    }

    pub(crate) fn public_api(&self) -> bool {
        self.modifiers.public_api()
    }
}

impl<'a: 'b, 'b> Borrow<[&'b str]> for Path<'a> {
    fn borrow(&self) -> &[&'b str] {
        &self.components
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(crate) struct ImplEntry<'a> {
    /// Tuple of:
    /// - the Id of the struct/enum/union that owns the item,
    /// - the name of the item in the owner's `impl` block.
    ///
    /// Stored as a tuple to make the `Borrow` impl work.
    pub(crate) data: (&'a Id, &'a str),
}

impl<'a> ImplEntry<'a> {
    #[inline]
    fn new(owner_id: &'a Id, item_name: &'a str) -> Self {
        Self {
            data: (owner_id, item_name),
        }
    }

    #[allow(dead_code)]
    #[inline]
    pub(crate) fn owner_id(&self) -> &'a Id {
        self.data.0
    }

    #[inline]
    pub(crate) fn item_name(&self) -> &'a str {
        self.data.1
    }
}

impl<'a: 'b, 'b> Borrow<(&'b Id, &'b str)> for ImplEntry<'a> {
    fn borrow(&self) -> &(&'b Id, &'b str) {
        &(self.data)
    }
}

pub(crate) const PARTIAL_EQ_PATH: &[&str] = &["core", "cmp", "PartialEq"];
pub(crate) const PARTIAL_ORD_PATH: &[&str] = &["core", "cmp", "PartialOrd"];

/// Whether some known `Sized + 'static` type fails this bound with generic
/// arguments omitted. A `false` result means we have no counterexample recorded.
///
/// If substituting that type for the parameter subject to the bound produces
/// a legal owner instantiation, the impl excludes the resulting instantiation
/// and `Impl.applies_to_all_owner_instantiations` can return `false`.
pub(crate) fn standard_trait_has_known_excluded_type(summary: &rustdoc_types::ItemSummary) -> bool {
    if let Some(trait_) = ManualTraitItem::from_summary(summary) {
        return trait_.has_known_excluded_type;
    }
    additional_nongeneric_trait(summary).is_some_and(|trait_| trait_.has_known_excluded_type)
}

/// Metadata for a nongeneric standard-library trait whose declaration rustdoc may omit.
/// The adapter uses it to evaluate `Impl.applies_to_all_owner_instantiations`.
struct NongenericTrait {
    path: &'static [&'static str],
    /// Whether a known `Sized + 'static` type fails this trait bound.
    /// A `false` value means no counterexample is recorded.
    has_known_excluded_type: bool,
}

fn additional_nongeneric_trait(
    summary: &rustdoc_types::ItemSummary,
) -> Option<&'static NongenericTrait> {
    ADDITIONAL_NONGENERIC_TRAITS
        .iter()
        .find(|t| t.path == summary.path)
}

// These entries let `Impl.applies_to_all_owner_instantiations` recognize
// traits with no generic parameters when rustdoc records only their paths.
// The adapter synthesizes trait items only for the traits in `MANUAL_TRAIT_ITEMS`.
const ADDITIONAL_NONGENERIC_TRAITS: &[NongenericTrait] = &[
    NongenericTrait {
        path: &["core", "fmt", "Display"],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &["core", "str", "traits", "FromStr"],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &["core", "error", "Error"],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &["core", "iter", "traits", "iterator", "Iterator"],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &["core", "iter", "traits", "collect", "IntoIterator"],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &[
            "core",
            "iter",
            "traits",
            "double_ended",
            "DoubleEndedIterator",
        ],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &["core", "iter", "traits", "exact_size", "ExactSizeIterator"],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &["core", "iter", "traits", "marker", "FusedIterator"],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &["core", "ops", "deref", "Deref"],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &["core", "ops", "deref", "DerefMut"],
        has_known_excluded_type: true, // `()`
    },
    NongenericTrait {
        path: &["core", "future", "future", "Future"],
        has_known_excluded_type: true, // `()`
    },
];

/// Metadata for synthesizing a standard-library trait from rustdoc's `paths`
/// and evaluating `Impl.applies_to_all_owner_instantiations`.
#[derive(Debug)]
struct ManualTraitItem {
    name: &'static str,
    path: &'static [&'static str],
    has_generic_parameters: bool,
    /// Whether a known `Sized + 'static` type fails this trait bound
    /// with generic arguments omitted.
    /// For example, since `Rhs` defaults to `Self`,
    /// `T: PartialEq` requires `T: PartialEq<T>`.
    /// A `false` value means no counterexample is recorded.
    has_known_excluded_type: bool,
    is_auto: bool,
    is_unsafe: bool,
    stability_feature: &'static str,
    stability_since: &'static str,
    const_stability_feature: Option<&'static str>,
}

impl ManualTraitItem {
    fn from_summary(summary: &rustdoc_types::ItemSummary) -> Option<&'static Self> {
        if summary.kind != rustdoc_types::ItemKind::Trait {
            return None;
        }

        // This is a linear scan, but across a tiny array.
        // It isn't worth doing anything fancier here.
        MANUAL_TRAIT_ITEMS.iter().find(|t| t.path == summary.path)
    }
}

/// Traits that the adapter knows how to manually inline when they appear in rustdoc's `paths`.
///
/// Rustdoc does not necessarily include every one of these traits. Since
/// <https://github.com/rust-lang/rust/pull/159623>, external auto traits are recorded when
/// rustdoc constructs their synthesized impls, so traits with no emitted impl may be absent.
/// This is therefore an allowlist, not a list of traits that every rustdoc JSON is expected
/// to contain.
///
/// This allowlist is limited to traits used by the lints. There are other foreign traits, but
/// it is not obvious how the manually inlined traits should look for them.
const MANUAL_TRAIT_ITEMS: [ManualTraitItem; 16] = [
    ManualTraitItem {
        name: "Debug",
        path: &["core", "fmt", "Debug"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `struct Plain;` with no derives or impls
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: None,
    },
    ManualTraitItem {
        name: "Clone",
        path: &["core", "clone", "Clone"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `&'static mut u8`
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: Some("const_clone"),
    },
    ManualTraitItem {
        name: "Default",
        path: &["core", "default", "Default"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `&'static u8`
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: Some("const_default"),
    },
    ManualTraitItem {
        name: "Copy",
        path: &["core", "marker", "Copy"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `&'static mut u8`
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: None,
    },
    ManualTraitItem {
        name: "Drop",
        path: &["core", "ops", "drop", "Drop"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `()`
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: Some("const_destruct"),
    },
    ManualTraitItem {
        name: "PartialOrd",
        path: PARTIAL_ORD_PATH,
        has_generic_parameters: true,
        has_known_excluded_type: true, // `struct Plain;` with no derives or impls
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: Some("const_cmp"),
    },
    ManualTraitItem {
        name: "Ord",
        path: &["core", "cmp", "Ord"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `f32`
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: Some("const_cmp"),
    },
    ManualTraitItem {
        name: "PartialEq",
        path: PARTIAL_EQ_PATH,
        has_generic_parameters: true,
        has_known_excluded_type: true, // `struct Plain;` with no derives or impls
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: Some("const_cmp"),
    },
    ManualTraitItem {
        name: "Eq",
        path: &["core", "cmp", "Eq"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `f32`
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: Some("const_cmp"),
    },
    ManualTraitItem {
        name: "Hash",
        path: &["core", "hash", "Hash"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `f32`
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: None,
    },
    ManualTraitItem {
        name: "Send",
        path: &["core", "marker", "Send"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `*const ()`
        is_auto: true,
        is_unsafe: true,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: None,
    },
    ManualTraitItem {
        name: "Sync",
        path: &["core", "marker", "Sync"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `core::cell::Cell<()>`
        is_auto: true,
        is_unsafe: true,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: None,
    },
    ManualTraitItem {
        name: "Unpin",
        path: &["core", "marker", "Unpin"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `core::marker::PhantomPinned`
        is_auto: true,
        is_unsafe: false,
        stability_feature: "pin",
        stability_since: "1.33.0",
        const_stability_feature: None,
    },
    ManualTraitItem {
        name: "RefUnwindSafe",
        path: &["core", "panic", "unwind_safe", "RefUnwindSafe"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `core::cell::Cell<()>`
        is_auto: true,
        is_unsafe: false,
        stability_feature: "catch_unwind",
        stability_since: "1.9.0",
        const_stability_feature: None,
    },
    ManualTraitItem {
        name: "UnwindSafe",
        path: &["core", "panic", "unwind_safe", "UnwindSafe"],
        has_generic_parameters: false,
        has_known_excluded_type: true, // `&'static mut u8`
        is_auto: true,
        is_unsafe: false,
        stability_feature: "catch_unwind",
        stability_since: "1.9.0",
        const_stability_feature: None,
    },
    ManualTraitItem {
        name: "Sized",
        path: &["core", "marker", "Sized"],
        has_generic_parameters: false,
        // Every candidate counterexample must itself be `Sized`.
        has_known_excluded_type: false,
        is_auto: false,
        is_unsafe: false,
        stability_feature: "rust1",
        stability_since: "1.0.0",
        const_stability_feature: None,
    },
];

fn new_trait(manual_trait_item: &ManualTraitItem, id: Id, crate_id: u32) -> Item {
    Item {
        id,
        crate_id,
        name: Some(manual_trait_item.name.to_string()),
        span: None,
        visibility: rustdoc_types::Visibility::Public,
        docs: None,
        links: HashMap::default(),
        attrs: Vec::new(),
        deprecation: None,
        stability: Some(Box::new(Stability {
            feature: manual_trait_item.stability_feature.to_string(),
            level: StabilityLevel::Stable {
                since: Some(manual_trait_item.stability_since.to_string()),
            },
        })),
        const_stability: manual_trait_item.const_stability_feature.map(|feature| {
            Box::new(Stability {
                feature: feature.to_string(),
                level: StabilityLevel::Unstable,
            })
        }),
        inner: rustdoc_types::ItemEnum::Trait(rustdoc_types::Trait {
            is_auto: manual_trait_item.is_auto,
            is_unsafe: manual_trait_item.is_unsafe,
            is_dyn_compatible: matches!(
                manual_trait_item.name,
                "Debug"
                    | "Drop"
                    | "PartialEq"
                    | "PartialOrd"
                    | "Send"
                    | "Sync"
                    | "Unpin"
                    | "UnwindSafe"
                    | "RefUnwindSafe"
            ),
            // These placeholders model trait identity and basic metadata only.
            // Members, generics, supertraits, and implementations are not reconstructed.
            items: Vec::new(),
            generics: rustdoc_types::Generics {
                params: Vec::new(),
                where_predicates: Vec::new(),
            },
            bounds: Vec::new(),
            implementations: Vec::new(),
        }),
    }
}

fn create_manually_inlined_builtin_traits(crate_: &Crate) -> (HashMap<Id, Item>, Id) {
    let manually_inlined_builtin_traits: HashMap<Id, Item> = crate_
        .paths
        .iter()
        .filter_map(|(id, entry)| {
            ManualTraitItem::from_summary(entry)
                .map(|manual| (*id, new_trait(manual, *id, entry.crate_id)))
        })
        .collect();

    // Unlike the other allowlisted traits, `Sized` is required to model implicit `Sized`
    // bounds, so its path must be available even if other allowlisted traits are absent.
    let sized_id = manually_inlined_builtin_traits
        .iter()
        .find(|(_, item)| item.name.as_deref() == Some("Sized"))
        .map(|(id, _)| *id)
        .expect("failed to find `Sized` trait");

    (manually_inlined_builtin_traits, sized_id)
}

#[cfg(test)]
mod tests {
    use itertools::Itertools;
    use rustdoc_types::{Crate, Id};

    use crate::{
        ImportablePath, IndexedCrate, test_util::load_pregenerated_rustdoc,
        type_privacy::TypePrivacy,
    };

    fn find_item_id<'a>(crate_: &'a Crate, name: &str) -> &'a Id {
        crate_
            .index
            .iter()
            .filter_map(|(id, item)| (item.name.as_deref() == Some(name)).then_some(id))
            .exactly_one()
            .expect("exactly one matching name")
    }

    // These tests stay at the indexing layer when they assert rustdoc JSON
    // invariants or path/reachability facts. Schema-visible behavior belongs
    // in `src/adapter/tests.rs`.
    mod rust_std_stability {
        use rustdoc_types::{Item, ItemEnum, StabilityLevel};

        use super::{ImportablePath, find_item_id};
        use crate::{PackageIndex, test_util::load_pregenerated_rustdoc};

        const STABILITY_FIXTURE: &str = "rust_std_stability";
        const CRATE_ROOT: &str = "rust_std_stability";

        fn public_path<'a>(
            paths: &'a [ImportablePath<'a>],
            components: &[&str],
        ) -> &'a ImportablePath<'a> {
            paths
                .iter()
                .find(|path| path.path.components == components)
                .expect("expected importable path not found")
        }

        fn assert_const_unstable_feature(item: &Item, expected_feature: &str) {
            let const_stability = item
                .const_stability
                .as_deref()
                .expect("expected const stability");
            assert!(matches!(const_stability.level, StabilityLevel::Unstable));
            assert_eq!(expected_feature, const_stability.feature);
        }

        fn assert_unstable_feature(item: &Item, expected_feature: &str) {
            let stability = item.stability.as_deref().expect("expected stability");
            assert!(matches!(stability.level, StabilityLevel::Unstable));
            assert_eq!(expected_feature, stability.feature);
        }

        #[test]
        fn rustdoc_fixture_propagates_inherited_const_stability_to_child_items() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);

            let const_impl_method_id = find_item_id(&rustdoc, "const_impl_method");
            let const_impl_method = &rustdoc.index[const_impl_method_id];
            let ItemEnum::Function(function) = &const_impl_method.inner else {
                panic!("expected function item");
            };
            assert!(function.header.is_const);
            assert_const_unstable_feature(const_impl_method, "const_inherent_impl_unstable");

            let provided_method_id = find_item_id(&rustdoc, "provided");
            let provided_method = &rustdoc.index[provided_method_id];
            let ItemEnum::Function(function) = &provided_method.inner else {
                panic!("expected function item");
            };
            assert!(!function.header.is_const);
            assert_const_unstable_feature(provided_method, "fixture_const_trait_unstable");
        }

        #[test]
        fn rustdoc_fixture_propagates_inherited_item_stability_to_child_items() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);

            for (name, expected_feature) in [
                (
                    "unannotated_method_in_unstable_trait",
                    "unstable_trait_with_unannotated_method",
                ),
                (
                    "method_inside_unstable_inherent_impl",
                    "unstable_inherent_impl",
                ),
            ] {
                let item_id = find_item_id(&rustdoc, name);
                let item = &rustdoc.index[item_id];
                let ItemEnum::Function(_) = &item.inner else {
                    panic!("expected function item");
                };
                assert_unstable_feature(item, expected_feature);
            }
        }

        #[test]
        fn only_rust_std_policy_excludes_methods_in_unstable_impls_from_public_api() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);
            let method = find_item_id(&rustdoc, "method_inside_unstable_inherent_impl");

            let ordinary = PackageIndex::from_crate(&rustdoc).own_crate.flags[method];
            assert!(ordinary.is_pub_reachable());
            assert!(!ordinary.is_non_pub_api_reachable());

            let std = PackageIndex::from_rust_std_component_crate(&rustdoc)
                .own_crate
                .flags[method];
            assert!(!std.is_pub_reachable());
            assert!(std.is_non_pub_api_reachable());
        }

        #[test]
        fn default_policy_ignores_rust_std_structured_stability() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);
            let item_id = find_item_id(&rustdoc, "unstable_function");
            let package_index = PackageIndex::from_crate(&rustdoc);
            let paths = package_index.own_crate.publicly_importable_names(item_id);

            assert_eq!(paths.len(), 1);
            assert!(paths[0].public_api());
            assert!(
                package_index
                    .own_crate
                    .public_api_eligible(&rustdoc.index[item_id])
            );
        }

        #[test]
        fn rust_std_policy_treats_unstable_item_as_non_public_api() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);
            let item_id = find_item_id(&rustdoc, "unstable_function");
            let package_index = PackageIndex::from_rust_std_component_crate(&rustdoc);
            let paths = package_index.own_crate.publicly_importable_names(item_id);

            assert_eq!(paths.len(), 1);
            assert!(paths[0].modifiers.unstable);
            assert!(!paths[0].public_api());
            assert!(
                !package_index
                    .own_crate
                    .public_api_eligible(&rustdoc.index[item_id])
            );

            let flags = &package_index.own_crate.flags;
            assert!(flags[item_id].is_reachable());
            assert!(!flags[item_id].is_pub_reachable());
            assert!(flags[item_id].is_non_pub_api_reachable());
        }

        #[test]
        fn rust_std_storage_constructor_applies_stability_to_own_crate() {
            let storage =
                crate::PackageStorage::from_rustdoc(load_pregenerated_rustdoc(STABILITY_FIXTURE));
            let item_id = find_item_id(&storage.own_crate, "unstable_function");
            let package_index = PackageIndex::from_rust_std_component_storage(&storage);
            let paths = package_index.own_crate.publicly_importable_names(item_id);

            assert_eq!(paths.len(), 1);
            assert!(!paths[0].public_api());
            assert!(paths[0].modifiers.unstable);
        }

        #[test]
        fn rust_std_policy_treats_stable_item_under_unstable_module_as_non_public_api() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);
            let item_id = find_item_id(&rustdoc, "stable_inside_unstable_module");
            let package_index = PackageIndex::from_rust_std_component_crate(&rustdoc);
            let paths = package_index.own_crate.publicly_importable_names(item_id);

            let path = public_path(
                &paths,
                &[
                    CRATE_ROOT,
                    "unstable_module",
                    "stable_inside_unstable_module",
                ],
            );
            assert!(path.modifiers.unstable);
            assert!(!path.public_api());
            assert!(
                package_index
                    .own_crate
                    .public_api_eligible(&rustdoc.index[item_id])
            );
        }

        #[test]
        fn rust_std_policy_allows_stable_reexport_from_unstable_module() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);
            let item_id = find_item_id(&rustdoc, "stable_reexported_from_unstable_module");
            let package_index = PackageIndex::from_rust_std_component_crate(&rustdoc);
            let paths = package_index.own_crate.publicly_importable_names(item_id);

            let stable_reexport_path = public_path(
                &paths,
                &[CRATE_ROOT, "stable_reexport_from_unstable_module"],
            );
            let unstable_definition_path = public_path(
                &paths,
                &[
                    CRATE_ROOT,
                    "unstable_reexport_source",
                    "stable_reexported_from_unstable_module",
                ],
            );
            assert!(stable_reexport_path.public_api());
            assert!(!stable_reexport_path.modifiers.unstable);
            assert!(!unstable_definition_path.public_api());
            assert!(unstable_definition_path.modifiers.unstable);
            assert!(
                package_index
                    .own_crate
                    .public_api_eligible(&rustdoc.index[item_id])
            );
        }

        #[test]
        fn rust_std_policy_keeps_public_and_non_public_paths_for_same_item() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);
            let item_id = find_item_id(&rustdoc, "reexport_target");
            let package_index = PackageIndex::from_rust_std_component_crate(&rustdoc);
            let paths = package_index.own_crate.publicly_importable_names(item_id);

            let stable_path = public_path(&paths, &[CRATE_ROOT, "stable_reexport_target"]);
            let unstable_path = public_path(&paths, &[CRATE_ROOT, "unstable_reexport_target"]);
            assert!(stable_path.public_api());
            assert!(!stable_path.modifiers.unstable);
            assert!(!unstable_path.public_api());
            assert!(unstable_path.modifiers.unstable);

            let flags = package_index.own_crate.flags[item_id];
            assert!(flags.is_pub_reachable());
            assert!(flags.is_non_pub_api_reachable());
        }

        #[test]
        fn rust_std_policy_applies_direct_glob_use_stability_to_importable_path() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);
            let item_id = find_item_id(&rustdoc, "direct_glob_target");
            let package_index = PackageIndex::from_rust_std_component_crate(&rustdoc);
            let paths = package_index.own_crate.publicly_importable_names(item_id);

            let module_path = public_path(
                &paths,
                &[CRATE_ROOT, "direct_glob_source", "direct_glob_target"],
            );
            let glob_path = public_path(&paths, &[CRATE_ROOT, "direct_glob_target"]);
            assert!(module_path.public_api());
            assert!(!module_path.modifiers.unstable);
            assert!(!glob_path.public_api());
            assert!(glob_path.modifiers.unstable);
        }

        #[test]
        fn rust_std_policy_applies_nested_glob_stability_to_synthesized_paths() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);
            let item_id = find_item_id(&rustdoc, "nested_glob_target");
            let package_index = PackageIndex::from_rust_std_component_crate(&rustdoc);
            let paths = package_index.own_crate.publicly_importable_names(item_id);

            let root_glob_path = public_path(&paths, &[CRATE_ROOT, "nested_glob_target"]);
            let outer_path =
                public_path(&paths, &[CRATE_ROOT, "nested_outer", "nested_glob_target"]);
            let inner_path = public_path(
                &paths,
                &[
                    CRATE_ROOT,
                    "nested_outer",
                    "nested_inner",
                    "nested_glob_target",
                ],
            );
            assert!(!root_glob_path.public_api());
            assert!(root_glob_path.modifiers.unstable);
            assert!(!outer_path.public_api());
            assert!(outer_path.modifiers.unstable);
            assert!(inner_path.public_api());
            assert!(!inner_path.modifiers.unstable);
        }

        #[test]
        fn rust_std_policy_preserves_non_glob_reexport_stability_through_glob() {
            let rustdoc = load_pregenerated_rustdoc(STABILITY_FIXTURE);
            let item_id = find_item_id(&rustdoc, "non_glob_target");
            let package_index = PackageIndex::from_rust_std_component_crate(&rustdoc);
            let paths = package_index.own_crate.publicly_importable_names(item_id);

            let stable_glob_path = public_path(&paths, &[CRATE_ROOT, "non_glob_target"]);
            let unstable_glob_path = public_path(&paths, &[CRATE_ROOT, "non_glob_unstable_alias"]);
            assert!(stable_glob_path.public_api());
            assert!(!stable_glob_path.modifiers.unstable);
            assert!(!unstable_glob_path.public_api());
            assert!(unstable_glob_path.modifiers.unstable);
        }
    }

    /// We chose `Deref` as an example of a trait the adapter does not manually inline.
    /// A wrapper `struct Slot<T>(T)` can implement it for every `T` by setting
    /// `Target = T` and returning `&self.0`, with no additional bounds on `T`.
    ///
    /// If we manually inlined `Deref` solely to mark it as nongeneric,
    /// `Impl.applies_to_all_owner_instantiations` would remain `true` for this impl.
    /// `ImplementedTrait.trait` would then incorrectly expose a `Deref` declaration
    /// without the `deref` method. This is why the test also checks that the adapter
    /// does not synthesize a trait item for `Deref`.
    ///
    /// If rustdoc starts supplying the declaration or we deliberately inline `Deref`,
    /// choose another trait whose declaration rustdoc omits and whose path the adapter
    /// recognizes as nongeneric without synthesizing a trait item.
    #[test]
    fn recognizing_deref_for_impl_coverage_does_not_synthesize_a_trait_item() {
        let rustdoc = load_pregenerated_rustdoc("impl_owner_instantiations");
        let indexed_crate = IndexedCrate::new(&rustdoc);
        let (id, _) = rustdoc
            .paths
            .iter()
            .find(|(_, item)| item.path == ["core", "ops", "deref", "Deref"])
            .expect("the fixture implements Deref for Slot<T>");

        assert!(
            !rustdoc.index.contains_key(id),
            "expected rustdoc to omit the declaration of core::ops::Deref",
        );
        assert_eq!(indexed_crate.trait_generic_parameter_count(id), Some(0));
        assert!(
            !indexed_crate
                .manually_inlined_builtin_traits
                .contains_key(id)
        );
    }

    fn type_alias_target_privacy(rustdoc: &Crate, name: &str) -> TypePrivacy {
        let item = &rustdoc.index[find_item_id(rustdoc, name)];
        let rustdoc_types::ItemEnum::TypeAlias(alias) = &item.inner else {
            panic!("{name} must be a type alias");
        };
        TypePrivacy::of(&alias.type_, rustdoc)
    }

    /// Both `Unknown` and `NoPrivateType` yield `false` for `inherent_with_private_self_type`.
    /// Check the classification directly to verify that neither the public type default
    /// nor the const default leaves privacy unknown.
    #[test]
    fn self_type_privacy_with_omitted_generic_arguments() {
        let rustdoc = load_pregenerated_rustdoc("pub_generic_type_alias_omitted_default");
        assert_eq!(
            type_alias_target_privacy(&rustdoc, "NonGenericType"),
            TypePrivacy::NoPrivateType
        );
        assert_eq!(
            type_alias_target_privacy(&rustdoc, "NonGenericConst"),
            TypePrivacy::NoPrivateType
        );
    }

    /// Both aliases reuse the same public default.
    /// The explicit argument in `ExplicitProjection` still needs its own privacy check.
    /// It resolves to `Private`, but the fixture's rustdoc omits
    /// the `Iterator` impl for `Once<T>` that defines `Item`, leaving privacy `Unknown`.
    /// Check the classification directly because `inherent_with_private_self_type`
    /// returns `false` for both classifications.
    #[test]
    fn a_repeated_default_preserves_explicit_argument_privacy() {
        let rustdoc = load_pregenerated_rustdoc("inherent_impl_privacy");
        assert_eq!(
            type_alias_target_privacy(&rustdoc, "PublicDefaults"),
            TypePrivacy::NoPrivateType
        );
        assert_eq!(
            type_alias_target_privacy(&rustdoc, "ExplicitProjection"),
            TypePrivacy::Unknown
        );
    }

    /// Check `imports_index` directly. Even if a lookup returned `Parser::parse`
    /// as a free function, a query requiring `importable_path` would discard it
    /// because `publicly_importable_names()` returns no paths for the method.
    #[test]
    fn trait_members_are_reachable_but_not_importable() {
        let rustdoc = load_pregenerated_rustdoc("trait_member_paths");
        let indexed = IndexedCrate::new(&rustdoc);

        for name in ["parse", "Parsed", "MAX_LEN"] {
            let id = find_item_id(&rustdoc, name);
            assert!(indexed.flags[id].is_pub_reachable());
            assert!(indexed.publicly_importable_names(id).is_empty());
            for owner in ["Parser", "HiddenParser"] {
                let path = ["trait_member_paths", owner, name];
                assert!(!indexed.imports_index.contains_key(path.as_slice()));
            }
        }

        // All three members inherit only public API reachability from `Parser`.
        // `supported_item_kind()` excludes associated constants like `MAX_LEN`,
        // so only the method and associated type get separate visits that record
        // non-public API reachability through `HiddenParser`.
        for name in ["parse", "Parsed"] {
            let id = find_item_id(&rustdoc, name);
            assert!(indexed.flags[id].is_non_pub_api_reachable());
        }
    }

    /// Ensure that methods, consts, and fields within structs are not importable.
    #[test]
    fn structs_are_not_modules() {
        let rustdoc = load_pregenerated_rustdoc("structs_are_not_modules");
        let indexed_crate = IndexedCrate::new(&rustdoc);

        let top_level_function = find_item_id(&rustdoc, "top_level_function");
        let method = find_item_id(&rustdoc, "method");
        let associated_fn = find_item_id(&rustdoc, "associated_fn");
        let field = find_item_id(&rustdoc, "field");
        let const_item = find_item_id(&rustdoc, "THE_ANSWER");

        // All the items are public.
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&top_level_function.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&method.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&associated_fn.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&field.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&const_item.0)
        );

        // But only `top_level_function` is importable.
        assert_eq!(
            vec![ImportablePath::new(
                vec!["structs_are_not_modules", "top_level_function"],
                false,
                false,
                false,
            )],
            indexed_crate.publicly_importable_names(top_level_function)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(method)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(associated_fn)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(field)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(const_item)
        );
    }

    /// Ensure that methods and consts within enums are not importable.
    /// However, enum variants are the exception: they are importable!
    #[test]
    fn enums_are_not_modules() {
        let rustdoc = load_pregenerated_rustdoc("enums_are_not_modules");
        let indexed_crate = IndexedCrate::new(&rustdoc);

        let top_level_function = find_item_id(&rustdoc, "top_level_function");
        let variant = find_item_id(&rustdoc, "Variant");
        let method = find_item_id(&rustdoc, "method");
        let associated_fn = find_item_id(&rustdoc, "associated_fn");
        let const_item = find_item_id(&rustdoc, "THE_ANSWER");

        // All the items are public.
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&top_level_function.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&variant.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&method.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&associated_fn.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&const_item.0)
        );

        // But only `top_level_function` and `Foo::variant` is importable.
        assert_eq!(
            vec![ImportablePath::new(
                vec!["enums_are_not_modules", "top_level_function"],
                false,
                false,
                false,
            )],
            indexed_crate.publicly_importable_names(top_level_function)
        );
        assert_eq!(
            vec![ImportablePath::new(
                vec!["enums_are_not_modules", "Foo", "Variant"],
                false,
                false,
                false,
            )],
            indexed_crate.publicly_importable_names(variant)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(method)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(associated_fn)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(const_item)
        );
    }

    /// Ensure that methods, consts, and fields within unions are not importable.
    #[test]
    fn unions_are_not_modules() {
        let rustdoc = load_pregenerated_rustdoc("unions_are_not_modules");
        let indexed_crate = IndexedCrate::new(&rustdoc);

        let top_level_function = find_item_id(&rustdoc, "top_level_function");
        let method = find_item_id(&rustdoc, "method");
        let associated_fn = find_item_id(&rustdoc, "associated_fn");
        let left_field = find_item_id(&rustdoc, "left");
        let right_field = find_item_id(&rustdoc, "right");
        let const_item = find_item_id(&rustdoc, "THE_ANSWER");

        // All the items are public.
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&top_level_function.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&method.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&associated_fn.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&left_field.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&right_field.0)
        );
        assert!(
            indexed_crate
                .visibility_tracker
                .visible_parent_edges()
                .contains_key(&const_item.0)
        );

        // But only `top_level_function` is importable.
        assert_eq!(
            vec![ImportablePath::new(
                vec!["unions_are_not_modules", "top_level_function"],
                false,
                false,
                false,
            )],
            indexed_crate.publicly_importable_names(top_level_function)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(method)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(associated_fn)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(left_field)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(right_field)
        );
        assert_eq!(
            Vec::<ImportablePath<'_>>::new(),
            indexed_crate.publicly_importable_names(const_item)
        );
    }

    #[test]
    fn an_impl_cannot_be_imported_under_its_owners_name() {
        let rustdoc = load_pregenerated_rustdoc("function_has_body");
        let indexed = IndexedCrate::new(&rustdoc);
        let owner = find_item_id(&rustdoc, "Foo");
        let [impl_] = indexed.inherent_impl_index[owner].as_slice() else {
            panic!("expected one inherent impl");
        };
        assert!(indexed.publicly_importable_names(&impl_.id).is_empty());
    }

    /// An `Impl` cannot satisfy an `importable_path` constraint on `Crate.item`,
    /// so query results would hide any extra `Impl` entries in the index.
    /// To avoid this, we check the index directly.
    #[test]
    fn impls_keep_both_reachability_flags_without_appearing_in_the_imports_index() {
        let rustdoc = load_pregenerated_rustdoc("structs_are_not_modules");
        let indexed = IndexedCrate::new(&rustdoc);
        let owner = find_item_id(&rustdoc, "Reexported");

        for name in ["Reexported", "HiddenAlias"] {
            let path = ["structs_are_not_modules", name];
            assert_eq!(
                indexed.imports_index[path.as_slice()],
                [&rustdoc.index[owner]]
            );
        }

        let impls = super::listed_impls(&rustdoc.index[owner]);
        assert!(!impls.is_empty());
        for id in impls {
            assert!(indexed.flags[id].is_pub_reachable());
            assert!(indexed.flags[id].is_non_pub_api_reachable());
        }
    }

    #[test]
    fn public_field_inherits_reachability_from_a_public_struct() {
        let rustdoc = load_pregenerated_rustdoc("structs_are_not_modules");
        let indexed = IndexedCrate::new(&rustdoc);
        let field = find_item_id(&rustdoc, "field");
        assert!(indexed.flags[field].is_pub_reachable());
        assert!(!indexed.flags[field].is_non_pub_api_reachable());
    }

    #[test]
    fn private_field_does_not_inherit_reachability_from_a_public_struct() {
        let rustdoc = load_pregenerated_rustdoc("impl_for_ref");
        let indexed = IndexedCrate::new(&rustdoc);
        let owner = find_item_id(&rustdoc, "StringHolder");
        let field = find_item_id(&rustdoc, "content");
        assert!(indexed.flags[owner].is_pub_reachable());
        assert!(!indexed.flags[field].is_reachable());
    }

    #[test]
    fn public_field_inherits_only_public_api_reachability_in_either_path_order() {
        let rustdoc = load_pregenerated_rustdoc("structs_are_not_modules");
        let indexed = IndexedCrate::new(&rustdoc);
        let owner = find_item_id(&rustdoc, "Reexported");
        let field = find_item_id(&rustdoc, "value");

        assert!(indexed.flags[owner].is_pub_reachable());
        assert!(indexed.flags[owner].is_non_pub_api_reachable());
        assert!(indexed.flags[field].is_pub_reachable());
        assert!(!indexed.flags[field].is_non_pub_api_reachable());

        // Indexing uses the order returned by `publicly_importable_names()`.
        // Checking both orders catches a visitor that uses only the first or last path.
        let mut paths = indexed.publicly_importable_names(owner);
        paths.reverse();
        let mut inherited = super::ItemFlag::default();
        super::visit_reachability(
            &rustdoc.index,
            &rustdoc.index[owner],
            &paths,
            indexed.stability_policy,
            &mut |id, reachability| {
                if id == *field {
                    inherited.record_reachability(reachability);
                }
            },
        );
        assert!(inherited.is_pub_reachable());
        assert!(!inherited.is_non_pub_api_reachable());
    }

    /// `GENERIC` and `HIDDEN_IMPL` are both `pub` constants on `Reader`.
    /// Only the impl defining `HIDDEN_IMPL` has `#[doc(hidden)]`.
    #[test]
    fn associated_constants_inherit_reachability_from_their_impl() {
        let rustdoc = load_pregenerated_rustdoc("inherent_impl_privacy");
        let indexed = IndexedCrate::new(&rustdoc);

        let visible = indexed.flags[find_item_id(&rustdoc, "GENERIC")];
        assert!(visible.is_pub_reachable());
        assert!(!visible.is_non_pub_api_reachable());

        let hidden = indexed.flags[find_item_id(&rustdoc, "HIDDEN_IMPL")];
        assert!(!hidden.is_pub_reachable());
        assert!(hidden.is_non_pub_api_reachable());
    }

    /// Rustdoc gives `from` the same ID in the blanket `From<T> for T` impls
    /// for `PublicToken` and `HiddenToken`. Both have a hidden path, but
    /// `PublicToken` also has a public reexport. Only `HiddenToken` should
    /// contribute non-public API reachability to `from`.
    #[test]
    fn shared_method_inherits_reachability_from_both_owners() {
        let rustdoc = load_pregenerated_rustdoc("sealing_with_public_reexports");
        let indexed = IndexedCrate::new(&rustdoc);
        let method = find_item_id(&rustdoc, "from");
        assert!(indexed.publicly_importable_names(method).is_empty());

        // Even a path that can't be imported can set a reachability flag.
        // A path to `from` itself could hide a failure to visit one of its owners.
        let method_paths = indexed.visibility_tracker.collect_paths(method.0);
        assert!(method_paths.is_empty());

        let flags = indexed.flags[method];
        assert!(flags.is_pub_reachable());
        assert!(flags.is_non_pub_api_reachable());
    }

    mod reexports {
        use std::collections::{BTreeMap, BTreeSet};

        use itertools::Itertools;
        use maplit::{btreemap, btreeset};
        use rustdoc_types::{ItemEnum, Visibility};

        use crate::{ImportablePath, IndexedCrate, test_util::load_pregenerated_rustdoc};

        fn assert_exported_items_match(
            test_crate: &str,
            expected_items: &BTreeMap<&str, BTreeSet<&str>>,
        ) {
            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            for (&expected_item_name, expected_importable_paths) in expected_items {
                assert!(
                    !expected_item_name.contains(':'),
                    "only direct item names can be checked at the moment: {expected_item_name}"
                );

                let item_id_candidates = rustdoc
                    .index
                    .iter()
                    .filter_map(|(id, item)| {
                        (item.name.as_deref() == Some(expected_item_name)).then_some(id)
                    })
                    .collect_vec();
                if item_id_candidates.len() != 1 {
                    panic!(
                        "Expected to find exactly one item with name {expected_item_name}, \
                        but found these matching IDs: {item_id_candidates:?}"
                    );
                }
                let item_id = item_id_candidates[0];
                let actual_items: Vec<_> = indexed_crate
                    .publicly_importable_names(item_id)
                    .into_iter()
                    .map(|importable| importable.path.components.into_iter().join("::"))
                    .collect();
                let deduplicated_actual_items: BTreeSet<_> =
                    actual_items.iter().map(|x| x.as_str()).collect();
                assert_eq!(
                    actual_items.len(),
                    deduplicated_actual_items.len(),
                    "duplicates found: {actual_items:?}"
                );

                assert_eq!(
                    expected_importable_paths, &deduplicated_actual_items,
                    "mismatch for item name {expected_item_name}",
                );
            }
        }

        /// Allows testing for items with overlapping names, such as a function and a type
        /// with the same name (which Rust considers in separate namespaces).
        fn assert_duplicated_exported_items_match(
            test_crate: &str,
            expected_items_and_counts: &BTreeMap<&str, (usize, BTreeSet<&str>)>,
        ) {
            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            for (&expected_item_name, (expected_count, expected_importable_paths)) in
                expected_items_and_counts
            {
                assert!(
                    !expected_item_name.contains(':'),
                    "only direct item names can be checked at the moment: {expected_item_name}"
                );

                let item_id_candidates = rustdoc
                    .index
                    .iter()
                    .filter_map(|(id, item)| {
                        (item.name.as_deref() == Some(expected_item_name)).then_some(id)
                    })
                    .collect_vec();
                if item_id_candidates.len() != *expected_count {
                    panic!(
                        "Expected to find exactly {expected_count} items with name \
                        {expected_item_name}, but found these matching IDs: {item_id_candidates:?}"
                    );
                }
                for item_id in item_id_candidates {
                    let actual_items: Vec<_> = indexed_crate
                        .publicly_importable_names(item_id)
                        .into_iter()
                        .map(|importable| importable.path.components.into_iter().join("::"))
                        .collect();
                    let deduplicated_actual_items: BTreeSet<_> =
                        actual_items.iter().map(|x| x.as_str()).collect();
                    assert_eq!(
                        actual_items.len(),
                        deduplicated_actual_items.len(),
                        "duplicates found: {actual_items:?}"
                    );
                    assert_eq!(expected_importable_paths, &deduplicated_actual_items);
                }
            }
        }

        #[test]
        fn pub_inside_pub_crate_mod() {
            let test_crate = "pub_inside_pub_crate_mod";
            let expected_items = btreemap! {
                "Foo" => btreeset![],
                "Bar" => btreeset![
                    "pub_inside_pub_crate_mod::Bar",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn reexport_declarations_have_no_importable_paths() {
            let rustdoc = load_pregenerated_rustdoc("trait_member_paths");
            let indexed = IndexedCrate::new(&rustdoc);

            for is_glob in [false, true] {
                let item = rustdoc
                    .index
                    .values()
                    .find(|item| matches!(&item.inner, ItemEnum::Use(import) if import.is_glob == is_glob))
                    .expect("expected both named and glob reexports");
                assert!(indexed.publicly_importable_names(&item.id).is_empty());
            }
        }

        #[test]
        fn reexport() {
            let test_crate = "reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    "reexport::foo",
                    "reexport::inner::foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn reexport_from_private_module() {
            let test_crate = "reexport_from_private_module";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    "reexport_from_private_module::foo",
                ],
                "Bar" => btreeset![
                    "reexport_from_private_module::Bar",
                ],
                "Baz" => btreeset![
                    "reexport_from_private_module::nested::Baz",
                ],
                "quux" => btreeset![
                    "reexport_from_private_module::quux",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn renaming_reexport() {
            let test_crate = "renaming_reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    "renaming_reexport::bar",
                    "renaming_reexport::inner::foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn renaming_reexport_of_reexport() {
            let test_crate = "renaming_reexport_of_reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    "renaming_reexport_of_reexport::bar",
                    "renaming_reexport_of_reexport::foo",
                    "renaming_reexport_of_reexport::inner::foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn renaming_mod_reexport() {
            let test_crate = "renaming_mod_reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    "renaming_mod_reexport::inner::a::foo",
                    "renaming_mod_reexport::inner::b::foo",
                    "renaming_mod_reexport::direct::foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        /// Prelude registration must not reexport items, even when written as `pub use`.
        #[test]
        fn prelude_import_does_not_reexport_items() {
            let expected_items = btreemap! {
                "PreludeOnly" => btreeset![],
                "Exported" => btreeset!["prelude_import::Exported"],
            };
            assert_exported_items_match("prelude_import", &expected_items);
        }

        /// Named imports expose a route only when the import itself is public.
        #[test]
        fn private_named_imports_do_not_create_public_routes() {
            let expected_items = btreemap! {
                "PrivateNamed" => btreeset![],
                "CrateNamed" => btreeset![],
                "SuperNamed" => btreeset![],
                "PublicNamed" => btreeset![
                    "private_import_routes::named_imports::PublicNamed",
                    "private_import_routes::named_chain::PublicNamed",
                ],
            };
            assert_exported_items_match("private_import_routes", &expected_items);
        }

        /// A private module alias can still be used to name a public reexport's target.
        #[test]
        fn public_named_import_through_private_module_alias() {
            let expected_items = btreemap! {
                "Aliased" => btreeset!["private_import_routes::PublicAlias"],
            };
            assert_exported_items_match("private_import_routes", &expected_items);
        }

        /// A non-public glob exposes no paths, including through subsequent public globs.
        #[test]
        fn private_glob_chains_do_not_create_public_routes() {
            let expected_items = btreemap! {
                "PrivateGlob" => btreeset![],
                "CrateGlob" => btreeset![],
                "SuperGlob" => btreeset![],
            };
            assert_exported_items_match("private_import_routes", &expected_items);
        }

        /// Enum variant globs obey the import's visibility just as module globs do.
        #[test]
        fn private_enum_globs_do_not_create_public_routes() {
            let expected_items = btreemap! {
                "PrivateVariant" => btreeset![],
                "PublicVariant" => btreeset![
                    "private_import_routes::public_enum_glob::PublicVariant",
                ],
            };
            assert_exported_items_match("private_import_routes", &expected_items);
        }

        /// A public glob cannot expose variants of a private enum.
        #[test]
        fn public_glob_of_private_enum_has_no_public_paths() {
            let expected_items = btreemap! {
                "PrivateEnum" => btreeset![],
                "PrivateVariant" => btreeset![],
            };
            assert_exported_items_match("enum_glob_visibility", &expected_items);
        }

        /// Crate-visible enum variants remain unavailable to downstream crates after a public glob.
        #[test]
        fn public_glob_of_crate_visible_enum_has_no_public_paths() {
            let expected_items = btreemap! {
                "CrateEnum" => btreeset![],
                "CrateVariant" => btreeset![],
            };
            assert_exported_items_match("enum_glob_visibility", &expected_items);
        }

        /// A `pub(super)` enum cannot supply public variant paths through a glob chain.
        #[test]
        fn public_glob_of_super_visible_enum_has_no_public_paths() {
            let expected_items = btreemap! {
                "SuperEnum" => btreeset![],
                "SuperVariant" => btreeset![],
            };
            assert_exported_items_match("enum_glob_visibility", &expected_items);
        }

        /// A `pub(in ...)` enum cannot supply public variant paths through a glob chain.
        #[test]
        fn public_glob_of_restricted_enum_has_no_public_paths() {
            let expected_items = btreemap! {
                "RestrictedEnum" => btreeset![],
                "RestrictedVariant" => btreeset![],
            };
            assert_exported_items_match("enum_glob_visibility", &expected_items);
        }

        /// Additional public globs cannot make a private enum's variants public.
        #[test]
        fn nested_public_globs_preserve_private_enum_visibility() {
            let expected_items = btreemap! {
                "NestedEnum" => btreeset![],
                "NestedVariant" => btreeset![],
            };
            assert_exported_items_match("enum_glob_visibility", &expected_items);
        }

        /// A public enum's variants retain both their direct path and their glob path.
        #[test]
        fn public_enum_glob_preserves_public_paths() {
            let expected_items = btreemap! {
                "PublicEnum" => btreeset!["enum_glob_visibility::public_enum::PublicEnum"],
                "PublicVariant" => btreeset![
                    "enum_glob_visibility::public_enum::PublicEnum::PublicVariant",
                    "enum_glob_visibility::public_enum::PublicVariant",
                ],
            };
            assert_exported_items_match("enum_glob_visibility", &expected_items);
        }

        /// A private containing module does not prevent reexporting a public enum's variants.
        #[test]
        fn enum_glob_through_private_module_preserves_public_paths() {
            let expected_items = btreemap! {
                "PublicInPrivateModule" => btreeset![],
                "PrivateModuleVariant" => btreeset!["enum_glob_visibility::private_module::PrivateModuleVariant"],
            };
            assert_exported_items_match("enum_glob_visibility", &expected_items);
        }

        /// A private alias can name a public enum as the target of a public variant glob.
        #[test]
        fn enum_glob_through_private_alias_preserves_public_paths() {
            let expected_items = btreemap! {
                "AliasTarget" => btreeset![],
                "AliasVariant" => btreeset!["enum_glob_visibility::private_alias::AliasVariant"],
            };
            assert_exported_items_match("enum_glob_visibility", &expected_items);
        }

        /// A private enum's variants still collide with public candidates imported into the same scope.
        // Earlier rustdoc omits the private glob that brings the competing variant into scope.
        #[rustversion::since(1.101)]
        #[test]
        fn nonpublic_enum_glob_retains_collision_candidates() {
            let expected_items = btreemap! {
                "Collision" => (2, btreeset![]),
            };
            assert_duplicated_exported_items_match("enum_glob_visibility", &expected_items);
        }

        /// Public routes survive private alternatives, but a private outer glob cannot expose them.
        #[test]
        fn parallel_public_glob_routes_remain_exported() {
            let expected_items = btreemap! {
                "Shared" => btreeset![
                    "private_import_routes::shared_direct::Shared",
                    "private_import_routes::shared_public::Shared",
                    "private_import_routes::shared_routes::Shared",
                ],
            };
            assert_exported_items_match("private_import_routes", &expected_items);
        }

        /// An unhidden private route must not weaken a hidden public route's attributes.
        #[test]
        fn private_glob_routes_do_not_remove_doc_hidden() {
            use crate::indexed_crate::{Modifiers, Path};

            let rustdoc = load_pregenerated_rustdoc("private_import_routes");
            let indexed_crate = IndexedCrate::new(&rustdoc);
            let item = rustdoc
                .index
                .values()
                .find(|item| item.name.as_deref() == Some("HiddenShared"))
                .expect("missing hidden-route fixture item");
            let mut actual_paths = indexed_crate.publicly_importable_names(&item.id);
            actual_paths.sort_unstable();

            assert_eq!(
                vec![
                    ImportablePath {
                        path: Path {
                            components: vec![
                                "private_import_routes",
                                "hidden_chain",
                                "HiddenShared"
                            ],
                        },
                        modifiers: Modifiers {
                            doc_hidden: true,
                            deprecated: false,
                            unstable: false,
                        },
                    },
                    ImportablePath {
                        path: Path {
                            components: vec![
                                "private_import_routes",
                                "hidden_routes",
                                "HiddenShared"
                            ],
                        },
                        modifiers: Modifiers {
                            doc_hidden: true,
                            deprecated: false,
                            unstable: false,
                        },
                    },
                ],
                actual_paths,
            );
        }

        /// Private glob candidates still conflict with distinct public candidates in the same module.
        // Earlier rustdoc omits the private import, so its JSON cannot represent this ambiguity.
        #[rustversion::since(1.101)]
        #[test]
        fn private_glob_candidates_preserve_ambiguity() {
            let expected_items = btreemap! {
                "PrivateCandidate" => btreeset![],
                "PublicCandidate" => btreeset![],
            };
            assert_exported_items_match("private_import_routes", &expected_items);
        }

        /// A descendant's glob can encounter a private ancestor name that blocks a public candidate.
        // Earlier rustdoc omits the ancestor's private import, losing the competing name.
        #[rustversion::since(1.101)]
        #[test]
        fn private_named_ancestor_candidates_preserve_ambiguity() {
            let expected_items = btreemap! {
                "AncestorPrivate" => btreeset![],
                "AncestorPublic" => btreeset![],
            };
            assert_exported_items_match("private_import_routes", &expected_items);
        }

        /// A private named import cannot collide with a public export in a sibling scope.
        #[test]
        fn inaccessible_private_named_import_preserves_export() {
            let expected_items = btreemap! {
                "PrivateCandidate" => btreeset![],
                "PrivateExport" => btreeset!["named_import_scope::private_sibling::PrivateExport"],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// A `pub(super)` import is inaccessible outside its parent module.
        #[test]
        fn inaccessible_super_named_import_preserves_export() {
            let expected_items = btreemap! {
                "SuperCandidate" => btreeset![],
                "SuperExport" => btreeset!["named_import_scope::super_sibling::SuperExport"],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// A `pub(in ...)` import cannot conflict outside its declared visibility scope.
        #[test]
        fn inaccessible_restricted_named_import_preserves_export() {
            let expected_items = btreemap! {
                "RestrictedCandidate" => btreeset![],
                "RestrictedExport" => btreeset!["named_import_scope::restricted_sibling::RestrictedExport"],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// A private ancestor import remains a candidate when the glob is in a descendant.
        // Earlier rustdoc omits non-public imports, losing the competing name.
        #[rustversion::since(1.101)]
        #[test]
        fn accessible_private_named_import_preserves_conflict() {
            let expected_items = btreemap! {
                "AncestorCandidate" => btreeset![],
                "AncestorExport" => btreeset![],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// A `pub(super)` import can still conflict in its parent module.
        // Earlier rustdoc omits non-public imports, losing the competing name.
        #[rustversion::since(1.101)]
        #[test]
        fn accessible_super_named_import_preserves_conflict() {
            let expected_items = btreemap! {
                "AccessibleSuperCandidate" => btreeset![],
                "AccessibleSuperExport" => btreeset![],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// A `pub(in ...)` import can still conflict within its declared visibility scope.
        // Earlier rustdoc omits non-public imports, losing the competing name.
        #[rustversion::since(1.101)]
        #[test]
        fn accessible_restricted_named_import_preserves_conflict() {
            let expected_items = btreemap! {
                "AccessibleRestrictedCandidate" => btreeset![],
                "AccessibleRestrictedExport" => btreeset![],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// Filtering inaccessible candidates must retain private imports for local shadowing.
        // Earlier rustdoc omits the private import that shadows the glob.
        #[rustversion::since(1.101)]
        #[test]
        fn private_named_import_still_shadows_local_glob() {
            let expected_items = btreemap! {
                "ShadowCandidate" => btreeset![],
                "ShadowExport" => btreeset![],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// Each nested glob checks accessibility from its own declaring module.
        #[test]
        fn nested_inaccessible_named_import_preserves_export() {
            let expected_items = btreemap! {
                "NestedCandidate" => btreeset![],
                "NestedExport" => btreeset!["named_import_scope::nested_inaccessible::NestedExport"],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// An accessible non-public import does not conflict with a public path to the same item.
        #[test]
        fn crate_visible_named_import_preserves_same_item_export() {
            let expected_items = btreemap! {
                "Shared" => btreeset!["named_import_scope::same_item::Shared"],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// A `pub(crate)` import remains a collision candidate when reached through a private glob.
        // Earlier rustdoc omits non-public imports, losing the competing name.
        #[rustversion::since(1.101)]
        #[test]
        fn crate_visible_named_import_preserves_conflict_through_private_glob() {
            let expected_items = btreemap! {
                "CrateCandidate" => btreeset![],
                "CrateExport" => btreeset![],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// A module visited from an inaccessible scope must be revisited from an accessible one.
        // Earlier rustdoc omits the private import that conflicts on the second visit.
        #[rustversion::since(1.101)]
        #[test]
        fn repeated_glob_target_preserves_importing_scope() {
            let expected_items = btreemap! {
                "RepeatedCandidate" => btreeset![],
                "RepeatedExport" => btreeset![],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// A private definition in another module must not erase an independent public path.
        #[test]
        fn private_definition_preserves_independent_public_route() {
            let expected_items = btreemap! {
                "IndependentExport" => btreeset![
                    "named_import_scope::independent_public_route::Collision",
                    "named_import_scope::independent_public_route::IndependentExport",
                ],
            };
            assert_exported_items_match("named_import_scope", &expected_items);
        }

        /// A local constructor shadows a glob value without hiding the public struct type.
        #[test]
        fn local_tuple_constructor_with_private_field_shadows_glob() {
            let expected_items = btreemap! {
                "PrivateField" => btreeset![
                    "tuple_constructor_shadowing::private_field::PrivateField",
                ],
                "PRIVATE_FIELD_VALUE" => btreeset![
                    "tuple_constructor_shadowing::PRIVATE_FIELD_VALUE",
                ],
            };
            assert_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// Crate-visible fields also leave a constructor binding in the declaring module.
        #[test]
        fn local_tuple_constructor_with_crate_field_shadows_glob() {
            let expected_items = btreemap! {
                "CrateField" => btreeset!["tuple_constructor_shadowing::crate_field::CrateField"],
                "CRATE_FIELD_VALUE" => btreeset![],
            };
            assert_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// A private tuple declaration blocks a glob value without creating an exported path.
        #[test]
        fn private_local_tuple_constructor_shadows_glob() {
            let expected_items = btreemap! {
                "PrivateStruct" => btreeset![],
                "PRIVATE_STRUCT_VALUE" => btreeset![],
            };
            assert_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// A crate-visible tuple declaration also shadows values in a public glob.
        #[test]
        fn crate_visible_local_tuple_constructor_shadows_glob() {
            let expected_items = btreemap! {
                "CrateStruct" => btreeset![],
                "CRATE_STRUCT_VALUE" => btreeset![],
            };
            assert_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// A glob can export a public constructor even when a local definition shadows its type.
        #[test]
        fn public_tuple_constructor_survives_type_shadowing() {
            let expected_items = btreemap! {
                "PublicFields" => (2, btreeset![
                    "tuple_constructor_shadowing::public_constructors::PublicFields",
                ]),
            };
            assert_duplicated_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// A public zero-field tuple struct also retains its glob-importable constructor.
        #[test]
        fn zero_field_tuple_constructor_survives_type_shadowing() {
            let expected_items = btreemap! {
                "ZeroFields" => (2, btreeset![
                    "tuple_constructor_shadowing::public_constructors::ZeroFields",
                ]),
            };
            assert_duplicated_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// Brace structs do not introduce a constructor in the value namespace.
        #[test]
        fn local_brace_struct_preserves_glob_value() {
            let expected_items = btreemap! {
                "BraceStruct" => btreeset!["tuple_constructor_shadowing::brace_struct::BraceStruct"],
                "BRACE_STRUCT_VALUE" => btreeset![
                    "tuple_constructor_shadowing::brace_struct::BraceStruct",
                ],
            };
            assert_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// A named import of a tuple type does not bind its inaccessible constructor.
        #[test]
        fn named_tuple_import_without_constructor_preserves_glob_value() {
            let expected_items = btreemap! {
                "NamedImported" => btreeset!["tuple_constructor_shadowing::named_import::NamedImported"],
                "NAMED_IMPORT_VALUE" => btreeset![
                    "tuple_constructor_shadowing::named_import::NamedImported",
                ],
            };
            assert_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// A glob import of a tuple type does not bring an inaccessible constructor into scope.
        #[test]
        fn glob_tuple_import_without_constructor_preserves_glob_value() {
            let expected_items = btreemap! {
                "GlobImported" => btreeset!["tuple_constructor_shadowing::glob_import::GlobImported"],
                "GLOB_IMPORT_VALUE" => btreeset![
                    "tuple_constructor_shadowing::glob_import::GlobImported",
                ],
            };
            assert_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// A value shadowed at its source must not reappear through subsequent glob reexports.
        #[test]
        fn local_tuple_constructor_shadowing_survives_nested_globs() {
            let expected_items = btreemap! {
                "NestedField" => btreeset!["tuple_constructor_shadowing::nested_globs::NestedField"],
                "NESTED_VALUE" => btreeset![],
            };
            assert_exported_items_match("tuple_constructor_shadowing", &expected_items);
        }

        /// A non-exhaustive unit constructor cannot export a path after its type is shadowed.
        #[test]
        fn non_exhaustive_unit_constructor_has_no_glob_path() {
            let expected_items = btreemap! {
                "HiddenUnit" => btreeset![],
                "UnitName" => btreeset![
                    "non_exhaustive_constructor_visibility::shadowed_types::UnitName",
                ],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// Public fields do not make a non-exhaustive tuple constructor publicly importable.
        #[test]
        fn non_exhaustive_tuple_constructor_has_no_glob_path() {
            let expected_items = btreemap! {
                "HiddenTuple" => btreeset![],
                "TupleName" => btreeset![
                    "non_exhaustive_constructor_visibility::shadowed_types::TupleName",
                ],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// A zero-field tuple constructor has the same non-exhaustive visibility restriction.
        #[test]
        fn non_exhaustive_zero_field_constructor_has_no_glob_path() {
            let expected_items = btreemap! {
                "HiddenZero" => btreeset![],
                "ZeroName" => btreeset![
                    "non_exhaustive_constructor_visibility::shadowed_types::ZeroName",
                ],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// Ordinary constructors remain importable even when a local definition shadows their type.
        #[test]
        fn exhaustive_constructors_retain_glob_paths() {
            let expected_items = btreemap! {
                "OrdinaryUnit" => btreeset![
                    "non_exhaustive_constructor_visibility::shadowed_types::OrdinaryUnitName",
                ],
                "OrdinaryTuple" => btreeset![
                    "non_exhaustive_constructor_visibility::shadowed_types::OrdinaryTupleName",
                ],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// Nested globs must not expose a non-exhaustive constructor,
        /// but independent type exports survive.
        #[test]
        fn non_exhaustive_constructor_nested_globs_preserve_type_export() {
            let expected_items = btreemap! {
                "Nested" => btreeset!["non_exhaustive_constructor_visibility::PublicNested"],
                "NestedName" => btreeset![
                    "non_exhaustive_constructor_visibility::nested::NestedName",
                ],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// Excluding constructors must not exclude the corresponding public type bindings.
        #[test]
        fn non_exhaustive_types_retain_glob_paths() {
            let expected_items = btreemap! {
                "ExportedUnit" => btreeset![
                    "non_exhaustive_constructor_visibility::type_exports::ExportedUnit",
                ],
                "ExportedTuple" => btreeset![
                    "non_exhaustive_constructor_visibility::type_exports::ExportedTuple",
                ],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// A local constant can shadow a constructor while the type remains publicly importable.
        #[test]
        fn non_exhaustive_type_survives_value_shadowing() {
            let expected_items = btreemap! {
                "ValueShadowed" => btreeset![
                    "non_exhaustive_constructor_visibility::value_shadow::VALUE_SHADOW",
                ],
                "VALUE_SHADOW" => btreeset![
                    "non_exhaustive_constructor_visibility::value_shadow::VALUE_SHADOW",
                ],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// Non-exhaustive constructors still participate in shadowing within their defining crate.
        #[test]
        fn non_exhaustive_constructor_still_shadows_local_glob() {
            let expected_items = btreemap! {
                "LocalUnit" => btreeset![
                    "non_exhaustive_constructor_visibility::local_shadow::LocalConstructor",
                ],
                "SHADOWED_VALUE" => btreeset![],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// A non-exhaustive enum can still export its ordinary variants.
        #[test]
        fn non_exhaustive_enum_retains_variant_glob_path() {
            let expected_items = btreemap! {
                "OrdinaryVariant" => btreeset![
                    "non_exhaustive_constructor_visibility::ExtensibleEnum::OrdinaryVariant",
                    "non_exhaustive_constructor_visibility::OrdinaryVariant",
                ],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// A non-exhaustive tuple variant remains importable for use in braced patterns.
        #[test]
        fn non_exhaustive_variant_retains_glob_path() {
            let expected_items = btreemap! {
                "ExtensibleVariant" => btreeset![
                    "non_exhaustive_constructor_visibility::Variants::ExtensibleVariant",
                    "non_exhaustive_constructor_visibility::ExtensibleVariant",
                ],
            };
            assert_exported_items_match("non_exhaustive_constructor_visibility", &expected_items);
        }

        /// A crate alias shadows glob-imported types while retaining values and independent paths.
        #[test]
        fn self_crate_alias_shadows_glob_type() {
            let expected_items = btreemap! {
                "SelfShadowed" => btreeset!["extern_crate_shadowing::IndependentType"],
                "SELF_VALUE" => btreeset!["extern_crate_shadowing::self_alias::SelfAlias"],
                "SelfAlias" => btreeset!["extern_crate_shadowing::self_alias::SelfAlias"],
            };
            assert_exported_items_match("extern_crate_shadowing", &expected_items);
        }

        /// An external crate alias has the same local type-namespace shadowing behavior.
        #[test]
        fn external_crate_alias_shadows_glob_type() {
            let expected_items = btreemap! {
                "CoreShadowed" => btreeset![],
                "CORE_VALUE" => btreeset!["extern_crate_shadowing::core_alias::ExternalAlias"],
                "ExternalAlias" => btreeset!["extern_crate_shadowing::core_alias::ExternalAlias"],
            };
            assert_exported_items_match("extern_crate_shadowing", &expected_items);
        }

        /// An unrenamed extern declaration binds the crate's original name locally.
        #[test]
        fn unrenamed_extern_crate_shadows_glob_type() {
            let expected_items = btreemap! {
                "UnrenamedShadowed" => btreeset![],
                "UNRENAMED_VALUE" => btreeset!["extern_crate_shadowing::unrenamed::core"],
                "core" => btreeset!["extern_crate_shadowing::unrenamed::core"],
            };
            assert_exported_items_match("extern_crate_shadowing", &expected_items);
        }

        /// Renaming an extern declaration leaves the crate's original name available for other types.
        #[test]
        fn renamed_extern_crate_does_not_shadow_original_name() {
            let expected_items = btreemap! {
                "OriginalCoreName" => btreeset!["extern_crate_shadowing::core_alias::core"],
            };
            assert_exported_items_match("extern_crate_shadowing", &expected_items);
        }

        /// Importing a crate as `_` does not bind its original name in the type namespace.
        #[test]
        fn anonymous_extern_crate_does_not_shadow_original_name() {
            let expected_items = btreemap! {
                "AnonymousCoreName" => btreeset!["extern_crate_shadowing::anonymous::core"],
            };
            assert_exported_items_match("extern_crate_shadowing", &expected_items);
        }

        /// An anonymous crate declaration has no importable path even when public.
        #[test]
        fn anonymous_extern_crate_is_not_importable() {
            let expected_items = btreemap! {
                "_" => btreeset![],
            };
            assert_exported_items_match("extern_crate_shadowing", &expected_items);
        }

        /// Later globs preserve a crate alias's local shadowing without hiding same-named values.
        #[test]
        fn extern_crate_shadowing_survives_nested_globs() {
            let expected_items = btreemap! {
                "NestedShadowed" => btreeset![],
                "NESTED_VALUE" => btreeset!["extern_crate_shadowing::nested::NestedAlias"],
            };
            assert_exported_items_match("extern_crate_shadowing", &expected_items);
        }

        #[test]
        fn glob_reexport() {
            let test_crate = "glob_reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    "glob_reexport::foo",
                    "glob_reexport::inner::foo",
                ],
                "Bar" => btreeset![
                    "glob_reexport::Bar",
                    "glob_reexport::inner::Bar",
                ],
                "nested" => btreeset![
                    "glob_reexport::nested",
                ],
                "Baz" => btreeset![
                    "glob_reexport::Baz",
                ],
                "First" => btreeset![
                    "glob_reexport::First",
                    "glob_reexport::Baz::First",
                ],
                "Second" => btreeset![
                    "glob_reexport::Second",
                    "glob_reexport::Baz::Second",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn glob_of_glob_reexport() {
            let test_crate = "glob_of_glob_reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    "glob_of_glob_reexport::foo",
                ],
                "Bar" => btreeset![
                    "glob_of_glob_reexport::Bar",
                ],
                "Baz" => btreeset![
                    "glob_of_glob_reexport::Baz",
                ],
                "Onion" => btreeset![
                    "glob_of_glob_reexport::Onion",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn glob_of_renamed_reexport() {
            let test_crate = "glob_of_renamed_reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    "glob_of_renamed_reexport::renamed_foo",
                ],
                "Bar" => btreeset![
                    "glob_of_renamed_reexport::RenamedBar",
                ],
                "First" => btreeset![
                    "glob_of_renamed_reexport::RenamedFirst",
                ],
                "Onion" => btreeset![
                    "glob_of_renamed_reexport::RenamedOnion",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn glob_reexport_enum_variants() {
            let test_crate = "glob_reexport_enum_variants";
            let expected_items = btreemap! {
                "First" => btreeset![
                    "glob_reexport_enum_variants::First",
                ],
                "Second" => btreeset![
                    "glob_reexport_enum_variants::Second",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn glob_reexport_cycle() {
            let test_crate = "glob_reexport_cycle";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    "glob_reexport_cycle::first::foo",
                    "glob_reexport_cycle::second::foo",
                ],
                "Bar" => btreeset![
                    "glob_reexport_cycle::first::Bar",
                    "glob_reexport_cycle::second::Bar",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn infinite_recursive_reexport() {
            let test_crate = "infinite_recursive_reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    // We don't want to expand all infinitely-many names here.
                    // We only return cycle-free paths, which are the following:
                    "infinite_recursive_reexport::foo",
                    "infinite_recursive_reexport::inner::foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn infinite_indirect_recursive_reexport() {
            let test_crate = "infinite_indirect_recursive_reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    // We don't want to expand all infinitely-many names here.
                    // We only return cycle-free paths, which are the following:
                    "infinite_indirect_recursive_reexport::foo",
                    "infinite_indirect_recursive_reexport::nested::foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn infinite_corecursive_reexport() {
            let test_crate = "infinite_corecursive_reexport";
            let expected_items = btreemap! {
                "foo" => btreeset![
                    // We don't want to expand all infinitely-many names here.
                    // We only return cycle-free paths, which are the following:
                    "infinite_corecursive_reexport::a::foo",
                    "infinite_corecursive_reexport::b::a::foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn pub_type_alias_reexport() {
            let test_crate = "pub_type_alias_reexport";
            let expected_items = btreemap! {
                "Foo" => btreeset![
                    "pub_type_alias_reexport::Exported",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn pub_generic_type_alias_reexport() {
            let test_crate = "pub_generic_type_alias_reexport";
            let expected_items = btreemap! {
                "Foo" => btreeset![
                    // Only `Exported` and `ExportedRenamedParams` are re-exports.
                    //
                    //`ExportedRenamedParams` renames the generic parameters
                    // but does not change their meaning.
                    //
                    // `ExportedWithDefaults` is not a re-export because it adds
                    //
                    // The other type aliases are not equivalent since they constrain
                    // some of the underlying type's generic parameters.
                    "pub_generic_type_alias_reexport::Exported",
                    "pub_generic_type_alias_reexport::ExportedRenamedParams",
                ],
                "Exported" => btreeset![
                    // The type alias itself is also a visible item.
                    "pub_generic_type_alias_reexport::Exported",
                ],
                "ExportedWithDefaults" => btreeset![
                    // The type alias itself is also a visible item.
                    "pub_generic_type_alias_reexport::ExportedWithDefaults",
                ],
                "ExportedRenamedParams" => btreeset![
                    // The type alias itself is also a visible item.
                    "pub_generic_type_alias_reexport::ExportedRenamedParams",
                ],
                "ExportedSpecificLifetime" => btreeset![
                    "pub_generic_type_alias_reexport::ExportedSpecificLifetime",
                ],
                "ExportedSpecificType" => btreeset![
                    "pub_generic_type_alias_reexport::ExportedSpecificType",
                ],
                "ExportedSpecificConst" => btreeset![
                    "pub_generic_type_alias_reexport::ExportedSpecificConst",
                ],
                "ExportedFullySpecified" => btreeset![
                    "pub_generic_type_alias_reexport::ExportedFullySpecified",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn pub_generic_type_alias_shuffled_order() {
            let test_crate = "pub_generic_type_alias_shuffled_order";
            let expected_items = btreemap! {
                // The type aliases reverse the generic parameters' orders,
                // so they are not re-exports of the underlying types.
                "GenericFoo" => btreeset![
                    "pub_generic_type_alias_shuffled_order::inner::GenericFoo",
                ],
                "LifetimeFoo" => btreeset![
                    "pub_generic_type_alias_shuffled_order::inner::LifetimeFoo",
                ],
                "ConstFoo" => btreeset![
                    "pub_generic_type_alias_shuffled_order::inner::ConstFoo",
                ],
                "ReversedGenericFoo" => btreeset![
                    "pub_generic_type_alias_shuffled_order::ReversedGenericFoo",
                ],
                "ReversedLifetimeFoo" => btreeset![
                    "pub_generic_type_alias_shuffled_order::ReversedLifetimeFoo",
                ],
                "ReversedConstFoo" => btreeset![
                    "pub_generic_type_alias_shuffled_order::ReversedConstFoo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn pub_generic_type_alias_added_defaults() {
            let test_crate = "pub_generic_type_alias_added_defaults";
            let expected_items = btreemap! {
                "Foo" => btreeset![
                    "pub_generic_type_alias_added_defaults::inner::Foo",
                ],
                "Bar" => btreeset![
                    "pub_generic_type_alias_added_defaults::inner::Bar",
                ],
                "DefaultFoo" => btreeset![
                    "pub_generic_type_alias_added_defaults::DefaultFoo",
                ],
                "DefaultBar" => btreeset![
                    "pub_generic_type_alias_added_defaults::DefaultBar",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn pub_generic_type_alias_changed_defaults() {
            let test_crate = "pub_generic_type_alias_changed_defaults";
            let expected_items = btreemap! {
                // The type aliases change the default values of the generic parameters,
                // so they are not re-exports of the underlying types.
                "Foo" => btreeset![
                    "pub_generic_type_alias_changed_defaults::inner::Foo",
                ],
                "Bar" => btreeset![
                    "pub_generic_type_alias_changed_defaults::inner::Bar",
                ],
                "ExportedWithoutTypeDefault" => btreeset![
                    "pub_generic_type_alias_changed_defaults::ExportedWithoutTypeDefault",
                ],
                "ExportedWithoutConstDefault" => btreeset![
                    "pub_generic_type_alias_changed_defaults::ExportedWithoutConstDefault",
                ],
                "ExportedWithoutDefaults" => btreeset![
                    "pub_generic_type_alias_changed_defaults::ExportedWithoutDefaults",
                ],
                "ExportedWithDifferentTypeDefault" => btreeset![
                    "pub_generic_type_alias_changed_defaults::ExportedWithDifferentTypeDefault",
                ],
                "ExportedWithDifferentConstDefault" => btreeset![
                    "pub_generic_type_alias_changed_defaults::ExportedWithDifferentConstDefault",
                ],
                "ExportedWithDifferentDefaults" => btreeset![
                    "pub_generic_type_alias_changed_defaults::ExportedWithDifferentDefaults",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn pub_generic_type_alias_same_signature_but_not_equivalent() {
            let test_crate = "pub_generic_type_alias_same_signature_but_not_equivalent";
            let expected_items = btreemap! {
                "GenericFoo" => btreeset![
                    "pub_generic_type_alias_same_signature_but_not_equivalent::inner::GenericFoo",
                ],
                "ChangedFoo" => btreeset![
                    "pub_generic_type_alias_same_signature_but_not_equivalent::ChangedFoo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn pub_type_alias_of_type_alias() {
            let test_crate = "pub_type_alias_of_type_alias";
            let expected_items = btreemap! {
                "Foo" => btreeset![
                    "pub_type_alias_of_type_alias::inner::Foo",
                    "pub_type_alias_of_type_alias::inner::AliasedFoo",
                    "pub_type_alias_of_type_alias::ExportedFoo",
                ],
                "Bar" => btreeset![
                    "pub_type_alias_of_type_alias::inner::Bar",
                    "pub_type_alias_of_type_alias::inner::AliasedBar",
                    "pub_type_alias_of_type_alias::ExportedBar",
                ],
                "AliasedFoo" => btreeset![
                    "pub_type_alias_of_type_alias::inner::AliasedFoo",
                    "pub_type_alias_of_type_alias::ExportedFoo",
                ],
                "AliasedBar" => btreeset![
                    "pub_type_alias_of_type_alias::inner::AliasedBar",
                    "pub_type_alias_of_type_alias::ExportedBar",
                ],
                "ExportedFoo" => btreeset![
                    "pub_type_alias_of_type_alias::ExportedFoo",
                ],
                "ExportedBar" => btreeset![
                    "pub_type_alias_of_type_alias::ExportedBar",
                ],
                "DifferentLifetimeBar" => btreeset![
                    "pub_type_alias_of_type_alias::DifferentLifetimeBar",
                ],
                "DifferentGenericBar" => btreeset![
                    "pub_type_alias_of_type_alias::DifferentGenericBar",
                ],
                "DifferentConstBar" => btreeset![
                    "pub_type_alias_of_type_alias::DifferentConstBar",
                ],
                "ReorderedBar" => btreeset![
                    "pub_type_alias_of_type_alias::ReorderedBar",
                ],
                "DefaultValueBar" => btreeset![
                    "pub_type_alias_of_type_alias::DefaultValueBar",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn pub_type_alias_of_composite_type() {
            let test_crate = "pub_type_alias_of_composite_type";
            let expected_items = btreemap! {
                "Foo" => btreeset![
                    "pub_type_alias_of_composite_type::inner::Foo",
                ],
                "I64Tuple" => btreeset![
                    "pub_type_alias_of_composite_type::I64Tuple",
                ],
                "MixedTuple" => btreeset![
                    "pub_type_alias_of_composite_type::MixedTuple",
                ],
                "GenericTuple" => btreeset![
                    "pub_type_alias_of_composite_type::GenericTuple",
                ],
                "LifetimeTuple" => btreeset![
                    "pub_type_alias_of_composite_type::LifetimeTuple",
                ],
                "ConstTuple" => btreeset![
                    "pub_type_alias_of_composite_type::ConstTuple",
                ],
                "DefaultGenericTuple" => btreeset![
                    "pub_type_alias_of_composite_type::DefaultGenericTuple",
                ],
                "DefaultConstTuple" => btreeset![
                    "pub_type_alias_of_composite_type::DefaultConstTuple",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn pub_generic_type_alias_omitted_default() {
            let test_crate = "pub_generic_type_alias_omitted_default";
            let expected_items = btreemap! {
                "DefaultConst" => btreeset![
                    "pub_generic_type_alias_omitted_default::inner::DefaultConst",
                ],
                "DefaultType" => btreeset![
                    "pub_generic_type_alias_omitted_default::inner::DefaultType",
                ],
                "ConstOnly" => btreeset![
                    "pub_generic_type_alias_omitted_default::inner::ConstOnly",
                ],
                "TypeOnly" => btreeset![
                    "pub_generic_type_alias_omitted_default::inner::TypeOnly",
                ],
                "OmittedConst" => btreeset![
                    "pub_generic_type_alias_omitted_default::OmittedConst",
                ],
                "OmittedType" => btreeset![
                    "pub_generic_type_alias_omitted_default::OmittedType",
                ],
                "NonGenericConst" => btreeset![
                    "pub_generic_type_alias_omitted_default::NonGenericConst",
                ],
                "NonGenericType" => btreeset![
                    "pub_generic_type_alias_omitted_default::NonGenericType",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn swapping_names() {
            let test_crate = "swapping_names";
            let expected_items = btreemap! {
                "Foo" => btreeset![
                    "swapping_names::Foo",
                    "swapping_names::inner::Bar",
                    "swapping_names::inner::nested::Foo",
                ],
                "Bar" => btreeset![
                    "swapping_names::Bar",
                    "swapping_names::inner::Foo",
                    "swapping_names::inner::nested::Bar",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn overlapping_glob_and_local_module() {
            let test_crate = "overlapping_glob_and_local_module";
            let expected_items = btreemap! {
                "Foo" => btreeset![
                    "overlapping_glob_and_local_module::sibling::duplicated::Foo",
                ],
                "Bar" => btreeset![
                    "overlapping_glob_and_local_module::inner::duplicated::Bar",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn overlapping_glob_and_renamed_module() {
            let test_crate = "overlapping_glob_and_renamed_module";
            let expected_items = btreemap! {
                "Foo" => btreeset![
                    "overlapping_glob_and_renamed_module::sibling::duplicated::Foo",
                ],
                "Bar" => btreeset![
                    "overlapping_glob_and_renamed_module::inner::duplicated::Bar",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn type_and_value_with_matching_names() {
            let test_crate = "type_and_value_with_matching_names";
            let expected_items = btreemap! {
                "Foo" => (2, btreeset![
                    "type_and_value_with_matching_names::Foo",
                    "type_and_value_with_matching_names::nested::Foo",
                ]),
                "Bar" => (2, btreeset![
                    "type_and_value_with_matching_names::Bar",
                    "type_and_value_with_matching_names::nested::Bar",
                ]),
            };

            assert_duplicated_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn no_shadowing_across_namespaces() {
            let test_crate = "no_shadowing_across_namespaces";
            let expected_items = btreemap! {
                "Foo" => (2, btreeset![
                    "no_shadowing_across_namespaces::Foo",
                    "no_shadowing_across_namespaces::nested::Foo",
                ]),
            };

            assert_duplicated_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn explicit_reexport_of_matching_names() {
            let test_crate = "explicit_reexport_of_matching_names";
            let expected_items = btreemap! {
                "Foo" => (2, btreeset![
                    "explicit_reexport_of_matching_names::Bar",
                    "explicit_reexport_of_matching_names::Foo",
                    "explicit_reexport_of_matching_names::nested::Foo",
                ]),
            };

            assert_duplicated_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn overlapping_glob_and_local_item() {
            let test_crate = "overlapping_glob_and_local_item";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let foo_ids = rustdoc
                .index
                .iter()
                .filter_map(|(id, item)| (item.name.as_deref() == Some("Foo")).then_some(id))
                .collect_vec();
            if foo_ids.len() != 2 {
                panic!(
                    "Expected to find exactly 2 items with name \
                    Foo, but found these matching IDs: {foo_ids:?}"
                );
            }

            let item_id_candidates = rustdoc
                .index
                .iter()
                .filter_map(|(id, item)| {
                    (matches!(item.name.as_deref(), Some("Foo" | "Bar"))).then_some(id)
                })
                .collect_vec();
            if item_id_candidates.len() != 3 {
                panic!(
                    "Expected to find exactly 3 items named Foo or Bar, \
                    but found these matching IDs: {item_id_candidates:?}"
                );
            }

            let mut all_importable_paths = Vec::new();
            for item_id in item_id_candidates {
                let actual_items: Vec<_> = indexed_crate
                    .publicly_importable_names(item_id)
                    .into_iter()
                    .map(|importable| importable.path.components.into_iter().join("::"))
                    .collect();
                let deduplicated_actual_items: BTreeSet<_> =
                    actual_items.iter().map(|x| x.as_str()).collect();
                assert_eq!(
                    actual_items.len(),
                    deduplicated_actual_items.len(),
                    "duplicates found: {actual_items:?}"
                );

                if deduplicated_actual_items
                    .first()
                    .expect("no names")
                    .ends_with("::Foo")
                {
                    assert_eq!(
                        deduplicated_actual_items.len(),
                        1,
                        "\
expected exactly one importable path for `Foo` items in this crate but got: {actual_items:?}"
                    );
                } else {
                    assert_eq!(
                        deduplicated_actual_items,
                        btreeset! {
                            "overlapping_glob_and_local_item::Bar",
                            "overlapping_glob_and_local_item::inner::Bar",
                        }
                    );
                }

                all_importable_paths.extend(actual_items);
            }

            all_importable_paths.sort_unstable();
            assert_eq!(
                vec![
                    "overlapping_glob_and_local_item::Bar",
                    "overlapping_glob_and_local_item::Foo",
                    "overlapping_glob_and_local_item::inner::Bar",
                    "overlapping_glob_and_local_item::inner::Foo",
                ],
                all_importable_paths,
            );
        }

        #[test]
        fn nested_overlapping_glob_and_local_item() {
            let test_crate = "nested_overlapping_glob_and_local_item";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let item_id_candidates = rustdoc
                .index
                .iter()
                .filter_map(|(id, item)| (item.name.as_deref() == Some("Foo")).then_some(id))
                .collect_vec();
            if item_id_candidates.len() != 2 {
                panic!(
                    "Expected to find exactly 2 items with name \
                    Foo, but found these matching IDs: {item_id_candidates:?}"
                );
            }

            let mut all_importable_paths = Vec::new();
            for item_id in item_id_candidates {
                let actual_items: Vec<_> = indexed_crate
                    .publicly_importable_names(item_id)
                    .into_iter()
                    .map(|importable| importable.path.components.into_iter().join("::"))
                    .collect();
                let deduplicated_actual_items: BTreeSet<_> =
                    actual_items.iter().map(|x| x.as_str()).collect();

                assert_eq!(
                    actual_items.len(),
                    deduplicated_actual_items.len(),
                    "duplicates found: {actual_items:?}"
                );

                match deduplicated_actual_items.len() {
                    1 => assert_eq!(
                        deduplicated_actual_items,
                        btreeset! { "nested_overlapping_glob_and_local_item::Foo" },
                    ),
                    2 => assert_eq!(
                        deduplicated_actual_items,
                        btreeset! {
                            "nested_overlapping_glob_and_local_item::inner::Foo",
                            "nested_overlapping_glob_and_local_item::inner::nested::Foo",
                        }
                    ),
                    _ => unreachable!("unexpected value for {deduplicated_actual_items:?}"),
                };

                all_importable_paths.extend(actual_items);
            }

            all_importable_paths.sort_unstable();
            assert_eq!(
                vec![
                    "nested_overlapping_glob_and_local_item::Foo",
                    "nested_overlapping_glob_and_local_item::inner::Foo",
                    "nested_overlapping_glob_and_local_item::inner::nested::Foo",
                ],
                all_importable_paths,
            );
        }

        #[test]
        fn cyclic_overlapping_glob_and_local_item() {
            let test_crate = "cyclic_overlapping_glob_and_local_item";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let item_id_candidates = rustdoc
                .index
                .iter()
                .filter_map(|(id, item)| (item.name.as_deref() == Some("Foo")).then_some(id))
                .collect_vec();
            if item_id_candidates.len() != 2 {
                panic!(
                    "Expected to find exactly 2 items with name \
                    Foo, but found these matching IDs: {item_id_candidates:?}"
                );
            }

            let mut all_importable_paths = Vec::new();
            for item_id in item_id_candidates {
                let actual_items: Vec<_> = indexed_crate
                    .publicly_importable_names(item_id)
                    .into_iter()
                    .map(|importable| importable.path.components.into_iter().join("::"))
                    .collect();
                let deduplicated_actual_items: BTreeSet<_> =
                    actual_items.iter().map(|x| x.as_str()).collect();

                assert_eq!(
                    actual_items.len(),
                    deduplicated_actual_items.len(),
                    "duplicates found: {actual_items:?}"
                );

                match deduplicated_actual_items.len() {
                    1 => assert_eq!(
                        btreeset! { "cyclic_overlapping_glob_and_local_item::Foo" },
                        deduplicated_actual_items,
                    ),
                    4 => assert_eq!(
                        btreeset! {
                            "cyclic_overlapping_glob_and_local_item::inner::Foo",
                            "cyclic_overlapping_glob_and_local_item::inner::nested::Foo",
                            "cyclic_overlapping_glob_and_local_item::nested::Foo",
                            "cyclic_overlapping_glob_and_local_item::nested::inner::Foo",
                        },
                        deduplicated_actual_items,
                    ),
                    _ => unreachable!("unexpected value for {deduplicated_actual_items:?}"),
                };

                all_importable_paths.extend(actual_items);
            }

            all_importable_paths.sort_unstable();
            assert_eq!(
                vec![
                    "cyclic_overlapping_glob_and_local_item::Foo",
                    "cyclic_overlapping_glob_and_local_item::inner::Foo",
                    "cyclic_overlapping_glob_and_local_item::inner::nested::Foo",
                    "cyclic_overlapping_glob_and_local_item::nested::Foo",
                    "cyclic_overlapping_glob_and_local_item::nested::inner::Foo",
                ],
                all_importable_paths,
            );
        }

        #[test]
        fn overlapping_glob_of_enum_with_local_item() {
            let test_crate = "overlapping_glob_of_enum_with_local_item";
            let easy_expected_items = btreemap! {
                "Foo" => btreeset![
                    "overlapping_glob_of_enum_with_local_item::Foo",
                ],
                "Second" => btreeset![
                    "overlapping_glob_of_enum_with_local_item::Foo::Second",
                    "overlapping_glob_of_enum_with_local_item::inner::Second",
                ],
            };

            // Check the "easy" cases: `Foo` and `Second`.
            // This is necessary but not sufficient to confirm our implementation works,
            // since it doesn't check anything about `First` which is the point of this test case.
            assert_exported_items_match(test_crate, &easy_expected_items);

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let items_named_first: Vec<_> = indexed_crate
                .inner
                .index
                .values()
                .filter(|item| item.name.as_deref() == Some("First"))
                .collect();
            assert_eq!(2, items_named_first.len(), "{items_named_first:?}");
            let variant_item = items_named_first
                .iter()
                .copied()
                .find(|item| matches!(item.inner, ItemEnum::Variant(..)))
                .expect("no variant item found");
            let struct_item = items_named_first
                .iter()
                .copied()
                .find(|item| matches!(item.inner, ItemEnum::Struct(..)))
                .expect("no struct item found");

            assert_eq!(
                vec![ImportablePath::new(
                    vec!["overlapping_glob_of_enum_with_local_item", "Foo", "First"],
                    false,
                    false,
                    false,
                )],
                indexed_crate.publicly_importable_names(&variant_item.id),
            );
            assert_eq!(
                // The struct definition overrides the glob-imported variant here.
                vec![ImportablePath::new(
                    vec!["overlapping_glob_of_enum_with_local_item", "inner", "First"],
                    false,
                    false,
                    false,
                )],
                indexed_crate.publicly_importable_names(&struct_item.id),
            );
        }

        #[test]
        fn glob_of_enum_does_not_shadow_local_fn() {
            let test_crate = "glob_of_enum_does_not_shadow_local_fn";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let first_ids = rustdoc
                .index
                .iter()
                .filter_map(|(id, item)| (item.name.as_deref() == Some("First")).then_some(id))
                .collect_vec();
            if first_ids.len() != 2 {
                panic!(
                    "Expected to find exactly 2 items with name \
                    First, but found these matching IDs: {first_ids:?}"
                );
            }

            for item_id in first_ids {
                let actual_items: Vec<_> = indexed_crate
                    .publicly_importable_names(item_id)
                    .into_iter()
                    .map(|importable| importable.path.components.into_iter().join("::"))
                    .collect();
                let deduplicated_actual_items: BTreeSet<_> =
                    actual_items.iter().map(|x| x.as_str()).collect();
                assert_eq!(
                    actual_items.len(),
                    deduplicated_actual_items.len(),
                    "duplicates found: {actual_items:?}"
                );

                let expected_items = match &rustdoc.index[item_id].inner {
                    ItemEnum::Variant(..) => {
                        vec!["glob_of_enum_does_not_shadow_local_fn::Foo::First"]
                    }
                    ItemEnum::Function(..) => {
                        vec!["glob_of_enum_does_not_shadow_local_fn::inner::First"]
                    }
                    other => {
                        unreachable!("item {item_id:?} had unexpected inner content: {other:?}")
                    }
                };

                assert_eq!(expected_items, actual_items);
            }
        }

        /// Private imports shadow public glob exports.
        #[rustversion::attr(
            before(1.101),  // fixed in 1.101 in https://github.com/rust-lang/rust/pull/161362
            should_panic = "expected no importable item names but found \
                            [\"overlapping_glob_and_private_import::inner::Foo\"]"
        )]
        #[test]
        fn overlapping_glob_and_private_import() {
            let test_crate = "overlapping_glob_and_private_import";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let item_id_candidates = rustdoc
                .index
                .iter()
                .filter_map(|(id, item)| (item.name.as_deref() == Some("Foo")).then_some(id))
                .collect_vec();
            if item_id_candidates.len() != 2 {
                panic!(
                    "Expected to find exactly 2 items with name \
                    Foo, but found these matching IDs: {item_id_candidates:?}"
                );
            }

            for item_id in item_id_candidates {
                let actual_items: Vec<_> = indexed_crate
                    .publicly_importable_names(item_id)
                    .into_iter()
                    .map(|importable| importable.path.components.into_iter().join("::"))
                    .collect();

                assert!(
                    actual_items.is_empty(),
                    "expected no importable item names but found {actual_items:?}"
                );
            }
        }

        /// Our logic for determining whether a tuple struct's implicit constructor is exported
        /// is too simplistic: it assumes "yes" if all fields are pub, and "no" otherwise.
        /// This is why this test currently fails.
        /// TODO: fix this once rustdoc includes shadowing information
        ///       <https://github.com/rust-lang/rust/issues/111338>
        ///
        /// Its sibling test `visibility_modifier_avoids_shadowing` ensures that shadowing is
        /// not inappropriately applied when the tuple constructors do *not* shadow each other.
        #[test]
        #[should_panic = "expected no importable item names but found \
                         [\"visibility_modifier_causes_shadowing::Foo\"]"]
        fn visibility_modifier_causes_shadowing() {
            let test_crate = "visibility_modifier_causes_shadowing";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let item_id_candidates = rustdoc
                .index
                .iter()
                .filter_map(|(id, item)| (item.name.as_deref() == Some("Foo")).then_some(id))
                .collect_vec();
            if item_id_candidates.len() != 3 {
                panic!(
                    "Expected to find exactly 3 items with name \
                    Foo, but found these matching IDs: {item_id_candidates:?}"
                );
            }

            for item_id in item_id_candidates {
                let actual_items: Vec<_> = indexed_crate
                    .publicly_importable_names(item_id)
                    .into_iter()
                    .map(|importable| importable.path.components.into_iter().join("::"))
                    .collect();

                assert!(
                    actual_items.is_empty(),
                    "expected no importable item names but found {actual_items:?}"
                );
            }
        }

        #[test]
        fn visibility_modifier_avoids_shadowing() {
            let test_crate = "visibility_modifier_avoids_shadowing";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let item_id_candidates = rustdoc
                .index
                .iter()
                .filter_map(|(id, item)| (item.name.as_deref() == Some("Foo")).then_some(id))
                .collect_vec();
            if item_id_candidates.len() != 3 {
                panic!(
                    "Expected to find exactly 3 items with name \
                    Foo, but found these matching IDs: {item_id_candidates:?}"
                );
            }

            for item_id in item_id_candidates {
                let actual_items: Vec<_> = indexed_crate
                    .publicly_importable_names(item_id)
                    .into_iter()
                    .map(|importable| importable.path.components.into_iter().join("::"))
                    .collect();

                if rustdoc.index[item_id].visibility == Visibility::Public {
                    assert_eq!(
                        vec!["visibility_modifier_avoids_shadowing::Foo"],
                        actual_items,
                    );
                } else {
                    assert!(
                        actual_items.is_empty(),
                        "expected no importable item names but found {actual_items:?}"
                    );
                }
            }
        }

        #[test]
        fn glob_vs_glob_shadowing() {
            let test_crate = "glob_vs_glob_shadowing";

            let expected_items = btreemap! {
                "Foo" => (2, btreeset![]),
                "Bar" => (1, btreeset![
                    "glob_vs_glob_shadowing::Bar",
                ]),
                "Baz" => (1, btreeset![
                    "glob_vs_glob_shadowing::Baz",
                ]),
            };

            assert_duplicated_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn glob_vs_glob_shadowing_downstream() {
            let test_crate = "glob_vs_glob_shadowing_downstream";

            let expected_items = btreemap! {
                "Foo" => (3, btreeset![]),
                "Bar" => (1, btreeset![
                    "glob_vs_glob_shadowing_downstream::second::Bar",
                ]),
            };

            assert_duplicated_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn glob_vs_glob_no_shadowing_for_same_item() {
            let test_crate = "glob_vs_glob_no_shadowing_for_same_item";

            let expected_items = btreemap! {
                "Foo" => btreeset![
                    "glob_vs_glob_no_shadowing_for_same_item::Foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn glob_vs_glob_no_shadowing_for_same_renamed_item() {
            let test_crate = "glob_vs_glob_no_shadowing_for_same_renamed_item";

            let expected_items = btreemap! {
                "Bar" => btreeset![
                    "glob_vs_glob_no_shadowing_for_same_renamed_item::Foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn glob_vs_glob_no_shadowing_for_same_multiply_renamed_item() {
            let test_crate = "glob_vs_glob_no_shadowing_for_same_multiply_renamed_item";

            let expected_items = btreemap! {
                "Bar" => btreeset![
                    "glob_vs_glob_no_shadowing_for_same_multiply_renamed_item::Foo",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn reexport_consts_and_statics() {
            let test_crate = "reexport_consts_and_statics";
            let expected_items = btreemap! {
                "FIRST" => btreeset![
                    "reexport_consts_and_statics::FIRST",
                    "reexport_consts_and_statics::inner::FIRST",
                ],
                "SECOND" => btreeset![
                    "reexport_consts_and_statics::SECOND",
                    "reexport_consts_and_statics::inner::SECOND",
                ],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn reexport_as_underscore() {
            let test_crate = "reexport_as_underscore";
            let expected_items = btreemap! {
                "Struct" => btreeset![
                    "reexport_as_underscore::Struct",
                ],
                "Trait" => btreeset![],
                "hidden" => btreeset![],
                "UnderscoreImported" => btreeset![],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn nested_reexport_as_underscore() {
            let test_crate = "nested_reexport_as_underscore";
            let expected_items = btreemap! {
                "Trait" => btreeset![],  // no importable paths!
            };

            assert_exported_items_match(test_crate, &expected_items);
        }

        #[test]
        fn overlapping_reexport_as_underscore() {
            let test_crate = "overlapping_reexport_as_underscore";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let item_id_candidates = rustdoc
                .index
                .iter()
                .filter_map(|(id, item)| (item.name.as_deref() == Some("Example")).then_some(id))
                .collect_vec();
            if item_id_candidates.len() != 2 {
                panic!(
                    "Expected to find exactly 2 items with name \
                    Example, but found these matching IDs: {item_id_candidates:?}"
                );
            }

            for item_id in item_id_candidates {
                let importable_paths: Vec<_> = indexed_crate
                    .publicly_importable_names(item_id)
                    .into_iter()
                    .map(|importable| importable.path.components.into_iter().join("::"))
                    .collect();

                match &rustdoc.index[item_id].inner {
                    ItemEnum::Struct(..) => {
                        assert_eq!(
                            vec!["overlapping_reexport_as_underscore::Example"],
                            importable_paths,
                        );
                    }
                    ItemEnum::Trait(..) => {
                        assert!(
                            importable_paths.is_empty(),
                            "expected no importable item names but found {importable_paths:?}"
                        );
                    }
                    _ => unreachable!(
                        "unexpected item for ID {item_id:?}: {:?}",
                        rustdoc.index[item_id]
                    ),
                }
            }
        }

        #[test]
        fn reexport_declarative_macro() {
            let test_crate = "reexport_declarative_macro";
            let expected_items = btreemap! {
                "top_level_exported" => btreeset![
                    "reexport_declarative_macro::top_level_exported",
                ],
                "private_mod_exported" => btreeset![
                    "reexport_declarative_macro::private_mod_exported",
                ],
                "top_level_reexported" => btreeset![
                    "reexport_declarative_macro::top_level_reexported",
                    "reexport_declarative_macro::macros::top_level_reexported",
                    "reexport_declarative_macro::reexports::top_level_reexported",
                    "reexport_declarative_macro::glob_reexports::top_level_reexported",
                ],
                "private_mod_reexported" => btreeset![
                    "reexport_declarative_macro::private_mod_reexported",
                    "reexport_declarative_macro::macros::private_mod_reexported",
                    "reexport_declarative_macro::reexports::private_mod_reexported",
                    "reexport_declarative_macro::glob_reexports::private_mod_reexported",
                ],
                "top_level_not_exported" => btreeset![],
                "private_mod_not_exported" => btreeset![],
            };

            assert_exported_items_match(test_crate, &expected_items);
        }
    }

    mod index_tests {
        use itertools::Itertools;

        use crate::{
            IndexedCrate,
            indexed_crate::{ImplEntry, listed_impls},
            test_util::load_pregenerated_rustdoc,
        };

        /// `Impl.method` can fall back to a scan when the owner lookup misses,
        /// so query results alone can hide an incomplete index.
        ///
        /// Rustdoc lists `impl ReadFrom<Source> for MultiMethodOwner` under
        /// both `Source` and `MultiMethodOwner`. Either is a valid owner.
        #[test]
        fn impl_owner_index_covers_inherent_and_trait_impls() {
            let rustdoc = load_pregenerated_rustdoc("method_lookup_optimization");
            let indexed_crate = IndexedCrate::new(&rustdoc);
            let id = super::find_item_id(&rustdoc, "MultiMethodOwner");
            let rustdoc_types::ItemEnum::Struct(owner) = &rustdoc.index[id].inner else {
                panic!("MultiMethodOwner must be a struct");
            };

            for impl_id in &owner.impls {
                let owner_id = indexed_crate.impl_owner_index[impl_id];
                let recorded_owner = &rustdoc.index[&owner_id];
                assert!(listed_impls(recorded_owner).contains(impl_id));
            }
        }

        /// The `Decode` impl on `Widths` has no methods.
        /// If we indexed it as inherent, a query requiring the `method` edge
        /// would still discard it. Compare impl IDs directly to catch that mistake.
        #[test]
        fn inherent_impl_index_matches_listed_inherent_impls() {
            let rustdoc = load_pregenerated_rustdoc("impl_owner_instantiations");
            let indexed_crate = IndexedCrate::new(&rustdoc);
            let id = super::find_item_id(&rustdoc, "Widths");
            let rustdoc_types::ItemEnum::Union(union) = &rustdoc.index[id].inner else {
                panic!("Widths must be a union");
            };

            let mut expected = union
                .impls
                .iter()
                .filter_map(|id| rustdoc.index.get(id))
                .filter_map(|item| match &item.inner {
                    rustdoc_types::ItemEnum::Impl(impl_) if impl_.trait_.is_none() => Some(item.id),
                    _ => None,
                })
                .collect_vec();
            assert!(
                expected.len() > 1,
                "need multiple inherent impls on `Widths` to catch one overwriting another"
            );
            let mut actual = indexed_crate.inherent_impl_index[id]
                .iter()
                .map(|item| item.id)
                .collect_vec();

            expected.sort_unstable();
            actual.sort_unstable();
            assert_eq!(expected, actual);
        }

        /// `PubInPriv` is declared `pub` in a private module and isn't reexported,
        /// so it has no importable path. A query requiring `importable_path`
        /// would discard it even if the adapter visited it in the struct index.
        /// Check the index directly to catch that extra work.
        #[test]
        fn struct_index_excludes_public_items_without_paths() {
            let rustdoc = load_pregenerated_rustdoc("importable_paths");
            let indexed_crate = IndexedCrate::new(&rustdoc);
            let structs = &indexed_crate.importable_item_kind_index.structs;
            let pub_in_priv = super::find_item_id(&rustdoc, "PubInPriv");
            assert_eq!(
                rustdoc.index[pub_in_priv].visibility,
                rustdoc_types::Visibility::Public
            );
            assert!(!structs.contains_key(pub_in_priv));
            assert!(structs.contains_key(super::find_item_id(&rustdoc, "HiddenGlobOnly")));
            assert!(structs.contains_key(super::find_item_id(&rustdoc, "BothHiddenAndVisible")));
        }

        /// Keep `Foo::inside_impl_block` public so the visibility check alone
        /// can't exclude it from the free function index.
        ///
        /// Queries that use this index require an `importable_path`. Since
        /// `Foo::inside_impl_block` cannot be imported, that edge would hide
        /// the mistake if we indexed it as a free function. Check the index directly.
        #[test]
        fn free_function_index_excludes_associated_functions() {
            let rustdoc = load_pregenerated_rustdoc("function_has_body");
            let indexed_crate = IndexedCrate::new(&rustdoc);
            let mut names = indexed_crate
                .importable_item_kind_index
                .free_functions
                .values()
                .map(|item| item.name.as_deref().expect("missing function name"))
                .collect_vec();
            names.sort_unstable();
            assert_eq!(["extern_no_body", "top_level"], names.as_slice());
        }

        #[test]
        fn defaulted_trait_items_overridden_in_impls_have_single_item_in_index() {
            let test_crate = "defaulted_trait_items_overridden_in_impls";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let impl_owner = indexed_crate
                .inner
                .index
                .values()
                .filter(|item| item.name.as_deref() == Some("Example"))
                .exactly_one()
                .expect("failed to find exactly one Example item");
            let trait_item = indexed_crate
                .inner
                .index
                .values()
                .filter(|item| item.name.as_deref() == Some("Trait"))
                .exactly_one()
                .expect("failed to find exactly one Trait item");
            let trait_provided_items: Vec<_> = match &trait_item.inner {
                rustdoc_types::ItemEnum::Trait(t) => t
                    .items
                    .iter()
                    .map(|id| &indexed_crate.inner.index[id])
                    .collect(),
                _ => unreachable!(),
            };
            let trait_provided_method = trait_provided_items
                .iter()
                .copied()
                .filter(|item| matches!(item.inner, rustdoc_types::ItemEnum::Function { .. }))
                .exactly_one()
                .expect("more than one provided method");

            let impl_index = &indexed_crate.impl_method_index;
            let method_entries = impl_index
                .get(&ImplEntry::new(&impl_owner.id, "method"))
                .expect("no method entries found");

            // Associated const items aren't part of the `impl_index` at the moment, it's just methods.
            let const_entries = impl_index.get(&ImplEntry::new(&impl_owner.id, "N"));
            assert_eq!(const_entries, None, "{const_entries:#?}");

            // There's exactly one provided method and it isn't the trait's default one.
            assert_eq!(method_entries.len(), 1, "{method_entries:#?}");
            assert_ne!(method_entries[0].1, trait_provided_method);
        }

        #[test]
        fn provided_trait_method_index_ignores_same_named_associated_types() {
            let test_crate = "defaulted_trait_items_overridden_in_impls";

            let rustdoc = load_pregenerated_rustdoc(test_crate);
            let indexed_crate = IndexedCrate::new(&rustdoc);

            let impl_owner = indexed_crate
                .inner
                .index
                .values()
                .filter(|item| item.name.as_deref() == Some("SameNameExample"))
                .exactly_one()
                .expect("failed to find exactly one SameNameExample item");

            let impl_index = &indexed_crate.impl_method_index;
            let method_entries = impl_index
                .get(&ImplEntry::new(&impl_owner.id, "method"))
                .expect("no method entries found");

            assert_eq!(method_entries.len(), 1, "{method_entries:#?}");
            assert!(
                matches!(
                    method_entries[0].1.inner,
                    rustdoc_types::ItemEnum::Function(..)
                ),
                "impl method index included a non-function item: {method_entries:#?}",
            );
        }
    }
}
