use rustdoc_types::{Id, Item, ItemSummary};

use crate::{
    attributes::Attribute, hashtables::HashMap, indexed_crate::ImportablePath,
    stability::PublicApiStabilityPolicy,
};

#[derive(Debug, Clone, Copy)]
#[repr(transparent)]
pub(crate) struct ItemFlag(u8);

impl Default for ItemFlag {
    #[inline]
    fn default() -> Self {
        Self::new()
    }
}

/// Layout:
/// +---+---+---+---+---+---+---+---+
/// | 7 | 6 | 5 | 4 | 3 | 2 | 1 | 0 |
/// +---+---+---+---+---+---+---+---+
/// | D | S | B | R | R | C | N | P |
/// +---+---+---+---+---+---+---+---+
///
/// Key:
/// P = pub reachable item: an item with a publicly importable name,
///     or a public API associated item of such an item
/// N = item reachable through non-public API: either a `#[doc(hidden)]` non-deprecated
///     path/item or, for Rust standard-library rustdoc, an explicitly unstable path/item
/// C = compiler-provided size trait: sealed itself, but satisfiable by downstream types
/// R = reserved for future use
/// B = trait with blanket impls (`impl<T> Trait for T`, possibly with some bounds on `T`)
/// S = sealed trait, external crates cannot provide an impl for this trait
/// D = public-API-sealed trait, providing an impl requires using non-public or unstable API
impl ItemFlag {
    const PUB_REACHABLE: Self = Self(1 << 0);
    const NON_PUB_API_REACHABLE: Self = Self(1 << 1);
    const COMPILER_PROVIDED_SIZE_TRAIT: Self = Self(1 << 2);
    const TRAIT_BLANKET_IMPLS: Self = Self(1 << 5);
    const TRAIT_SEALED: Self = Self(1 << 6);
    const TRAIT_PUB_API_SEALED: Self = Self(1 << 7);

    #[inline]
    pub(crate) fn new() -> Self {
        Self(0)
    }

    /// Whether the item is reachable from another crate, ignoring public API considerations.
    ///
    /// Items that aren't reachable simply cannot be used in a downstream crate.
    /// Their visibility does not allow them to be accessed, and doing so is a hard compiler error.
    #[inline]
    pub(crate) fn is_reachable(&self) -> bool {
        (self.0 & (Self::PUB_REACHABLE.0 | Self::NON_PUB_API_REACHABLE.0)) != 0
    }

    /// Whether a downstream crate can reach this item through the public API.
    ///
    /// Given `pub trait Parser { fn parse(); }` at the crate root, downstream crates
    /// can import `Parser` and use `parse` through the trait. Both are public API
    /// even though `parse` cannot be imported separately.
    ///
    /// A non-deprecated `#[doc(hidden)] pub fn hidden() {}` at the crate root
    /// can be imported directly. If that's its only path, [`Self::is_reachable()`]
    /// returns `true` and this method returns `false`.
    #[inline]
    pub(crate) fn is_pub_reachable(&self) -> bool {
        (self.0 & Self::PUB_REACHABLE.0) != 0
    }

    /// Whether the item is reachable via non-public API in this crate.
    ///
    /// This is not mutually-exclusive with [`Self::is_pub_reachable()`]!
    /// For example, it's possible for an item to be both public API and non-public API
    /// simultaneously at different paths, and have both [`Self::is_non_pub_api_reachable()`] and
    /// [`Self::is_pub_reachable()`] return `true`:
    /// ```no_run
    /// #[doc(hidden)]
    /// pub mod hidden {
    ///     // The item path `this_crate::hidden::Example` is accessible, but not public API.
    ///     pub struct Example;
    /// }
    ///
    /// // The item path `this_crate::Example` is public API, and not hidden.
    /// pub use hidden::Example;
    /// ```
    #[inline]
    pub(crate) fn is_non_pub_api_reachable(&self) -> bool {
        (self.0 & Self::NON_PUB_API_REACHABLE.0) != 0
    }

    #[inline]
    pub(crate) fn record_reachability(&mut self, reachability: Reachability) {
        self.0 |= match reachability {
            Reachability::PublicAPI => Self::PUB_REACHABLE.0,
            Reachability::NonPublicAPI => Self::NON_PUB_API_REACHABLE.0,
        };
    }

    /// Whether this is a built-in size trait whose bounds downstream types can satisfy.
    ///
    /// `Sized`, `MetaSized`, and `PointeeSized` forbid explicit implementations, but the
    /// compiler supplies them for qualifying types. Their bounds therefore cannot alone
    /// seal another trait, even when naming the size trait requires an unstable feature.
    #[inline]
    pub(crate) fn is_compiler_provided_size_trait(&self) -> bool {
        (self.0 & Self::COMPILER_PROVIDED_SIZE_TRAIT.0) != 0
    }

    /// Whether the trait has impls like `impl<T> TheTrait for T`, with optional bounds on `T`.
    #[inline]
    pub(crate) fn trait_has_blanket_impls(&self) -> bool {
        (self.0 & Self::TRAIT_BLANKET_IMPLS.0) != 0
    }

    /// Whether the trait is unconditionally sealed: a downstream crate cannot provide its own impl.
    ///
    /// Attempting to implement the trait in a downstream crate is guaranteed to be a compile error.
    #[inline]
    pub(crate) fn is_unconditionally_sealed(&self) -> bool {
        (self.0 & Self::TRAIT_SEALED.0) != 0
    }

    /// Whether the trait is sealed only in public API: impls of the trait rely on non-public API.
    ///
    /// Implementations of the trait in a downstream crate are forced to rely on non-public API,
    /// meaning they are not covered by SemVer stability guarantees and may suffer breakage.
    ///
    /// If the trait is unconditionally sealed, this method returns `false`. In other words,
    /// at most one of [`Self::is_only_pub_api_sealed()`] and
    /// [`Self::is_unconditionally_sealed()`] returns `true`.
    #[inline]
    pub(crate) fn is_only_pub_api_sealed(&self) -> bool {
        (self.0 & Self::TRAIT_PUB_API_SEALED.0) != 0
    }

    /// Whether downstream crates can provide impls for this trait within public API.
    ///
    /// Such impls are then covered by SemVer stability guarantees.
    #[inline]
    pub(crate) fn is_pub_api_implementable(&self) -> bool {
        (self.0 & (Self::TRAIT_PUB_API_SEALED.0 | Self::TRAIT_SEALED.0)) == 0
    }

    #[inline]
    pub(crate) fn set_compiler_provided_size_trait(&mut self) {
        self.0 |= Self::COMPILER_PROVIDED_SIZE_TRAIT.0;
    }

    #[inline]
    pub(crate) fn set_trait_has_blanket_impls(&mut self) {
        self.0 |= Self::TRAIT_BLANKET_IMPLS.0;
    }

    #[inline]
    pub(crate) fn set_unconditionally_sealed(&mut self) {
        // Turn off the "public-API-sealed" bit, since sealed dominates.
        self.0 &= !Self::TRAIT_PUB_API_SEALED.0;
        self.0 |= Self::TRAIT_SEALED.0;
    }

    #[inline]
    pub(crate) fn set_pub_api_sealed(&mut self) {
        if !self.is_unconditionally_sealed() {
            self.0 |= Self::TRAIT_PUB_API_SEALED.0;
        }
    }
}

/// A single contribution to an item's reachability.
///
/// [`ItemFlag`] can accumulate both kinds of reachability from different
/// paths or owners. For example, the same item may be importable via both
/// a public API path and a separate `#[doc(hidden)]` non-public API path.
#[derive(Debug, Clone, Copy)]
pub(crate) enum Reachability {
    NonPublicAPI,
    PublicAPI,
}

impl Reachability {
    fn for_child(self, item: &Item, stability_policy: PublicApiStabilityPolicy) -> Option<Self> {
        match item.visibility {
            rustdoc_types::Visibility::Crate | rustdoc_types::Visibility::Restricted { .. } => {
                return None;
            }
            rustdoc_types::Visibility::Public | rustdoc_types::Visibility::Default => {}
        }

        if matches!(self, Self::NonPublicAPI)
            || stability_policy.item_is_unstable(item)
            || (item.deprecation.is_none() && item.attrs.iter().any(Attribute::is_doc_hidden))
        {
            Some(Self::NonPublicAPI)
        } else {
            Some(Self::PublicAPI)
        }
    }
}

pub(crate) fn initialize_flags(
    index: &HashMap<Id, Item>,
    paths: &HashMap<Id, ItemSummary>,
) -> HashMap<Id, ItemFlag> {
    index
        .iter()
        .map(|(id, item)| {
            let mut flags = ItemFlag::default();
            if matches!(item.inner, rustdoc_types::ItemEnum::Trait(_))
                && paths.get(id).is_some_and(|summary| {
                    matches!(summary.path.as_slice(), [crate_name, module, name]
                        if crate_name == "core" && module == "marker"
                            && matches!(name.as_str(), "Sized" | "MetaSized" | "PointeeSized"))
                })
            {
                flags.set_compiler_provided_size_trait();
                flags.set_unconditionally_sealed();
            }
            (*id, flags)
        })
        .collect()
}

/// Report how `item` is reachable and what its children inherit.
/// Pass the complete, nonempty result of [`VisibilityTracker::collect_paths`]
/// for `item`, using the same `stability_policy` as the tracker.
///
/// A struct, enum, union or trait with both public and non-public API paths
/// keeps both flags. Its children inherit only from public API paths.
/// For example, visiting the paths of `pub struct S { pub x: u8 }` separately
/// would incorrectly give `x` both flags.
///
/// A child can also have its own paths or inherit reachability
/// from several owners. Combine all contributions for each ID with
/// [`ItemFlag::record_reachability`].
///
/// [`VisibilityTracker::collect_paths`]: crate::visibility_tracker::VisibilityTracker::collect_paths
pub(crate) fn visit_reachability(
    index: &HashMap<Id, Item>,
    item: &Item,
    paths: &[ImportablePath<'_>],
    stability_policy: PublicApiStabilityPolicy,
    record: &mut impl FnMut(Id, Reachability),
) {
    debug_assert!(!paths.is_empty());
    let mut parent_reachability = Reachability::NonPublicAPI;
    for path in paths {
        if path.public_api() {
            parent_reachability = Reachability::PublicAPI;
            record(item.id, Reachability::PublicAPI);
        } else {
            record(item.id, Reachability::NonPublicAPI);
        }
    }

    match &item.inner {
        rustdoc_types::ItemEnum::Union(inner) => {
            visit_leaf_items(
                inner.fields.iter().filter_map(|id| index.get(id)),
                parent_reachability,
                stability_policy,
                record,
            );
            visit_impls(
                index,
                inner.impls.iter().filter_map(|id| index.get(id)),
                parent_reachability,
                stability_policy,
                record,
            );
        }
        rustdoc_types::ItemEnum::Struct(inner) => {
            match &inner.kind {
                rustdoc_types::StructKind::Unit => {}
                rustdoc_types::StructKind::Tuple(ids) => {
                    visit_leaf_items(
                        ids.iter()
                            .filter_map(|x| x.as_ref())
                            .filter_map(|id| index.get(id)),
                        parent_reachability,
                        stability_policy,
                        record,
                    );
                }
                rustdoc_types::StructKind::Plain { fields, .. } => {
                    visit_leaf_items(
                        fields.iter().filter_map(|id| index.get(id)),
                        parent_reachability,
                        stability_policy,
                        record,
                    );
                }
            }

            visit_impls(
                index,
                inner.impls.iter().filter_map(|id| index.get(id)),
                parent_reachability,
                stability_policy,
                record,
            );
        }
        rustdoc_types::ItemEnum::Enum(inner) => {
            visit_variants(
                index,
                inner.variants.iter().filter_map(|id| index.get(id)),
                parent_reachability,
                stability_policy,
                record,
            );
            visit_impls(
                index,
                inner.impls.iter().filter_map(|id| index.get(id)),
                parent_reachability,
                stability_policy,
                record,
            );
        }
        rustdoc_types::ItemEnum::Trait(inner) => {
            visit_leaf_items(
                inner.items.iter().filter_map(|id| index.get(id)),
                parent_reachability,
                stability_policy,
                record,
            );
        }
        _ => {}
    }
}

fn visit_leaf_items<'a>(
    items: impl Iterator<Item = &'a Item>,
    parent_reachability: Reachability,
    stability_policy: PublicApiStabilityPolicy,
    record: &mut impl FnMut(Id, Reachability),
) {
    for item in items {
        if let Some(reachability) = parent_reachability.for_child(item, stability_policy) {
            record(item.id, reachability);
        }
    }
}

fn visit_variants<'a>(
    index: &HashMap<Id, Item>,
    variants: impl Iterator<Item = &'a Item>,
    parent_reachability: Reachability,
    stability_policy: PublicApiStabilityPolicy,
    record: &mut impl FnMut(Id, Reachability),
) {
    for item in variants {
        let Some(reachability) = parent_reachability.for_child(item, stability_policy) else {
            continue;
        };
        record(item.id, reachability);

        match &item.inner {
            rustdoc_types::ItemEnum::Variant(variant) => match &variant.kind {
                rustdoc_types::VariantKind::Plain => {}
                rustdoc_types::VariantKind::Tuple(ids) => {
                    visit_leaf_items(
                        ids.iter()
                            .filter_map(|x| x.as_ref())
                            .filter_map(|id| index.get(id)),
                        reachability,
                        stability_policy,
                        record,
                    );
                }
                rustdoc_types::VariantKind::Struct { fields, .. } => {
                    visit_leaf_items(
                        fields.iter().filter_map(|id| index.get(id)),
                        reachability,
                        stability_policy,
                        record,
                    );
                }
            },
            _ => unreachable!("not a variant item: {item:?}"),
        }
    }
}

fn visit_impls<'a>(
    index: &HashMap<Id, Item>,
    impls: impl Iterator<Item = &'a Item>,
    parent_reachability: Reachability,
    stability_policy: PublicApiStabilityPolicy,
    record: &mut impl FnMut(Id, Reachability),
) {
    for item in impls {
        let Some(reachability) = parent_reachability.for_child(item, stability_policy) else {
            continue;
        };
        record(item.id, reachability);

        match &item.inner {
            rustdoc_types::ItemEnum::Impl(impl_inner) => {
                visit_leaf_items(
                    impl_inner.items.iter().filter_map(|id| index.get(id)),
                    reachability,
                    stability_policy,
                    record,
                );
            }
            _ => unreachable!("not an impl item: {item:?}"),
        }
    }
}
