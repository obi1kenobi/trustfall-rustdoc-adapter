use std::{rc::Rc, sync::Arc};

use rustdoc_types::{Id, Item, ItemEnum};
use trustfall::{
    FieldValue,
    provider::{
        AsVertex, CandidateValue, ContextIterator, ContextOutcomeIterator, ResolveEdgeInfo,
        VertexInfo, VertexIterator, resolve_neighbors_with,
    },
};

use super::super::{
    RustdocAdapter, enum_variant::LazyDiscriminants, origin::Origin, vertex::Vertex,
};

use crate::{
    IndexedCrate,
    hashtables::{HashMap, HashSet},
};

pub(crate) fn resolve_crate_items<'a, V: AsVertex<Vertex<'a>> + 'a>(
    adapter: &'a RustdocAdapter<'a>,
    contexts: ContextIterator<'a, V>,
    resolve_info: &ResolveEdgeInfo,
) -> ContextOutcomeIterator<'a, V, VertexIterator<'a, Vertex<'a>>> {
    let destination = resolve_info.destination();

    // Both the path and kind indexes omit items without importable paths,
    // such as `f` in `mod private { pub fn f() {} }` with no reexports.
    // Only use these indexes when the query requires the item to have
    // at least one importable path.
    let mandatory_path_edge = destination.first_mandatory_edge("importable_path");
    if let Some(path_edge) = &mandatory_path_edge {
        let neighbor_info = path_edge.destination();

        // Is the `path` value within that edge known, either statically or dynamically?
        // If so, we can use an index to look up a specific item directly.
        //
        // There's no advantage in our implementation between knowing values
        // statically vs dynamically, so we check the dynamic case first since
        // it might be more specific.
        if let Some(dynamic_value) = neighbor_info.dynamically_required_property("path") {
            return dynamic_value.resolve_with(&adapter, contexts, move |vertex, candidate| {
                let crate_vertex = vertex.as_indexed_crate().expect("vertex was not a Crate");
                let origin = vertex.origin;
                resolve_items_by_importable_path(
                    crate_vertex,
                    origin,
                    destination.coerced_to_type().cloned(),
                    candidate,
                )
            });
        } else if let Some(path_value) = neighbor_info.statically_required_property("path") {
            return resolve_neighbors_with(contexts, move |vertex| {
                let crate_vertex = vertex.as_indexed_crate().expect("vertex was not a Crate");
                let origin = vertex.origin;
                resolve_items_by_importable_path(
                    crate_vertex,
                    origin,
                    destination.coerced_to_type().cloned(),
                    path_value.clone(),
                )
            });
        }
    }

    // For this edge, normally the destination is of type `Item`.
    // But if the destination is coerced to type `Function`, and is then filtered on `export_name`,
    // we have another index we can apply to look up the relevant functions directly.
    if destination.coerced_to_type().map(|x| x.as_ref()) == Some("Function") {
        if let Some(candidate) = destination.statically_required_property("export_name") {
            return resolve_neighbors_with(contexts, move |vertex| {
                let crate_vertex = vertex.as_indexed_crate().expect("vertex was not a Crate");
                let origin = vertex.origin;
                resolve_function_by_export_name(crate_vertex, origin, candidate.clone())
            });
        } else if let Some(dynamic_value) = destination.dynamically_required_property("export_name")
        {
            return dynamic_value.resolve_with(&adapter, contexts, |vertex, candidate| {
                let crate_vertex = vertex.as_indexed_crate().expect("vertex was not a Crate");
                let origin = vertex.origin;
                resolve_function_by_export_name(crate_vertex, origin, candidate)
            });
        }
    }

    // Is the `importable_path` edge being resolved in a subsequent step in a *mandatory* fashion?
    // If so, we can only match on items with an importable path.
    // Even without knowing the specific path, we can check which kinds of items
    // we're looking for and only scan those parts of the index.
    if mandatory_path_edge.is_some() {
        if let Some(item_type) = destination.coerced_to_type().map(|x| x.as_ref()) {
            match item_type {
                "Function" => {
                    let requires_c_variadic = matches!(
                        destination.statically_required_property("c_variadic"),
                        Some(CandidateValue::Single(FieldValue::Boolean(true)))
                    );
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        if requires_c_variadic && !crate_vertex.has_c_variadic_functions {
                            return Box::new(std::iter::empty());
                        }

                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .free_functions
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "Struct" => {
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .structs
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "Enum" => {
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .enums
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "Union" => {
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .unions
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "Trait" => {
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .traits
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "ImplOwner" => {
                    // Like `resolve_owner_impl`, we can rule out inherent methods
                    // using crate-wide flags. To skip the owners too, the query must
                    // require a matching method. A fold can keep owners with zero matches.
                    let mut requires_non_unwinding_abi = false;
                    let mut requires_target_feature = false;
                    if let Some(impl_edge) = destination.first_mandatory_edge("inherent_impl")
                        && let Some(method_edge) =
                            impl_edge.destination().first_mandatory_edge("method")
                    {
                        let method = method_edge.destination();
                        requires_target_feature =
                            method.first_mandatory_edge("requires_feature").is_some();

                        // `unwind != true` also matches `null` when unwind support is unknown.
                        // Such methods don't set the flag for non-unwinding ABIs.
                        requires_non_unwinding_abi =
                            method.first_mandatory_edge("abi").is_some_and(|abi| {
                                matches!(
                                    abi.destination().statically_required_property("unwind"),
                                    Some(CandidateValue::Single(FieldValue::Boolean(false)))
                                )
                            });
                    }

                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        if requires_non_unwinding_abi
                            && !crate_vertex.has_inherent_methods_with_non_unwinding_abi
                        {
                            return Box::new(std::iter::empty());
                        }

                        // Without `#[target_feature]`, `Method.requires_feature` has no
                        // explicit features to start from, so it has no implied features either.
                        if requires_target_feature
                            && !crate_vertex.has_inherent_methods_with_target_features
                        {
                            return Box::new(std::iter::empty());
                        }

                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .structs
                                .values()
                                .chain(crate_vertex.importable_item_kind_index.enums.values())
                                .chain(crate_vertex.importable_item_kind_index.unions.values())
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "Constant" => {
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .free_consts
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "Static" => {
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .statics
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "GlobalValue" => {
                    // const or static
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .free_consts
                                .values()
                                .chain(crate_vertex.importable_item_kind_index.statics.values())
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "Macro" => {
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .decl_macros
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "ProcMacro"
                | "FunctionLikeProcMacro"
                | "AttributeProcMacro"
                | "DeriveProcMacro" => {
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .proc_macros
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                "Module" => {
                    return resolve_neighbors_with(contexts, move |vertex| {
                        let crate_vertex =
                            vertex.as_indexed_crate().expect("vertex was not a Crate");
                        let origin = vertex.origin;
                        Box::new(
                            crate_vertex
                                .importable_item_kind_index
                                .modules
                                .values()
                                .map(move |item| origin.make_item_vertex(item)),
                        )
                    });
                }
                _ => {}
            }
        }
    }

    resolve_neighbors_with(contexts, |vertex| {
        let crate_vertex = vertex.as_indexed_crate().expect("vertex was not a Crate");
        let origin = vertex.origin;
        resolve_items_slow_path(crate_vertex, origin)
    })
}

/// Resolve public items with candidate value `importable_path` and type `destination_type`.
///
/// If the destination is `None` or an unrecognised string, we conservatively return
/// all matching items eligible for `Crate.item`.
fn resolve_items_by_importable_path<'a>(
    crate_vertex: &'a IndexedCrate,
    origin: Origin,
    destination_type: Option<Arc<str>>,
    importable_path: CandidateValue<FieldValue>,
) -> VertexIterator<'a, Vertex<'a>> {
    let items = match importable_path {
        CandidateValue::Impossible => return Box::new(std::iter::empty()),
        CandidateValue::Single(value) => resolve_items_by_importable_path_field_value(
            crate_vertex,
            destination_type.as_deref(),
            &value,
        ),
        CandidateValue::Multiple(values) => {
            resolve_items_by_any_importable_path(crate_vertex, destination_type, values)
        }
        _ => {
            // fall through to slow path
            return resolve_items_slow_path(crate_vertex, origin);
        }
    };

    // Every hit in `imports_index` already passes the kind and ownership checks
    // in `resolve_item_vertices()`, so we can construct vertices directly.
    //
    // All candidate paths must share one vertex iterator so each enum's discriminants
    // are computed at most once during this traversal.
    make_item_vertices(crate_vertex, origin, items)
}

fn resolve_items_by_any_importable_path<'a>(
    crate_vertex: &'a IndexedCrate,
    destination_type: Option<Arc<str>>,
    importable_paths: Vec<FieldValue>,
) -> Box<dyn Iterator<Item = &'a Item> + 'a> {
    let mut produced_items: HashSet<&Id> = Default::default();

    // This is the `Crate.item` edge, not the nested `importable_path` edge.
    // If we're looking up multiple importable paths and they happen to be on the same item,
    // we must only produce that item's vertex *once*, or else we'll get duplicates.
    // Union the items before constructing vertices to prevent this.
    // This is analogous to `resolve_impls_based_on_any_method_name()` in `impl_lookup.rs`.
    Box::new(
        importable_paths
            .into_iter()
            .flat_map(move |importable_path| {
                resolve_items_by_importable_path_field_value(
                    crate_vertex,
                    destination_type.as_deref(),
                    &importable_path,
                )
            })
            .filter(move |item| produced_items.insert(&item.id)),
    )
}

/// Resolve public items with importable path `path`, optionally of vertex type `destination_type`.
///
/// For example, "structs at path `foo::bar`" or "anything at `foo::bar`".
/// The former has destination type `Some("Struct")`, while the latter has `None`.
///
/// When the destination is `None` or the name of a type that we don't have an index for,
/// we conservatively return all items that match the path.
fn resolve_items_by_importable_path_field_value<'a>(
    crate_vertex: &'a IndexedCrate,
    destination_type: Option<&str>,
    path: &FieldValue,
) -> Box<dyn Iterator<Item = &'a Item> + 'a> {
    let path_components: Vec<&str> = path
        .as_slice()
        .expect("ImportablePath.path was not a list")
        .iter()
        .map(|x| x.as_str().unwrap())
        .collect();
    if let Some(items) = crate_vertex.imports_index.get(path_components.as_slice()) {
        let base_iter = items.iter().copied();
        if let Some(destination_type) = destination_type {
            match destination_type {
                "Function" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .free_functions
                        .contains_key(&item.id)
                })),
                "Struct" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .structs
                        .contains_key(&item.id)
                })),
                "Enum" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .enums
                        .contains_key(&item.id)
                })),
                "Union" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .unions
                        .contains_key(&item.id)
                })),
                "Trait" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .traits
                        .contains_key(&item.id)
                })),
                "ImplOwner" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .structs
                        .contains_key(&item.id)
                        || crate_vertex
                            .importable_item_kind_index
                            .enums
                            .contains_key(&item.id)
                        || crate_vertex
                            .importable_item_kind_index
                            .unions
                            .contains_key(&item.id)
                })),
                "Constant" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .free_consts
                        .contains_key(&item.id)
                })),
                "Static" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .statics
                        .contains_key(&item.id)
                })),
                "GlobalValue" => Box::new(base_iter.filter(move |item| {
                    // const or static
                    crate_vertex
                        .importable_item_kind_index
                        .free_consts
                        .contains_key(&item.id)
                        || crate_vertex
                            .importable_item_kind_index
                            .statics
                            .contains_key(&item.id)
                })),
                "Macro" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .decl_macros
                        .contains_key(&item.id)
                })),
                "ProcMacro"
                | "FunctionLikeProcMacro"
                | "AttributeProcMacro"
                | "DeriveProcMacro" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .proc_macros
                        .contains_key(&item.id)
                })),
                "Module" => Box::new(base_iter.filter(move |item| {
                    crate_vertex
                        .importable_item_kind_index
                        .modules
                        .contains_key(&item.id)
                })),
                _ => {
                    // No index is available for this type.
                    //
                    // If this branch is reached inside time sensitive code, consider
                    // adding the destination type to an index.
                    Box::new(base_iter)
                }
            }
        } else {
            // This query doesn't apply a coercion on the resulting vertex,
            // so we produce all items that matched the path lookup.
            Box::new(base_iter)
        }
    } else {
        // No items found at the given path.
        Box::new(std::iter::empty())
    }
}

fn resolve_function_by_export_name<'a>(
    crate_vertex: &'a IndexedCrate<'a>,
    origin: Origin,
    export_name: CandidateValue<FieldValue>,
) -> VertexIterator<'a, Vertex<'a>> {
    // The export name index also serves `Crate.ffi_exported_function`,
    // which includes methods and associated functions. Filter index hits
    // by crate and owner just as in a full `Crate.item` scan.
    match export_name {
        CandidateValue::Impossible => Box::new(std::iter::empty()),
        CandidateValue::Single(FieldValue::String(name)) => {
            let Some(&item) = crate_vertex.export_name_index.get(name.as_ref()) else {
                return Box::new(std::iter::empty());
            };
            resolve_top_level_items(crate_vertex, origin, std::iter::once(item))
        }
        CandidateValue::Multiple(names) if !names.contains(&FieldValue::Null) => {
            let items = super::distinct_non_null_names(names)
                .filter_map(move |name| crate_vertex.export_name_index.get(name.as_ref()).copied());
            resolve_top_level_items(crate_vertex, origin, items)
        }
        // `is_not_null` yields a range with no endpoint bounds but with null excluded.
        // Even without a specific name to look up, an empty index rules out every match.
        CandidateValue::Range(range)
            if !range.null_included() && crate_vertex.export_name_index.is_empty() =>
        {
            Box::new(std::iter::empty())
        }
        // Functions without an export name have no index entry. When `null`
        // remains a candidate, scan once and let Trustfall apply the entire filter.
        _ => resolve_items_slow_path(crate_vertex, origin),
    }
}

fn resolve_items_slow_path<'a>(
    crate_vertex: &'a IndexedCrate,
    origin: Origin,
) -> VertexIterator<'a, Vertex<'a>> {
    resolve_top_level_items(crate_vertex, origin, crate_vertex.inner.index.values())
}

fn resolve_top_level_items<'a>(
    crate_vertex: &'a IndexedCrate<'a>,
    origin: Origin,
    items: impl Iterator<Item = &'a Item> + 'a,
) -> VertexIterator<'a, Vertex<'a>> {
    // When listing the items in the crate index, ensure we return
    // only the items that belong to the crate itself.
    // This is a concern since the crate index in rustdoc JSON can sometimes contain
    // inlined items from language builtins like `str`:
    // https://rust-lang.zulipchat.com/#narrow/stream/266220-rustdoc/topic/Rustdoc.20JSON.3A.20Unexpected.20.60core.60.20items.20included.20in.20output/near/377420065
    //
    // We look up the `crate_id` of the root module of the crate, and then discard any items
    // that don't belong to that same `crate_id`. This matches the fast-path behavior.
    let own_crate_id = crate_vertex.inner.index[&crate_vertex.inner.root].crate_id;
    let items = items.filter(move |item| item.crate_id == own_crate_id);

    resolve_item_vertices(crate_vertex, origin, items)
}

pub(in crate::adapter) fn resolve_item_vertices<'a>(
    crate_vertex: &'a IndexedCrate<'a>,
    origin: Origin,
    items: impl Iterator<Item = &'a Item> + 'a,
) -> VertexIterator<'a, Vertex<'a>> {
    let items = items.filter(move |item| match item.inner {
        // Rustdoc uses `Function` for both free functions and methods.
        // Check the owner to keep only free functions on `Crate.item`.
        // Methods belong on `Trait.method` and `Impl.method`.
        ItemEnum::Function(..) => !crate_vertex.associated_item_ids.contains(&item.id),
        // Fields and associated items are never top-level items.
        ItemEnum::StructField(..) | ItemEnum::AssocType { .. } | ItemEnum::AssocConst { .. } => {
            false
        }
        _ => crate::adapter::supported_item_kind(item),
    });
    make_item_vertices(crate_vertex, origin, items)
}

fn make_item_vertices<'a>(
    crate_vertex: &'a IndexedCrate<'a>,
    origin: Origin,
    items: impl Iterator<Item = &'a Item> + 'a,
) -> VertexIterator<'a, Vertex<'a>> {
    let mut discriminants_by_enum: HashMap<_, _> = HashMap::default();
    Box::new(items.map(move |item| {
        if matches!(item.inner, ItemEnum::Variant(_)) {
            let (owner, index) = crate_vertex
                .variant_owner_index
                .get(&item.id)
                .expect("variant was missing its owning enum");
            // Direct item traversal can interleave variants from different enums.
            // Share each enum's lazy discriminants across its variant vertices.
            let discriminants = discriminants_by_enum.entry(owner.id).or_insert_with(|| {
                Rc::new(LazyDiscriminants::new(owner, &crate_vertex.inner.index))
            });
            origin.make_variant_vertex(item, discriminants.clone(), *index)
        } else {
            origin.make_item_vertex(item)
        }
    }))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn indexed_variant_lookup_shares_discriminant_cache_across_paths() {
        let data = crate::test_util::load_pregenerated_rustdoc("enum_variant_imports");
        let indexed = IndexedCrate::new(&data);
        let paths = [
            vec!["Base", "Plain"],
            vec!["glob_same_item", "Source", "SameTuple"],
            vec!["Base", "Deprecated"],
            vec!["RenamedPlain"],
            vec!["glob_same_item", "SameStruct"],
        ]
        .into_iter()
        .map(|path| {
            FieldValue::from(
                std::iter::once("enum_variant_imports")
                    .chain(path)
                    .collect::<Vec<_>>(),
            )
        })
        .collect();

        let vertices: Vec<_> = resolve_items_by_importable_path(
            &indexed,
            Origin::CurrentCrate,
            Some("Variant".into()),
            CandidateValue::Multiple(paths),
        )
        .collect();
        let variants: Vec<_> = vertices
            .iter()
            .map(|vertex| vertex.as_variant().expect("expected a variant vertex"))
            .collect();
        let expected = [
            ("Plain", Some("0")),
            ("SameTuple", None),
            ("Deprecated", Some("1")),
            ("SameStruct", None),
        ];
        assert_eq!(variants.len(), expected.len(), "duplicate variant alias");
        for (variant, (name, value)) in variants.iter().zip(expected) {
            assert_eq!(variant.item().name.as_deref(), Some(name));
            assert_eq!(variant.discriminant().as_deref(), value);
        }

        assert!(Rc::ptr_eq(
            variants[0].discriminant_cache(),
            variants[2].discriminant_cache(),
        ));
        assert!(Rc::ptr_eq(
            variants[1].discriminant_cache(),
            variants[3].discriminant_cache(),
        ));
        assert!(!Rc::ptr_eq(
            variants[0].discriminant_cache(),
            variants[1].discriminant_cache(),
        ));
    }
}
