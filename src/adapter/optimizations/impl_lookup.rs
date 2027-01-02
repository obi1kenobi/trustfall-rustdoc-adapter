use std::{borrow::Borrow, rc::Rc};

use rustdoc_types::{Id, Impl, Item, ItemEnum};
use trustfall::{
    FieldValue,
    provider::{
        AsVertex, CandidateValue, ContextIterator, ContextOutcomeIterator, ResolveEdgeInfo,
        VertexInfo, VertexIterator, resolve_neighbors_with,
    },
};

use crate::{
    IndexedCrate,
    hashtables::{HashMap, HashSet},
    indexed_crate::ImplEntry,
};

use super::super::{RustdocAdapter, origin::Origin, vertex::Vertex};

/// Resolve the `ImplOwner.impl` and `ImplOwner.inherent_impl` edges.
pub(crate) fn resolve_owner_impl<'a, V: AsVertex<Vertex<'a>> + 'a>(
    adapter: &'a RustdocAdapter<'a>,
    contexts: ContextIterator<'a, V>,
    edge_name: &str,
    resolve_info: &ResolveEdgeInfo,
) -> ContextOutcomeIterator<'a, V, VertexIterator<'a, Vertex<'a>>> {
    let inherent_impls_only = match edge_name {
        "inherent_impl" => true,
        "impl" => false,
        _ => unreachable!("unexpected edge name: {edge_name}"),
    };

    let destination = resolve_info.destination();
    let mut requires_c_variadic_method = false;
    let mut requires_exported_method = false;
    let mut requires_target_feature = false;
    let mut requires_non_unwinding_abi = false;

    // Check if the `method` edge is used in a mandatory fashion at the destination.
    if let Some(method_edge) = destination.first_mandatory_edge("method") {
        let method = method_edge.destination();

        // Is the method's `name` property required to be some value, either statically or dynamically?
        // If so, we can use an index to look up a specific item directly.
        // We try method name filters first because there's no index from trait paths to impls.
        //
        // With static lookup keys, we can leave tag filters to Trustfall
        // instead of resolving a tag for each owner. A tag may still supply
        // a key when a static filter gives us only a range.
        if let Some(candidate) = method.statically_required_property("name")
            && !matches!(candidate, CandidateValue::All | CandidateValue::Range(_))
        {
            return resolve_neighbors_with(contexts, move |vertex| {
                resolve_impl_based_on_method_name_candidate(
                    vertex,
                    adapter,
                    inherent_impls_only,
                    candidate.clone(),
                )
            });
        } else if let Some(resolver) = method.dynamically_required_property("name") {
            return resolver.resolve_with(&adapter, contexts, move |vertex, candidate| {
                resolve_impl_based_on_method_name_candidate(
                    vertex,
                    adapter,
                    inherent_impls_only,
                    candidate,
                )
            });
        }

        requires_c_variadic_method = matches!(
            method.statically_required_property("c_variadic"),
            Some(CandidateValue::Single(FieldValue::Boolean(true)))
        );
        requires_exported_method = match method.statically_required_property("export_name") {
            Some(CandidateValue::Single(name)) => name != FieldValue::Null,
            Some(CandidateValue::Multiple(names)) => !names.contains(&FieldValue::Null),
            Some(CandidateValue::Range(range)) => !range.null_included(),
            _ => false,
        };

        if inherent_impls_only {
            requires_target_feature = method.first_mandatory_edge("requires_feature").is_some();

            // `unwind != true` also matches `null` when unwind support is unknown.
            // Such methods don't set the flag for non-unwinding ABIs.
            requires_non_unwinding_abi = method.first_mandatory_edge("abi").is_some_and(|abi| {
                matches!(
                    abi.destination().statically_required_property("unwind"),
                    Some(CandidateValue::Single(FieldValue::Boolean(false)))
                )
            });
        }
    }

    // Look ahead along `implemented_trait -> trait -> canonical_path`
    // for a `path` filter we can use to narrow the set of impls we return.
    //
    // We can require a matching path here only if every edge to it is mandatory.
    // For example, if `implemented_trait` is optional, a path filter below it
    // can reject a trait impl but must still let inherent impls through.
    if !inherent_impls_only
        && let Some(implemented) = destination.first_mandatory_edge("implemented_trait")
        && let Some(trait_edge) = implemented.destination().first_mandatory_edge("trait")
        && let Some(canonical) = trait_edge
            .destination()
            .first_mandatory_edge("canonical_path")
    {
        let path = canonical.destination();
        if let Some(candidate) = path.statically_required_property("path")
            && !matches!(candidate, CandidateValue::All | CandidateValue::Range(_))
        {
            // Cloning a static `one_of` candidate would copy the entire list for each owner.
            let candidate = Rc::new(candidate);
            return resolve_neighbors_with(contexts, move |vertex| {
                resolve_impls_by_trait_canonical_path(vertex, adapter, Rc::clone(&candidate))
            });
        } else if let Some(resolver) = path.dynamically_required_property("path") {
            return resolver.resolve_with(&adapter, contexts, move |vertex, candidate| {
                resolve_impls_by_trait_canonical_path(vertex, adapter, candidate)
            });
        }
    }

    resolve_neighbors_with(contexts, move |vertex| {
        let indexed_crate = &adapter.crate_at_origin(vertex.origin).own_crate;

        // `Impl.method` gets both explicit methods and inherited trait defaults
        // from function items in the owner's rustdoc index.
        //
        // If the query requires methods with export names but the crate has none,
        // or if it requires methods with C-variadic signatures but the crate has none,
        // we know there will be no matches and can short-circuit.
        if (requires_c_variadic_method && !indexed_crate.has_c_variadic_functions)
            || (requires_exported_method && indexed_crate.export_name_index.is_empty())
        {
            return Box::new(std::iter::empty());
        }

        if requires_non_unwinding_abi && !indexed_crate.has_inherent_methods_with_non_unwinding_abi
        {
            return Box::new(std::iter::empty());
        }

        // `Method.requires_feature` returns only features enabled by
        // `#[target_feature]` and those they imply. Without that attribute,
        // even queries for implied features cannot match.
        if requires_target_feature && !indexed_crate.has_inherent_methods_with_target_features {
            return Box::new(std::iter::empty());
        }

        resolve_all_impls(vertex, indexed_crate, inherent_impls_only)
    })
}

fn resolve_impl_based_on_method_name_candidate<'a>(
    vertex: &Vertex<'a>,
    adapter: &'a RustdocAdapter<'a>,
    inherent_impls_only: bool,
    method_name: CandidateValue<FieldValue>,
) -> VertexIterator<'a, Vertex<'a>> {
    let origin = vertex.origin;
    let indexed_crate = &adapter.crate_at_origin(origin).own_crate;
    let impl_index = &indexed_crate.impl_method_index;

    let item_id = &vertex.as_item().expect("not an item").id;

    match method_name {
        // The schema allows `is_null` on `Method.name`, but `Impl.method`
        // only yields named methods. Since the query requires that edge,
        // no impl can match when `null` is the only candidate.
        CandidateValue::Impossible | CandidateValue::Single(FieldValue::Null) => {
            Box::new(std::iter::empty())
        }
        CandidateValue::Single(value) => {
            let method_name = value.as_str().expect("method name was not a string");
            resolve_impl_based_on_method_name(
                origin,
                impl_index,
                inherent_impls_only,
                item_id,
                method_name,
            )
        }
        CandidateValue::Multiple(values) => resolve_impls_based_on_any_method_name(
            origin,
            impl_index,
            inherent_impls_only,
            item_id,
            values,
        ),
        _ => resolve_all_impls(vertex, indexed_crate, inherent_impls_only),
    }
}

fn resolve_impl_based_on_method_name<'a>(
    origin: Origin,
    impl_index: &'a HashMap<ImplEntry<'a>, Vec<(&'a Item, &'a Item)>>,
    inherent_impls_only: bool,
    item_id: &Id,
    method_name: &str,
) -> VertexIterator<'a, Vertex<'a>> {
    if let Some(method_ids) = impl_index.get(&(item_id, method_name)) {
        Box::new(method_ids.iter().filter_map(move |(impl_item, _)| {
            let impl_content = match &impl_item.inner {
                rustdoc_types::ItemEnum::Impl(imp) => imp,
                _ => unreachable!(
                    "\
the `impl_index` returned a value where the `impl_item` was not an impl: {impl_item:?}"
                ),
            };
            if !inherent_impls_only || impl_content.trait_.is_none() {
                Some(origin.make_item_vertex(impl_item))
            } else {
                None
            }
        }))
    } else {
        Box::new(std::iter::empty())
    }
}

fn resolve_impls_based_on_any_method_name<'a>(
    origin: Origin,
    impl_index: &'a HashMap<ImplEntry<'a>, Vec<(&'a Item, &'a Item)>>,
    inherent_impls_only: bool,
    item_id: &'a Id,
    method_names: Vec<FieldValue>,
) -> VertexIterator<'a, Vertex<'a>> {
    let mut produced_impls: HashSet<&Id> = Default::default();

    // This is the `ImplOwner.impl` / `ImplOwner.inherent_impl` edge, not the
    // nested `method` edge. If we're looking up multiple methods that appear inside
    // the same `impl` block, we must only produce that `impl` vertex *once*.
    // We can't produce it once per method name, because given 2 methods we'll get 4 results not 2:
    // each time the `impl` vertex is produced, it'll in turn produce both method vertices.
    // Hence the need to deduplicate using `produced_impls`.
    // This is analogous to `resolve_items_by_any_importable_path()` in `item_lookup.rs`.
    Box::new(
        method_names
            .into_iter()
            .filter(|name| !matches!(name, FieldValue::Null))
            .filter_map(move |method_name| {
                // Use the `impl_index` to find the matching list
                // of (impl item, method item) tuples, if any.
                let method_name = method_name.as_str().expect("method name was not a string");
                impl_index.get(&(item_id, method_name))
            })
            .flatten()
            .filter_map(move |(impl_item, _)| {
                if !produced_impls.insert(&impl_item.id) {
                    // The edge already produced that impl vertex.
                    // The desired methods would already have been produced there.
                    return None;
                }

                let impl_content = match &impl_item.inner {
                    rustdoc_types::ItemEnum::Impl(impl_) => impl_,
                    _ => unreachable!(
                        "the `impl_index` returned a value where the `impl_item` was not an impl: \
                        {impl_item:?}"
                    ),
                };
                if !inherent_impls_only || impl_content.trait_.is_none() {
                    Some(origin.make_item_vertex(impl_item))
                } else {
                    None
                }
            }),
    )
}

/// Return candidate impls for a filter on the implemented trait's `canonical_path`.
fn resolve_impls_by_trait_canonical_path<'a>(
    vertex: &Vertex<'a>,
    adapter: &'a RustdocAdapter<'a>,
    candidate: impl Borrow<CandidateValue<FieldValue>> + 'a,
) -> VertexIterator<'a, Vertex<'a>> {
    if matches!(candidate.borrow(), CandidateValue::Impossible) {
        return Box::new(std::iter::empty());
    }

    let indexed_crate = &adapter.crate_at_origin(vertex.origin).own_crate;
    let paths = &indexed_crate.inner.paths;
    resolve_matching_impls(vertex, indexed_crate, move |imp| {
        // Even manually inlined traits use rustdoc's trait ID for `canonical_path`.
        // A path match alone doesn't guarantee a trait definition exists.
        // Trustfall still checks that when it follows `ImplementedTrait.trait`.
        let Some(summary) = imp.trait_.as_ref().and_then(|t| paths.get(&t.id)) else {
            return false;
        };

        match candidate.borrow() {
            CandidateValue::Single(path) => trait_path_matches(path, &summary.path),
            CandidateValue::Multiple(paths) => paths
                .iter()
                .any(|path| trait_path_matches(path, &summary.path)),
            // Leave ranges to Trustfall. A tag from an absent optional edge
            // can yield a range that admits every path.
            _ => true,
        }
    })
}

fn trait_path_matches(candidate: &FieldValue, path: &[String]) -> bool {
    let parts = candidate.as_slice().expect("Path.path was not a list");
    parts.len() == path.len()
        && parts.iter().zip(path).all(|(part, name)| {
            part.as_str().expect("Path.path component was not a string") == name
        })
}

fn resolve_all_impls<'a>(
    vertex: &Vertex<'a>,
    indexed_crate: &'a IndexedCrate<'a>,
    inherent_impls_only: bool,
) -> VertexIterator<'a, Vertex<'a>> {
    if !inherent_impls_only {
        return resolve_matching_impls(vertex, indexed_crate, |_| true);
    }

    let origin = vertex.origin;
    let Some(Item {
        id,
        inner: ItemEnum::Struct(_) | ItemEnum::Enum(_) | ItemEnum::Union(_),
        ..
    }) = vertex.as_item()
    else {
        panic!("vertex was neither a struct, enum, or union");
    };

    if let Some(impls) = indexed_crate.inherent_impl_index.get(id) {
        Box::new(impls.iter().map(move |item| origin.make_item_vertex(item)))
    } else {
        Box::new(std::iter::empty())
    }
}

fn resolve_matching_impls<'a>(
    vertex: &Vertex<'a>,
    indexed_crate: &'a IndexedCrate<'a>,
    include: impl Fn(&Impl) -> bool + 'a,
) -> VertexIterator<'a, Vertex<'a>> {
    let origin = vertex.origin;
    let item_index = &indexed_crate.inner.index;

    // Get the IDs of all the impl blocks.
    // Relies on the fact that only structs, enums, and unions can have impls,
    // so we know that the vertex must represent either a struct, enum, or union.
    let impl_ids = vertex
        .as_struct()
        .map(|s| &s.impls)
        .or_else(|| vertex.as_enum().map(|e| &e.impls))
        .or_else(|| vertex.as_union().map(|u| &u.impls))
        .expect("vertex was neither a struct, enum, or union");

    Box::new(impl_ids.iter().filter_map(move |item_id| {
        let next_item = item_index.get(item_id);
        next_item.and_then(|next_item| match &next_item.inner {
            rustdoc_types::ItemEnum::Impl(imp) => {
                if include(imp) {
                    Some(origin.make_item_vertex(next_item))
                } else {
                    None
                }
            }
            _ => None,
        })
    }))
}
