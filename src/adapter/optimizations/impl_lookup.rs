use rustdoc_types::{Id, Item};
use trustfall::{
    FieldValue,
    provider::{
        AsVertex, CandidateValue, ContextIterator, ContextOutcomeIterator, ResolveEdgeInfo,
        VertexInfo, VertexIterator, resolve_neighbors_with,
    },
};

use crate::{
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

    // Check if the `method` edge is used in a mandatory fashion at the destination.
    if let Some(method_vertex_info) = resolve_info
        .destination()
        .first_mandatory_edge("method")
        .as_ref()
        .map(|e| e.destination())
    {
        // Try to use information about the `method` vertex to speed up the query.
        resolve_owner_impl_based_on_method_info(
            adapter,
            contexts,
            inherent_impls_only,
            method_vertex_info,
        )
    } else {
        // We don't seem to be looking up methods. No fast path available.
        resolve_neighbors_with(contexts, move |vertex| {
            resolve_owner_impl_slow_path(vertex, adapter, inherent_impls_only)
        })
    }
}

fn resolve_owner_impl_based_on_method_info<'a, V: AsVertex<Vertex<'a>> + 'a>(
    adapter: &'a RustdocAdapter<'a>,
    contexts: ContextIterator<'a, V>,
    inherent_impls_only: bool,
    method_vertex_info: &impl VertexInfo,
) -> ContextOutcomeIterator<'a, V, VertexIterator<'a, Vertex<'a>>> {
    // Is the method's `name` property required to be some value, either statically or dynamically?
    // If so, we can use an index to look up a specific item directly.
    //
    // There's no advantage in our implementation between knowing values
    // statically vs dynamically, so we check the dynamic case first since
    // it might be more specific.
    if let Some(resolver) = method_vertex_info.dynamically_required_property("name") {
        resolver.resolve_with(&adapter, contexts, move |vertex, candidate| {
            resolve_impl_based_on_method_name_candidate(
                vertex,
                adapter,
                inherent_impls_only,
                candidate,
            )
        })
    } else if let Some(candidate) = method_vertex_info.statically_required_property("name") {
        resolve_neighbors_with(contexts, move |vertex| {
            resolve_impl_based_on_method_name_candidate(
                vertex,
                adapter,
                inherent_impls_only,
                candidate.clone(),
            )
        })
    } else {
        // The methods are not looked up by name. None of the fast paths are available.
        resolve_neighbors_with(contexts, move |vertex| {
            resolve_owner_impl_slow_path(vertex, adapter, inherent_impls_only)
        })
    }
}

fn resolve_impl_based_on_method_name_candidate<'a>(
    vertex: &Vertex<'a>,
    adapter: &'a RustdocAdapter<'a>,
    inherent_impls_only: bool,
    method_name: CandidateValue<FieldValue>,
) -> VertexIterator<'a, Vertex<'a>> {
    let origin = vertex.origin;
    let impl_index = &adapter.crate_at_origin(origin).own_crate.impl_method_index;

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
        _ => {
            // fall through to slow path
            resolve_owner_impl_slow_path(vertex, adapter, inherent_impls_only)
        }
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

fn resolve_owner_impl_slow_path<'a>(
    vertex: &Vertex<'a>,
    adapter: &'a RustdocAdapter<'a>,
    inherent_impls_only: bool,
) -> VertexIterator<'a, Vertex<'a>> {
    let origin = vertex.origin;
    let item_index = &adapter.crate_at_origin(origin).own_crate.inner.index;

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
                if !inherent_impls_only || imp.trait_.is_none() {
                    Some(origin.make_item_vertex(next_item))
                } else {
                    None
                }
            }
            _ => None,
        })
    }))
}
