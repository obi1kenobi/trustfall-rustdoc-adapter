use std::rc::Rc;

use rustdoc_types::{Id, Item, ItemEnum};
use trustfall::FieldValue;
use trustfall::provider::{
    AsVertex, CandidateValue, ContextIterator, ContextOutcomeIterator, ResolveEdgeInfo, VertexInfo,
    VertexIterator, resolve_neighbors_with,
};

use crate::hashtables::HashMap;

use super::super::{
    RustdocAdapter, enum_variant::LazyDiscriminants, origin::Origin, vertex::Vertex,
};

fn resolve_enum_variants_slow_path<'a>(
    origin: Origin,
    item_vertex: &'a Item,
    item_index: &'a HashMap<Id, Item>,
) -> VertexIterator<'a, Vertex<'a>> {
    let discriminants = Rc::new(LazyDiscriminants::new(item_vertex, item_index));
    let enum_item = match &item_vertex.inner {
        ItemEnum::Enum(x) => x,
        _ => unreachable!("Item {item_vertex:?} is not an Enum"),
    };

    Box::new(
        enum_item
            .variants
            .iter()
            .enumerate()
            .map(move |(index, field_id)| {
                origin.make_variant_vertex(
                    item_index.get(field_id).expect("missing item"),
                    discriminants.clone(),
                    index,
                )
            }),
    )
}

fn resolve_enum_variant_by_candidate_value<'a>(
    origin: Origin,
    item_vertex: &'a Item,
    candidate: CandidateValue<FieldValue>,
    variant_name_index: &'a HashMap<(Id, &str), (&'a Item, usize)>,
    item_index: &'a HashMap<Id, Item>,
) -> VertexIterator<'a, Vertex<'a>> {
    match candidate {
        // The schema allows `is_null` on `Variant.name`, but building
        // the variant index requires every variant to have a name.
        CandidateValue::Impossible | CandidateValue::Single(FieldValue::Null) => {
            Box::new(std::iter::empty())
        }
        CandidateValue::Single(name) => {
            let name = name.as_str().expect("variant name was not a string");
            let Some((item, index)) = variant_name_index.get(&(item_vertex.id, name)) else {
                return Box::new(std::iter::empty());
            };
            let discriminants = Rc::new(LazyDiscriminants::new(item_vertex, item_index));
            Box::new(std::iter::once(origin.make_variant_vertex(
                item,
                discriminants,
                *index,
            )))
        }
        CandidateValue::Multiple(names) => {
            let mut discriminants = None;
            Box::new(
                super::distinct_non_null_names(names).filter_map(move |name| {
                    let (item, index) = variant_name_index.get(&(item_vertex.id, &name))?;
                    let shared = discriminants.get_or_insert_with(|| {
                        Rc::new(LazyDiscriminants::new(item_vertex, item_index))
                    });
                    Some(origin.make_variant_vertex(item, shared.clone(), *index))
                }),
            )
        }
        _ => resolve_enum_variants_slow_path(origin, item_vertex, item_index),
    }
}

pub(crate) fn resolve_enum_variant<'a, V: AsVertex<Vertex<'a>> + 'a>(
    adapter: &'a RustdocAdapter<'a>,
    contexts: ContextIterator<'a, V>,
    resolve_info: &ResolveEdgeInfo,
) -> ContextOutcomeIterator<'a, V, VertexIterator<'a, Vertex<'a>>> {
    // If the name of the variant is required to be a particular value, we can
    // use the variant_name_index to find the corresponding variant.
    //
    // There's no advantage in our implementation between knowing values
    // statically vs dynamically, so we check the dynamic case first since
    // it might be more specific.
    if let Some(dynamic_value) = resolve_info
        .destination()
        .dynamically_required_property("name")
    {
        dynamic_value.resolve_with(&adapter, contexts, move |vertex, candidate| {
            let origin = vertex.origin;
            let item_vertex = vertex.as_item().expect("vertex is not an item.");
            let indexed_crate = &adapter.crate_at_origin(origin).own_crate;

            resolve_enum_variant_by_candidate_value(
                origin,
                item_vertex,
                candidate,
                &indexed_crate.variant_name_index,
                &indexed_crate.inner.index,
            )
        })
    } else if let Some(name_value) = resolve_info
        .destination()
        .statically_required_property("name")
    {
        resolve_neighbors_with(contexts, move |vertex| {
            let origin = vertex.origin;
            let item_vertex = vertex.as_item().expect("vertex is not an item.");
            let indexed_crate = &adapter.crate_at_origin(origin).own_crate;

            resolve_enum_variant_by_candidate_value(
                origin,
                item_vertex,
                name_value.clone(),
                &indexed_crate.variant_name_index,
                &indexed_crate.inner.index,
            )
        })
    } else {
        resolve_neighbors_with(contexts, move |vertex| {
            let item_index = &adapter.crate_at_origin(vertex.origin).own_crate.inner.index;
            let item_vertex = vertex.as_item().expect("vertex is not an item.");
            resolve_enum_variants_slow_path(vertex.origin, item_vertex, item_index)
        })
    }
}
