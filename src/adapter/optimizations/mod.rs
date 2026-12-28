//! Query optimizations must preserve the semantics of the edge being resolved.
//!
//! Several optimizations in this module use constraints on a mandatory child edge to speed up
//! resolution of a parent edge. If multiple child-constraint values can match the same parent-edge
//! result, the optimization must treat those matches as a set union and emit the parent-edge result
//! once. The `HashSet` filters in those paths are not defensive deduplication; they preserve the
//! edge's result identity. An example of a duplication bug and fix involving the above
//! can be found here: <https://github.com/obi1kenobi/trustfall-rustdoc-adapter/pull/1066>.

use std::sync::Arc;

use trustfall::FieldValue;

use crate::hashtables::HashSet;

pub(super) mod impl_lookup;
pub(super) mod item_lookup;
pub(super) mod method_lookup;
pub(super) mod variant_lookup;

/// `one_of` tests membership. Repeating a name must not emit the same item twice.
/// Only use this for lookups where `null` cannot match.
fn distinct_non_null_names(names: Vec<FieldValue>) -> impl Iterator<Item = Arc<str>> {
    let mut seen: HashSet<_> = Default::default();
    names.into_iter().filter_map(move |name| match name {
        FieldValue::Null => None,
        FieldValue::String(name) => seen.insert(name.clone()).then_some(name),
        _ => unreachable!("expected a string or null, got {name:?}"),
    })
}
