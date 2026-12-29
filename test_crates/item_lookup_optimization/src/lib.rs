pub mod inner {
    pub struct MultiPathItem;
}

pub use inner::MultiPathItem;

mod source {
    pub struct Shared;
}

pub mod exports {
    // A unit struct has a type name and a constructor in separate namespaces.
    // The alias shadows only the type name, so the glob still exports
    // the constructor as `Shared`. Both routes lead to the same struct.
    // Hiding only the alias lets the query distinguish the two routes.
    #[doc(hidden)]
    pub type Shared = crate::source::Shared;
    pub use crate::source::*;
}

// For each route, `VisibilityTracker` visits `exports::Shared` and
// `reexports::Shared` in the same order. This separates the two occurrences
// of each spelling, so `dedup_by` alone would miss both duplicates.
pub use exports as reexports;
