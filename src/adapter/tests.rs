// The Trustfall API requires the adapter to be passed in as an Arc.
// Our adapter is not Send/Sync (it doesn't need it),
// but there's currently nothing we can do about this lint.
#![allow(clippy::arc_with_non_send_sync)]

use std::collections::BTreeMap;
use std::sync::Arc;

use anyhow::Context;
use maplit::btreemap;
use trustfall::{FieldValue, Schema, TryIntoStruct};

use crate::{PackageIndex, RustdocAdapter};

#[allow(dead_code)]
mod type_level_invariants {
    use crate::{IndexedCrate, PackageIndex, RustdocAdapter};

    fn ensure_send_and_sync<T: Send + Sync>(_value: &T) {}

    fn ensure_indexed_crate_is_send_and_sync(value: &IndexedCrate<'_>) {
        ensure_send_and_sync(value);
    }

    fn ensure_crate_handler_is_send_and_sync(value: &PackageIndex<'_>) {
        ensure_send_and_sync(value);
    }

    fn ensure_adapter_is_send_and_sync(value: &RustdocAdapter<'_>) {
        ensure_send_and_sync(value);
    }
}

// This has to be a macro due to borrows. It can't be a function call
// unless we get a "super let" feature in Rust.
macro_rules! get_test_data {
    ($data:ident, $case:ident) => {
        let rustdoc_path = format!("./localdata/test_data/{}/rustdoc.json", stringify!($case));
        let content = std::fs::read_to_string(&rustdoc_path)
            .with_context(|| format!("Could not load {rustdoc_path} file, did you forget to run ./scripts/regenerate_test_rustdocs.sh ?"))
            .expect("failed to load rustdoc");
        let crate_ = serde_json::from_str(&content).expect("failed to parse rustdoc");

        let manifest_path = format!("./test_crates/{}/Cargo.toml", stringify!($case));

        let mut metadata = cargo_metadata::MetadataCommand::new().manifest_path(&manifest_path).no_deps().exec().expect("failed to run cargo metadata");
        assert_eq!(metadata.packages.len(), 1, "{metadata:?}");
        let package = metadata.packages.pop().expect("failed to pop only item in vec");

        let storage = crate::PackageStorage::from_rustdoc_and_package(
            crate_,
            package,
        );

        let $data = crate::PackageIndex::from_storage(&storage);
    }
}

// This mirrors `get_test_data!` for fixtures that intentionally need the
// Rust standard-library indexing policy instead of ordinary crate indexing.
macro_rules! get_rust_std_test_data {
    ($data:ident, $case:ident) => {
        let crate_ = crate::test_util::load_pregenerated_rustdoc(stringify!($case));
        let $data = crate::PackageIndex::from_rust_std_component_crate(&crate_);
    };
}

#[test]
fn rustdoc_json_format_version() {
    let path = "./localdata/test_data/reexport/rustdoc.json";
    let content = std::fs::read_to_string(path)
        .with_context(|| format!("Could not load {path} file, did you forget to run ./scripts/regenerate_test_rustdocs.sh ?"))
        .expect("failed to load rustdoc");

    let expected_version = rustdoc_types::FORMAT_VERSION;
    let actual_version = crate::test_util::detect_rustdoc_format_version(&content)
        .expect("unrecognized rustdoc format");

    assert_eq!(
        expected_version, actual_version,
        "Expected to find rustdoc v{expected_version} but got v{actual_version} instead.",
    );
}

#[test]
fn adapter_invariants() {
    // Which rustdoc file we use doesn't really matter,
    // we just need it to create the `RustdocAdapter` struct.
    get_test_data!(data, impl_for_ref);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    trustfall::provider::check_adapter_invariants(&schema, &adapter)
}

/// Ensure that methods implemented on references (like `&Foo`) show up in queries.
#[test]
fn impl_for_ref() {
    get_test_data!(data, impl_for_ref);
    let adapter = RustdocAdapter::new(&data, None);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @filter(op: "=", value: ["$struct"])

                impl @fold @transform(op: "count") @output(name: "matching_methods") {
                    method {
                        name @filter(op: "=", value: ["$method"])
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "struct" => "StringHolder",
        "method" => "eq",
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        matching_methods: u64,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![Output {
            matching_methods: 3
        }],
        results
    );
}

#[test]
fn rustdoc_finds_supertrait() {
    get_test_data!(data, supertrait);
    let adapter = RustdocAdapter::new(&data, None);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @output

                supertrait {
                    supertrait: name @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        supertrait: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                name: "DebugPartialOrd".into(),
                // We *specifically* require the supertrait name to be "Debug",
                // not "std::fmt::Debug" or any other option. Failing to do this
                // could cause false-positives in cargo-semver-checks.
                supertrait: "Debug".into(),
            },
            Output {
                name: "DebugPartialOrd".into(),
                supertrait: "PartialOrd".into(),
            },
            Output {
                name: "MyTrait".into(),
                supertrait: "Supertrait".into(),
            },
            Output {
                name: "MyTrait".into(),
                supertrait: "Supertrait2".into(),
            },
        ],
        results
    );
}

#[test]
fn rustdoc_finds_where_self_supertraits() {
    get_test_data!(data, supertrait_where_self);
    let adapter = RustdocAdapter::new(&data, None);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @output @filter(op: "one_of", value: ["$traits"])

                supertrait {
                    supertrait: name @output
                    instantiated_name @output
                }
            }
        }
    }
}
"#;

    let mut variables: BTreeMap<&str, FieldValue> = BTreeMap::default();
    variables.insert(
        "traits",
        vec![
            "HeaderSupertrait",
            "MixedSuperAndNonSuper",
            "NonSelfWhere",
            "RefSelfWithTraitLifetime",
            "RefSelfWhere",
            "TwoColonTwoWhere",
            "WhereSelfGeneric",
            "WhereSelfSupertrait",
        ]
        .into(),
    );

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        supertrait: String,
        instantiated_name: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                name: "HeaderSupertrait".into(),
                supertrait: "Base".into(),
                instantiated_name: "Base<Assoc = u8>".into(),
            },
            Output {
                name: "MixedSuperAndNonSuper".into(),
                supertrait: "Base".into(),
                instantiated_name: "Base<Assoc = u8>".into(),
            },
            Output {
                name: "MixedSuperAndNonSuper".into(),
                supertrait: "GenericBase".into(),
                instantiated_name: "GenericBase<T>".into(),
            },
            Output {
                name: "TwoColonTwoWhere".into(),
                supertrait: "Base".into(),
                instantiated_name: "Base<Assoc = u8>".into(),
            },
            Output {
                name: "TwoColonTwoWhere".into(),
                supertrait: "GenericBase".into(),
                instantiated_name: "GenericBase<T>".into(),
            },
            Output {
                name: "TwoColonTwoWhere".into(),
                supertrait: "GenericMarker".into(),
                instantiated_name: "GenericMarker<T>".into(),
            },
            Output {
                name: "TwoColonTwoWhere".into(),
                supertrait: "LocalMarker".into(),
                instantiated_name: "LocalMarker".into(),
            },
            Output {
                name: "WhereSelfGeneric".into(),
                supertrait: "GenericBase".into(),
                instantiated_name: "GenericBase<T>".into(),
            },
            Output {
                name: "WhereSelfSupertrait".into(),
                supertrait: "Base".into(),
                instantiated_name: "Base<Assoc = u8>".into(),
            },
        ],
        results
    );
}

/// A public reexport makes a trait implementable even when another path is hidden.
#[test]
fn public_reexports_prevent_sealing_trait() {
    get_test_data!(data, sealing_with_public_reexports);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let query = r#"
    {
        Crate {
            item {
                ... on Trait {
                    name @filter(op: "one_of", value: ["$names"]) @output
                    unconditionally_sealed @output
                    public_api_sealed @output
                }
            }
        }
    }
    "#;
    let variables = btreemap! {
        "names" => FieldValue::from(vec!["HiddenTrait", "PublicTrait"]),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        unconditionally_sealed: bool,
        public_api_sealed: bool,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let expected_results = vec![
        Output {
            name: "HiddenTrait".into(),
            unconditionally_sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "PublicTrait".into(),
            unconditionally_sealed: false,
            public_api_sealed: false,
        },
    ];

    similar_asserts::assert_eq!(expected_results, results);
}

/// A public reexport of a required method parameter type prevents public-API sealing.
#[test]
fn public_reexports_prevent_sealing_method_input() {
    get_test_data!(data, sealing_with_public_reexports);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let query = r#"
    {
        Crate {
            item {
                ... on Trait {
                    name @filter(op: "one_of", value: ["$names"]) @output
                    unconditionally_sealed @output
                    public_api_sealed @output
                }
            }
        }
    }
    "#;
    let variables = btreemap! {
        "names" => FieldValue::from(vec!["HiddenMethodInput", "PublicMethodInput"]),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        unconditionally_sealed: bool,
        public_api_sealed: bool,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let expected_results = vec![
        Output {
            name: "HiddenMethodInput".into(),
            unconditionally_sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "PublicMethodInput".into(),
            unconditionally_sealed: false,
            public_api_sealed: false,
        },
    ];

    similar_asserts::assert_eq!(expected_results, results);
}

/// A public reexport of a required method return type prevents public-API sealing.
#[test]
fn public_reexports_prevent_sealing_method_return() {
    get_test_data!(data, sealing_with_public_reexports);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let query = r#"
    {
        Crate {
            item {
                ... on Trait {
                    name @filter(op: "one_of", value: ["$names"]) @output
                    unconditionally_sealed @output
                    public_api_sealed @output
                }
            }
        }
    }
    "#;
    let variables = btreemap! {
        "names" => FieldValue::from(vec!["HiddenMethodReturn", "PublicMethodReturn"]),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        unconditionally_sealed: bool,
        public_api_sealed: bool,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let expected_results = vec![
        Output {
            name: "HiddenMethodReturn".into(),
            unconditionally_sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "PublicMethodReturn".into(),
            unconditionally_sealed: false,
            public_api_sealed: false,
        },
    ];

    similar_asserts::assert_eq!(expected_results, results);
}

/// A public reexport of a required associated constant type prevents public-API sealing.
#[test]
fn public_reexports_prevent_sealing_associated_const() {
    get_test_data!(data, sealing_with_public_reexports);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let query = r#"
    {
        Crate {
            item {
                ... on Trait {
                    name @filter(op: "one_of", value: ["$names"]) @output
                    unconditionally_sealed @output
                    public_api_sealed @output
                }
            }
        }
    }
    "#;
    let variables = btreemap! {
        "names" => FieldValue::from(vec!["HiddenAssociatedConst", "PublicAssociatedConst"]),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        unconditionally_sealed: bool,
        public_api_sealed: bool,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let expected_results = vec![
        Output {
            name: "HiddenAssociatedConst".into(),
            unconditionally_sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "PublicAssociatedConst".into(),
            unconditionally_sealed: false,
            public_api_sealed: false,
        },
    ];

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn rustdoc_sealed_traits() {
    get_test_data!(data, sealed_traits);
    let adapter = RustdocAdapter::new(&data, None);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @output
                sealed @output
                public_api_sealed @output

                importable_path @fold {
                    path @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        path: Vec<Vec<String>>,
        sealed: bool,
        public_api_sealed: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "Sealed".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "InternalMarker".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "DirectlyTraitSealed".into(),
            path: vec![vec!["sealed_traits".into(), "DirectlyTraitSealed".into()]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "TransitivelyTraitSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "TransitivelyTraitSealed".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "SealedTraitWithStdSupertrait".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "SealedTraitWithStdSupertrait".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "SealedWithWhereSelfBound".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "SealedWithWhereSelfBound".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "PrivateSealed".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "SealedWithPrivateSupertrait".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "SealedWithPrivateSupertrait".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "Unsealed".into(),
            path: vec![vec!["sealed_traits".into(), "Unsealed".into()]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "MethodSealed".into(),
            path: vec![vec!["sealed_traits".into(), "MethodSealed".into()]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "MethodReturnSealed".into(),
            path: vec![vec!["sealed_traits".into(), "MethodReturnSealed".into()]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "TransitivelyMethodSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "TransitivelyMethodSealed".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "NotMethodSealedBecauseOfDefaultImpl".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "NotMethodSealedBecauseOfDefaultImpl".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "ConstItemPubInPrivTypeSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "ConstItemPubInPrivTypeSealed".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "NotSealedDueToConstDefaultValue".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "NotSealedDueToConstDefaultValue".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "NotTransitivelySealed".into(),
            path: vec![vec!["sealed_traits".into(), "NotTransitivelySealed".into()]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "TraitUnsealedButMethodGenericSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "TraitUnsealedButMethodGenericSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "NotGenericSealedBecauseOfDefaultImpl".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "NotGenericSealedBecauseOfDefaultImpl".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "IteratorExt".into(),
            path: vec![vec!["sealed_traits".into(), "IteratorExt".into()]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "Iterator".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "shadow_builtins".into(),
                "Iterator".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "ShadowedSubIterator".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "shadow_builtins".into(),
                "ShadowedSubIterator".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "Super".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "generic_seal".into(),
                "Super".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "Marker".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "NotGenericSealedBecauseOfPubSupertrait".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "generic_seal".into(),
                "NotGenericSealedBecauseOfPubSupertrait".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "FullBlanket".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "PrivateBlanket".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "RefBlanket".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "ExternalSupertraitsBlanket".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketWithWhereClause".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "IteratorBlanket".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverLocalUnsealedTrait".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverSealedTrait".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverSealedAndUnsealedTrait".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "TransitiveBlanket".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverArc".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverTuple".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverSlice".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverArray".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverPointer".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketUnsealed".into(),
            path: vec![vec!["sealed_traits".into(), "BlanketUnsealed".into()]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "RefBlanketUnsealed".into(),
            path: vec![vec!["sealed_traits".into(), "RefBlanketUnsealed".into()]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "ExternalSupertraitsBlanketUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "ExternalSupertraitsBlanketUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "BlanketWithWhereClauseUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "BlanketWithWhereClauseUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "IteratorBlanketUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "IteratorBlanketUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "BlanketOverLocalUnsealedTraitUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "BlanketOverLocalUnsealedTraitUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "BlanketOverSealedTraitSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "BlanketOverSealedTraitSealed".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketSealedOverMultiple".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "BlanketSealedOverMultiple".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "TransitiveBlanketUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "TransitiveBlanketUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "BlanketOverArcSealed".into(),
            path: vec![vec!["sealed_traits".into(), "BlanketOverArcSealed".into()]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverTupleSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "BlanketOverTupleSealed".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverSliceSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "BlanketOverSliceSealed".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverArraySealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "BlanketOverArraySealed".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverPointerSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "BlanketOverPointerSealed".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "RecursiveSealed".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "SealedPlusRecursiveBlanket".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "cyclic_bounds".into(),
                "SealedPlusRecursiveBlanket".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "NonRefRecursiveSealed".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "NonRefSealedPlusRecursiveBlanket".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "cyclic_bounds2".into(),
                "NonRefSealedPlusRecursiveBlanket".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "DirectCycleSuper".into(),
            path: vec![],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "DirectCycleSub".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "direct_cycle".into(),
                "DirectCycleSub".into(),
            ]],
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            name: "HiddenSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "hidden_module".into(),
                "HiddenSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "Unsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "Unsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "DirectlyHiddenSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "DirectlyHiddenSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "HiddenSealedInherited".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "HiddenSealedInherited".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "TransitivelyHiddenSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "TransitivelyHiddenSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "HiddenSealedWithWhereSelfBound".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "HiddenSealedWithWhereSelfBound".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "MethodHiddenSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "MethodHiddenSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "MethodReturnHiddenSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "MethodReturnHiddenSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "HiddenMethodHiddenSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "HiddenMethodHiddenSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "TransitivelyMethodHiddenSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "TransitivelyMethodHiddenSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "NotMethodHiddenSealedBecauseOfDefaultImpl".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "NotMethodHiddenSealedBecauseOfDefaultImpl".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "HiddenSealedAssocType".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "HiddenSealedAssocType".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "HiddenSealedAssocConst".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "HiddenSealedAssocConst".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "HiddenSealedAssocConstType".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "HiddenSealedAssocConstType".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "UnsealedDefaultAssocConst".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "UnsealedDefaultAssocConst".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "MethodWithHiddenBound".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "MethodWithHiddenBound".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "FullBlanket".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "FullBlanket".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "RefBlanket".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "RefBlanket".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "ExternalSupertraitsBlanket".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "ExternalSupertraitsBlanket".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketWithWhereClause".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "BlanketWithWhereClause".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "IteratorBlanket".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "IteratorBlanket".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverLocalUnsealedTrait".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "BlanketOverLocalUnsealedTrait".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverSealedTrait".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "BlanketOverSealedTrait".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverSealedAndUnsealedTrait".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "BlanketOverSealedAndUnsealedTrait".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "TransitiveBlanket".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "TransitiveBlanket".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverArc".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "BlanketOverArc".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverTuple".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "BlanketOverTuple".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverSlice".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "BlanketOverSlice".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverArray".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "BlanketOverArray".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverPointer".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "blanket_impls".into(),
                "BlanketOverPointer".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "RefBlanketUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "RefBlanketUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "ExternalSupertraitsBlanketUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "ExternalSupertraitsBlanketUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "BlanketWithWhereClauseUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketWithWhereClauseUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "IteratorBlanketUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "IteratorBlanketUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "BlanketOverLocalUnsealedTraitUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketOverLocalUnsealedTraitUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "BlanketOverSealedTraitSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketOverSealedTraitSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketSealedOverMultiple".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketSealedOverMultiple".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "TransitiveBlanketUnsealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "TransitiveBlanketUnsealed".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "BlanketOverArcSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketOverArcSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverTupleSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketOverTupleSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverSliceSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketOverSliceSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverArraySealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketOverArraySealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "BlanketOverPointerSealed".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "BlanketOverPointerSealed".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "DeprecatedHidden".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "DeprecatedHidden".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "UnsealedDueToDeprecatedSuper".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "UnsealedDueToDeprecatedSuper".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "DeprecatedAssocType".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "DeprecatedAssocType".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "DeprecatedAssocConst".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "DeprecatedAssocConst".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "DeprecatedMethod".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "DeprecatedMethod".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "MethodDeprecatedArgType".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "MethodDeprecatedArgType".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "DirectCycleSuper".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "direct_cycle".into(),
                "hidden".into(),
                "DirectCycleSuper".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "DirectCycleSub".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "doc_hidden".into(),
                "direct_cycle".into(),
                "DirectCycleSub".into(),
            ]],
            sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "Base".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "regression_csc_1200".into(),
                "Base".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "Left".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "regression_csc_1200".into(),
                "Left".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "Right".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "regression_csc_1200".into(),
                "Right".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "Top".into(),
            path: vec![vec![
                "sealed_traits".into(),
                "regression_csc_1200".into(),
                "Top".into(),
            ]],
            sealed: false,
            public_api_sealed: false,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results,);
}

#[test]
fn rustdoc_finds_consts() {
    get_test_data!(data, consts);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Constant {
                name @output
                expr @output
                value @output
                is_literal @output

                importable_path {
                    path @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        path: Vec<String>,
        expr: String,
        value: Option<String>,
        is_literal: bool,
    }
    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct OutputSimple {
        name: String,
        path: Vec<String>,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct::<Output>().expect("shape mismatch"))
            .collect();
    results.sort_unstable();
    // to compare to GlobalValue that doesn't Constant-specific properties
    let mut results_simple: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| {
                row.try_into_struct::<OutputSimple>()
                    .expect("shape mismatch")
            })
            .collect();
    results_simple.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                name: "FIRST".into(),
                path: vec!["consts".into(), "FIRST".into()],
                expr: "1".to_string(),
                value: Some("1u32".to_string()),
                is_literal: true,
            },
            Output {
                name: "SECOND".into(),
                path: vec!["consts".into(), "inner".into(), "SECOND".into()],
                expr: "2".to_string(),
                value: Some("2i64".to_string()),
                is_literal: true,
            },
        ],
        results
    );

    // Ensure that querying for GlobalValue items also retrieves all consts.
    let global_values_query = r#"
{
    Crate {
        item {
            ... on GlobalValue {
                name @output

                importable_path {
                    path @output
                }
            }
        }
    }
}
"#;
    let mut global_values_results: Vec<_> =
        trustfall::execute_query(&schema, adapter, global_values_query, variables)
            .expect("failed to run query")
            .map(|row| {
                row.try_into_struct::<OutputSimple>()
                    .expect("shape mismatch")
            })
            .collect();
    global_values_results.sort_unstable();
    assert_eq!(results_simple, global_values_results);
}

#[test]
fn rustdoc_trait_has_associated_types() {
    get_test_data!(data, traits_with_associated_types);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                associated_type {
                    name @output
                    has_default @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        has_default: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                name: "DeserializedType".into(),
                has_default: false,
            },
            Output {
                name: "SerializedType".into(),
                has_default: true,
            },
        ],
        results
    );
}

#[test]
fn rustdoc_finds_statics() {
    get_test_data!(data, statics);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Static {
                name @output
                mutable @output
                is_unsafe: unsafe @output

                importable_path {
                    path @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        path: Vec<String>,
        mutable: bool,
        is_unsafe: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                name: "FIRST".into(),
                path: vec!["statics".into(), "FIRST".into()],
                mutable: false,
                is_unsafe: false,
            },
            Output {
                name: "MUT".into(),
                path: vec!["statics".into(), "MUT".into()],
                mutable: true,
                is_unsafe: false,
            },
            Output {
                name: "SAFE".into(),
                path: vec!["statics".into(), "SAFE".into()],
                mutable: false,
                is_unsafe: false,
            },
            Output {
                name: "SECOND".into(),
                path: vec!["statics".into(), "inner".into(), "SECOND".into()],
                mutable: false,
                is_unsafe: false,
            },
            Output {
                name: "UNSAFE".into(),
                path: vec!["statics".into(), "UNSAFE".into()],
                mutable: false,
                is_unsafe: true,
            },
        ],
        results
    );

    // Ensure that querying for GlobalValue items also retrieves all statics.
    let global_values_query = r#"
{
    Crate {
        item {
            ... on GlobalValue {
                name @output

                importable_path {
                    path @output
                }
            }
        }
    }
}
"#;
    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct OutputWithoutMut {
        name: String,
        path: Vec<String>,
    }

    let mut global_values_results: Vec<OutputWithoutMut> =
        trustfall::execute_query(&schema, adapter, global_values_query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    global_values_results.sort_unstable();
    assert_eq!(results.len(), global_values_results.len());
    for (expected, actual) in results.into_iter().zip(global_values_results) {
        assert_eq!(expected.name, actual.name);
        assert_eq!(expected.path, actual.path);
    }
}

#[test]
fn static_export_name() {
    get_test_data!(data2021, static_export_name_2021);
    get_test_data!(data, static_export_name);

    let adapter2021 = RustdocAdapter::new(&data2021, None);
    let adapter2021 = Arc::new(&adapter2021);

    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Static {
                name @output
                export_name @output
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        export_name: Option<String>,
    }

    let expected_results = vec![
        Output {
            name: "VAR1".into(),
            export_name: Some("VAR1".into()),
        },
        Output {
            name: "VAR2".into(),
            export_name: Some("EXTERNALLY_VISIBLE".into()),
        },
        Output {
            name: "VAR3".into(),
            export_name: Some("EXTERNALLY_VISIBLE_3".into()),
        },
        Output {
            name: "VAR4".into(),
            export_name: Some("EXTERNALLY_VISIBLE_4".into()),
        },
    ];

    let mut results2021: Vec<Output> =
        trustfall::execute_query(&schema, adapter2021.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results2021.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results2021,);

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn rustdoc_modules() {
    get_test_data!(data, modules);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let mod_query = r#"
{
    Crate {
        item {
            ... on Module {
                module: name @output
                is_stripped @output

                item @fold {
                    members: name @output
                    types: __typename @output
                }

                importable_path @fold {
                    paths: path @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        module: String,
        is_stripped: bool,
        members: Vec<Option<String>>,
        types: Vec<String>,
        paths: Vec<Vec<String>>,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), mod_query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();

    // Ensure both the rows and the folded paths within each row come
    // in a consistent, deterministic order.
    results.sort_unstable();
    results.iter_mut().for_each(|row| row.paths.sort());

    similar_asserts::assert_eq!(
        vec![
            Output {
                module: "hello".into(),
                is_stripped: false,
                members: vec![Some("world".into()), Some("T2".into())],
                types: vec!["Module".into(), "Struct".into()],
                paths: vec![
                    vec!["modules".into(), "hello".into()],
                    vec!["modules".into(), "hi".into()],
                ],
            },
            Output {
                module: "inner".into(),
                is_stripped: false,
                members: vec![Some("T4".into(),),],
                types: vec!["Struct".into()],
                paths: vec![],
            },
            Output {
                module: "modules".into(),
                is_stripped: false,
                members: vec![Some("hello".into()), Some("outer".into())],
                types: vec!["Module".into(), "Module".into()],
                paths: vec![vec!["modules".into()]],
            },
            Output {
                module: "outer".into(),
                is_stripped: false,
                members: vec![Some("inner".into()), Some("T3".into())],
                types: vec!["Module".into(), "Struct".into()],
                paths: vec![vec!["modules".into(), "outer".into()]],
            },
            Output {
                module: "world".into(),
                is_stripped: false,
                members: vec![Some("T1".into())],
                types: vec!["Struct".into()],
                paths: vec![
                    vec!["modules".into(), "hello".into(), "world".into()],
                    vec!["modules".into(), "hi".into(), "world".into()],
                ],
            },
        ],
        results
    );

    let root_query = r#"
{
    Crate {
        root_module {
            module: name @output
            is_stripped @output

            item @fold {
                members: name @output
                types: __typename @output
            }

            importable_path @fold {
                paths: path @output
            }
        }
    }
}
"#;

    let results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), root_query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();

    similar_asserts::assert_eq!(
        vec![Output {
            module: "modules".into(),
            is_stripped: false,
            members: vec![Some("hello".into()), Some("outer".into())],
            types: vec!["Module".into(), "Module".into()],
            paths: vec![vec!["modules".into()]]
        }],
        results
    );
}

#[test]
fn rustdoc_associated_consts() {
    get_test_data!(data, associated_consts);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let impl_owner_query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                inherent_impl {
                    associated_constant {
                        name @output
                        kind: __typename @output
                        default @output
                    }
                }
            }
        }
    }
}
"#;
    let trait_query = r#"
{
    Crate {
        item {
            ... on Trait {
                associated_constant {
                    name @output
                    kind: __typename @output
                    default @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        kind: String,
        default: Option<String>,
    }

    let mut results: Vec<_> = trustfall::execute_query(
        &schema,
        adapter.clone(),
        impl_owner_query,
        variables.clone(),
    )
    .expect("failed to run query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![Output {
            name: "START".into(),
            kind: "AssociatedConstant".into(),
            default: Some("0".into()),
        },],
        results
    );

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), trait_query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                name: "DEFAULT_BATCH_SIZE".into(),
                kind: "AssociatedConstant".into(),
                default: Some("16".into()),
            },
            Output {
                name: "INVALID_BATCH_SIZE".into(),
                kind: "AssociatedConstant".into(),
                default: Some("_".into()), // evaluating a const expression
            },
            Output {
                name: "LOG_AS".into(),
                kind: "AssociatedConstant".into(),
                default: Some("\"[batch]\"".into()),
            },
            Output {
                name: "MAX_BATCH_SIZE".into(),
                kind: "AssociatedConstant".into(),
                default: None,
            },
            Output {
                name: "MIN_BATCH_SIZE".into(),
                kind: "AssociatedConstant".into(),
                default: Some("_".into()), // call to a `const fn`
            },
        ],
        results
    );
}

#[test]
fn function_abi() {
    // Check both spellings independently of whether the fixture's rustdoc version
    // includes quotes. Unquoting must preserve the `-unwind` suffix.
    assert_eq!("efiapi", super::unquote_other_abi(r#""efiapi""#));
    assert_eq!("efiapi", super::unquote_other_abi("efiapi"));
    assert_eq!(
        "vectorcall-unwind",
        super::unquote_other_abi(r#""vectorcall-unwind""#)
    );
    assert_eq!(
        "vectorcall-unwind",
        super::unquote_other_abi("vectorcall-unwind")
    );

    get_test_data!(data, function_abi);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output
                signature @output

                abi_: abi {
                    name @output
                    raw_name @output
                    unwind @output
                }

                parameter @fold {
                    normalized_type_signature {
                        signature @output(name: "parameter_signatures")
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, &str> = BTreeMap::default();
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
        abi_name: String,
        abi_raw_name: String,
        abi_unwind: Option<bool>,
        parameter_signatures: Vec<String>,
    }

    let mut results: Vec<_> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            // rustdoc stores `efiapi` as `Other`. Using it for the function and its callback
            // exercises ABI properties and both function-pointer signature renderers.
            #[cfg(any(
                target_arch = "aarch64",
                target_arch = "arm",
                target_arch = "loongarch32",
                target_arch = "loongarch64",
                target_arch = "riscv32",
                target_arch = "riscv64",
                target_arch = "x86",
                target_arch = "x86_64",
            ))]
            Output {
                name: "efiapi".into(),
                signature: r#"extern "efiapi" fn efiapi(_callback: extern "efiapi" fn())"#.into(),
                abi_name: "efiapi".into(),
                abi_raw_name: "efiapi".into(),
                abi_unwind: Some(false),
                parameter_signatures: vec![r#"extern "efiapi" fn()"#.into()],
            },
            // Structured ABI variants retain their names and unwind flags.
            Output {
                name: "example_not_unwind".into(),
                signature: r#"extern "C" fn example_not_unwind()"#.into(),
                abi_name: "C".into(),
                abi_raw_name: "C".into(),
                abi_unwind: Some(false),
                parameter_signatures: vec![],
            },
            Output {
                name: "example_unwind".into(),
                signature: r#"extern "C-unwind" fn example_unwind()"#.into(),
                abi_name: "C".into(),
                abi_raw_name: "C-unwind".into(),
                abi_unwind: Some(true),
                parameter_signatures: vec![],
            },
            Output {
                name: "rust_abi".into(),
                signature: "fn rust_abi()".into(),
                abi_name: "Rust".into(),
                abi_raw_name: "Rust".into(),
                abi_unwind: Some(true),
                parameter_signatures: vec![],
            },
        ],
        results
    );
}

#[test]
fn function_c_variadic() {
    get_test_data!(data, c_variadic);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        signature: String,
        c_variadic: bool,
        is_unsafe: bool,
        has_body: bool,
        abi: String,
        params: Vec<String>,
    }

    let mut expected_results = vec![
        Output {
            signature: r#"unsafe extern "C" fn declared_unsafe(count: i32, _: ...)"#.into(),
            c_variadic: true,
            is_unsafe: true,
            has_body: false,
            abi: "C".into(),
            params: vec!["count".into()],
        },
        Output {
            signature: r#"extern "C" fn declared_safe(_: ...)"#.into(),
            c_variadic: true,
            is_unsafe: false,
            has_body: false,
            abi: "C".into(),
            params: vec![],
        },
        Output {
            signature: r#"unsafe extern "C" fn declared_non_variadic(value: i32)"#.into(),
            c_variadic: false,
            is_unsafe: true,
            has_body: false,
            abi: "C".into(),
            params: vec!["value".into()],
        },
        Output {
            signature: r#"unsafe extern "C-unwind" fn declared_unwind(count: i32, _: ...)"#.into(),
            c_variadic: true,
            is_unsafe: true,
            has_body: false,
            abi: "C-unwind".into(),
            params: vec!["count".into()],
        },
        Output {
            signature: r#"unsafe extern "C" fn defined_named(count: i32, _: ...) -> i32"#.into(),
            c_variadic: true,
            is_unsafe: true,
            has_body: true,
            abi: "C".into(),
            params: vec!["count".into()],
        },
        Output {
            signature: r#"unsafe extern "C" fn defined_unnamed(count: i32, _: ...)"#.into(),
            c_variadic: true,
            is_unsafe: true,
            has_body: true,
            abi: "C".into(),
            params: vec!["count".into()],
        },
        Output {
            signature: r#"unsafe extern "C" fn defined_no_fixed_params(_: ...)"#.into(),
            c_variadic: true,
            is_unsafe: true,
            has_body: true,
            abi: "C".into(),
            params: vec![],
        },
        Output {
            signature: r#"unsafe extern "C-unwind" fn defined_unwind(_: ...)"#.into(),
            c_variadic: true,
            is_unsafe: true,
            has_body: true,
            abi: "C-unwind".into(),
            params: vec![],
        },
        Output {
            signature: r#"extern "C" fn non_variadic_c(value: i32)"#.into(),
            c_variadic: false,
            is_unsafe: false,
            has_body: true,
            abi: "C".into(),
            params: vec!["value".into()],
        },
        Output {
            signature: "fn non_variadic_rust(value: i32)".into(),
            c_variadic: false,
            is_unsafe: false,
            has_body: true,
            abi: "Rust".into(),
            params: vec!["value".into()],
        },
        Output {
            signature: r#"fn takes_variadic_pointer(callback: unsafe extern "C" fn(_: i32, ...))"#
                .into(),
            c_variadic: false,
            is_unsafe: false,
            has_body: true,
            abi: "Rust".into(),
            params: vec!["callback".into()],
        },
        Output {
            signature: "fn takes_va_list(args: core::ffi::VaList<'_>)".into(),
            c_variadic: false,
            is_unsafe: false,
            has_body: true,
            abi: "Rust".into(),
            params: vec!["args".into()],
        },
    ];
    expected_results.sort_unstable();

    // Query the concrete type and its `Item` subinterface. Traversing the root module
    // restricts the results to free functions, excluding associated functions.
    for type_name in ["Function", "ExportableFunction"] {
        let query = r#"
{
    Crate {
        root_module {
            item {
                ... on FUNCTION_TYPE {
                    signature @output
                    c_variadic @output
                    is_unsafe: unsafe @output
                    has_body @output
                    abi {
                        raw_name @output(name: "abi")
                    }
                    parameter @fold {
                        name @output(name: "params")
                    }
                }
            }
        }
    }
}
"#
        .replace("FUNCTION_TYPE", type_name);
        let variables: BTreeMap<&str, &str> = BTreeMap::new();
        let mut results: Vec<Output> =
            trustfall::execute_query(&schema, adapter.clone(), &query, variables)
                .expect("failed to run query")
                .map(|row| row.try_into_struct().expect("shape mismatch"))
                .collect();
        results.sort_unstable();
        similar_asserts::assert_eq!(expected_results, results, "{type_name}");
    }
}

#[test]
fn method_c_variadic() {
    get_test_data!(data, c_variadic);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
        c_variadic: bool,
        has_body: bool,
        params: Vec<String>,
    }

    let check_query = |query, variables: BTreeMap<&str, &str>, mut expected: Vec<Output>| {
        let mut results: Vec<Output> =
            trustfall::execute_query(&schema, adapter.clone(), query, variables)
                .expect("failed to run query")
                .map(|row| row.try_into_struct().expect("shape mismatch"))
                .collect();
        results.sort_unstable();
        expected.sort_unstable();
        similar_asserts::assert_eq!(expected, results);
    };

    check_query(
        r#"
{
    Crate {
        item {
            ... on Struct {
                inherent_impl {
                    method {
                        name @output
                        signature @output
                        c_variadic @output
                        has_body @output
                        parameter @fold {
                            name @output(name: "params")
                        }
                    }
                }
            }
        }
    }
}
"#,
        BTreeMap::new(),
        vec![
            Output {
                name: "inherent_variadic".into(),
                signature: r#"unsafe extern "C" fn inherent_variadic(_: ...)"#.into(),
                c_variadic: true,
                has_body: true,
                params: vec![],
            },
            Output {
                name: "variadic_receiver".into(),
                signature: r#"unsafe extern "C" fn variadic_receiver(self: &Self, _: ...)"#.into(),
                c_variadic: true,
                has_body: true,
                params: vec!["self".into()],
            },
            Output {
                name: "inherent_non_variadic".into(),
                signature: "fn inherent_non_variadic()".into(),
                c_variadic: false,
                has_body: true,
                params: vec![],
            },
        ],
    );

    check_query(
        r#"
{
    Crate {
        item {
            ... on Trait {
                method {
                    name @output
                    signature @output
                    c_variadic @output
                    has_body @output
                    parameter @fold {
                        name @output(name: "params")
                    }
                }
            }
        }
    }
}
"#,
        BTreeMap::new(),
        vec![
            Output {
                name: "required_variadic".into(),
                signature: r#"unsafe extern "C" fn required_variadic(count: i32, _: ...)"#.into(),
                c_variadic: true,
                has_body: false,
                params: vec!["count".into()],
            },
            Output {
                name: "default_variadic".into(),
                signature: r#"unsafe extern "C-unwind" fn default_variadic(_: ...)"#.into(),
                c_variadic: true,
                has_body: true,
                params: vec![],
            },
            Output {
                name: "non_variadic".into(),
                signature: "fn non_variadic()".into(),
                c_variadic: false,
                has_body: true,
                params: vec![],
            },
        ],
    );
    // Include inherited default methods as well as the method implemented in this `impl`.
    check_query(
        r#"
{
    Crate {
        item {
            ... on Struct {
                impl {
                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait"])
                    }
                    method {
                        name @output
                        signature @output
                        c_variadic @output
                        has_body @output
                        parameter @fold {
                            name @output(name: "params")
                        }
                    }
                }
            }
        }
    }
}
"#,
        btreemap! { "trait" => "VariadicTrait" },
        vec![
            Output {
                name: "required_variadic".into(),
                signature: r#"unsafe extern "C" fn required_variadic(count: i32, _: ...)"#.into(),
                c_variadic: true,
                has_body: true,
                params: vec!["count".into()],
            },
            Output {
                name: "default_variadic".into(),
                signature: r#"unsafe extern "C-unwind" fn default_variadic(_: ...)"#.into(),
                c_variadic: true,
                has_body: true,
                params: vec![],
            },
            Output {
                name: "non_variadic".into(),
                signature: "fn non_variadic()".into(),
                c_variadic: false,
                has_body: true,
                params: vec![],
            },
        ],
    );
}

#[test]
fn function_export_name() {
    get_test_data!(data2021, function_export_name_2021);
    get_test_data!(data, function_export_name);

    let adapter2021 = RustdocAdapter::new(&data2021, None);
    let adapter2021 = Arc::new(&adapter2021);

    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output
                export_name @output
                visibility_limit @output
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        export_name: Option<String>,
        visibility_limit: String,
    }

    let mut expected_results = vec![
        Output {
            name: "example_export_name".into(),
            export_name: Some("renamed".into()),
            visibility_limit: "public".into(),
        },
        Output {
            name: "example_not_mangled".into(),
            export_name: Some("example_not_mangled".into()),
            visibility_limit: "public".into(),
        },
        Output {
            name: "mangled".into(),
            export_name: None,
            visibility_limit: "public".into(),
        },
        Output {
            name: "private_export_name".into(),
            export_name: Some("private_renamed".into()),
            visibility_limit: "crate".into(),
        },
        Output {
            name: "export_name_not_mangled".into(),
            export_name: Some("renamed_3".into()),
            visibility_limit: "crate".into(),
        },
        Output {
            name: "export_name_not_mangled_reversed".into(),
            export_name: Some("renamed_4".into()),
            visibility_limit: "crate".into(),
        },
        Output {
            name: "private_not_mangled".into(),
            export_name: Some("private_not_mangled".into()),
            visibility_limit: "crate".into(),
        },
    ];
    expected_results.sort_unstable();

    let mut results2021: Vec<_> =
        trustfall::execute_query(&schema, adapter2021.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results2021.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results2021,);

    // Ensure that looking up functions by export name works correctly,
    // since this path is expected to hit our index instead of iterating over everything.
    let inner_query = r#"
    {
        Crate {
            item {
                ... on Function {
                    name @output
                    export_name @filter(op: "=", value: ["$export_name"]) @output
                    visibility_limit @output
                }
            }
        }
    }
    "#;
    for row in results2021 {
        let Some(export_name) = &row.export_name else {
            continue;
        };
        let inner_variables: BTreeMap<&str, &str> = [("export_name", export_name.as_str())]
            .into_iter()
            .collect();

        let mut results2021: Vec<_> = trustfall::execute_query(
            &schema,
            adapter2021.clone(),
            inner_query,
            inner_variables.clone(),
        )
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
        results2021.sort_unstable();

        similar_asserts::assert_eq!(vec![row], results2021);
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);

    // Ensure that looking up functions by export name works correctly,
    // since this path is expected to hit our index instead of iterating over everything.
    for row in results {
        let Some(export_name) = &row.export_name else {
            continue;
        };
        let inner_variables: BTreeMap<&str, &str> = [("export_name", export_name.as_str())]
            .into_iter()
            .collect();

        let mut results: Vec<_> = trustfall::execute_query(
            &schema,
            adapter.clone(),
            inner_query,
            inner_variables.clone(),
        )
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
        results.sort_unstable();

        similar_asserts::assert_eq!(vec![row], results);
    }
}

#[test]
fn function_lookup_skips_export_searches_in_crates_without_exports() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(baseline, reexport);
    get_test_data!(current, ffi_exported_functions);
    let adapter = RustdocAdapter::new(&current, Some(&baseline));
    let traced = Arc::new(TracingAdapter::new(&adapter));
    let query = r#"
{
    CrateDiff {
        baseline {
            item @fold @transform(op: "count") @output(name: "baseline_exported") {
                ... on Function {
                    export_name @filter(op: "is_not_null")
                }
            }
            item @fold @transform(op: "count") @output(name: "baseline_unexported") {
                ... on Function {
                    export_name @filter(op: "is_null")
                }
            }
        }
        current {
            item @fold @transform(op: "count") @output(name: "current_exported") {
                ... on Function {
                    export_name @filter(op: "is_not_null")
                }
            }
        }
    }
}
"#;
    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        baseline_exported: u64,
        baseline_unexported: u64,
        current_exported: u64,
    }

    let results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        traced.clone(),
        query,
        BTreeMap::<String, FieldValue>::new(),
    )
    .expect("failed to query function export names")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    assert_eq!(
        results,
        [Output {
            baseline_exported: 0,
            baseline_unexported: 1,
            current_exported: 2,
        }]
    );

    // Trustfall would discard unexported functions after a full scan.
    // Each `Crate.item` edge that yields an item adds one `ResolveNeighborsInner`
    // entry to the trace, so only the two searches with matches should appear here.
    let searches = traced
        .finish()
        .calls
        .keys()
        .filter(|call| {
            matches!(call, FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "Crate")
        })
        .count();
    assert_eq!(searches, 2);
}

#[test]
fn function_lookup_by_null_export_name() {
    get_test_data!(data, function_export_name);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output
                export_name @filter(op: "is_null")
            }
        }
    }
}
"#;
    let names: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        BTreeMap::<String, FieldValue>::new(),
    )
    .expect("failed to query functions without an export name")
    .map(|row| row["name"].clone())
    .collect();

    assert_eq!(names, [FieldValue::from("mangled")]);
}

#[test]
fn function_lookup_by_export_names_including_null() {
    get_test_data!(data, function_export_name);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output
                export_name @filter(op: "one_of", value: ["$names"]) @output
            }
        }
    }
}
"#;
    let names = vec![Some("private_renamed"), None];

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        export_name: Option<String>,
    }

    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "names" => names },
    )
    .expect("failed to query functions by export name")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();
    assert_eq!(
        results,
        [
            Output {
                name: "mangled".into(),
                export_name: None,
            },
            Output {
                name: "private_export_name".into(),
                export_name: Some("private_renamed".into()),
            },
        ]
    );
}

#[test]
fn function_lookup_ignores_duplicate_export_names() {
    get_test_data!(data, function_export_name);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output
                export_name @filter(op: "one_of", value: ["$names"])
            }
        }
    }
}
"#;
    let names = vec!["renamed", "private_renamed", "renamed"];

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
    }

    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "names" => names },
    )
    .expect("failed to query functions by export name")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();
    assert_eq!(
        results,
        [
            Output {
                name: "example_export_name".into(),
            },
            Output {
                name: "private_export_name".into(),
            },
        ]
    );
}

#[test]
fn crate_item_lookup_by_single_export_name_excludes_associated_functions() {
    get_test_data!(data, ffi_exported_functions);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output
                export_name @filter(op: "=", value: ["$name"])
            }
        }
    }
}
"#;
    let mut rows = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "name" => "assoc_exported" },
    )
    .expect("failed to query a free function by export name");
    assert_eq!(rows.next(), None);
}

#[test]
fn crate_item_lookup_by_multiple_export_names_excludes_associated_functions_and_methods() {
    get_test_data!(data, ffi_exported_functions);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output
                export_name @filter(op: "one_of", value: ["$names"])
            }
        }
    }
}
"#;
    let names = vec!["assoc_exported", "exported", "method"];
    let results: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "names" => names },
    )
    .expect("failed to query exported free functions")
    .map(|row| row["name"].clone())
    .collect();

    assert_eq!(results, [FieldValue::from("top_level_export_name_fn")]);
}

#[test]
fn importable_paths() {
    get_test_data!(data, importable_paths);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @output
                importable_path {
                    path @output
                    doc_hidden @output
                    deprecated @output
                    public_api @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        path: Vec<String>,
        doc_hidden: bool,
        deprecated: bool,
        public_api: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "PublicImportable".into(),
            path: vec!["importable_paths".into(), "PublicImportable".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "ModuleHidden".into(),
            path: vec![
                "importable_paths".into(),
                "hidden".into(),
                "ModuleHidden".into(),
            ],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "DeprecatedModuleHidden".into(),
            path: vec![
                "importable_paths".into(),
                "hidden".into(),
                "DeprecatedModuleHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleDeprecatedModuleHidden".into(),
            path: vec![
                "importable_paths".into(),
                "hidden".into(),
                "deprecated".into(),
                "ModuleDeprecatedModuleHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "Hidden".into(),
            path: vec![
                "importable_paths".into(),
                "submodule".into(),
                "Hidden".into(),
            ],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "DeprecatedHidden".into(),
            path: vec![
                "importable_paths".into(),
                "submodule".into(),
                "DeprecatedHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleDeprecated".into(),
            path: vec![
                "importable_paths".into(),
                "deprecated".into(),
                "ModuleDeprecated".into(),
            ],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleDeprecatedHidden".into(),
            path: vec![
                "importable_paths".into(),
                "deprecated".into(),
                "ModuleDeprecatedHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleHidden".into(),
            path: vec!["importable_paths".into(), "UsedVisible".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "Hidden".into(),
            path: vec!["importable_paths".into(), "UsedHidden".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "ModuleDeprecated".into(),
            path: vec!["importable_paths".into(), "UsedModuleDeprecated".into()],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleDeprecatedHidden".into(),
            path: vec![
                "importable_paths".into(),
                "UsedModuleDeprecatedHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "PublicImportable".into(),
            path: vec![
                "importable_paths".into(),
                "reexports".into(),
                "DeprecatedReexport".into(),
            ],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "PublicImportable".into(),
            path: vec![
                "importable_paths".into(),
                "reexports".into(),
                "HiddenReexport".into(),
            ],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "ModuleDeprecated".into(),
            path: vec![
                "importable_paths".into(),
                "reexports".into(),
                "HiddenDeprecatedReexport".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "HiddenGlobOnly".into(),
            path: vec!["importable_paths".into(), "HiddenGlobOnly".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "BothHiddenAndVisible".into(),
            path: vec!["importable_paths".into(), "BothHiddenAndVisible".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "BothHiddenAndVisible".into(),
            path: vec![
                "importable_paths".into(),
                "VisibleBothHiddenAndVisible".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "BothHiddenAndVisibleSameName".into(),
            path: vec![
                "importable_paths".into(),
                "BothHiddenAndVisibleSameName".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "HiddenSubmodulePathCanSortFirst".into(),
            path: vec![
                "importable_paths".into(),
                "hidden_glob_path_order_module".into(),
                "HiddenSubmodulePathCanSortFirst".into(),
            ],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "HiddenSubmodulePathCanSortFirst".into(),
            path: vec![
                "importable_paths".into(),
                "VisibleHiddenSubmodulePathCanSortFirst".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "DuplicateGlobHiddenAndVisible".into(),
            path: vec![
                "importable_paths".into(),
                "DuplicateGlobHiddenAndVisible".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "DuplicateGlobHiddenDeprecatedAndVisible".into(),
            path: vec![
                "importable_paths".into(),
                "DuplicateGlobHiddenDeprecatedAndVisible".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "DuplicateGlobDeprecatedAndVisible".into(),
            path: vec![
                "importable_paths".into(),
                "DuplicateGlobDeprecatedAndVisible".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "DeprecatedGlobOnly".into(),
            path: vec!["importable_paths".into(), "DeprecatedGlobOnly".into()],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "HiddenDeprecatedGlobOnly".into(),
            path: vec!["importable_paths".into(), "HiddenDeprecatedGlobOnly".into()],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "NestedHiddenGlobOnly".into(),
            path: vec!["importable_paths".into(), "NestedHiddenGlobOnly".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "NestedHiddenDeprecatedGlobOnly".into(),
            path: vec![
                "importable_paths".into(),
                "NestedHiddenDeprecatedGlobOnly".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "PlainGlobOnly".into(),
            path: vec!["importable_paths".into(), "PlainGlobOnly".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "HiddenPerItemThenRootPerItem".into(),
            path: vec![
                "importable_paths".into(),
                "HiddenPerItemThenRootPerItem".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "HiddenPerItemThenRootGlob".into(),
            path: vec![
                "importable_paths".into(),
                "HiddenPerItemThenRootGlob".into(),
            ],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "HiddenGlobThenRootPerItem".into(),
            path: vec![
                "importable_paths".into(),
                "HiddenGlobThenRootPerItem".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "HiddenGlobThenRootGlob".into(),
            path: vec!["importable_paths".into(), "HiddenGlobThenRootGlob".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "Aliased".into(),
            path: vec!["importable_paths".into(), "Aliased".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Ensure that if the same path is available via both a `#[doc(hidden)]` glob re-export
/// and also via some other manner that is public API, the net result is a valid public API path.
#[test]
fn hidden_glob_reexports_affect_synthesized_public_api_paths() {
    get_test_data!(data, doc_hidden_glob_reexports);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @output
                importable_path {
                    path @output
                    doc_hidden @output
                    deprecated @output
                    public_api @output
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, &str> = Default::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        path: Vec<String>,
        doc_hidden: bool,
        deprecated: bool,
        public_api: bool,
    }

    let mut results: Vec<Output> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "HiddenGlobOnly".into(),
            path: vec!["doc_hidden_glob_reexports".into(), "HiddenGlobOnly".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "HiddenAndVisibleGlob".into(),
            path: vec![
                "doc_hidden_glob_reexports".into(),
                "HiddenAndVisibleGlob".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "HiddenGlobAndDirectUse".into(),
            path: vec![
                "doc_hidden_glob_reexports".into(),
                "HiddenGlobAndDirectUse".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn normalized_paths_prefer_public_api_importable_path() {
    get_test_data!(data, importable_paths);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @filter(op: "=", value: ["$name"])

                return_value {
                    normalized_type_signature {
                        signature @output
                    }
                }
            }
        }
    }
}
"#;
    let variables = BTreeMap::from([("name", "hidden_glob_path_order_return")]);

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        signature: String,
    }

    let results: Vec<Output> = trustfall::execute_query(&schema, adapter.clone(), query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();

    similar_asserts::assert_eq!(
        vec![Output {
            signature: "::importable_paths::VisibleHiddenSubmodulePathCanSortFirst".into(),
        }],
        results,
    );
}

#[derive(Debug, Clone, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
struct VariantImportablePath {
    name: String,
    path: Vec<String>,
    doc_hidden: bool,
    deprecated: bool,
    public_api: bool,
}

#[derive(Debug, Clone, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
struct ImportableItemPath {
    name: String,
    kind: String,
    path: Vec<String>,
}

fn collect_variant_importable_paths(data: &PackageIndex<'_>) -> Vec<VariantImportablePath> {
    let adapter = RustdocAdapter::new(data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Variant {
                name @output
                importable_path {
                    path @output
                    doc_hidden @output
                    deprecated @output
                    public_api @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    results
}

fn collect_module_importable_item_paths(
    data: &PackageIndex<'_>,
    module_name: &str,
) -> Vec<ImportableItemPath> {
    let adapter = RustdocAdapter::new(data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Module {
                name @filter(op: "=", value: ["$module"])
                item {
                    ... on Importable {
                        kind: __typename @output @filter(op: "one_of", value: ["$kinds"])
                        name @output
                        importable_path {
                            path @output
                        }
                    }
                }
            }
        }
    }
}
"#;

    let mut variables: BTreeMap<&str, FieldValue> = BTreeMap::default();
    variables.insert("module", module_name.into());
    variables.insert("kinds", vec!["Struct", "Enum"].into());

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    results
}

/// Verifies enum variant importable paths across direct, renamed, doc-hidden, deprecated,
/// namespace, and glob shadowing cases in `enum_variant_imports`.
#[test]
fn enum_variant_importable_paths() {
    get_test_data!(data, enum_variant_imports);
    let results = collect_variant_importable_paths(&data);

    let mut expected_results = vec![
        VariantImportablePath {
            name: "Plain".into(),
            path: vec!["enum_variant_imports".into(), "Base".into(), "Plain".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Plain".into(),
            path: vec!["enum_variant_imports".into(), "Plain".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Plain".into(),
            path: vec!["enum_variant_imports".into(), "RenamedPlain".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Plain".into(),
            path: vec!["enum_variant_imports".into(), "HiddenPlain".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        VariantImportablePath {
            name: "Plain".into(),
            path: vec!["enum_variant_imports".into(), "DeprecatedPlain".into()],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        VariantImportablePath {
            name: "Deprecated".into(),
            path: vec![
                "enum_variant_imports".into(),
                "Base".into(),
                "Deprecated".into(),
            ],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        VariantImportablePath {
            name: "Deprecated".into(),
            path: vec!["enum_variant_imports".into(), "Deprecated".into()],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        VariantImportablePath {
            name: "Hidden".into(),
            path: vec![
                "enum_variant_imports".into(),
                "Base".into(),
                "Hidden".into(),
            ],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        VariantImportablePath {
            name: "Hidden".into(),
            path: vec!["enum_variant_imports".into(), "Hidden".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        VariantImportablePath {
            name: "DeprecatedHidden".into(),
            path: vec![
                "enum_variant_imports".into(),
                "Base".into(),
                "DeprecatedHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        VariantImportablePath {
            name: "DeprecatedHidden".into(),
            path: vec!["enum_variant_imports".into(), "DeprecatedHidden".into()],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        VariantImportablePath {
            name: "Red".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace".into(),
                "Colors".into(),
                "Red".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Red".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace".into(),
                "Red".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Green".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace".into(),
                "Colors".into(),
                "Green".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Blue".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace".into(),
                "Colors".into(),
                "Blue".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Clash".into(),
            path: vec![
                "enum_variant_imports".into(),
                "value_shadow".into(),
                "Shadowed".into(),
                "Clash".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Red".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Primary".into(),
                "Red".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Red".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Red".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Green".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Primary".into(),
                "Green".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Green".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Secondary".into(),
                "Green".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Blue".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Primary".into(),
                "Blue".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Blue".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Secondary".into(),
                "Blue".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Cyan".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Secondary".into(),
                "Cyan".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Cyan".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Cyan".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Same".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "Source".into(),
                "Same".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Same".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "Same".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "SameTuple".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "Source".into(),
                "SameTuple".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "SameTuple".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "SameTuple".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "SameStruct".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "Source".into(),
                "SameStruct".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "SameStruct".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "SameStruct".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Clash".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "Left".into(),
                "Clash".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Tuple".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "Left".into(),
                "Tuple".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Struct".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "Left".into(),
                "Struct".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Clash".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "Right".into(),
                "Clash".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Tuple".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "Right".into(),
                "Tuple".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Struct".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "Right".into(),
                "Struct".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "LeftOnly".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "Left".into(),
                "LeftOnly".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "LeftOnly".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "LeftOnly".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "RightOnly".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "Right".into(),
                "RightOnly".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "RightOnly".into(),
            path: vec![
                "enum_variant_imports".into(),
                "glob_conflict".into(),
                "RightOnly".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Verifies importable paths for enum/struct items that drive variant shadowing and
/// glob-vs-glob ambiguity. We filter to the two modules that define those items,
/// since variant importable paths are validated separately and the full crate list
/// would be noisy.
#[test]
fn enum_variant_imports_module_item_paths() {
    get_test_data!(data, enum_variant_imports);

    let mut namespace_results = collect_module_importable_item_paths(&data, "namespace");
    let mut expected_namespace_results = vec![
        ImportableItemPath {
            name: "Blue".into(),
            kind: "Struct".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace".into(),
                "Blue".into(),
            ],
        },
        ImportableItemPath {
            name: "Colors".into(),
            kind: "Enum".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace".into(),
                "Colors".into(),
            ],
        },
        ImportableItemPath {
            name: "Green".into(),
            kind: "Struct".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace".into(),
                "Green".into(),
            ],
        },
        ImportableItemPath {
            name: "Red".into(),
            kind: "Struct".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace".into(),
                "Red".into(),
            ],
        },
    ];
    namespace_results.sort_unstable();
    expected_namespace_results.sort_unstable();
    similar_asserts::assert_eq!(expected_namespace_results, namespace_results);

    let mut conflict_results =
        collect_module_importable_item_paths(&data, "namespace_glob_conflict");
    let mut expected_conflict_results = vec![
        ImportableItemPath {
            name: "Primary".into(),
            kind: "Enum".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Primary".into(),
            ],
        },
        ImportableItemPath {
            name: "Secondary".into(),
            kind: "Enum".into(),
            path: vec![
                "enum_variant_imports".into(),
                "namespace_glob_conflict".into(),
                "Secondary".into(),
            ],
        },
    ];
    conflict_results.sort_unstable();
    expected_conflict_results.sort_unstable();
    similar_asserts::assert_eq!(expected_conflict_results, conflict_results);
}

/// Ensures glob reexports of enum variants surface as importable paths.
#[test]
fn enum_variant_glob_reexport_enum_variants() {
    get_test_data!(data, glob_reexport_enum_variants);
    let mut results: Vec<_> = collect_variant_importable_paths(&data);
    results.sort_unstable();

    let mut expected_results = vec![
        VariantImportablePath {
            name: "First".into(),
            path: vec!["glob_reexport_enum_variants".into(), "First".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Second".into(),
            path: vec!["glob_reexport_enum_variants".into(), "Second".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Confirms glob-of-glob reexports preserve enum variant importability.
#[test]
fn enum_variant_glob_of_glob_reexport() {
    get_test_data!(data, glob_of_glob_reexport);
    let mut results: Vec<_> = collect_variant_importable_paths(&data);
    results.sort_unstable();

    let mut expected_results = vec![VariantImportablePath {
        name: "First".into(),
        path: vec!["glob_of_glob_reexport".into(), "Baz".into(), "First".into()],
        doc_hidden: false,
        deprecated: false,
        public_api: true,
    }];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Confirms glob-of-renamed reexports preserve enum variant importability.
#[test]
fn enum_variant_glob_of_renamed_reexport() {
    get_test_data!(data, glob_of_renamed_reexport);
    let mut results: Vec<_> = collect_variant_importable_paths(&data);
    results.sort_unstable();

    let mut expected_results = vec![VariantImportablePath {
        name: "First".into(),
        path: vec!["glob_of_renamed_reexport".into(), "RenamedFirst".into()],
        doc_hidden: false,
        deprecated: false,
        public_api: true,
    }];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Verifies that glob-reexporting both an enum and its variants yields both importable paths.
#[test]
fn enum_variant_glob_reexport_enum_and_contents() {
    get_test_data!(data, glob_reexport);
    let mut results: Vec<_> = collect_variant_importable_paths(&data);
    results.sort_unstable();

    let mut expected_results = vec![
        VariantImportablePath {
            name: "First".into(),
            path: vec!["glob_reexport".into(), "First".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "First".into(),
            path: vec!["glob_reexport".into(), "Baz".into(), "First".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Second".into(),
            path: vec!["glob_reexport".into(), "Second".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Second".into(),
            path: vec!["glob_reexport".into(), "Baz".into(), "Second".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Ensures enum variant glob reexports do not shadow same-named functions in other namespaces.
#[test]
fn enum_variant_glob_of_enum_does_not_shadow_local_fn() {
    get_test_data!(data, glob_of_enum_does_not_shadow_local_fn);
    let mut results: Vec<_> = collect_variant_importable_paths(&data);
    results.sort_unstable();

    let mut expected_results = vec![VariantImportablePath {
        name: "First".into(),
        path: vec![
            "glob_of_enum_does_not_shadow_local_fn".into(),
            "Foo".into(),
            "First".into(),
        ],
        doc_hidden: false,
        deprecated: false,
        public_api: true,
    }];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Verifies that a local type shadows a glob-imported variant in the value namespace,
/// while other variants remain glob-importable. This crate only defines those variants.
#[test]
fn enum_variant_overlapping_glob_of_enum_with_local_item() {
    get_test_data!(data, overlapping_glob_of_enum_with_local_item);
    let mut results: Vec<_> = collect_variant_importable_paths(&data);
    results.sort_unstable();

    let mut expected_results = vec![
        VariantImportablePath {
            name: "First".into(),
            path: vec![
                "overlapping_glob_of_enum_with_local_item".into(),
                "Foo".into(),
                "First".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Second".into(),
            path: vec![
                "overlapping_glob_of_enum_with_local_item".into(),
                "Foo".into(),
                "Second".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        VariantImportablePath {
            name: "Second".into(),
            path: vec![
                "overlapping_glob_of_enum_with_local_item".into(),
                "inner".into(),
                "Second".into(),
            ],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn item_own_public_api_properties() {
    get_test_data!(data, importable_paths);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @output
                doc_hidden @output
                deprecated @output
                public_api_eligible @output
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        doc_hidden: bool,
        deprecated: bool,
        public_api_eligible: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We are checking whether the *items themselves* are deprecated / hidden.
    // We are *not* checking whether their paths are deprecated or hidden.
    // Recall that Rust propagates deprecations into child item definitions,
    // but does not propagate "hidden"-ness.
    //
    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "PublicImportable".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "PubInPriv".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "Private".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: false,
        },
        Output {
            name: "ModuleHidden".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "DeprecatedModuleHidden".into(),
            doc_hidden: false,
            deprecated: true,
            public_api_eligible: true,
        },
        Output {
            name: "ModuleDeprecatedModuleHidden".into(),
            doc_hidden: false,
            deprecated: true,
            public_api_eligible: true,
        },
        Output {
            name: "Hidden".into(),
            doc_hidden: true,
            deprecated: false,
            public_api_eligible: false,
        },
        Output {
            name: "DeprecatedHidden".into(),
            doc_hidden: true,
            deprecated: true,
            public_api_eligible: true,
        },
        Output {
            name: "ModuleDeprecated".into(),
            doc_hidden: false,
            deprecated: true,
            public_api_eligible: true,
        },
        Output {
            name: "ModuleDeprecatedHidden".into(),
            doc_hidden: true,
            deprecated: true,
            public_api_eligible: true,
        },
        Output {
            name: "HiddenGlobOnly".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "BothHiddenAndVisible".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "BothHiddenAndVisibleSameName".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "HiddenSubmodulePathCanSortFirst".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "DuplicateGlobHiddenAndVisible".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "DuplicateGlobHiddenDeprecatedAndVisible".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "DuplicateGlobDeprecatedAndVisible".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "DeprecatedGlobOnly".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "HiddenDeprecatedGlobOnly".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "NestedHiddenGlobOnly".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "NestedHiddenDeprecatedGlobOnly".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "PlainGlobOnly".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "HiddenPerItemThenRootPerItem".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "HiddenPerItemThenRootGlob".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "HiddenGlobThenRootPerItem".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "HiddenGlobThenRootGlob".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "Aliased".into(),
            doc_hidden: true,
            deprecated: false,
            public_api_eligible: false,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn importable_items_cover_expected_kinds() {
    get_test_data!(data, target_feature);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Importable {
                name @output
                kind: __typename @output
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        kind: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "Example".into(),
            kind: "Struct".into(),
        },
        Output {
            name: "Trait".into(),
            kind: "Trait".into(),
        },
        Output {
            name: "globally_enabled_features_are_still_listed".into(),
            kind: "Function".into(),
        },
        Output {
            name: "implies_avx".into(),
            kind: "Function".into(),
        },
        Output {
            name: "multiple_attrs".into(),
            kind: "Function".into(),
        },
        Output {
            name: "multiple_enable_clauses".into(),
            kind: "Function".into(),
        },
        Output {
            name: "target_feature".into(),
            kind: "Module".into(),
        },
        Output {
            name: "top_level_fn".into(),
            kind: "Function".into(),
        },
        Output {
            name: "unsafe_top_level_fn".into(),
            kind: "Function".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn importable_items_cover_more_kinds() {
    let query = r#"
{
    Crate {
        item {
            ... on Importable {
                name @output
                kind: __typename @output
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        kind: String,
    }

    {
        get_test_data!(data, enum_discriminants);
        let adapter = RustdocAdapter::new(&data, None);
        let adapter = Arc::new(&adapter);

        let mut results: Vec<_> =
            trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
                .expect("failed to run enum discriminants importable query")
                .map(|row| row.try_into_struct().expect("shape mismatch"))
                .collect();
        results.sort_unstable();

        let mut expected_results = vec![
            Output {
                name: "A".into(),
                kind: "Enum".into(),
            },
            Output {
                name: "Zero".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "One".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Two".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Three".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Four".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Five".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "FieldlessWithDiscrimants".into(),
                kind: "Enum".into(),
            },
            Output {
                name: "First".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Tuple".into(),
                kind: "TupleVariant".into(),
            },
            Output {
                name: "Second".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Struct".into(),
                kind: "StructVariant".into(),
            },
            Output {
                name: "Unit".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Fieldful".into(),
                kind: "Enum".into(),
            },
            Output {
                name: "Unit".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Tuple".into(),
                kind: "TupleVariant".into(),
            },
            Output {
                name: "Struct".into(),
                kind: "StructVariant".into(),
            },
            Output {
                name: "Unit2".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "TupleExplicit".into(),
                kind: "TupleVariant".into(),
            },
            Output {
                name: "StructExplicit".into(),
                kind: "StructVariant".into(),
            },
            Output {
                name: "FieldlessWithExplicitDiscriminants".into(),
                kind: "Enum".into(),
            },
            Output {
                name: "First".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Tuple".into(),
                kind: "TupleVariant".into(),
            },
            Output {
                name: "Second".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Struct".into(),
                kind: "StructVariant".into(),
            },
            Output {
                name: "Unit".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "FieldfulNoRepr".into(),
                kind: "Enum".into(),
            },
            Output {
                name: "Unit".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Tuple".into(),
                kind: "TupleVariant".into(),
            },
            Output {
                name: "Struct".into(),
                kind: "StructVariant".into(),
            },
            Output {
                name: "EmptyStructVariant".into(),
                kind: "Enum".into(),
            },
            Output {
                name: "Unit".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Struct".into(),
                kind: "StructVariant".into(),
            },
            Output {
                name: "EmptyTupleVariant".into(),
                kind: "Enum".into(),
            },
            Output {
                name: "Unit".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Tuple".into(),
                kind: "TupleVariant".into(),
            },
            Output {
                name: "FieldfulStructVariant".into(),
                kind: "Enum".into(),
            },
            Output {
                name: "Unit".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Struct".into(),
                kind: "StructVariant".into(),
            },
            Output {
                name: "Pathological".into(),
                kind: "Enum".into(),
            },
            Output {
                name: "Min".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "MinPlusOne".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "MinPlusTwo".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "Max".into(),
                kind: "PlainVariant".into(),
            },
            Output {
                name: "enum_discriminants".into(),
                kind: "Module".into(),
            },
        ];
        expected_results.sort_unstable();

        similar_asserts::assert_eq!(expected_results, results);
    }

    {
        get_test_data!(data, unions);
        let adapter = RustdocAdapter::new(&data, None);
        let adapter = Arc::new(&adapter);

        let mut results: Vec<Output> =
            trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
                .expect("failed to run unions importable query")
                .map(|row| row.try_into_struct().expect("shape mismatch"))
                .collect();
        results.retain(|row| {
            matches!(
                row.name.as_str(),
                "PublicImportable"
                    | "ModuleHidden"
                    | "DeprecatedModuleHidden"
                    | "Hidden"
                    | "ModuleDeprecated"
            )
        });
        results.sort_unstable();

        let mut expected_results = vec![
            Output {
                name: "PublicImportable".into(),
                kind: "Union".into(),
            },
            Output {
                name: "ModuleHidden".into(),
                kind: "Union".into(),
            },
            Output {
                name: "DeprecatedModuleHidden".into(),
                kind: "Union".into(),
            },
            Output {
                name: "Hidden".into(),
                kind: "Union".into(),
            },
            Output {
                name: "ModuleDeprecated".into(),
                kind: "Union".into(),
            },
        ];
        expected_results.sort_unstable();

        similar_asserts::assert_eq!(expected_results, results);
    }

    {
        get_test_data!(data, reexport_consts_and_statics);
        let adapter = RustdocAdapter::new(&data, None);
        let adapter = Arc::new(&adapter);

        let mut results: Vec<_> =
            trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
                .expect("failed to run consts and statics importable query")
                .map(|row| row.try_into_struct().expect("shape mismatch"))
                .collect();
        results.sort_unstable();

        let mut expected_results = vec![
            Output {
                name: "FIRST".into(),
                kind: "Constant".into(),
            },
            Output {
                name: "SECOND".into(),
                kind: "Static".into(),
            },
            Output {
                name: "inner".into(),
                kind: "Module".into(),
            },
            Output {
                name: "reexport_consts_and_statics".into(),
                kind: "Module".into(),
            },
        ];
        expected_results.sort_unstable();

        similar_asserts::assert_eq!(expected_results, results);
    }

    {
        get_test_data!(data, declarative_macros);
        let adapter = RustdocAdapter::new(&data, None);
        let adapter = Arc::new(&adapter);

        let mut results: Vec<Output> =
            trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
                .expect("failed to run declarative macros importable query")
                .map(|row| row.try_into_struct().expect("shape mismatch"))
                .collect();
        results.retain(|row| {
            matches!(
                row.name.as_str(),
                "top_level" | "nested_private" | "nested_public" | "hidden_parent" | "hidden"
            )
        });
        results.sort_unstable();

        let mut expected_results = vec![
            Output {
                name: "top_level".into(),
                kind: "Macro".into(),
            },
            Output {
                name: "hidden".into(),
                kind: "Module".into(),
            },
            Output {
                name: "nested_private".into(),
                kind: "Macro".into(),
            },
            Output {
                name: "nested_public".into(),
                kind: "Macro".into(),
            },
            Output {
                name: "hidden_parent".into(),
                kind: "Macro".into(),
            },
            Output {
                name: "hidden".into(),
                kind: "Macro".into(),
            },
        ];
        expected_results.sort_unstable();

        similar_asserts::assert_eq!(expected_results, results);
    }
}

/// Enum variants have as-if-public visibility by default -- they are public if the enum is public.
#[test]
fn enum_variant_public_api_eligible() {
    get_test_data!(data, importable_paths);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Variant {
                name @output
                doc_hidden @output
                deprecated @output
                public_api_eligible @output
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        doc_hidden: bool,
        deprecated: bool,
        public_api_eligible: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We are checking whether the *items themselves* are deprecated / hidden.
    // We are *not* checking whether their paths are deprecated or hidden.
    // This is why it doesn't matter that the enum itself is private.
    //
    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "NotHidden".into(),
            doc_hidden: false,
            deprecated: false,
            public_api_eligible: true,
        },
        Output {
            name: "Deprecated".into(),
            doc_hidden: false,
            deprecated: true,
            public_api_eligible: true,
        },
        Output {
            name: "DeprecatedHidden".into(),
            doc_hidden: true,
            deprecated: true,
            public_api_eligible: true,
        },
        Output {
            name: "Hidden".into(),
            doc_hidden: true,
            deprecated: false,
            public_api_eligible: false,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn inherent_impl_self_type_privacy_and_public_api_eligibility() {
    get_test_data!(data, inherent_impl_privacy);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        root_module {
            crate_id @tag(name: "local_crate")
        }
        item {
            ... on Impl {
                inherent_with_private_self_type @output
                public_api_eligible @output
                associated_constant {
                    crate_id @filter(op: "=", value: ["%local_crate"])
                    name @output
                }
            }
        }
    }
}
"#;

    #[derive(Debug, PartialEq, Eq, PartialOrd, Ord, serde::Deserialize)]
    struct Output {
        name: String,
        inherent_with_private_self_type: bool,
        public_api_eligible: bool,
    }

    let mut expected = vec![
        Output {
            name: "PRIVATE_OWNER".into(),
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "PRIVATE_ARGUMENT".into(),
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "PRIVATE_DEFAULT".into(),
            // `impl WithPrivateDefault<8>` is not public API eligible because
            // of the `T` value (the default) being private.
            // This constant cannot be used due to type privacy.
            //
            // A general-case `impl<const N: usize, T> WithPrivateDefault<N, T>` impl
            // would be public API because it generalizes over `T` rather than reusing
            // the private default value.
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "OVERRIDDEN_PRIVATE_DEFAULT".into(),
            inherent_with_private_self_type: false,
            public_api_eligible: true,
        },
        Output {
            name: "NESTED_PRIVATE_DEFAULT".into(),
            // The omitted argument to `WithNestedDefault` defaults to `WithPrivateDefault<8>`,
            // whose omitted type argument defaults to `Option<Private>`.
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "DIFFERENT_OMITTED_ARGUMENTS".into(),
            // All three uses of `TwoDefaults` omit the second argument.
            // Only the middle use omits the first argument, which defaults to `Private`.
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "CRATE_VISIBLE_ARGUMENT".into(),
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "NESTED_RESTRICTED_ARGUMENT".into(),
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "INFERRED_PUBLIC_ARGUMENT".into(),
            inherent_with_private_self_type: false,
            public_api_eligible: true,
        },
        Output {
            name: "PRIVATE_CALLBACK_INPUT".into(),
            // In `Reader::PRIVATE_CALLBACK_INPUT`, Rust infers `Reader<fn(&[Private])>`.
            // The callback parameter contains `Private`, so Rust rejects that self type
            // even though the constant is public and has type `()`.
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "PRIVATE_CALLBACK_RETURN".into(),
            // `Reader::PRIVATE_CALLBACK_RETURN` fails the same self-type privacy check.
            // The return type `([*const Private; 2], usize)` contains `Private`
            // as the pointee of the raw pointers.
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "PRIVATE_TRAIT_ARGUMENT".into(),
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "PRIVATE_ITERATOR_ITEM".into(),
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "PUBLIC_ITERATOR_ITEM".into(),
            inherent_with_private_self_type: false,
            public_api_eligible: true,
        },
        Output {
            name: "PRIVATE_FN_INPUT".into(),
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "PRIVATE_FN_OUTPUT".into(),
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "PUBLIC_FN_INPUT_AND_OUTPUT".into(),
            inherent_with_private_self_type: false,
            public_api_eligible: true,
        },
        Output {
            name: "UNUSED_TRAIT_ALIAS_ARGUMENT".into(),
            inherent_with_private_self_type: false,
            public_api_eligible: true,
        },
        Output {
            name: "PRIVATE_OPAQUE_ITEM".into(),
            inherent_with_private_self_type: true,
            public_api_eligible: false,
        },
        Output {
            name: "PUBLIC_OPAQUE_ITEM".into(),
            inherent_with_private_self_type: false,
            public_api_eligible: true,
        },
        Output {
            name: "GENERIC".into(),
            inherent_with_private_self_type: false,
            public_api_eligible: true,
        },
        Output {
            name: "HIDDEN_IMPL".into(),
            inherent_with_private_self_type: false,
            public_api_eligible: false,
        },
        Output {
            name: "TRAIT_CONSTANT".into(),
            // This impl is eligible because downstream code can use it through `T: Limit`.
            // Suppose a downstream crate implements a trait method `fn visit<T: Limit>(_: T)`.
            // When the defining crate passes a `Reader<Private>` to `visit`,
            // the method can read `<T as Limit>::TRAIT_CONSTANT` without naming `Private`.
            inherent_with_private_self_type: false,
            public_api_eligible: true,
        },
    ];
    expected.sort_unstable();

    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        BTreeMap::<&str, &str>::new(),
    )
    .expect("failed to run query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected, results);
}

/// Trait associated items have as-if-public visibility by default.
#[test]
fn trait_associated_items_public_api_eligible() {
    get_test_data!(data, importable_paths);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])

                associated_type {
                    name @output
                    doc_hidden @output
                    deprecated @output
                    public_api_eligible @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = btreemap! {
        "trait" => "SomeTrait"
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        doc_hidden: bool,
        deprecated: bool,
        public_api_eligible: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![Output {
            name: "T".into(),
            doc_hidden: true,
            deprecated: true,
            public_api_eligible: true
        },],
        results
    );

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])

                associated_constant {
                    name @output
                    doc_hidden @output
                    deprecated @output
                    public_api_eligible @output
                }
            }
        }
    }
}
"#;

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![Output {
            name: "N".into(),
            doc_hidden: true,
            deprecated: true,
            public_api_eligible: true
        },],
        results
    );

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])

                method {
                    name @output
                    doc_hidden @output
                    deprecated @output
                    public_api_eligible @output
                }
            }
        }
    }
}
"#;

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![Output {
            name: "associated".into(),
            doc_hidden: true,
            deprecated: true,
            public_api_eligible: true
        },],
        results
    );
}

#[test]
fn defaulted_trait_items_overridden_in_impls() {
    get_test_data!(data, defaulted_trait_items_overridden_in_impls);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @output

                impl {
                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait_name"])
                    }

                    associated_constant @fold {
                        consts: name @output
                    }

                    method @fold {
                        methods: name @output
                    }
                }
            }
        }
    }
}
"#;

    let mut variables: BTreeMap<&str, &str> = BTreeMap::default();
    variables.insert("trait_name", "Trait");

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        consts: Vec<String>,
        methods: Vec<String>,
    }

    let mut expected_results = vec![Output {
        name: "Example".into(),
        consts: vec!["N".into()],
        methods: vec!["method".into()],
    }];
    expected_results.sort_unstable();

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results,);
}

/// This test relies on rustdoc omitting the declaration of `Iterator::count`.
/// If rustdoc starts including it, use another external trait default
/// whose declaration rustdoc still omits.
#[test]
fn only_the_iterator_impl_inheriting_count_lists_it_as_unresolved() {
    get_test_data!(data, defaulted_trait_items_overridden_in_impls);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @output

                impl {
                    unresolved_provided_method_names @filter(op: "contains", value: ["$method"])

                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait"])
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! { "trait" => "Iterator", "method" => "count" };

    let results: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to query unresolved Iterator methods")
    .collect();

    assert_eq!(
        results,
        [btreemap! { "owner".into() => "UsesDefaultCount".into() }]
    );
}

#[test]
fn inherent_impl_has_no_unresolved_provided_methods() {
    get_test_data!(data, defaulted_trait_items_overridden_in_impls);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @filter(op: "=", value: ["$owner"])

                inherent_impl {
                    unresolved_provided_method_names @output
                }
            }
        }
    }
}
"#;
    let results: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "owner" => "UsesDefaultCount" },
    )
    .expect("failed to query inherent impl")
    .collect();

    assert_eq!(
        results,
        [btreemap! { "unresolved_provided_method_names".into() => FieldValue::List([].into()) }]
    );
}

#[test]
fn defaulted_trait_items_overridden_in_impls_when_looked_up_by_name() {
    get_test_data!(data, defaulted_trait_items_overridden_in_impls);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @output

                impl {
                    method {
                        method: name @filter(op: "=", value: ["$method"]) @output
                    }
                }
            }
        }
    }
}
"#;

    let mut variables: BTreeMap<&str, &str> = BTreeMap::default();
    variables.insert("method", "method");

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        method: String,
    }

    let mut expected_results = vec![
        // We *must* only get one result for `Example` here.
        //
        // If we get two, we've erroneously returned both
        // the trait's provided default impl for the method
        // and the `impl Trait for Example` override for the method.
        Output {
            name: "Example".into(),
            method: "method".into(),
        },
        // `SameNameExample` has a same-named associated type but no method override;
        // the provided method should still be discoverable.
        Output {
            name: "SameNameExample".into(),
            method: "method".into(),
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results,);
}

#[test]
fn unions() {
    get_test_data!(data, unions);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    // Part 1: make sure unions have correct visibility (similart to importable_paths
    // test case)

    let query = r#"
{
    Crate {
        item {
            ... on Union {
                name @output
                importable_path {
                    path @output
                    doc_hidden @output
                    deprecated @output
                    public_api @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        path: Vec<String>,
        doc_hidden: bool,
        deprecated: bool,
        public_api: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "PublicImportable".into(),
            path: vec!["unions".into(), "PublicImportable".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "ModuleHidden".into(),
            path: vec!["unions".into(), "hidden".into(), "ModuleHidden".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "DeprecatedModuleHidden".into(),
            path: vec![
                "unions".into(),
                "hidden".into(),
                "DeprecatedModuleHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleDeprecatedModuleHidden".into(),
            path: vec![
                "unions".into(),
                "hidden".into(),
                "deprecated".into(),
                "ModuleDeprecatedModuleHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "Hidden".into(),
            path: vec!["unions".into(), "submodule".into(), "Hidden".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "DeprecatedHidden".into(),
            path: vec![
                "unions".into(),
                "submodule".into(),
                "DeprecatedHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleDeprecated".into(),
            path: vec![
                "unions".into(),
                "deprecated".into(),
                "ModuleDeprecated".into(),
            ],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleDeprecatedHidden".into(),
            path: vec![
                "unions".into(),
                "deprecated".into(),
                "ModuleDeprecatedHidden".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleHidden".into(),
            path: vec!["unions".into(), "UsedVisible".into()],
            doc_hidden: false,
            deprecated: false,
            public_api: true,
        },
        Output {
            name: "Hidden".into(),
            path: vec!["unions".into(), "UsedHidden".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "ModuleDeprecated".into(),
            path: vec!["unions".into(), "UsedModuleDeprecated".into()],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "ModuleDeprecatedHidden".into(),
            path: vec!["unions".into(), "UsedModuleDeprecatedHidden".into()],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "PublicImportable".into(),
            path: vec![
                "unions".into(),
                "reexports".into(),
                "DeprecatedReexport".into(),
            ],
            doc_hidden: false,
            deprecated: true,
            public_api: true,
        },
        Output {
            name: "PublicImportable".into(),
            path: vec!["unions".into(), "reexports".into(), "HiddenReexport".into()],
            doc_hidden: true,
            deprecated: false,
            public_api: false,
        },
        Output {
            name: "ModuleDeprecated".into(),
            path: vec![
                "unions".into(),
                "reexports".into(),
                "HiddenDeprecatedReexport".into(),
            ],
            doc_hidden: true,
            deprecated: true,
            public_api: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);

    // Part 2: make sure union data is properly queryable

    let query = r#"
{
    Crate {
        item {
            ... on Module {
                name @filter(op: "=", value: ["$data"])

                item {
                    ... on Union {
                        union_name: name @output
                        field @fold {
                            visibility_limit @filter(op: "=", value: ["$public"])
                            name @output
                            raw_type {
                                type_name: name @output
                            }
                        }
                    }
                }
            }
        }
    }
}"#;

    let variables: BTreeMap<&str, &str> = btreemap! { "data" => "data" , "public" => "public"};

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct FieldInfo {
        union_name: String,
        name: Vec<String>,
        type_name: Vec<String>,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct::<FieldInfo>().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        FieldInfo {
            union_name: "NoFieldsPublic".into(),
            name: vec![],
            type_name: vec![],
        },
        FieldInfo {
            union_name: "SomeFieldsPublic".into(),
            name: vec!["y".into()],
            type_name: vec!["f32".into()],
        },
        FieldInfo {
            union_name: "AllFieldsPublic".into(),
            name: vec!["x".into(), "y".into()],
            type_name: vec!["usize".into(), "f32".into()],
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn function_has_body() {
    get_test_data!(data, function_has_body);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    // This query should only return functions defined at top level,
    // not ones inside traits or `impl` blocks. Those are supposed to be of type `Method` instead.
    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output
                has_body @output
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        has_body: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "top_level".into(),
            has_body: true,
        },
        Output {
            name: "extern_no_body".into(),
            has_body: false,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                owner: name @output

                method {
                    name @output
                    has_body @output
                }
            }
        }
    }
}
"#;
    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct OutputWithOwner {
        owner: String,
        name: String,
        has_body: bool,
    }
    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        OutputWithOwner {
            owner: "Bar".into(),
            name: "trait_no_body".into(),
            has_body: false,
        },
        OutputWithOwner {
            owner: "Bar".into(),
            name: "trait_with_body".into(),
            has_body: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);

    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                owner: name @output

                inherent_impl {
                    method {
                        name @output
                        has_body @output
                    }
                }
            }
        }
    }
}
"#;
    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![OutputWithOwner {
        owner: "Foo".into(),
        name: "inside_impl_block".into(),
        has_body: true,
    }];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn enum_discriminants() {
    get_test_data!(data, enum_discriminants);
    let adapter = RustdocAdapter::new(&data, None);

    let query = r#"
{
    Crate {
        item {
            ... on Enum {
                enum_name: name @output
                variant {
                    variant_name: name @output
                    discriminant @optional {
                        value @output
                        explicit @output
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, &str> = btreemap! {};

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        enum_name: String,
        variant_name: String,
        value: Option<String>,
        explicit: Option<bool>,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                enum_name: "A".into(),
                variant_name: "Five".into(),
                value: Some("100".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "A".into(),
                variant_name: "Four".into(),
                value: Some("99".into(),),
                explicit: Some(true),
            },
            Output {
                enum_name: "A".into(),
                variant_name: "One".into(),
                value: Some("1".into(),),
                explicit: Some(true),
            },
            Output {
                enum_name: "A".into(),
                variant_name: "Three".into(),
                value: Some("3".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "A".into(),
                variant_name: "Two".into(),
                value: Some("2".into(),),
                explicit: Some(true),
            },
            Output {
                enum_name: "A".into(),
                variant_name: "Zero".into(),
                value: Some("0".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "EmptyStructVariant".into(),
                variant_name: "Struct".into(),
                value: Some("1".into()),
                explicit: Some(false),
            },
            Output {
                enum_name: "EmptyStructVariant".into(),
                variant_name: "Unit".into(),
                value: Some("0".into()),
                explicit: Some(false),
            },
            Output {
                enum_name: "EmptyTupleVariant".into(),
                variant_name: "Tuple".into(),
                value: Some("1".into()),
                explicit: Some(false),
            },
            Output {
                enum_name: "EmptyTupleVariant".into(),
                variant_name: "Unit".into(),
                value: Some("0".into()),
                explicit: Some(false),
            },
            Output {
                enum_name: "Fieldful".into(),
                variant_name: "Struct".into(),
                value: Some("2".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "Fieldful".into(),
                variant_name: "StructExplicit".into(),
                value: Some("11".into()),
                explicit: Some(true),
            },
            Output {
                enum_name: "Fieldful".into(),
                variant_name: "Tuple".into(),
                value: Some("1".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "Fieldful".into(),
                variant_name: "TupleExplicit".into(),
                value: Some("10".into()),
                explicit: Some(true),
            },
            Output {
                enum_name: "Fieldful".into(),
                variant_name: "Unit".into(),
                value: Some("0".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "Fieldful".into(),
                variant_name: "Unit2".into(),
                value: Some("9".into(),),
                explicit: Some(true),
            },
            Output {
                enum_name: "FieldfulNoRepr".into(),
                variant_name: "Struct".into(),
                value: None,
                explicit: None,
            },
            Output {
                enum_name: "FieldfulNoRepr".into(),
                variant_name: "Tuple".into(),
                value: None,
                explicit: None,
            },
            Output {
                enum_name: "FieldfulNoRepr".into(),
                variant_name: "Unit".into(),
                value: None,
                explicit: None,
            },
            Output {
                enum_name: "FieldfulStructVariant".into(),
                variant_name: "Struct".into(),
                value: None,
                explicit: None,
            },
            Output {
                enum_name: "FieldfulStructVariant".into(),
                variant_name: "Unit".into(),
                value: None,
                explicit: None,
            },
            Output {
                enum_name: "FieldlessWithDiscrimants".into(),
                variant_name: "First".into(),
                value: Some("10".into(),),
                explicit: Some(true),
            },
            Output {
                enum_name: "FieldlessWithDiscrimants".into(),
                variant_name: "Second".into(),
                value: Some("20".into(),),
                explicit: Some(true),
            },
            Output {
                enum_name: "FieldlessWithDiscrimants".into(),
                variant_name: "Struct".into(),
                value: Some("21".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "FieldlessWithDiscrimants".into(),
                variant_name: "Tuple".into(),
                value: Some("11".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "FieldlessWithDiscrimants".into(),
                variant_name: "Unit".into(),
                value: Some("22".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "FieldlessWithExplicitDiscriminants".into(),
                variant_name: "First".into(),
                value: Some("10".into()),
                explicit: Some(true),
            },
            Output {
                enum_name: "FieldlessWithExplicitDiscriminants".into(),
                variant_name: "Second".into(),
                value: Some("20".into()),
                explicit: Some(true),
            },
            Output {
                enum_name: "FieldlessWithExplicitDiscriminants".into(),
                variant_name: "Struct".into(),
                value: Some("21".into()),
                explicit: Some(true),
            },
            Output {
                enum_name: "FieldlessWithExplicitDiscriminants".into(),
                variant_name: "Tuple".into(),
                value: Some("11".into()),
                explicit: Some(true),
            },
            Output {
                enum_name: "FieldlessWithExplicitDiscriminants".into(),
                variant_name: "Unit".into(),
                value: Some("22".into()),
                explicit: Some(false),
            },
            Output {
                enum_name: "Pathological".into(),
                variant_name: "Max".into(),
                value: Some("170141183460469231731687303715884105727".into(),),
                explicit: Some(true),
            },
            Output {
                enum_name: "Pathological".into(),
                variant_name: "Min".into(),
                value: Some("-170141183460469231731687303715884105728".into(),),
                explicit: Some(true),
            },
            Output {
                enum_name: "Pathological".into(),
                variant_name: "MinPlusOne".into(),
                value: Some("-170141183460469231731687303715884105727".into(),),
                explicit: Some(false),
            },
            Output {
                enum_name: "Pathological".into(),
                variant_name: "MinPlusTwo".into(),
                value: Some("-170141183460469231731687303715884105726".into(),),
                explicit: Some(false),
            },
        ],
        results
    );
}

#[test]
fn enum_discriminants_through_concrete_variant_types() {
    get_test_data!(data, enum_discriminants);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Enum {
                name @filter(op: "=", value: ["$enum_name"])
                variant {
                    ... on VariantKind {
                        name @output
                        discriminant {
                            value @output
                            explicit @output
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "enum_name" => "FieldlessWithExplicitDiscriminants",
    };
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        value: String,
        explicit: bool,
    }

    for (variant_kind, expected) in [
        (
            "PlainVariant",
            vec![
                ("First", "10", true),
                ("Second", "20", true),
                ("Unit", "22", false),
            ],
        ),
        ("TupleVariant", vec![("Tuple", "11", true)]),
        ("StructVariant", vec![("Struct", "21", true)]),
    ] {
        let query = query.replace("VariantKind", variant_kind);
        let mut results: Vec<Output> =
            trustfall::execute_query(&schema, adapter.clone(), &query, variables.clone())
                .expect("failed to run discriminant query through concrete variant type")
                .map(|row| row.try_into_struct().expect("shape mismatch"))
                .collect();
        results.sort_unstable();

        let expected_results: Vec<_> = expected
            .into_iter()
            .map(|(name, value, explicit)| Output {
                name: name.into(),
                value: value.into(),
                explicit,
            })
            .collect();
        similar_asserts::assert_eq!(expected_results, results);
    }
}

#[test]
fn direct_plain_variant_discriminants() {
    check_direct_variant_discriminants(
        "PlainVariant",
        &[
            ("Fieldful", "Unit", Some("0"), Some(false)),
            ("Fieldful", "Unit2", Some("9"), Some(true)),
            ("FieldfulNoRepr", "Unit", None, None),
        ],
    );
}

#[test]
fn direct_tuple_variant_discriminants() {
    check_direct_variant_discriminants(
        "TupleVariant",
        &[
            ("Fieldful", "Tuple", Some("1"), Some(false)),
            ("Fieldful", "TupleExplicit", Some("10"), Some(true)),
            ("FieldfulNoRepr", "Tuple", None, None),
        ],
    );
}

#[test]
fn direct_struct_variant_discriminants() {
    check_direct_variant_discriminants(
        "StructVariant",
        &[
            ("Fieldful", "Struct", Some("2"), Some(false)),
            ("Fieldful", "StructExplicit", Some("11"), Some(true)),
            ("FieldfulNoRepr", "Struct", None, None),
        ],
    );
}

#[test]
fn direct_empty_tuple_variant_discriminants() {
    check_direct_variant_discriminants(
        "Variant",
        &[
            ("EmptyTupleVariant", "Unit", Some("0"), Some(false)),
            ("EmptyTupleVariant", "Tuple", Some("1"), Some(false)),
        ],
    );
}

fn check_direct_variant_discriminants(
    variant_kind: &str,
    expected: &[(&str, &str, Option<&str>, Option<bool>)],
) {
    get_test_data!(data, enum_discriminants);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let query = r#"
{
    Crate {
        item {
            ... on VARIANT_KIND {
                discriminant @optional {
                    value @output
                    explicit @output
                }
                importable_path {
                    path @output @filter(op: "contains", value: ["$enum_name"])
                    PATH_FILTER
                }
            }
        }
    }
}
"#;

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        path: Vec<String>,
        value: Option<String>,
        explicit: Option<bool>,
    }

    let enum_names: std::collections::BTreeSet<_> =
        expected.iter().map(|(owner, ..)| *owner).collect();
    for enum_name in enum_names {
        let mut expected_results: Vec<_> = expected
            .iter()
            .filter(|(owner, _, _, _)| *owner == enum_name)
            .map(|(owner, name, value, explicit)| Output {
                path: vec!["enum_discriminants".into(), (*owner).into(), (*name).into()],
                value: value.map(str::to_owned),
                explicit: *explicit,
            })
            .collect();
        expected_results.sort_unstable();

        // A path membership test leaves item lookup unconstrained, whereas an exact
        // list of paths lets the adapter select variants from its importable path index.
        for path_filter in ["", r#"@filter(op: "one_of", value: ["$paths"])"#] {
            let query = query
                .replace("VARIANT_KIND", variant_kind)
                .replace("PATH_FILTER", path_filter);
            let mut variables: BTreeMap<&str, FieldValue> =
                BTreeMap::from([("enum_name", enum_name.into())]);
            if !path_filter.is_empty() {
                variables.insert(
                    "paths",
                    expected_results
                        .iter()
                        .map(|row| FieldValue::from(row.path.clone()))
                        .collect::<Vec<_>>()
                        .into(),
                );
            }

            let mut results: Vec<Output> =
                trustfall::execute_query(&schema, adapter.clone(), &query, variables)
                    .expect("failed to run direct variant discriminant query")
                    .map(|row| row.try_into_struct().expect("shape mismatch"))
                    .collect();
            results.sort_unstable();

            similar_asserts::assert_eq!(expected_results, results);
        }
    }
}

#[test]
fn direct_variants_with_multiple_importable_paths() {
    get_test_data!(data, enum_variant_imports);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let query = r#"
{
    Crate {
        item {
            ... on Variant {
                name @output
                position @output
                discriminant @optional {
                    value @output
                    explicit @output
                }
                field @fold {
                    field_names: name @output
                    field_positions: position @output
                }
                importable_path {
                    path @output @filter(op: "one_of", value: ["$paths"])
                }
            }
        }
    }
}
"#;

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        position: u64,
        value: Option<String>,
        explicit: Option<bool>,
        field_names: Vec<String>,
        field_positions: Vec<u64>,
        path: Vec<String>,
    }

    let mut expected_results = vec![
        Output {
            name: "Plain".into(),
            position: 1,
            value: Some("0".into()),
            explicit: Some(false),
            field_names: vec![],
            field_positions: vec![],
            path: vec!["enum_variant_imports".into(), "Base".into(), "Plain".into()],
        },
        Output {
            name: "Plain".into(),
            position: 1,
            value: Some("0".into()),
            explicit: Some(false),
            field_names: vec![],
            field_positions: vec![],
            path: vec!["enum_variant_imports".into(), "RenamedPlain".into()],
        },
        Output {
            name: "Deprecated".into(),
            position: 2,
            value: Some("1".into()),
            explicit: Some(false),
            field_names: vec![],
            field_positions: vec![],
            path: vec![
                "enum_variant_imports".into(),
                "Base".into(),
                "Deprecated".into(),
            ],
        },
        Output {
            name: "Deprecated".into(),
            position: 2,
            value: Some("1".into()),
            explicit: Some(false),
            field_names: vec![],
            field_positions: vec![],
            path: vec!["enum_variant_imports".into(), "Deprecated".into()],
        },
        Output {
            name: "SameTuple".into(),
            position: 2,
            value: None,
            explicit: None,
            field_names: vec!["0".into()],
            field_positions: vec![1],
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "Source".into(),
                "SameTuple".into(),
            ],
        },
        Output {
            name: "SameTuple".into(),
            position: 2,
            value: None,
            explicit: None,
            field_names: vec!["0".into()],
            field_positions: vec![1],
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "SameTuple".into(),
            ],
        },
        Output {
            name: "SameStruct".into(),
            position: 3,
            value: None,
            explicit: None,
            field_names: vec!["amount".into()],
            field_positions: vec![1],
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "Source".into(),
                "SameStruct".into(),
            ],
        },
        Output {
            name: "SameStruct".into(),
            position: 3,
            value: None,
            explicit: None,
            field_names: vec!["amount".into()],
            field_positions: vec![1],
            path: vec![
                "enum_variant_imports".into(),
                "glob_same_item".into(),
                "SameStruct".into(),
            ],
        },
    ];
    expected_results.sort_unstable();

    let variables = btreemap! {
        "paths" => expected_results
            .iter()
            .map(|row| FieldValue::from(row.path.clone()))
            .collect::<Vec<_>>(),
    };
    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to query variants with multiple importable paths")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // Each variant has two matching paths, but must be emitted by `Crate.item` only once.
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn declarative_macros() {
    get_test_data!(data, declarative_macros);
    let adapter = RustdocAdapter::new(&data, None);

    let query = r#"
{
    Crate {
        item {
            ... on Macro {
                name @output
                public_api_eligible @output
                visibility_limit @output

                attribute @optional {
                    raw_attribute @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        public_api_eligible: bool,
        visibility_limit: String,
        raw_attribute: Option<String>,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "top_level".into(),
            public_api_eligible: true,
            visibility_limit: "public".into(),
            raw_attribute: Some("#[macro_export]".into()),
        },
        Output {
            name: "nested_private".into(),
            public_api_eligible: true,
            visibility_limit: "public".into(),
            raw_attribute: Some("#[macro_export]".into()),
        },
        Output {
            name: "nested_public".into(),
            public_api_eligible: true,
            visibility_limit: "public".into(),
            raw_attribute: Some("#[macro_export]".into()),
        },
        Output {
            name: "not_exported".into(),
            public_api_eligible: false,
            visibility_limit: "crate".into(),
            raw_attribute: None,
        },
        Output {
            name: "hidden_parent".into(),
            public_api_eligible: true,
            visibility_limit: "public".into(),
            raw_attribute: Some("#[macro_export]".into()),
        },
        Output {
            name: "hidden".into(),
            public_api_eligible: false,
            visibility_limit: "public".into(),
            raw_attribute: Some("#[doc(hidden)]".into()),
        },
        Output {
            name: "hidden".into(),
            public_api_eligible: false,
            visibility_limit: "public".into(),
            raw_attribute: Some("#[macro_export]".into()),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn proc_macros() {
    get_test_data!(data, proc_macros);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on ProcMacro {
                kind: __typename @output
                name @output
                public_api_eligible @output
                visibility_limit @output

                importable_path {
                    path @output
                    public_api @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        kind: String,
        name: String,
        public_api_eligible: bool,
        visibility_limit: String,
        path: Vec<String>,
        public_api: bool,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            kind: "FunctionLikeProcMacro".into(),
            name: "make_answer".into(),
            public_api_eligible: true,
            visibility_limit: "public".into(),
            path: vec!["proc_macros".into(), "make_answer".into()],
            public_api: true,
        },
        Output {
            kind: "AttributeProcMacro".into(),
            name: "return_as_is".into(),
            public_api_eligible: true,
            visibility_limit: "public".into(),
            path: vec!["proc_macros".into(), "return_as_is".into()],
            public_api: true,
        },
        Output {
            kind: "DeriveProcMacro".into(),
            name: "AnswerFn".into(),
            public_api_eligible: true,
            visibility_limit: "public".into(),
            path: vec!["proc_macros".into(), "AnswerFn".into()],
            public_api: true,
        },
        Output {
            kind: "DeriveProcMacro".into(),
            name: "HelperAttr".into(),
            public_api_eligible: true,
            visibility_limit: "public".into(),
            path: vec!["proc_macros".into(), "HelperAttr".into()],
            public_api: true,
        },
        Output {
            kind: "FunctionLikeProcMacro".into(),
            name: "hidden".into(),
            public_api_eligible: false,
            visibility_limit: "public".into(),
            path: vec!["proc_macros".into(), "hidden".into()],
            public_api: false,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);

    // Ensure that derive macro helper attributes can be queried correctly.
    let query = r#"
{
    Crate {
        item {
            ... on DeriveProcMacro {
                name @output

                helper_attribute {
                    attr: name @output
                }
            }
        }
    }
}
"#;

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct DeriveOutput {
        name: String,
        attr: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        DeriveOutput {
            name: "HelperAttr".into(),
            attr: "helper".into(),
        },
        DeriveOutput {
            name: "HelperAttr".into(),
            attr: "second".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// The only item with generic parameters in this fixture is `impl<T> Zed for T`.
#[test]
fn generic_item_includes_impls() {
    get_test_data!(data, impl_trait_in_fn_trait_return);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on GenericItem {
                kind: __typename @output
                item_name: name @output
                generic_parameter {
                    name @output
                }
            }
        }
    }
}
"#;
    let rows: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        BTreeMap::<&str, &str>::new(),
    )
    .expect("failed to query generic parameters")
    .collect();

    assert_eq!(
        rows,
        [btreemap! {
            "kind".into() => "Impl".into(),
            "item_name".into() => FieldValue::Null,
            "name".into() => "T".into(),
        }]
    );
}

#[test]
fn generic_parameters() {
    get_test_data!(data, generic_parameters);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let top_level_query = r#"
{
    Crate {
        item {
            ... on GenericItem {
                # Only `Impl` is unnamed. A missing name on any other kind should fail this test.
                __typename @filter(op: "!=", value: ["$impl_kind"])
                name @output

                generic_parameter {
                    generic_kind: __typename @output
                    generic_name: name @output
                }
            }
        }
    }
}
"#;
    let impl_owner_methods_query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                impl {
                    method {
                        name @output

                        generic_parameter {
                            generic_kind: __typename @output
                            generic_name: name @output
                        }
                    }
                }
            }
        }
    }
}
"#;
    let trait_methods_query = r#"
{
    Crate {
        item {
            ... on Trait {
                method {
                    name @output

                    generic_parameter {
                        generic_kind: __typename @output
                        generic_name: name @output
                    }
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, i64> = BTreeMap::default();
    let top_level_variables = btreemap! { "impl_kind" => "Impl" };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        generic_kind: String,
        generic_name: String,
    }

    let mut results: Vec<_> = trustfall::execute_query(
        &schema,
        adapter.clone(),
        top_level_query,
        top_level_variables,
    )
    .expect("failed to run top level query")
    .chain(
        trustfall::execute_query(
            &schema,
            adapter.clone(),
            impl_owner_methods_query,
            variables.clone(),
        )
        .expect("failed to run impl owners query"),
    )
    .chain(
        trustfall::execute_query(
            &schema,
            adapter.clone(),
            trait_methods_query,
            variables.clone(),
        )
        .expect("failed to run trait methods query"),
    )
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "GenericStruct".into(),
            generic_kind: "GenericLifetimeParameter".into(),
            generic_name: "'a".into(),
        },
        Output {
            name: "GenericStruct".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "GenericStruct".into(),
            generic_kind: "GenericConstParameter".into(),
            generic_name: "N".into(),
        },
        Output {
            name: "GenericEnum".into(),
            generic_kind: "GenericLifetimeParameter".into(),
            generic_name: "'a".into(),
        },
        Output {
            name: "GenericEnum".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "GenericEnum".into(),
            generic_kind: "GenericConstParameter".into(),
            generic_name: "N".into(),
        },
        Output {
            name: "GenericUnion".into(),
            generic_kind: "GenericLifetimeParameter".into(),
            generic_name: "'a".into(),
        },
        Output {
            name: "GenericUnion".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "GenericUnion".into(),
            generic_kind: "GenericConstParameter".into(),
            generic_name: "N".into(),
        },
        Output {
            name: "GenericTrait".into(),
            generic_kind: "GenericLifetimeParameter".into(),
            generic_name: "'a".into(),
        },
        Output {
            name: "GenericTrait".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "GenericTrait".into(),
            generic_kind: "GenericConstParameter".into(),
            generic_name: "N".into(),
        },
        Output {
            name: "method".into(),
            generic_kind: "GenericLifetimeParameter".into(),
            generic_name: "'b".into(),
        },
        Output {
            name: "method".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "U".into(),
        },
        Output {
            name: "method".into(),
            generic_kind: "GenericConstParameter".into(),
            generic_name: "M".into(),
        },
        Output {
            name: "impl_method".into(),
            generic_kind: "GenericLifetimeParameter".into(),
            generic_name: "'b".into(),
        },
        Output {
            name: "impl_method".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "U".into(),
        },
        Output {
            name: "impl_method".into(),
            generic_kind: "GenericConstParameter".into(),
            generic_name: "M".into(),
        },
        Output {
            name: "generic_fn".into(),
            generic_kind: "GenericLifetimeParameter".into(),
            generic_name: "'a".into(),
        },
        Output {
            name: "generic_fn".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "generic_fn".into(),
            generic_kind: "GenericConstParameter".into(),
            generic_name: "N".into(),
        },
        Output {
            name: "impl_trait".into(),
            generic_kind: "GenericLifetimeParameter".into(),
            generic_name: "'a".into(),
        },
        Output {
            name: "impl_trait".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "impl_trait".into(),
            generic_kind: "GenericConstParameter".into(),
            generic_name: "N".into(),
        },
        Output {
            name: "impl_trait".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "impl GenericTrait<'a, T, N>".into(),
        },
        Output {
            name: "non_included_bound".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "explicit_where_bound".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "combined_explicit_where_bound".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "complex_explicit_where_bound".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "combined_bounds".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "full_path_trait_bound".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "renamed_trait_bound".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "DefaultGenerics".into(),
            generic_kind: "GenericTypeParameter".into(),
            generic_name: "T".into(),
        },
        Output {
            name: "DefaultGenerics".into(),
            generic_kind: "GenericConstParameter".into(),
            generic_name: "N".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn generic_type_parameters() {
    get_test_data!(data, generic_parameters);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let top_level_query = r#"
{
    Crate {
        item {
            ... on GenericItem {
                # Only `Impl` is unnamed. A missing name on any other kind should fail this test.
                __typename @filter(op: "!=", value: ["$impl_kind"])
                name @output

                generic_parameter {
                    ... on GenericTypeParameter {
                        generic_name: name @output
                        synthetic @output
                        has_default @output

                        type_bound @fold {
                            bound: name @output
                        }
                    }
                }
            }
        }
    }
}
"#;
    let impl_owner_methods_query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                impl {
                    method {
                        name @output

                        generic_parameter {
                            ... on GenericTypeParameter {
                                generic_name: name @output
                                synthetic @output
                                has_default @output

                                type_bound @fold {
                                    bound: name @output
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let trait_methods_query = r#"
{
    Crate {
        item {
            ... on Trait {
                method {
                    name @output

                    generic_parameter {
                        ... on GenericTypeParameter {
                            generic_name: name @output
                            synthetic @output
                            has_default @output

                            type_bound @fold {
                                bound: name @output
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, i64> = BTreeMap::default();
    let top_level_variables = btreemap! { "impl_kind" => "Impl" };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        generic_name: String,
        synthetic: bool,
        has_default: bool,
        bound: Vec<String>,
    }

    let mut results: Vec<Output> = trustfall::execute_query(
        &schema,
        adapter.clone(),
        top_level_query,
        top_level_variables,
    )
    .expect("failed to run top level query")
    .chain(
        trustfall::execute_query(
            &schema,
            adapter.clone(),
            impl_owner_methods_query,
            variables.clone(),
        )
        .expect("failed to run impl owners query"),
    )
    .chain(
        trustfall::execute_query(
            &schema,
            adapter.clone(),
            trait_methods_query,
            variables.clone(),
        )
        .expect("failed to run trait methods query"),
    )
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();

    // Ensure that the results are in sorted order, and also that the aggregated bounds are sorted.
    results.sort_unstable();
    results.iter_mut().for_each(|row| row.bound.sort_unstable());

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "GenericStruct".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: ["Clone", "PartialOrd"]
                .into_iter()
                .map(ToString::to_string)
                .collect(),
        },
        Output {
            name: "GenericEnum".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: ["Clone", "PartialOrd"]
                .into_iter()
                .map(ToString::to_string)
                .collect(),
        },
        Output {
            name: "GenericUnion".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: ["Clone", "PartialOrd"]
                .into_iter()
                .map(ToString::to_string)
                .collect(),
        },
        Output {
            name: "GenericTrait".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: ["Clone", "PartialOrd"]
                .into_iter()
                .map(ToString::to_string)
                .collect(),
        },
        Output {
            name: "method".into(),
            generic_name: "U".into(),
            synthetic: false,
            has_default: false,
            bound: ["Hash"].into_iter().map(ToString::to_string).collect(),
        },
        Output {
            name: "impl_method".into(),
            generic_name: "U".into(),
            synthetic: false,
            has_default: false,
            bound: ["Hash"].into_iter().map(ToString::to_string).collect(),
        },
        Output {
            name: "generic_fn".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: ["Clone", "PartialOrd"]
                .into_iter()
                .map(ToString::to_string)
                .collect(),
        },
        Output {
            name: "impl_trait".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: ["Clone", "PartialOrd"]
                .into_iter()
                .map(ToString::to_string)
                .collect(),
        },
        Output {
            name: "impl_trait".into(),
            generic_name: "impl GenericTrait<'a, T, N>".into(),
            synthetic: true,
            has_default: false,
            bound: ["GenericTrait"]
                .into_iter()
                .map(ToString::to_string)
                .collect(),
        },
        Output {
            name: "non_included_bound".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: ["Unpin"].into_iter().map(ToString::to_string).collect(),
        },
        Output {
            name: "explicit_where_bound".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: { ["Iterator"].into_iter().map(ToString::to_string).collect() },
        },
        Output {
            name: "combined_explicit_where_bound".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: {
                ["Clone", "Iterator"]
                    .into_iter()
                    .map(ToString::to_string)
                    .collect()
            },
        },
        Output {
            name: "complex_explicit_where_bound".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: { ["Iterator"].into_iter().map(ToString::to_string).collect() },
        },
        Output {
            name: "combined_bounds".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: {
                ["Clone", "Iterator"]
                    .into_iter()
                    .map(ToString::to_string)
                    .collect()
            },
        },
        Output {
            name: "full_path_trait_bound".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: { ["Debug"].into_iter().map(ToString::to_string).collect() },
        },
        Output {
            name: "renamed_trait_bound".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: false,
            bound: { ["Write"].into_iter().map(ToString::to_string).collect() },
        },
        Output {
            name: "DefaultGenerics".into(),
            generic_name: "T".into(),
            synthetic: false,
            has_default: true,
            bound: ["Copy"].into_iter().map(ToString::to_string).collect(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn generic_const_parameters() {
    get_test_data!(data, generic_parameters);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let top_level_query = r#"
{
    Crate {
        item {
            ... on GenericItem {
                # Only `Impl` is unnamed. A missing name on any other kind should fail this test.
                __typename @filter(op: "!=", value: ["$impl_kind"])
                name @output

                generic_parameter {
                    ... on GenericConstParameter {
                        generic_name: name @output
                        has_default @output
                    }
                }
            }
        }
    }
}
"#;
    let impl_owner_methods_query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                impl {
                    method {
                        name @output

                        generic_parameter {
                            ... on GenericConstParameter {
                                generic_name: name @output
                                has_default @output
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let trait_methods_query = r#"
{
    Crate {
        item {
            ... on Trait {
                method {
                    name @output

                    generic_parameter {
                        ... on GenericConstParameter {
                            generic_name: name @output
                            has_default @output
                        }
                    }
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, i64> = BTreeMap::default();
    let top_level_variables = btreemap! { "impl_kind" => "Impl" };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        generic_name: String,
        has_default: bool,
    }

    let mut results: Vec<_> = trustfall::execute_query(
        &schema,
        adapter.clone(),
        top_level_query,
        top_level_variables,
    )
    .expect("failed to run top level query")
    .chain(
        trustfall::execute_query(
            &schema,
            adapter.clone(),
            impl_owner_methods_query,
            variables.clone(),
        )
        .expect("failed to run impl owners query"),
    )
    .chain(
        trustfall::execute_query(
            &schema,
            adapter.clone(),
            trait_methods_query,
            variables.clone(),
        )
        .expect("failed to run trait methods query"),
    )
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "GenericStruct".into(),
            generic_name: "N".into(),
            has_default: false,
        },
        Output {
            name: "GenericEnum".into(),
            generic_name: "N".into(),
            has_default: false,
        },
        Output {
            name: "GenericUnion".into(),
            generic_name: "N".into(),
            has_default: false,
        },
        Output {
            name: "GenericTrait".into(),
            generic_name: "N".into(),
            has_default: false,
        },
        Output {
            name: "method".into(),
            generic_name: "M".into(),
            has_default: false,
        },
        Output {
            name: "impl_method".into(),
            generic_name: "M".into(),
            has_default: false,
        },
        Output {
            name: "generic_fn".into(),
            generic_name: "N".into(),
            has_default: false,
        },
        Output {
            name: "impl_trait".into(),
            generic_name: "N".into(),
            has_default: false,
        },
        Output {
            name: "DefaultGenerics".into(),
            generic_name: "N".into(),
            has_default: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn implemented_trait_instantiated_name() {
    get_test_data!(data, rust_type_name);
    let adapter = RustdocAdapter::new(&data, None);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @filter(op: "=", value: ["$struct"])

                impl {
                    implemented_trait {
                        bare_name @output @filter(op: "one_of", value: ["$traits"])
                        instantiated_name @output
                    }
                }
            }
        }
    }
}
"#;

    let mut variables: BTreeMap<&str, FieldValue> = BTreeMap::default();
    variables.insert("struct", "A".into());
    variables.insert(
        "traits",
        vec![
            "MyTrait",
            "MyTrait2",
            "Any",
            "Borrow",
            "BorrowMut",
            "From",
            "Into",
            "RefUnwindSafe",
            "Send",
            "Sync",
            "TryFrom",
            "TryInto",
            "Unpin",
            "UnwindSafe",
        ]
        .into(),
    );

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        bare_name: String,
        instantiated_name: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            bare_name: "Any".into(),
            instantiated_name: "Any".into(),
        },
        Output {
            bare_name: "Borrow".into(),
            instantiated_name: "Borrow<T>".into(),
        },
        Output {
            bare_name: "BorrowMut".into(),
            instantiated_name: "BorrowMut<T>".into(),
        },
        Output {
            bare_name: "From".into(),
            instantiated_name: "From<T>".into(),
        },
        Output {
            bare_name: "Into".into(),
            instantiated_name: "Into<U>".into(),
        },
        Output {
            bare_name: "MyTrait".into(),
            instantiated_name: "MyTrait".into(),
        },
        Output {
            bare_name: "MyTrait2".into(),
            instantiated_name: "MyTrait2<'a, N, i64>".into(),
        },
        Output {
            bare_name: "RefUnwindSafe".into(),
            instantiated_name: "RefUnwindSafe".into(),
        },
        Output {
            bare_name: "Send".into(),
            instantiated_name: "Send".into(),
        },
        Output {
            bare_name: "Sync".into(),
            instantiated_name: "Sync".into(),
        },
        Output {
            bare_name: "TryFrom".into(),
            instantiated_name: "TryFrom<U>".into(),
        },
        Output {
            bare_name: "TryInto".into(),
            instantiated_name: "TryInto<U>".into(),
        },
        Output {
            bare_name: "Unpin".into(),
            instantiated_name: "Unpin".into(),
        },
        Output {
            bare_name: "UnwindSafe".into(),
            instantiated_name: "UnwindSafe".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn parenthesized_type_bounds_on_type_and_impl() {
    get_test_data!(data, rust_type_name);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @filter(op: "=", value: ["$struct"]) @output

                generic_parameter {
                    ... on GenericTypeParameter {
                        generic: name @output
                        bound_: type_bound {
                            instantiated_name @output
                        }
                    }
                }
            }
        }
    }
}
"#;

    let mut variables: BTreeMap<&str, &str> = BTreeMap::default();
    variables.insert("struct", "ParenthesizedGenericType");

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        generic: String,
        bound_instantiated_name: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![Output {
        name: "ParenthesizedGenericType".into(),
        generic: "T".into(),
        bound_instantiated_name: "for<'a> Fn(&'a i64) -> &'a i64".into(),
    }];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @filter(op: "=", value: ["$struct"]) @output

                generic_parameter {
                    ... on GenericTypeParameter {
                        generic: name @output
                    }
                }

                impl_: inherent_impl {
                    generic_parameter {
                        ... on GenericTypeParameter {
                            generic: name @output
                            bound_: type_bound {
                                instantiated_name @output
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;

    let mut variables: BTreeMap<&str, &str> = BTreeMap::default();
    variables.insert("struct", "ParenthesizedGenericImpl");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct LatterOutput {
        name: String,
        generic: String,
        impl_generic: String,
        impl_bound_instantiated_name: String,
    }

    let mut results: Vec<LatterOutput> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![LatterOutput {
        name: "ParenthesizedGenericImpl".into(),
        generic: "T".into(),
        impl_generic: "T".into(),
        impl_bound_instantiated_name: "for<'a> Fn(&'a i64) -> &'a i64".into(),
    }];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Check coverage per inherent impl, using method names to distinguish impls on the same owner.
#[test]
fn inherent_impl_applies_to_all_owner_instantiations() {
    get_test_data!(data, impl_owner_instantiations);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                inherent_impl {
                    applies_to_all_owner_instantiations @output
                    method {
                        method: name @output
                    }
                }
            }
        }
    }
}
"#;
    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        method: String,
        applies_to_all_owner_instantiations: Option<bool>,
    }

    let variables = BTreeMap::<&str, &str>::new();
    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to run query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    let mut expected = vec![
        Output {
            method: "plain_where_copy".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "owner_already_requires_copy".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "copy_implied_by_marker".into(),
            // The owner requires `CopyMarker`, which has `Copy` as a supertrait.
            // The analysis leaves coverage unknown because it does not infer supertraits.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "conditional_blanket_reader".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "byte_reader".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "vector_reader".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "unit_reader".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "reference_reader".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "explicitly_sized".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "copy_reader".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "locally_sized_reader".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "locally_copy_reader".into(),
            // `&'static mut u8` implements `local::Copy` despite lacking the standard `Copy` trait.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "local_sized_and_standard_copy_reader".into(),
            // The `Copy` bound excludes an argument even without a proof about `local::Sized`.
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "blanket_byte_reader".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "default_marker_reader".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "external_blanket_reader".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "only_byte".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "only_byte_inline".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "any_associated_value".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "requires_byte_value".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "swapped_parameters".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "repeated_parameter".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "fixed_second_parameter".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "default_second_parameter".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "wrapped_first_parameter".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "copy_second_parameter".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "compare_second_with_itself".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "order_second_with_itself".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        // For a `struct NoComparison;` with neither comparison trait impl,
        // `Pair<NoComparison, NoComparison>` is legal and has neither method.
        Output {
            method: "compare_second_with_first".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "order_second_with_first".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "compare_copy_first_with_second".into(),
            // The owner's `Copy` bound prevents substituting an arbitrary type on the left.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "order_second_with_copy_first".into(),
            // Here the owner's `Copy` bound restricts the right-hand side instead.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "matching_relation".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "copy_related_argument".into(),
            // `Related<u8, &'static mut u8>` violates the owner's `A: RelatedTo<B>`
            // bound, so this substitution cannot prove that the impl excludes a legal
            // instantiation. The owner bound does not imply `B: Copy` either, so the
            // analysis leaves the result unknown.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "additional_reverse_relation".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "also_requires_relation_to_self".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "independent_widths".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "aliased_const_parameter_type".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "equal_widths".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "independent_lifetimes".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "equal_lifetimes".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "static_lifetime".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "reflexive_unmapped_lifetime_bound".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "static_outlives_unmapped_lifetime".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "requires_outlives_through_middle".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "every_reborrow".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "matching_outlives_and_trait_arguments".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "also_requires_reverse_lifetime".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "mixed_parameters".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "fixed_buffer_argument".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "two_elements".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "matching_buffer_arguments".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "tag_matches_first".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "tag_matches_last".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "default_buffer_length".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            method: "also_for_str".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "sized_only".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "sized_blanket".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "unsized_blanket".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "requires_sized".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            method: "narrowed_meta_sized".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "narrowed_pointee_sized".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "relaxed_pointee_sized".into(),
            applies_to_all_owner_instantiations: None,
        },
        Output {
            method: "different_const_bounds".into(),
            applies_to_all_owner_instantiations: None,
        },
    ];
    expected.extend(
        [
            "clone_reader",
            "drop_reader",
            "unwind_safe_reader",
            "debug_reader",
            "hash_reader",
            "eq_reader",
            "ord_reader",
            "partial_eq_reader",
            "partial_ord_reader",
            "send_reader",
            "sync_reader",
            "unpin_reader",
            "ref_unwind_safe_reader",
            "display_reader",
            "from_str_reader",
            "error_reader",
            "iterator_reader",
            "into_iterator_reader",
            "double_ended_iterator_reader",
            "exact_size_iterator_reader",
            "fused_iterator_reader",
            "deref_reader",
            "deref_mut_reader",
            "future_reader",
        ]
        .map(|method| Output {
            method: method.into(),
            applies_to_all_owner_instantiations: Some(false),
        }),
    );
    expected.sort_unstable();
    similar_asserts::assert_eq!(expected, results);
}

/// Checks owner coverage for declared positive trait impls, including derived impls.
#[test]
fn owner_coverage_for_positive_trait_impls() {
    get_test_data!(data, impl_owner_instantiations);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                owner: name @output
                impl {
                    negative @filter(op: "=", value: ["$false"])
                    synthetic @filter(op: "=", value: ["$false"])
                    applies_to_all_owner_instantiations @output

                    implemented_trait {
                        trait_name: bare_name @filter(op: "one_of", value: ["$traits"]) @output
                        trait_id @output
                    }
                }
            }
        }
    }
}
"#;
    #[derive(Debug, PartialEq, Eq, PartialOrd, Ord, serde::Deserialize)]
    struct Output {
        owner: String,
        trait_name: String,
        applies_to_all_owner_instantiations: Option<bool>,
    }

    #[derive(serde::Deserialize)]
    struct QueryRow {
        #[serde(flatten)]
        coverage: Output,
        trait_id: String,
    }

    let variables: BTreeMap<&str, FieldValue> = btreemap! {
        "false" => false.into(),
        "traits" => vec!["Clone", "Decode", "DecodeWithDefault", "Default", "Deref", "LowerExp", "PartialEq", "Transferable"].into(),
    };
    let rows: Vec<QueryRow> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to run query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();

    // Use the impl's trait ID to verify that rustdoc records the path to `core::fmt::LowerExp`
    // but omits its declaration. If rustdoc starts including the declaration, `Some(true)`
    // is correct because this impl applies to every `View`. To keep testing the `None` case,
    // choose another trait with an omitted declaration and no built-in adapter metadata.
    // Use the same trait for `Slot<u8>` to keep testing `Some(false)` without the declaration.
    let lower_exp = rows
        .iter()
        .find(|row| row.coverage.owner == "View" && row.coverage.trait_name == "LowerExp")
        .expect("expected View to implement LowerExp");
    let id = rustdoc_types::Id(
        lower_exp
            .trait_id
            .parse()
            .expect("expected a numeric rustdoc ID"),
    );
    let rustdoc = data.own_crate.inner;
    let summary = rustdoc
        .paths
        .get(&id)
        .expect("expected a path for View's LowerExp impl");
    assert_eq!(summary.path, ["core", "fmt", "LowerExp"]);
    assert!(
        !rustdoc.index.contains_key(&id),
        "expected rustdoc to omit the declaration of core::fmt::LowerExp",
    );

    let mut results: Vec<Output> = rows.into_iter().map(|row| row.coverage).collect();
    results.sort_unstable();

    let mut expected = vec![
        Output {
            owner: "Plain".into(),
            trait_name: "Clone".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Plain".into(),
            trait_name: "PartialEq".into(),
            // Rustdoc omits the trait declaration, but `Plain` has only one instantiation.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Plain".into(),
            trait_name: "Decode".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Plain".into(),
            trait_name: "DecodeWithDefault".into(),
            // The trait has a defaulted parameter, but `Plain` has only one instantiation.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "CopyReader".into(),
            trait_name: "Transferable".into(),
            // `CopyReader` and its impl require the same `Copy` bound, so coverage is `true`.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            trait_name: "Decode".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            trait_name: "DecodeWithDefault".into(),
            // The default `&'static Reader<T>` excludes readers that borrow local data.
            // The analysis leaves coverage unknown because it does not expand this default.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "Pair".into(),
            trait_name: "Decode".into(),
            // The `impl` edge reaches this `Decode` impl from `Pair`.
            // Using `Pair` as the owner would count the impl for `&Pair<A, B>`
            // as an impl for `Pair<A, B>` itself. The reference self type
            // has no declaration of its own to check, so coverage is `None`.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "Widths".into(),
            trait_name: "Decode".into(),
            // `Widths<N, N>` excludes unequal widths, so coverage is `false`.
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            owner: "View".into(),
            trait_name: "Clone".into(),
            // Rustdoc omits the `Clone` declaration. The built-in trait metadata establishes
            // that it has no generic parameters. The derived impl adds no bounds on either
            // of `View`'s lifetimes.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "View".into(),
            trait_name: "PartialEq".into(),
            // The trait path contains no arguments, but `PartialEq` has a defaulted `Rhs`.
            // The analysis does not evaluate that argument to establish coverage for `View`.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "View".into(),
            trait_name: "Default".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "View".into(),
            trait_name: "LowerExp".into(),
            // Rustdoc records the path to `core::fmt::LowerExp` but omits its declaration.
            // The adapter has no built-in metadata for this trait, so coverage remains unknown.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "Slot".into(),
            trait_name: "Default".into(),
            // `Slot<&u8>` is legal, but the derived impl's `T: Default` bound excludes it.
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            owner: "Slot".into(),
            trait_name: "Deref".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        // Both trait impls target `Slot<u8>`, which excludes the legal instantiation
        // `Slot<u16>` without resolving the default or the missing declaration.
        Output {
            owner: "Slot".into(),
            trait_name: "DecodeWithDefault".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            owner: "Slot".into(),
            trait_name: "LowerExp".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            owner: "MaybeSized".into(),
            trait_name: "Decode".into(),
            // `MaybeSized<&'static mut u8>` is legal, but its argument fails the
            // `Decode` impl's `T: Copy` bound.
            applies_to_all_owner_instantiations: Some(false),
        },
    ];
    expected.sort_unstable();
    similar_asserts::assert_eq!(expected, results);
}

/// Checks which generic trait arguments let the adapter establish whether an impl
/// applies to every legal instantiation of its owner.
#[test]
fn owner_coverage_with_generic_trait_arguments() {
    get_test_data!(data, impl_owner_instantiations);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                owner: name @output
                impl {
                    applies_to_all_owner_instantiations @output
                    implemented_trait {
                        trait_name: bare_name @filter(op: "one_of", value: ["$traits"]) @output
                    }
                }
            }
        }
    }
}
"#;
    #[derive(Debug, PartialEq, Eq, PartialOrd, Ord, serde::Deserialize)]
    struct Output {
        owner: String,
        trait_name: String,
        applies_to_all_owner_instantiations: Option<bool>,
    }
    let variables: BTreeMap<&str, FieldValue> = btreemap! {
        "traits" => vec!["BorrowFrom", "CompareWith", "DecodeFrom", "TextFormat"].into(),
    };
    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to run query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    let mut expected = vec![
        Output {
            owner: "Reader".into(),
            trait_name: "DecodeFrom".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "CopyReader".into(),
            trait_name: "DecodeFrom".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "MaybeSized".into(),
            trait_name: "DecodeFrom".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            owner: "Slot".into(),
            trait_name: "DecodeFrom".into(),
            // The analysis does not expand the omitted second argument `&'static T`
            // to see that it requires `T: 'static`.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "Reader".into(),
            trait_name: "CompareWith".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Slot".into(),
            trait_name: "CompareWith".into(),
            // The trait argument `Slot<&'static T>` and the self type `Slot<T>` have different arguments,
            // so the analysis stops before checking the `T: 'static` requirement.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "CopyReader".into(),
            trait_name: "CompareWith".into(),
            // The trait argument `LocalKey<T>` and the self type `CopyReader<T>`
            // name different declarations, so the analysis stops before checking
            // `LocalKey`'s `T: 'static` bound.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "MaybeSized".into(),
            trait_name: "CompareWith".into(),
            // With a type parameter as the referent of `&'static T`, the analysis leaves
            // the reference's `T: 'static` requirement unevaluated.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "Pair".into(),
            trait_name: "CompareWith".into(),
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            owner: "Reader".into(),
            trait_name: "BorrowFrom".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "View".into(),
            trait_name: "BorrowFrom".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Slot".into(),
            trait_name: "BorrowFrom".into(),
            // `str` outlives `'a` even though `'a` appears only in the trait argument.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "MaybeSized".into(),
            trait_name: "BorrowFrom".into(),
            // `str` outlives the elided lifetime.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Pair".into(),
            trait_name: "BorrowFrom".into(),
            // The analysis leaves the reference's `T: 'static` requirement unevaluated.
            // The fixed first argument still excludes `Pair<u16, u8>`.
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            owner: "Buffer".into(),
            trait_name: "TextFormat".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            trait_name: "TextFormat".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Slot".into(),
            trait_name: "TextFormat".into(),
            // The bare lifetime `'a` imposes no outlives requirement on `T`.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "View".into(),
            trait_name: "TextFormat".into(),
            // The impl accepts any width `N` for each `View`.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "CopyReader".into(),
            trait_name: "TextFormat".into(),
            // The anonymous lifetime imposes no outlives requirement on `T`.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "MaybeSized".into(),
            trait_name: "TextFormat".into(),
            // The computed width is independent of `T`, but `T: Copy` excludes
            // `MaybeSized<&mut u8>`.
            applies_to_all_owner_instantiations: Some(false),
        },
        Output {
            owner: "Pair".into(),
            trait_name: "TextFormat".into(),
            // Together, `'a: 'static` and `A: 'a` require `A: 'static`.
            // The bounds analysis cannot represent these predicates because `'a`
            // has no position in the owner's generic arguments.
            applies_to_all_owner_instantiations: None,
        },
    ];
    expected.sort_unstable();
    similar_asserts::assert_eq!(expected, results);
}

/// Checks owner coverage for fixed trait type arguments and forms
/// that can constrain an owner parameter.
#[test]
fn owner_coverage_with_fixed_trait_types() {
    get_test_data!(data, impl_owner_instantiations);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                owner: name @filter(op: "one_of", value: ["$owners"]) @output
                impl {
                    applies_to_all_owner_instantiations @output
                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait"])
                        instantiated_name @output
                    }
                }
            }
        }
    }
}
"#;
    #[derive(Debug, PartialEq, Eq, PartialOrd, Ord, serde::Deserialize)]
    struct Output {
        owner: String,
        instantiated_name: String,
        applies_to_all_owner_instantiations: Option<bool>,
    }

    let variables: BTreeMap<&str, FieldValue> = btreemap! {
        "owners" => vec!["Reader", "Slot", "View"].into(),
        "trait" => "DecodeFixed".into(),
    };
    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to run query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    let mut expected = vec![
        Output {
            owner: "Reader".into(),
            instantiated_name: "DecodeFixed<()>".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            instantiated_name: "DecodeFixed<[u8]>".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            instantiated_name: "DecodeFixed<&[u8]>".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            instantiated_name: "DecodeFixed<Header>".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            instantiated_name: "DecodeFixed<Plain>".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            instantiated_name: "DecodeFixed<Word>".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            instantiated_name: "DecodeFixed<String>".into(),
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Reader".into(),
            instantiated_name: "DecodeFixed<Token>".into(),
            // The default `()` satisfies `A: 'static` independently of `T`.
            applies_to_all_owner_instantiations: Some(true),
        },
        Output {
            owner: "Slot".into(),
            instantiated_name: "DecodeFixed<(&'static T, u8)>".into(),
            // The analysis leaves nonempty tuples unresolved. Forming the
            // element type `&'static T` requires `T: 'static`.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "Slot".into(),
            instantiated_name: "DecodeFixed<[&'static T]>".into(),
            // The analysis only recognizes slices of primitives. Forming the
            // element type `&'static T` requires `T: 'static`.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "Slot".into(),
            instantiated_name: "DecodeFixed<&'static [T]>".into(),
            // The analysis only recognizes slice referents with primitive elements.
            // For `&'static [T]`, the element type must satisfy `T: 'static`.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "Slot".into(),
            instantiated_name: "DecodeFixed<Token<T>>".into(),
            // The recorded argument puts `Token<T>` outside the fixed-type check.
            // Substituting `T` into `Token`'s `A: 'static` bound requires `T: 'static`.
            applies_to_all_owner_instantiations: None,
        },
        Output {
            owner: "View".into(),
            instantiated_name: "DecodeFixed<Reborrow<'a, 'b>>".into(),
            // The recorded lifetime arguments rule out the empty-list case.
            // `Reborrow<'a, 'b>` requires `'a: 'b`, but `View<'a, 'b>`
            // permits `'a` to be shorter than `'b`.
            applies_to_all_owner_instantiations: None,
        },
    ];
    expected.sort_unstable();
    similar_asserts::assert_eq!(expected, results);
}

/// Checks that negative impls, inferred auto-trait impls, and applications of
/// blanket impls have unknown owner coverage.
#[test]
fn owner_coverage_for_negative_synthetic_and_blanket_impls() {
    get_test_data!(data, impl_owner_instantiations);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                owner: name @filter(op: "one_of", value: ["$owners"]) @output
                impl {
                    negative @output
                    synthetic @output
                    applies_to_all_owner_instantiations @filter(op: "is_null")
                    implemented_trait {
                        trait_name: bare_name @filter(op: "one_of", value: ["$traits"]) @output
                    }
                }
            }
        }
    }
}
"#;
    #[derive(Debug, PartialEq, Eq, PartialOrd, Ord, serde::Deserialize)]
    struct Output {
        owner: String,
        trait_name: String,
        negative: bool,
        synthetic: bool,
    }

    let variables: BTreeMap<&str, FieldValue> = btreemap! {
        "owners" => vec!["Plain", "Reader"].into(),
        "traits" => vec!["Byte", "Transferable"].into(),
    };
    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to run query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    let mut expected = vec![
        Output {
            owner: "Plain".into(),
            trait_name: "Transferable".into(),
            negative: false,
            synthetic: true,
        },
        Output {
            owner: "Reader".into(),
            trait_name: "Transferable".into(),
            negative: true,
            synthetic: false,
        },
        // Rustdoc lists `impl<T> Byte for T` as applied to both `Plain` and `Reader`.
        // The blanket declaration's self type `T` has no named owner whose coverage we can check.
        Output {
            owner: "Plain".into(),
            trait_name: "Byte".into(),
            negative: false,
            synthetic: false,
        },
        Output {
            owner: "Reader".into(),
            trait_name: "Byte".into(),
            negative: false,
            synthetic: false,
        },
    ];
    expected.sort_unstable();
    similar_asserts::assert_eq!(expected, results);
}

/// Checks for `null` owner coverage on `impl ReadByte for ByteAlias`. The query
/// reaches the impl through `Crate.item` because neither `ByteAlias` nor `u8`
/// exposes an `ImplOwner.impl` edge.
#[test]
fn trait_impl_on_primitive_type_alias_has_unknown_owner_coverage() {
    get_test_data!(data, impl_owner_instantiations);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Impl {
                applies_to_all_owner_instantiations @output
                implemented_trait {
                    bare_name @filter(op: "=", value: ["$trait"])
                }
            }
        }
    }
}
"#;
    let results: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "trait" => "ReadByte" },
    )
    .expect("failed to run query")
    .map(|row| row["applies_to_all_owner_instantiations"].clone())
    .collect();

    similar_asserts::assert_eq!(vec![FieldValue::Null], results);
}

#[test]
fn features_directly_enables() {
    get_test_data!(data, features);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        feature {
            name @output

            directly_enables @optional {
                enables: name @output
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct FeatureEnablesOutput {
        name: String,
        enables: Option<String>,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        FeatureEnablesOutput {
            name: "default".into(),
            enables: Some("foo".into()),
        },
        FeatureEnablesOutput {
            name: "default".into(),
            enables: Some("bar".into()),
        },
        FeatureEnablesOutput {
            name: "foo".into(),
            enables: Some("baz".into()),
        },
        FeatureEnablesOutput {
            name: "bar".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "baz".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "opt_in".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "serialization".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "json_weak".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "serde_json".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "nightly".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "chain_root".into(),
            enables: Some("chain_mid".into()),
        },
        FeatureEnablesOutput {
            name: "chain_mid".into(),
            enables: Some("chain_deep".into()),
        },
        FeatureEnablesOutput {
            name: "chain_deep".into(),
            enables: Some("chain_leaf".into()),
        },
        FeatureEnablesOutput {
            name: "chain_leaf".into(),
            enables: None,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);

    //
    // Check default features as well.
    //

    let query = r#"
{
    Crate {
        default_feature {
            name @output
        }
    }
}
"#;

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct DefaultsOutput {
        name: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        DefaultsOutput {
            name: "default".into(),
        },
        DefaultsOutput { name: "foo".into() },
        DefaultsOutput { name: "bar".into() },
        DefaultsOutput { name: "baz".into() },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn features_transitively_enables() {
    get_test_data!(data, features);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        feature {
            name @output

            transitively_enables @optional {
                enables: name @output
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct FeatureEnablesOutput {
        name: String,
        enables: Option<String>,
    }

    let mut results: Vec<_> = trustfall::execute_query(&schema, adapter.clone(), query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        FeatureEnablesOutput {
            name: "default".into(),
            enables: Some("foo".into()),
        },
        FeatureEnablesOutput {
            name: "default".into(),
            enables: Some("bar".into()),
        },
        FeatureEnablesOutput {
            name: "default".into(),
            enables: Some("baz".into()),
        },
        FeatureEnablesOutput {
            name: "foo".into(),
            enables: Some("baz".into()),
        },
        FeatureEnablesOutput {
            name: "bar".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "baz".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "opt_in".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "serialization".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "json_weak".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "serde_json".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "nightly".into(),
            enables: None,
        },
        FeatureEnablesOutput {
            name: "chain_root".into(),
            enables: Some("chain_mid".into()),
        },
        FeatureEnablesOutput {
            name: "chain_root".into(),
            enables: Some("chain_deep".into()),
        },
        FeatureEnablesOutput {
            name: "chain_root".into(),
            enables: Some("chain_leaf".into()),
        },
        FeatureEnablesOutput {
            name: "chain_mid".into(),
            enables: Some("chain_deep".into()),
        },
        FeatureEnablesOutput {
            name: "chain_mid".into(),
            enables: Some("chain_leaf".into()),
        },
        FeatureEnablesOutput {
            name: "chain_deep".into(),
            enables: Some("chain_leaf".into()),
        },
        FeatureEnablesOutput {
            name: "chain_leaf".into(),
            enables: None,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Strong dependency-feature references directly enable the dependency's package feature.
/// TODO: Include this activation in the adapter's `directly_enables` edge.
///
/// The upstream report documents the same activation missing from recursive resolution:
/// <https://gitlab.com/lib.rs/cargo_toml/-/work_items/40>.
#[test]
#[should_panic(expected = "missing directly enabled package feature")]
fn features_dependency_feature_directly_enables() {
    get_test_data!(data, features_dependency_feature);
    let adapter = RustdocAdapter::new(&data, None);

    let query = r#"
{
    Crate {
        feature {
            name @filter(op: "=", value: ["$feature"])

            directly_enables {
                name @output
            }
        }
    }
}
"#;
    let variables = btreemap! { "feature" => "strong" };
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
    }

    let results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();

    assert_eq!(
        vec![Output {
            name: "serde_json".into(),
        }],
        results,
        "missing directly enabled package feature",
    );
}

/// Strong dependency-feature references also enable the package feature's transitive features.
/// TODO: Remove `should_panic` once `cargo_toml` resolves this activation correctly.
///
/// Upstream issue: <https://gitlab.com/lib.rs/cargo_toml/-/work_items/40>.
#[test]
#[should_panic(expected = "missing transitively enabled package features")]
fn features_dependency_feature_transitively_enables() {
    get_test_data!(data, features_dependency_feature);
    let adapter = RustdocAdapter::new(&data, None);

    let query = r#"
{
    Crate {
        feature {
            name @filter(op: "=", value: ["$feature"])

            transitively_enables {
                name @output
            }
        }
    }
}
"#;
    let variables = btreemap! { "feature" => "strong" };
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    assert_eq!(
        vec![
            Output {
                name: "marker".into(),
            },
            Output {
                name: "serde_json".into(),
            },
        ],
        results,
        "missing transitively enabled package features",
    );
}

#[test]
fn type_generic_bounds() {
    get_test_data!(data, type_generic_bounds);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                kind: __typename @output
                name @output

                generic_parameter {
                    ... on GenericTypeParameter {
                        generic: name @output

                        type_bound {
                            bound: instantiated_name @output
                        }
                    }
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        kind: String,
        name: String,
        generic: String,
        bound: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            kind: "Struct".into(),
            name: "ExampleStruct".into(),
            generic: "T".into(),
            bound: "Ord".into(),
        },
        Output {
            kind: "Enum".into(),
            name: "ExampleEnum".into(),
            generic: "T".into(),
            bound: "PartialEq".into(),
        },
        Output {
            kind: "Enum".into(),
            name: "ExampleEnum".into(),
            generic: "T".into(),
            bound: "Sync".into(),
        },
        Output {
            kind: "Union".into(),
            name: "ExampleUnion".into(),
            generic: "T".into(),
            bound: "core::fmt::Debug".into(),
        },
        Output {
            kind: "Union".into(),
            name: "ExampleUnion".into(),
            generic: "T".into(),
            bound: "Copy".into(),
        },
        Output {
            kind: "Struct".into(),
            name: "IteratorWrapper".into(),
            generic: "T".into(),
            bound: "Sync".into(),
        },
        Output {
            kind: "Struct".into(),
            name: "IteratorWrapper".into(),
            generic: "T".into(),
            bound: "Iterator<Item = i64>".into(),
        },
        Output {
            kind: "Struct".into(),
            name: "LifetimedIterator".into(),
            generic: "T".into(),
            // `T: Iterator<Item = &'a str> + 'a` is equivalent to:
            // ```
            // where
            //   T: Iterator<Item = &'a str>,
            //   T: 'a
            // ```
            // and only the `Iterator` portion is a *type* bound.
            bound: "Iterator<Item = &'a str>".into(),
        },
        Output {
            kind: "Struct".into(),
            name: "SeparateIteratorBounds".into(),
            generic: "T".into(),
            // confirming the equivalence of the previous case
            bound: "Iterator<Item = &'a str>".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn rust_std_function_facets_report_stable_guarantee() {
    get_rust_std_test_data!(data, rust_std_stability);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @filter(op: "one_of", value: ["$names"]) @output
                const @output
                has_body @output
                public_api_eligible @output
                signature @output
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "names" => FieldValue::List(vec![
            FieldValue::String("stable_const_stable".into()),
            FieldValue::String("stable_const_unstable".into()),
            FieldValue::String("unstable_const_function".into()),
        ].into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        #[serde(rename = "const")]
        const_: bool,
        has_body: bool,
        public_api_eligible: bool,
        signature: String,
    }

    let mut results: Vec<_> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "stable_const_stable".into(),
            const_: true,
            has_body: true,
            public_api_eligible: true,
            signature: "const fn stable_const_stable() -> u32".into(),
        },
        Output {
            name: "stable_const_unstable".into(),
            const_: false,
            has_body: true,
            public_api_eligible: true,
            signature: "fn stable_const_unstable() -> u32".into(),
        },
        Output {
            name: "unstable_const_function".into(),
            const_: true,
            has_body: true,
            public_api_eligible: false,
            signature: "const fn unstable_const_function() -> u32".into(),
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn default_policy_ignores_rust_std_const_stability() {
    let rustdoc = crate::test_util::load_pregenerated_rustdoc("rust_std_stability");
    let data = PackageIndex::from_crate(&rustdoc);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @filter(op: "=", value: ["$name"])
                const @output
                signature @output
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "name" => FieldValue::String("stable_const_unstable".into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        #[serde(rename = "const")]
        const_: bool,
        signature: String,
    }

    let results: Vec<Output> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();

    similar_asserts::assert_eq!(
        vec![Output {
            const_: true,
            signature: "const fn stable_const_unstable() -> u32".into(),
        }],
        results,
    );
}

#[test]
fn rust_std_default_facets_report_stable_guarantee() {
    get_rust_std_test_data!(data, rust_std_stability);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let trait_name = FieldValue::String("DefaultStabilityTrait".into());

    let method_query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])

                method {
                    name @filter(op: "one_of", value: ["$methods"]) @output
                    has_body @output
                    public_api_eligible @output
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "trait" => trait_name.clone(),
        "methods" => FieldValue::List(vec![
            FieldValue::String("stable_default_method".into()),
            FieldValue::String("unstable_default_method".into()),
            FieldValue::String("required_method".into()),
        ].into()),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct MethodOutput {
        name: String,
        has_body: bool,
        public_api_eligible: bool,
    }

    let mut results: Vec<MethodOutput> =
        trustfall::execute_query(&schema, adapter.clone(), method_query, variables)
            .expect("failed to run method query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        MethodOutput {
            name: "stable_default_method".into(),
            has_body: true,
            public_api_eligible: true,
        },
        MethodOutput {
            name: "unstable_default_method".into(),
            has_body: false,
            public_api_eligible: true,
        },
        MethodOutput {
            name: "required_method".into(),
            has_body: false,
            public_api_eligible: true,
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);

    let associated_type_query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])

                associated_type {
                    name @filter(op: "one_of", value: ["$types"]) @output
                    has_default @output
                    public_api_eligible @output
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "trait" => trait_name.clone(),
        "types" => FieldValue::List(vec![
            FieldValue::String("StableDefaultType".into()),
            FieldValue::String("UnstableDefaultType".into()),
            FieldValue::String("RequiredType".into()),
        ].into()),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct AssociatedTypeOutput {
        name: String,
        has_default: bool,
        public_api_eligible: bool,
    }

    let mut results: Vec<AssociatedTypeOutput> =
        trustfall::execute_query(&schema, adapter.clone(), associated_type_query, variables)
            .expect("failed to run associated type query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        AssociatedTypeOutput {
            name: "StableDefaultType".into(),
            has_default: true,
            public_api_eligible: true,
        },
        AssociatedTypeOutput {
            name: "UnstableDefaultType".into(),
            has_default: false,
            public_api_eligible: true,
        },
        AssociatedTypeOutput {
            name: "RequiredType".into(),
            has_default: false,
            public_api_eligible: true,
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);

    let associated_const_query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])

                associated_constant {
                    name @filter(op: "one_of", value: ["$consts"]) @output
                    default @output
                    public_api_eligible @output
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "trait" => trait_name,
        "consts" => FieldValue::List(vec![
            FieldValue::String("STABLE_DEFAULT_CONST".into()),
            FieldValue::String("UNSTABLE_DEFAULT_CONST".into()),
            FieldValue::String("REQUIRED_CONST".into()),
        ].into()),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct AssociatedConstOutput {
        name: String,
        default: Option<String>,
        public_api_eligible: bool,
    }

    let mut results: Vec<AssociatedConstOutput> =
        trustfall::execute_query(&schema, adapter, associated_const_query, variables)
            .expect("failed to run associated const query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        AssociatedConstOutput {
            name: "STABLE_DEFAULT_CONST".into(),
            default: Some("1".into()),
            public_api_eligible: true,
        },
        AssociatedConstOutput {
            name: "UNSTABLE_DEFAULT_CONST".into(),
            default: None,
            public_api_eligible: true,
        },
        AssociatedConstOutput {
            name: "REQUIRED_CONST".into(),
            default: None,
            public_api_eligible: true,
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn default_policy_ignores_rust_std_default_stability() {
    let rustdoc = crate::test_util::load_pregenerated_rustdoc("rust_std_stability");
    let data = PackageIndex::from_crate(&rustdoc);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let trait_name = FieldValue::String("DefaultStabilityTrait".into());

    let method_query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])

                method {
                    name @filter(op: "one_of", value: ["$methods"]) @output
                    has_body @output
                    public_api_eligible @output
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "trait" => trait_name.clone(),
        "methods" => FieldValue::List(vec![
            FieldValue::String("stable_default_method".into()),
            FieldValue::String("unstable_default_method".into()),
            FieldValue::String("required_method".into()),
        ].into()),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct MethodOutput {
        name: String,
        has_body: bool,
        public_api_eligible: bool,
    }

    let mut results: Vec<MethodOutput> =
        trustfall::execute_query(&schema, adapter.clone(), method_query, variables)
            .expect("failed to run method query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        MethodOutput {
            name: "stable_default_method".into(),
            has_body: true,
            public_api_eligible: true,
        },
        MethodOutput {
            name: "unstable_default_method".into(),
            has_body: true,
            public_api_eligible: true,
        },
        MethodOutput {
            name: "required_method".into(),
            has_body: false,
            public_api_eligible: true,
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);

    let associated_type_query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])

                associated_type {
                    name @filter(op: "one_of", value: ["$types"]) @output
                    has_default @output
                    public_api_eligible @output
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "trait" => trait_name.clone(),
        "types" => FieldValue::List(vec![
            FieldValue::String("StableDefaultType".into()),
            FieldValue::String("UnstableDefaultType".into()),
            FieldValue::String("RequiredType".into()),
        ].into()),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct AssociatedTypeOutput {
        name: String,
        has_default: bool,
        public_api_eligible: bool,
    }

    let mut results: Vec<AssociatedTypeOutput> =
        trustfall::execute_query(&schema, adapter.clone(), associated_type_query, variables)
            .expect("failed to run associated type query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        AssociatedTypeOutput {
            name: "StableDefaultType".into(),
            has_default: true,
            public_api_eligible: true,
        },
        AssociatedTypeOutput {
            name: "UnstableDefaultType".into(),
            has_default: true,
            public_api_eligible: true,
        },
        AssociatedTypeOutput {
            name: "RequiredType".into(),
            has_default: false,
            public_api_eligible: true,
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);

    let associated_const_query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])

                associated_constant {
                    name @filter(op: "one_of", value: ["$consts"]) @output
                    default @output
                    public_api_eligible @output
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "trait" => trait_name,
        "consts" => FieldValue::List(vec![
            FieldValue::String("STABLE_DEFAULT_CONST".into()),
            FieldValue::String("UNSTABLE_DEFAULT_CONST".into()),
            FieldValue::String("REQUIRED_CONST".into()),
        ].into()),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct AssociatedConstOutput {
        name: String,
        default: Option<String>,
        public_api_eligible: bool,
    }

    let mut results: Vec<AssociatedConstOutput> =
        trustfall::execute_query(&schema, adapter, associated_const_query, variables)
            .expect("failed to run associated const query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        AssociatedConstOutput {
            name: "STABLE_DEFAULT_CONST".into(),
            default: Some("1".into()),
            public_api_eligible: true,
        },
        AssociatedConstOutput {
            name: "UNSTABLE_DEFAULT_CONST".into(),
            default: Some("2".into()),
            public_api_eligible: true,
        },
        AssociatedConstOutput {
            name: "REQUIRED_CONST".into(),
            default: None,
            public_api_eligible: true,
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn rust_std_impl_methods_hide_omitted_unstable_defaults() {
    get_rust_std_test_data!(data, rust_std_stability);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    // This query has no `method.name` filter, so both `ImplOwner.impl`
    // and nested `Impl.method` use their unfiltered paths.
    // It checks the complete std-mode method list for an impl that
    // omits an unstable default and one that overrides it.
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @filter(op: "one_of", value: ["$owners"]) @output

                impl {
                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait"])
                    }

                    method {
                        method_name: name @output
                        has_body @output
                    }
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "owners" => FieldValue::List(vec![
            FieldValue::String("DefaultStabilityImplOmittingDefaults".into()),
            FieldValue::String("DefaultStabilityImplOverridingDefault".into()),
        ].into()),
        "trait" => FieldValue::String("DefaultStabilityTrait".into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        method_name: String,
        has_body: bool,
    }

    let mut results: Vec<Output> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            owner: "DefaultStabilityImplOmittingDefaults".into(),
            method_name: "required_method".into(),
            has_body: true,
        },
        Output {
            owner: "DefaultStabilityImplOmittingDefaults".into(),
            method_name: "stable_default_method".into(),
            has_body: true,
        },
        Output {
            owner: "DefaultStabilityImplOverridingDefault".into(),
            method_name: "required_method".into(),
            has_body: true,
        },
        Output {
            owner: "DefaultStabilityImplOverridingDefault".into(),
            method_name: "stable_default_method".into(),
            has_body: true,
        },
        Output {
            owner: "DefaultStabilityImplOverridingDefault".into(),
            method_name: "unstable_default_method".into(),
            has_body: true,
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn resolved_trait_defaults_do_not_become_unresolved_under_std_stability_rules() {
    get_rust_std_test_data!(data, rust_std_stability);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @filter(op: "=", value: ["$owner"])

                impl {
                    unresolved_provided_method_names @output

                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait"])
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "owner" => "DefaultStabilityImplOmittingDefaults",
        "trait" => "DefaultStabilityTrait",
    };
    let results: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to query impl with stable and unstable defaults")
    .collect();

    assert_eq!(
        results,
        [btreemap! { "unresolved_provided_method_names".into() => FieldValue::List([].into()) }]
    );
}

#[test]
fn rust_std_impl_method_lookup_hides_omitted_unstable_default() {
    get_rust_std_test_data!(data, rust_std_stability);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    // This uses a mandatory `method.name` filter, so the owner-side
    // `ImplOwner.impl` method-name optimization may discard impls whose
    // matching method is absent before the nested `Impl.method` resolver runs.
    // Under std mode, the impl that omits the unstable default should disappear.
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @filter(op: "one_of", value: ["$owners"]) @output

                impl {
                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait"])
                    }

                    method {
                        method_name: name @filter(op: "=", value: ["$method"]) @output
                    }
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "owners" => FieldValue::List(vec![
            FieldValue::String("DefaultStabilityImplOmittingDefaults".into()),
            FieldValue::String("DefaultStabilityImplOverridingDefault".into()),
        ].into()),
        "trait" => FieldValue::String("DefaultStabilityTrait".into()),
        "method" => FieldValue::String("unstable_default_method".into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        method_name: String,
    }

    let results: Vec<Output> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();

    similar_asserts::assert_eq!(
        vec![Output {
            owner: "DefaultStabilityImplOverridingDefault".into(),
            method_name: "unstable_default_method".into(),
        }],
        results,
    );
}

#[test]
fn default_policy_impl_method_lookup_includes_omitted_unstable_default() {
    let rustdoc = crate::test_util::load_pregenerated_rustdoc("rust_std_stability");
    let data = PackageIndex::from_crate(&rustdoc);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    // This is the same owner-side method-name optimization shape as
    // the std-policy test above, but under the default indexing policy.
    // Ordinary crates should ignore std default-body stability and keep the
    // omitted unstable default visible.
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @filter(op: "one_of", value: ["$owners"]) @output

                impl {
                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait"])
                    }

                    method {
                        method_name: name @filter(op: "=", value: ["$method"]) @output
                    }
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "owners" => FieldValue::List(vec![
            FieldValue::String("DefaultStabilityImplOmittingDefaults".into()),
            FieldValue::String("DefaultStabilityImplOverridingDefault".into()),
        ].into()),
        "trait" => FieldValue::String("DefaultStabilityTrait".into()),
        "method" => FieldValue::String("unstable_default_method".into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        method_name: String,
    }

    let mut results: Vec<Output> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            owner: "DefaultStabilityImplOmittingDefaults".into(),
            method_name: "unstable_default_method".into(),
        },
        Output {
            owner: "DefaultStabilityImplOverridingDefault".into(),
            method_name: "unstable_default_method".into(),
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn impl_method_name_lookup_applies_default_body_stability_policy() {
    let rustdoc = crate::test_util::load_pregenerated_rustdoc("rust_std_stability");
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    // The folded `method` edge keeps impls whose matching-method count is zero,
    // so the owner-side `ImplOwner.impl` method-name optimization cannot remove
    // those impls before the nested `Impl.method` resolver runs.
    // This pins down the behavior of the name-filtered `Impl.method` path itself:
    // std mode hides omitted unstable defaults, while default mode keeps them visible.
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @filter(op: "one_of", value: ["$owners"]) @output

                impl {
                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait"])
                    }

                    method @fold @transform(op: "count") @output(name: "matching_methods") {
                        name @filter(op: "=", value: ["$method"])
                    }
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "owners" => FieldValue::List(vec![
            FieldValue::String("DefaultStabilityImplOmittingDefaults".into()),
            FieldValue::String("DefaultStabilityImplOverridingDefault".into()),
        ].into()),
        "trait" => FieldValue::String("DefaultStabilityTrait".into()),
        "method" => FieldValue::String("unstable_default_method".into()),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        matching_methods: u64,
    }

    let data = PackageIndex::from_rust_std_component_crate(&rustdoc);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);
    let mut rust_std_results: Vec<Output> =
        trustfall::execute_query(&schema, adapter, query, variables.clone())
            .expect("failed to run std policy query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    rust_std_results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                owner: "DefaultStabilityImplOmittingDefaults".into(),
                matching_methods: 0,
            },
            Output {
                owner: "DefaultStabilityImplOverridingDefault".into(),
                matching_methods: 1,
            },
        ],
        rust_std_results,
    );

    let data = PackageIndex::from_crate(&rustdoc);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);
    let mut default_results: Vec<Output> =
        trustfall::execute_query(&schema, adapter, query, variables)
            .expect("failed to run default policy query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    default_results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                owner: "DefaultStabilityImplOmittingDefaults".into(),
                matching_methods: 1,
            },
            Output {
                owner: "DefaultStabilityImplOverridingDefault".into(),
                matching_methods: 1,
            },
        ],
        default_results,
    );
}

#[test]
fn rust_std_unstable_defaults_affect_public_api_sealing() {
    get_rust_std_test_data!(data, rust_std_stability);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "one_of", value: ["$traits"]) @output
                unconditionally_sealed @output
                public_api_sealed @output
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "traits" => FieldValue::List(vec![
            FieldValue::String("StableHiddenDefaultIsNotSealed".into()),
            FieldValue::String("UnstableHiddenMethodDefaultIsPublicApiSealed".into()),
            FieldValue::String("UnstableHiddenAssocConstDefaultIsPublicApiSealed".into()),
            FieldValue::String("UnstableHiddenAssocTypeDefaultIsPublicApiSealed".into()),
        ].into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        unconditionally_sealed: bool,
        public_api_sealed: bool,
    }

    let mut results: Vec<Output> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "StableHiddenDefaultIsNotSealed".into(),
            unconditionally_sealed: false,
            public_api_sealed: false,
        },
        Output {
            name: "UnstableHiddenMethodDefaultIsPublicApiSealed".into(),
            unconditionally_sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "UnstableHiddenAssocConstDefaultIsPublicApiSealed".into(),
            unconditionally_sealed: false,
            public_api_sealed: true,
        },
        Output {
            name: "UnstableHiddenAssocTypeDefaultIsPublicApiSealed".into(),
            unconditionally_sealed: false,
            public_api_sealed: true,
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn rust_std_const_impl_methods_use_inherited_const_stability() {
    get_rust_std_test_data!(data, rust_std_stability);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                name @filter(op: "=", value: ["$owner"])

                impl {
                    method {
                        name @filter(op: "=", value: ["$method"])
                        const @output
                        signature @output
                    }
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "owner" => FieldValue::String("ConstImplOwner".into()),
        "method" => FieldValue::String("const_impl_method".into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        #[serde(rename = "const")]
        const_: bool,
        signature: String,
    }

    let results: Vec<Output> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();

    similar_asserts::assert_eq!(
        vec![Output {
            const_: false,
            signature: "fn const_impl_method() -> u32".into(),
        }],
        results,
    );
}

#[test]
fn rust_std_signatures_hide_const_trait_markers() {
    get_rust_std_test_data!(data, rust_std_stability);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @filter(op: "=", value: ["$name"])
                signature @output(name: "function_signature")

                parameter {
                    normalized_type_signature {
                        signature @output(name: "parameter_signature")
                    }
                }

                return_value {
                    normalized_type_signature {
                        signature @output(name: "return_signature")
                    }
                }
            }
        }
    }
}
    "#;
    let variables = btreemap! {
        "name" => FieldValue::String("const_trait_marker".into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        function_signature: String,
        parameter_signature: String,
        return_signature: String,
    }

    let results: Vec<Output> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();

    let expected_results = vec![Output {
        function_signature:
            "fn const_trait_marker(arg: impl FixtureConstBound) -> impl FixtureConstBound".into(),
        parameter_signature: "IT1_1".into(),
        return_signature: "impl ::rust_std_stability::FixtureConstBound".into(),
    }];

    similar_asserts::assert_eq!(expected_results, results);
}

/// `const Trait` isn't stable yet, so don't show the const impls in the normalization.
#[test]
fn function_return_normalized_type_signatures_hide_const_trait_markers_before_sorting() {
    get_test_data!(data, maybe_const_function_signature);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                return_value {
                    normalized_type_signature {
                        signature @output
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, FieldValue> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
    }

    let mut expected_results = vec![
        Output {
            name: "maybe_const_function_signature".into(),
            signature: "impl ::maybe_const_function_signature::MaybeConst".into(),
        },
        Output {
            name: "maybe_const_return_bound_const_then_plain".into(),
            signature: "impl ::maybe_const_function_signature::MaybeConst + ::maybe_const_function_signature::Plain".into(),
        },
        Output {
            name: "maybe_const_return_bound_plain_then_const".into(),
            signature: "impl ::maybe_const_function_signature::MaybeConst + ::maybe_const_function_signature::Plain".into(),
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<Output> = trustfall::execute_query(&schema, adapter, query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn function_signatures() {
    get_test_data!(data, raw_type_json);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output @filter(op: "one_of", value: ["$functions"])
                signature @output
            }
        }
    }
}
    "#;

    let variables = btreemap! { "functions" => vec!["awesome_function", "reborrow"] };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "awesome_function".into(),
            signature: "fn awesome_function<'a, const N: usize>(a: &'a Constant<N>, b: &impl Clone) -> impl Send".into()
        },
        Output {
            name: "reborrow".into(),
            signature: "fn reborrow<'long, 'short, T>(value: &'long T) -> impl Copy + use<'short, T> where 'long: 'short".into(),
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn function_signature_preserves_one_element_tuple() {
    get_test_data!(data, function_params_and_return_value);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @filter(op: "=", value: ["$func"])
                signature @output
            }
        }
    }
}
"#;

    #[derive(Debug, PartialEq, serde::Deserialize)]
    struct Output {
        signature: String,
    }

    let results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "func" => "unit_and_single_tuple" },
    )
    .expect("failed to run query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();

    similar_asserts::assert_eq!(
        vec![Output {
            signature: "fn unit_and_single_tuple(unit: (), single: (impl Clone,))".into(),
        }],
        results
    );
}

#[test]
fn callback_signatures_preserve_bounds_on_the_return_type() {
    get_test_data!(data, raw_type_json);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @filter(op: "=", value: ["$func"])
                signature @output
                parameter @fold {
                    normalized_type_signature {
                        signature @output(name: "parameter_signatures")
                    }
                }
            }
        }
    }
}
"#;

    #[derive(Debug, PartialEq, serde::Deserialize)]
    struct Output {
        signature: String,
        parameter_signatures: Vec<String>,
    }

    let results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "func" => "callback_results" },
    )
    .expect("failed to run query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();

    similar_asserts::assert_eq!(
        vec![Output {
            signature: "fn callback_results(pointer: fn() -> (dyn Send + Sync), callable: Box<dyn Fn() -> (dyn Send + Sync)>)".into(),
            parameter_signatures: vec![
                "fn() -> (dyn ::core::marker::Send + ::core::marker::Sync)".into(),
                "::alloc::boxed::Box<dyn ::core::ops::function::Fn() -> (dyn ::core::marker::Send + ::core::marker::Sync)>".into(),
            ],
        }],
        results
    );
}

#[test]
fn method_signature() {
    get_test_data!(data, raw_type_json);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])
                method {
                    name @output
                    signature @output
                }
            }
        }
    }
}
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::from_iter([("trait", "MyTrait")]);

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "associated_types".into(),
            signature:
                "fn associated_types<T, U>(a: Self::Assoc<T>, b: <Self as MyTrait>::Assoc<U>) \
                    where Self::Assoc<()>: Send + 'static"
                    .into(),
        },
        Output {
            name: "method".into(),
            signature: "fn method<'a, T, U: GAT<(T, ())>>() where Self: Sized,\n\
                for<'b> <U as GAT<(T, ())>>::Type<'b, ()>: 'static"
                .into(),
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn trait_method_nested_generics() {
    get_test_data!(data, raw_type_json);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                name @filter(op: "=", value: ["$trait"])
                method {
                    name @output
                    signature @output
                }
            }
        }
    }
}
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::from_iter([("trait", "GenericTrait")]);

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![Output {
        name: "nested_generics".into(),
        signature: "fn nested_generics<U>(t: T, u: U)".into(),
    }];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn extern_fn() {
    get_test_data!(data, extern_fn);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output
                is_unsafe: unsafe @output
                has_body @output

                importable_path @optional {
                    public_api @output
                    path @output
                }
            }
        }
    }
}
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        is_unsafe: bool,
        has_body: bool,
        public_api: Option<bool>,
        path: Option<Vec<String>>,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "legacy_extern_fn".into(),
            is_unsafe: true,
            has_body: false,
            public_api: Some(true),
            path: Some(vec!["extern_fn".into(), "legacy_extern_fn".into()]),
        },
        Output {
            name: "implicit_unsafe_extern_fn".into(),
            is_unsafe: true,
            has_body: false,
            public_api: Some(true),
            path: Some(vec!["extern_fn".into(), "implicit_unsafe_extern_fn".into()]),
        },
        Output {
            name: "explicit_unsafe_extern_fn".into(),
            is_unsafe: true,
            has_body: false,
            public_api: Some(true),
            path: Some(vec!["extern_fn".into(), "explicit_unsafe_extern_fn".into()]),
        },
        Output {
            name: "safe_extern_fn".into(),
            is_unsafe: false,
            has_body: false,
            public_api: Some(true),
            path: Some(vec!["extern_fn".into(), "safe_extern_fn".into()]),
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn item_lookup_by_path_optimization() {
    // Any test crate with non-public top-level items would work for this test.
    get_test_data!(data, associated_consts);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                # Since this edge is optional, this query matches:
                # - functions with an importable path matching the filter, and
                # - functions that *do not have* importable paths at all.
                #
                # Failure to return both of these means we have a bug in
                # the "item lookup by importable path" optimization code path.
                importable_path @optional {
                    public_api @output
                    path @output @filter(op: "=", value: ["$path"])
                }
            }
        }
    }
}
    "#;

    let variables = btreemap! {
        "path" => vec!["associated_consts", "will_not_match", "anything"],
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        public_api: Option<bool>,
        path: Option<Vec<String>>,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![Output {
        name: "min_batch_size".into(),
        public_api: None,
        path: None,
    }];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn item_lookup_keeps_public_items_when_the_path_fold_can_be_empty() {
    get_test_data!(data, importable_paths);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @filter(op: "one_of", value: ["$names"]) @output
                importable_path @fold @transform(op: "count") @output(name: "paths") {
                    path
                }
            }
        }
    }
}
"#;
    let names = vec!["PubInPriv", "HiddenGlobOnly", "BothHiddenAndVisible"];

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        paths: u64,
    }

    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "names" => names },
    )
    .expect("failed to query importable path counts")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                name: "BothHiddenAndVisible".into(),
                paths: 2,
            },
            Output {
                name: "HiddenGlobOnly".into(),
                paths: 1,
            },
            Output {
                name: "PubInPriv".into(),
                paths: 0,
            },
        ],
        results
    );
}

/// A query for `Function` would use the free function index, which already
/// excludes methods. Query `Importable` to exercise the path index alone.
#[test]
fn item_lookup_by_importable_path_excludes_trait_methods() {
    get_test_data!(data, function_has_body);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Importable {
                name @output
                importable_path {
                    path @filter(op: "one_of", value: ["$paths"])
                }
            }
        }
    }
}
"#;
    let paths = vec![
        vec!["function_has_body", "top_level"],
        vec!["function_has_body", "Bar", "trait_no_body"],
    ];
    let rows: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "paths" => paths },
    )
    .expect("failed to query items by importable path")
    .collect();

    assert_eq!(rows, [btreemap! { "name".into() => "top_level".into() }]);
}

/// The struct has two paths spelled `exports::Shared`. Visiting it once
/// should yield one row for each path, with its own modifiers.
#[test]
fn item_lookup_by_single_importable_path_visits_each_item_once() {
    get_test_data!(data, item_lookup_optimization);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                importable_path {
                    path @filter(op: "=", value: ["$path"])
                    doc_hidden @output
                    public_api @output
                }
            }
        }
    }
}
"#;

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        doc_hidden: bool,
        public_api: bool,
    }

    let path = vec!["item_lookup_optimization", "exports", "Shared"];
    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "path" => path },
    )
    .expect("failed to query a struct by importable path")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                doc_hidden: false,
                public_api: true,
            },
            Output {
                doc_hidden: true,
                public_api: false,
            },
        ],
        results
    );
}

#[test]
fn item_lookup_by_multiple_importable_paths_visits_each_item_once() {
    get_test_data!(data, item_lookup_optimization);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @output

                importable_path {
                    path @filter(op: "one_of", value: ["$paths"]) @output
                }
            }
        }
    }
}
    "#;

    let variables = btreemap! {
        "paths" => FieldValue::List(vec![
            FieldValue::List(vec![
                FieldValue::String("item_lookup_optimization".into()),
                FieldValue::String("MultiPathItem".into()),
            ].into()),
            FieldValue::List(vec![
                FieldValue::String("item_lookup_optimization".into()),
                FieldValue::String("inner".into()),
                FieldValue::String("MultiPathItem".into()),
            ].into()),
        ].into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        path: Vec<String>,
    }

    let mut results: Vec<_> = trustfall::execute_query(&schema, adapter.clone(), query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "MultiPathItem".into(),
            path: vec!["item_lookup_optimization".into(), "MultiPathItem".into()],
        },
        Output {
            name: "MultiPathItem".into(),
            path: vec![
                "item_lookup_optimization".into(),
                "inner".into(),
                "MultiPathItem".into(),
            ],
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn function_lookup_skips_impossible_c_variadic_searches_per_crate() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(baseline, reexport);
    get_test_data!(current, c_variadic);
    let adapter = RustdocAdapter::new(&current, Some(&baseline));
    let traced = Arc::new(TracingAdapter::new(&adapter));

    // Requiring `importable_path` lets the adapter scan the free function index.
    // Filtering by a specific `path` or `export_name` would bypass that scan
    // even if the C-variadic shortcut were broken.
    let query = r#"
{
    CrateDiff {
        baseline {
            item @fold @transform(op: "count") @output(name: "baseline_variadic") {
                ... on Function {
                    c_variadic @filter(op: "=", value: ["$true"])
                    importable_path {
                        public_api @filter(op: "=", value: ["$true"])
                    }
                }
            }
            item @fold @transform(op: "count") @output(name: "baseline_fixed") {
                ... on Function {
                    c_variadic @filter(op: "=", value: ["$false"])
                    importable_path {
                        public_api @filter(op: "=", value: ["$true"])
                    }
                }
            }
        }
        current {
            item @fold @transform(op: "count") @output(name: "current_variadic") {
                ... on Function {
                    name @filter(op: "=", value: ["$name"])
                    c_variadic @filter(op: "=", value: ["$true"])
                    importable_path {
                        public_api @filter(op: "=", value: ["$true"])
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "true" => FieldValue::Boolean(true),
        "false" => FieldValue::Boolean(false),
        "name" => FieldValue::from("defined_named"),
    };

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        baseline_variadic: u64,
        baseline_fixed: u64,
        current_variadic: u64,
    }

    let results: Vec<Output> =
        trustfall::execute_query(RustdocAdapter::schema(), traced.clone(), query, variables)
            .expect("failed to look up C-variadic functions")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    // The baseline's only function, `foo`, has two public paths.
    assert_eq!(
        results,
        [Output {
            baseline_variadic: 0,
            baseline_fixed: 2,
            current_variadic: 1,
        }]
    );

    // Trustfall would filter out `foo` even if the adapter returned it
    // for the variadic search. The trace records one `ResolveNeighborsInner` entry
    // per `Crate.item` edge that yielded at least one item.
    // Only the two searches with matches should have one.
    let searches = traced
        .finish()
        .calls
        .keys()
        .filter(|call| {
            matches!(call, FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "Crate")
        })
        .count();
    assert_eq!(searches, 2);
}

#[test]
fn item_lookup_skips_impossible_non_unwinding_method_searches_per_crate() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(baseline, target_feature);
    get_test_data!(current, ffi_exported_functions);
    let adapter = RustdocAdapter::new(&current, Some(&baseline));
    let traced = Arc::new(TracingAdapter::new(&adapter));

    let query = r#"
{
    CrateDiff {
        baseline {
            item @fold @transform(op: "count") @output(name: "baseline_non_unwinding") {
                ... on ImplOwner {
                    inherent_impl {
                        method {
                            abi {
                                unwind @filter(op: "=", value: ["$false"])
                            }
                        }
                    }
                    importable_path {
                        path
                    }
                }
            }
            item @fold @transform(op: "count") @output(name: "baseline_unwinding") {
                ... on ImplOwner {
                    inherent_impl {
                        method {
                            abi {
                                unwind @filter(op: "=", value: ["$true"])
                            }
                        }
                    }
                    importable_path {
                        path
                    }
                }
            }
        }
        current {
            item @fold @transform(op: "count") @output(name: "current_non_unwinding") {
                ... on ImplOwner {
                    inherent_impl {
                        method {
                            abi {
                                unwind @filter(op: "=", value: ["$false"])
                            }
                        }
                    }
                    importable_path {
                        path
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! { "false" => false, "true" => true };

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        baseline_non_unwinding: u64,
        baseline_unwinding: u64,
        current_non_unwinding: u64,
    }

    let results: Vec<Output> =
        trustfall::execute_query(RustdocAdapter::schema(), traced.clone(), query, variables)
            .expect("failed to query owners by inherent method ABI")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    assert_eq!(
        results,
        [Output {
            baseline_non_unwinding: 0,
            baseline_unwinding: 3,
            current_non_unwinding: 2,
        }]
    );

    // Trustfall would still count zero if `Crate.item` returned every owner
    // and `inherent_impl` returned no impls. Each `Crate.item` edge that yields
    // an owner adds one `ResolveNeighborsInner` entry to the trace.
    // Only the two searches with matches should have one.
    let searches = traced
        .finish()
        .calls
        .keys()
        .filter(|call| {
            matches!(call, FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "Crate")
        })
        .count();
    assert_eq!(searches, 2);
}

#[test]
fn item_lookup_skips_impossible_target_feature_searches_per_crate() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(baseline, ffi_exported_functions);
    get_test_data!(current, target_feature);
    let adapter = RustdocAdapter::new(&current, Some(&baseline));
    let traced = Arc::new(TracingAdapter::new(&adapter));

    let query = r#"
{
    CrateDiff {
        baseline {
            item @fold @transform(op: "count") @output(name: "baseline_with_features") {
                ... on ImplOwner {
                    inherent_impl {
                        method {
                            requires_feature @fold
                                             @transform(op: "count")
                                             @filter(op: ">", value: ["$zero"]) {
                                explicit @filter(op: "=", value: ["$true"])
                            }
                        }
                    }
                    importable_path {
                        path
                    }
                }
            }
            item @fold @transform(op: "count") @output(name: "baseline_without_features") {
                ... on ImplOwner {
                    inherent_impl {
                        method {
                            requires_feature @fold
                                             @transform(op: "count")
                                             @filter(op: "=", value: ["$zero"]) {
                                explicit @filter(op: "=", value: ["$true"])
                            }
                        }
                    }
                    importable_path {
                        path
                    }
                }
            }
        }
        current {
            item @fold @transform(op: "count") @output(name: "current_with_feature") {
                ... on ImplOwner {
                    inherent_impl {
                        method {
                            requires_feature {
                                name @filter(op: "=", value: ["$feature"])
                            }
                        }
                    }
                    importable_path {
                        path
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "zero" => FieldValue::Int64(0),
        "true" => FieldValue::Boolean(true),
        "feature" => FieldValue::from("sse2"),
    };

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        baseline_with_features: u64,
        baseline_without_features: u64,
        current_with_feature: u64,
    }

    let results: Vec<Output> =
        trustfall::execute_query(RustdocAdapter::schema(), traced.clone(), query, variables)
            .expect("failed to query owners by inherent method target feature")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    assert_eq!(
        results,
        [Output {
            baseline_with_features: 0,
            baseline_without_features: 4,
            current_with_feature: 2,
        }]
    );

    // Trustfall would still count zero if `Crate.item` returned every owner
    // and `inherent_impl` returned no impls. Each `Crate.item` edge that yields
    // an owner adds one `ResolveNeighborsInner` entry to the trace.
    // Only the two searches with matches should have one.
    let searches = traced
        .finish()
        .calls
        .keys()
        .filter(|call| {
            matches!(call, FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "Crate")
        })
        .count();
    assert_eq!(searches, 2);
}

#[test]
fn item_lookup_includes_owners_matching_only_through_trait_methods() {
    get_test_data!(data, trait_method_requirements);
    let adapter = RustdocAdapter::new(&data, None);

    // Requiring an importable path without filtering its value exercises
    // the `ImplOwner` scan. Omitting this edge or looking up a specific path
    // would bypass the shortcut even if it incorrectly skipped trait methods.
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                impl {
                    method {
                        name @output
                        abi {
                            unwind @filter(op: "=", value: ["$false"])
                        }
                        requires_feature {
                            name @filter(op: "=", value: ["$feature"])
                        }
                    }
                }
                importable_path {
                    path
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "false" => FieldValue::Boolean(false),
        "feature" => FieldValue::from("sse2"),
    };
    let rows: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to query owners by trait method ABI and target feature")
    .collect();

    assert_eq!(rows, [btreemap! { "name".into() => "fast".into() }]);
}

#[test]
fn inherent_impl_respects_crate_origin() {
    // `inherent_impl` must include `impl Private` even though `Private`
    // is private and the impl defines only a constant.
    get_test_data!(baseline, inherent_impl_privacy);

    // Rustdoc can reuse IDs across crates. With no impls in the current crate,
    // a lookup in the wrong index can't match by accident.
    get_test_data!(current, statics);
    let adapter = RustdocAdapter::new(&current, Some(&baseline));
    let query = r#"
{
    CrateDiff {
        baseline {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$owner"])
                    inherent_impl {
                        associated_constant {
                            name @output
                        }
                    }
                }
            }
        }
    }
}
"#;

    let results: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "owner" => "Private" },
    )
    .expect("failed to query the baseline's inherent impls")
    .collect();

    assert_eq!(
        results,
        [btreemap! { "name".into() => "PRIVATE_OWNER".into() }]
    );
}

#[test]
fn impl_lookup_by_method_name_optimization() {
    // Any test crate that has `impl` blocks without methods would work for this test.
    get_test_data!(data, associated_consts);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                name @output

                # Since this edge is optional, this query matches:
                # - types with inherent impls containing the named method
                # - types that *do not have* any methods in their inherent impls.
                #
                # Failure to account for either of these cases means we have a bug in
                # the "item lookup by importable path" optimization code path.
                inherent_impl {
                    method @optional {
                        method: name @output @filter(op: "=", value: ["$name"])
                    }
                }
            }
        }
    }
}
    "#;

    let variables = btreemap! {
        "name" => "non_existent",
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        method: Option<String>,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![Output {
        name: "Counter".into(),
        method: None,
    }];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

/// `Crate.item` treats a function as free unless we find its ID in a trait or impl.
/// Rustdoc gives `Decode::read` and `<String as Decode>::read` distinct IDs.
/// No struct, enum, or union in this crate lists `impl Decode for String`,
/// so relying on those lists would leave the impl's `read` in the results.
///
/// Keep `read` defined in the impl. If the impl inherited a default from `Decode`,
/// rustdoc would emit only the trait's `read` and this test would pass
/// even if we missed the impl.
#[test]
fn crate_item_excludes_methods_on_external_self_types() {
    get_test_data!(data, impl_for_external_type);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output @filter(op: "=", value: ["$method"])
            }
        }
    }
}
"#;
    let mut rows = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "method" => "read" },
    )
    .expect("failed to query free functions");
    assert_eq!(rows.next(), None);
}

#[test]
fn method_lookup_on_external_self_type() {
    get_test_data!(data, impl_for_external_type);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Impl {
                implemented_trait {
                    bare_name @filter(op: "=", value: ["$trait"])
                }
                method {
                    name @output @filter(op: "=", value: ["$method"])
                }
            }
        }
    }
}
"#;
    let rows: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "trait" => "Decode", "method" => "read" },
    )
    .expect("failed to query methods on the external self type")
    .collect();

    assert_eq!(rows, [btreemap! { "name".into() => "read".into() }]);
}

/// Starting at the impl bypasses the owner lookup, which would otherwise
/// discard every impl before the query reaches the `method` edge.
#[test]
fn method_lookup_by_null_name_matches_nothing() {
    get_test_data!(data, method_lookup_optimization);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Impl {
                method {
                    name @filter(op: "is_null") @output
                }
            }
        }
    }
}
"#;
    let mut rows = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        BTreeMap::<String, FieldValue>::new(),
    )
    .expect("failed to query methods by null name");
    assert_eq!(rows.next(), None);
}

/// The parameter list distinguishes the pointer impl's inherited `first()`
/// from the pointee's inherent `first(&self)`. Only the pointee defines `second(&self)`.
#[test]
fn method_lookup_on_pointer_impl_returns_its_own_trait_default() {
    get_test_data!(data, method_lookup_optimization);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Impl {
                implemented_trait {
                    bare_name @filter(op: "=", value: ["$trait"])
                }
                method {
                    name @output @filter(op: "one_of", value: ["$methods"])
                    parameter @fold {
                        parameters: name @output
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "trait" => FieldValue::from("PointerMethods"),
        "methods" => FieldValue::from(vec!["first", "second", "missing"]),
    };
    let rows: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to query methods on the pointer impl")
    .collect();

    assert_eq!(
        rows,
        [btreemap! {
            "name".into() => "first".into(),
            "parameters".into() => FieldValue::List([].into()),
        }]
    );
}

/// Filtering for `read` finds `impl ReadFrom<Source> for MultiMethodOwner`
/// through either type that lists it.
#[test]
fn method_lookup_finds_impl_under_each_type_that_lists_it() {
    get_test_data!(data, method_lookup_optimization);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @output
                impl {
                    method {
                        name @filter(op: "=", value: ["$method"])
                    }
                }
            }
        }
    }
}
"#;
    let mut owners: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "method" => "read" },
    )
    .expect("failed to query the shared impl's method")
    .map(|row| {
        row["owner"]
            .as_str()
            .expect("missing owner name")
            .to_owned()
    })
    .collect();
    owners.sort_unstable();

    assert_eq!(owners, ["MultiMethodOwner", "Source"]);
}

#[test]
fn impl_lookup_by_multiple_method_names_visits_each_impl_once() {
    get_test_data!(data, method_lookup_optimization);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @filter(op: "=", value: ["$owner"]) @output

                inherent_impl {
                    method {
                        method: name @filter(op: "one_of", value: ["$methods"]) @output
                    }
                }
            }
        }
    }
}
    "#;

    let variables = btreemap! {
        "owner" => FieldValue::String("MultiMethodOwner".into()),
        "methods" => FieldValue::List(vec![
            FieldValue::String("first".into()),
            FieldValue::String("second".into()),
        ].into()),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        method: String,
    }

    let mut results: Vec<_> = trustfall::execute_query(&schema, adapter.clone(), query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            owner: "MultiMethodOwner".into(),
            method: "first".into(),
        },
        Output {
            owner: "MultiMethodOwner".into(),
            method: "second".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// `Example` and `SameNameExample` each have a method named `method`.
/// Incorrectly deduplicating names across impls would drop one of the two owners.
#[test]
fn impl_lookup_ignores_null_and_duplicate_method_names() {
    get_test_data!(data, defaulted_trait_items_overridden_in_impls);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @output
                impl {
                    method {
                        name @filter(op: "one_of", value: ["$names"])
                    }
                }
            }
        }
    }
}
"#;
    let names = vec![None, Some("method"), Some("missing"), Some("method")];
    let mut owners: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "names" => names },
    )
    .expect("failed to query methods by name")
    .map(|row| {
        row["owner"]
            .as_str()
            .expect("missing owner name")
            .to_owned()
    })
    .collect();
    owners.sort_unstable();

    assert_eq!(owners, ["Example", "SameNameExample"]);
}

#[test]
fn impl_lookup_by_null_method_name_matches_nothing() {
    get_test_data!(data, method_lookup_optimization);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                inherent_impl {
                    method {
                        name @filter(op: "is_null") @output
                    }
                }
            }
        }
    }
}
"#;
    let mut rows = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        BTreeMap::<String, FieldValue>::new(),
    )
    .expect("failed to query impls by null method name");
    assert_eq!(rows.next(), None);
}

#[test]
fn impl_lookup_skips_impossible_c_variadic_searches_per_crate() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(baseline, method_lookup_optimization);
    get_test_data!(current, c_variadic);
    let adapter = RustdocAdapter::new(&current, Some(&baseline));
    let traced = Arc::new(TracingAdapter::new(&adapter));

    let query = r#"
{
    CrateDiff {
        baseline {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$baseline_owner"])
                    inherent_impl @fold @transform(op: "count") @output(name: "baseline_variadic") {
                        method {
                            c_variadic @filter(op: "=", value: ["$true"])
                        }
                    }
                    inherent_impl @fold @transform(op: "count") @output(name: "baseline_fixed") {
                        method {
                            c_variadic @filter(op: "=", value: ["$false"])
                        }
                    }
                }
            }
        }
        current {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$current_owner"])
                    inherent_impl @fold @transform(op: "count") @output(name: "current_variadic") {
                        method {
                            c_variadic @filter(op: "=", value: ["$true"])
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "baseline_owner" => FieldValue::from("MultiMethodOwner"),
        "current_owner" => FieldValue::from("Variadic"),
        "true" => FieldValue::Boolean(true),
        "false" => FieldValue::Boolean(false),
    };

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        baseline_variadic: u64,
        baseline_fixed: u64,
        current_variadic: u64,
    }

    let results: Vec<Output> =
        trustfall::execute_query(RustdocAdapter::schema(), traced.clone(), query, variables)
            .expect("failed to look up C-variadic methods")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    assert_eq!(
        results,
        [Output {
            baseline_variadic: 0,
            baseline_fixed: 2,
            current_variadic: 2,
        }]
    );

    // The folds count matching methods. Trustfall would still report zero
    // variadic methods on `MultiMethodOwner` if the adapter returned its impl.
    //
    // The baseline has no C-variadic functions, so the adapter should skip
    // that impl for the variadic search. Each of the other two searches
    // should return one inherent impl containing both matching methods.
    let impls: u32 = traced
        .finish()
        .calls
        .iter()
        .filter_map(|(call, summary)| match call {
            FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "ImplOwner" => {
                Some(summary.count())
            }
            _ => None,
        })
        .sum();
    assert_eq!(impls, 2);
}

#[test]
fn impl_lookup_skips_export_searches_in_crates_without_exports() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(data, function_has_body);
    let adapter = RustdocAdapter::new(&data, None);
    let traced = Arc::new(TracingAdapter::new(&adapter));
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                name @filter(op: "=", value: ["$owner"])
                inherent_impl @fold @transform(op: "count") @output(name: "exported") {
                    method {
                        export_name @filter(op: "is_not_null")
                    }
                }
                inherent_impl @fold @transform(op: "count") @output(name: "unexported") {
                    method {
                        export_name @filter(op: "is_null")
                    }
                }
            }
        }
    }
}
"#;
    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        exported: u64,
        unexported: u64,
    }

    let results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        traced.clone(),
        query,
        btreemap! { "owner" => "Foo" },
    )
    .expect("failed to query method export names")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    assert_eq!(
        results,
        [Output {
            exported: 0,
            unexported: 1,
        }]
    );

    // Trustfall would still report zero exported methods if the adapter
    // returned `impl Foo` for both searches. Only `is_null` should visit it.
    let impls: u32 = traced
        .finish()
        .calls
        .iter()
        .filter_map(|(call, summary)| match call {
            FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "ImplOwner" => {
                Some(summary.count())
            }
            _ => None,
        })
        .sum();
    assert_eq!(impls, 1);
}

#[test]
fn impl_lookup_by_method_export_name_candidates() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(baseline, function_has_body);
    get_test_data!(current, ffi_exported_functions);
    let adapter = RustdocAdapter::new(&current, Some(&baseline));
    let traced = Arc::new(TracingAdapter::new(&adapter));
    let query = r#"
{
    CrateDiff {
        baseline {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$foo"])
                    inherent_impl @fold @transform(op: "count") @output(name: "single") {
                        method {
                            export_name @filter(op: "=", value: ["$name"])
                        }
                    }
                    inherent_impl @fold @transform(op: "count") @output(name: "multiple") {
                        method {
                            export_name @filter(op: "one_of", value: ["$names"])
                        }
                    }
                    inherent_impl @fold @transform(op: "count") @output(name: "nullable") {
                        method {
                            export_name @filter(op: "one_of", value: ["$nullable_names"])
                        }
                    }
                }
            }
        }
        current {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$example"])
                    inherent_impl {
                        method {
                            export_name @filter(op: "one_of", value: ["$names"]) @output
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "foo" => FieldValue::from("Foo"),
        "example" => FieldValue::from("Example"),
        "name" => FieldValue::from("associated_fn"),
        "names" => FieldValue::from(vec!["associated_fn", "assoc_exported"]),
        "nullable_names" => FieldValue::from(vec![FieldValue::Null, FieldValue::from("associated_fn")]),
    };

    #[derive(Debug, PartialEq, Eq, PartialOrd, Ord, serde::Deserialize)]
    struct Output {
        single: u64,
        multiple: u64,
        nullable: u64,
        export_name: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(RustdocAdapter::schema(), traced.clone(), query, variables)
            .expect("failed to query methods by export name")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();
    assert_eq!(
        results,
        [
            Output {
                single: 0,
                multiple: 0,
                nullable: 1,
                export_name: "assoc_exported".into(),
            },
            Output {
                single: 0,
                multiple: 0,
                nullable: 1,
                export_name: "associated_fn".into(),
            },
        ]
    );

    // Only the list containing `null` can match the unexported method on `Foo`.
    // The two matching exports on `Example` belong to a single impl.
    let impls: u32 = traced
        .finish()
        .calls
        .iter()
        .filter_map(|(call, summary)| match call {
            FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "ImplOwner" => {
                Some(summary.count())
            }
            _ => None,
        })
        .sum();
    assert_eq!(impls, 2);
}

#[test]
fn impl_lookup_skips_impossible_non_unwinding_method_searches_per_crate() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(baseline, trait_method_requirements);
    get_test_data!(current, ffi_exported_functions);
    let adapter = RustdocAdapter::new(&current, Some(&baseline));
    let traced = Arc::new(TracingAdapter::new(&adapter));

    let query = r#"
{
    CrateDiff {
        baseline {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$baseline_owner"])
                    inherent_impl @fold @transform(op: "count") @output(name: "baseline_non_unwinding") {
                        method {
                            abi {
                                unwind @filter(op: "=", value: ["$false"])
                            }
                        }
                    }
                    inherent_impl @fold @transform(op: "count") @output(name: "baseline_unwinding") {
                        method {
                            abi {
                                unwind @filter(op: "=", value: ["$true"])
                            }
                        }
                    }
                }
            }
        }
        current {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$current_owner"])
                    inherent_impl @fold @transform(op: "count") @output(name: "current_non_unwinding") {
                        method {
                            abi {
                                unwind @filter(op: "=", value: ["$false"])
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "baseline_owner" => FieldValue::from("Foo"),
        "current_owner" => FieldValue::from("Example"),
        "true" => FieldValue::Boolean(true),
        "false" => FieldValue::Boolean(false),
    };

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        baseline_non_unwinding: u64,
        baseline_unwinding: u64,
        current_non_unwinding: u64,
    }

    let results: Vec<Output> =
        trustfall::execute_query(RustdocAdapter::schema(), traced.clone(), query, variables)
            .expect("failed to look up methods by ABI unwind support")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    assert_eq!(
        results,
        [Output {
            baseline_non_unwinding: 0,
            baseline_unwinding: 2,
            current_non_unwinding: 2,
        }]
    );

    // Both inherent methods on `Foo` permit unwinding, including the one
    // with the `"C-unwind"` ABI. Trustfall would still report the same counts
    // if the adapter returned `impl Foo` for both searches.
    //
    // Only `baseline_unwinding` should visit `impl Foo`. Both non-unwinding
    // methods on `Example` share one impl.
    let impls: u32 = traced
        .finish()
        .calls
        .iter()
        .filter_map(|(call, summary)| match call {
            FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "ImplOwner" => {
                Some(summary.count())
            }
            _ => None,
        })
        .sum();
    assert_eq!(impls, 2);
}

#[test]
fn impl_lookup_skips_impossible_target_feature_searches_per_crate() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(baseline, trait_method_requirements);
    get_test_data!(current, target_feature);
    let adapter = RustdocAdapter::new(&current, Some(&baseline));
    let traced = Arc::new(TracingAdapter::new(&adapter));

    let query = r#"
{
    CrateDiff {
        baseline {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$baseline_owner"])
                    inherent_impl @fold @transform(op: "count") @output(name: "baseline_with_features") {
                        method {
                            requires_feature @fold
                                             @transform(op: "count")
                                             @filter(op: ">", value: ["$zero"]) {
                                explicit @filter(op: "=", value: ["$true"])
                            }
                        }
                    }
                    inherent_impl @fold @transform(op: "count") @output(name: "baseline_without_features") {
                        method {
                            requires_feature @fold
                                             @transform(op: "count")
                                             @filter(op: "=", value: ["$zero"]) {
                                explicit @filter(op: "=", value: ["$true"])
                            }
                        }
                    }
                }
            }
        }
        current {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$current_owner"])
                    inherent_impl @fold @transform(op: "count") @output(name: "current_with_feature") {
                        method {
                            requires_feature {
                                name @filter(op: "=", value: ["$feature"])
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "baseline_owner" => FieldValue::from("Foo"),
        "current_owner" => FieldValue::from("Example"),
        "true" => FieldValue::Boolean(true),
        "zero" => FieldValue::Int64(0),
        "feature" => FieldValue::from("sse2"),
    };

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        baseline_with_features: u64,
        baseline_without_features: u64,
        current_with_feature: u64,
    }

    let results: Vec<Output> =
        trustfall::execute_query(RustdocAdapter::schema(), traced.clone(), query, variables)
            .expect("failed to look up methods by target feature")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    assert_eq!(
        results,
        [Output {
            baseline_with_features: 0,
            baseline_without_features: 2,
            current_with_feature: 2,
        }]
    );

    // Trustfall would still report zero for `baseline_with_features`
    // if the adapter returned `impl Foo`. Only `baseline_without_features` needs it.
    // Both matching inherent methods on `Example` share one impl.
    let impls: u32 = traced
        .finish()
        .calls
        .iter()
        .filter_map(|(call, summary)| match call {
            FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "ImplOwner" => {
                Some(summary.count())
            }
            _ => None,
        })
        .sum();
    assert_eq!(impls, 2);
}

#[test]
fn impl_lookup_includes_trait_methods_with_a_non_unwinding_abi_and_target_features() {
    get_test_data!(data, trait_method_requirements);
    let adapter = RustdocAdapter::new(&data, None);

    // A `method.name` filter for `fast` would use the method-name index
    // and bypass the ABI and target feature shortcuts.
    // The test would then pass even if either shortcut skipped trait impls.
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                impl {
                    method {
                        name @output
                        abi {
                            unwind @filter(op: "=", value: ["$false"])
                        }
                        requires_feature {
                            name @filter(op: "=", value: ["$feature"])
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "false" => FieldValue::Boolean(false),
        "feature" => FieldValue::from("sse2"),
    };
    let rows: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to query methods by ABI and target feature")
    .collect();

    assert_eq!(rows, [btreemap! { "name".into() => "fast".into() }]);
}

#[test]
fn impl_lookup_filters_by_static_and_tagged_trait_paths() {
    use super::tracer::ptrace::{FunctionCall, TracingAdapter};

    get_test_data!(data, impl_owner_instantiations);
    let adapter = RustdocAdapter::new(&data, Some(&data));
    let traced = Arc::new(TracingAdapter::new(&adapter));

    let query = r#"
{
    CrateDiff {
        baseline {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$baseline"])
                    impl {
                        implemented_trait {
                            trait {
                                trait_name: name @output
                                canonical_path {
                                    path @filter(op: "one_of", value: ["$paths"]) @tag
                                }
                            }
                        }
                    }
                }
            }
        }
        current {
            item {
                ... on ImplOwner {
                    name @filter(op: "=", value: ["$current"])
                    impl @fold @transform(op: "count") @output(name: "matching") {
                        implemented_trait {
                            trait {
                                canonical_path {
                                    path @filter(op: "=", value: ["%path"])
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "baseline" => FieldValue::from("View"),
        "current" => FieldValue::from("Slot"),
        "paths" => FieldValue::from(vec![
            vec!["core", "cmp", "PartialEq"],
            vec!["impl_owner_instantiations", "DecodeFixed"],
            // `View` implements `core::clone::Clone`. Neither path below should match it.
            vec!["core", "cmp", "Clone"],
            vec!["core", "clone"],
            // A repeated path must not produce the same impl twice.
            vec!["core", "cmp", "PartialEq"],
        ]),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        trait_name: String,
        matching: u64,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(RustdocAdapter::schema(), traced.clone(), query, variables)
            .expect("failed to compare trait impls by canonical path")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();
    assert_eq!(
        results,
        [
            Output {
                trait_name: "DecodeFixed".into(),
                matching: 4,
            },
            Output {
                trait_name: "PartialEq".into(),
                matching: 0,
            },
        ]
    );

    // Trustfall reapplies both filters, so the rows alone would also pass if
    // the adapter returned every impl. In this query the only edge from
    // `ImplOwner` is `impl`. Expect one `DecodeFixed` and one `PartialEq`
    // impl on `View`, then four `DecodeFixed` impls on `Slot`.
    let impls: u32 = traced
        .finish()
        .calls
        .iter()
        .filter_map(|(call, summary)| match call {
            FunctionCall::ResolveNeighborsInner(_, ty, _) if ty.as_ref() == "ImplOwner" => {
                Some(summary.count())
            }
            _ => None,
        })
        .sum();
    assert_eq!(impls, 6);
}

#[test]
fn optional_implemented_trait_keeps_inherent_impls_despite_trait_path_filter() {
    get_test_data!(data, method_lookup_optimization);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @filter(op: "=", value: ["$owner"])
                impl {
                    implemented_trait @optional {
                        trait {
                            canonical_path {
                                path @filter(op: "=", value: ["$path"]) @output
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let path = vec!["method_lookup_optimization".into(), "ReadFrom".into()];
    let variables = btreemap! {
        "owner" => FieldValue::from("MultiMethodOwner"),
        "path" => FieldValue::from(path.clone()),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        path: Option<Vec<String>>,
    }

    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to query optional implemented traits")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();
    assert_eq!(
        results,
        [Output { path: None }, Output { path: Some(path) }]
    );
}

/// An inherent impl has no `implemented_trait`, so the optional edge never
/// sets `%path`. Trustfall ignores filters that refer to an absent tag.
#[test]
fn missing_trait_path_tag_does_not_restrict_impl_lookup() {
    get_test_data!(data, method_lookup_optimization);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                name @filter(op: "=", value: ["$owner"])
                inherent_impl {
                    implemented_trait @optional {
                        trait {
                            canonical_path {
                                path @tag
                            }
                        }
                    }
                }
                impl {
                    implemented_trait {
                        trait {
                            name @filter(op: "=", value: ["$trait"])
                            canonical_path {
                                path @filter(op: "=", value: ["%path"]) @output
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let paths: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "owner" => "MultiMethodOwner", "trait" => "ReadFrom" },
    )
    .expect("failed to query impls with a missing path tag")
    .map(|row| row["path"].clone())
    .collect();

    let expected = FieldValue::from(vec!["method_lookup_optimization", "ReadFrom"]);
    assert_eq!(paths, [expected]);
}

#[test]
fn generic_param_positions() {
    get_test_data!(data, generic_param_positions);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on GenericItem {
                item: name @output
                # Only `Impl` is unnamed. A missing name on any other kind should fail this test.
                item_kind: __typename @filter(op: "!=", value: ["$impl_kind"]) @output

                generic_parameter {
                    name @output
                    kind: __typename @output
                    position @output
                }
            }
        }
    }
}
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();
    let top_level_variables = btreemap! { "impl_kind" => "Impl" };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        item_kind: String,
        item: String,
        name: String,
        kind: String,
        position: Option<i64>,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, top_level_variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            item_kind: "Function".into(),
            item: "function".into(),
            name: "'a".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(1),
        },
        Output {
            item_kind: "Function".into(),
            item: "function".into(),
            name: "'b".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(2),
        },
        Output {
            item_kind: "Function".into(),
            item: "function".into(),
            name: "T".into(),
            kind: "GenericTypeParameter".into(),
            position: Some(1),
        },
        Output {
            item_kind: "Function".into(),
            item: "function".into(),
            name: "U".into(),
            kind: "GenericTypeParameter".into(),
            position: Some(2),
        },
        Output {
            item_kind: "Function".into(),
            item: "function".into(),
            name: "N".into(),
            kind: "GenericConstParameter".into(),
            position: Some(3),
        },
        Output {
            item_kind: "Function".into(),
            item: "function".into(),
            name: "M".into(),
            kind: "GenericConstParameter".into(),
            position: Some(4),
        },
        Output {
            item_kind: "Function".into(),
            item: "mixed_order".into(),
            name: "'a".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(1),
        },
        Output {
            item_kind: "Function".into(),
            item: "mixed_order".into(),
            name: "'b".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(2),
        },
        Output {
            item_kind: "Function".into(),
            item: "mixed_order".into(),
            name: "T".into(),
            kind: "GenericTypeParameter".into(),
            position: Some(1),
        },
        Output {
            item_kind: "Function".into(),
            item: "mixed_order".into(),
            name: "N".into(),
            kind: "GenericConstParameter".into(),
            position: Some(2),
        },
        Output {
            item_kind: "Function".into(),
            item: "mixed_order".into(),
            name: "U".into(),
            kind: "GenericTypeParameter".into(),
            position: Some(3),
        },
        Output {
            item_kind: "Function".into(),
            item: "mixed_order".into(),
            name: "M".into(),
            kind: "GenericConstParameter".into(),
            position: Some(4),
        },
        Output {
            item_kind: "Trait".into(),
            item: "Trait".into(),
            name: "'a".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(1),
        },
        Output {
            item_kind: "Trait".into(),
            item: "Trait".into(),
            name: "T".into(),
            kind: "GenericTypeParameter".into(),
            position: Some(1),
        },
        Output {
            item_kind: "Trait".into(),
            item: "Trait".into(),
            name: "N".into(),
            kind: "GenericConstParameter".into(),
            position: Some(2),
        },
        Output {
            item_kind: "Function".into(),
            item: "impl_trait".into(),
            name: "T".into(),
            kind: "GenericTypeParameter".into(),
            position: Some(1),
        },
        Output {
            item_kind: "Function".into(),
            item: "impl_trait".into(),
            name: "U".into(),
            kind: "GenericTypeParameter".into(),
            position: Some(2),
        },
        Output {
            item_kind: "Function".into(),
            item: "impl_trait".into(),
            name: "impl Into<U>".into(),
            kind: "GenericTypeParameter".into(),
            position: None,
        },
        Output {
            item_kind: "Struct".into(),
            item: "Example".into(),
            name: "'a".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(1),
        },
        Output {
            item_kind: "Struct".into(),
            item: "Example".into(),
            name: "'b".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(2),
        },
        Output {
            item_kind: "Struct".into(),
            item: "SingleLifetimeElided".into(),
            name: "'a".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(1),
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);

    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                item: name @output
                item_kind: __typename @output

                inherent_impl {
                    generic_parameter {
                        name @output
                        kind: __typename @output
                        position @output
                    }
                }
            }
        }
    }
}
    "#;

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            item_kind: "Struct".into(),
            item: "Example".into(),
            name: "'a".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(1),
        },
        Output {
            item_kind: "Struct".into(),
            item: "Example".into(),
            name: "'b".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(2),
        },
        // `impl SingleLifetimeElided<'_>` doesn't have a generic parameter,
        // since neither implicit nor elided parameters get an entry.
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);

    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                item: name @output
                item_kind: __typename @output

                inherent_impl {
                    method {
                        method: name @output

                        generic_parameter {
                            name @output
                            kind: __typename @output
                            position @output
                        }
                    }
                }
            }
        }
    }
}
    "#;

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output2 {
        item_kind: String,
        item: String,
        method: String,
        name: String,
        kind: String,
        position: Option<i64>,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output2 {
            item_kind: "Struct".into(),
            item: "Example".into(),
            method: "elided_lifetimes".into(),
            name: "'c".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(1),
        },
        Output2 {
            item_kind: "Struct".into(),
            item: "SingleLifetimeElided".into(),
            method: "explicit_self_lifetime".into(),
            name: "'a".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(1),
        },
        Output2 {
            item_kind: "Struct".into(),
            item: "SingleLifetimeElided".into(),
            method: "explicit_self_lifetime".into(),
            name: "impl Into<&'a i64>".into(),
            kind: "GenericTypeParameter".into(),
            position: None,
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                item: name @output
                item_kind: __typename @output

                method {
                    method: name @output

                    generic_parameter {
                        name @output
                        kind: __typename @output
                        position @output
                    }
                }
            }
        }
    }
}
    "#;

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output2 {
            item_kind: "Trait".into(),
            item: "Trait".into(),
            method: "method".into(),
            name: "'b".into(),
            kind: "GenericLifetimeParameter".into(),
            position: Some(1),
        },
        Output2 {
            item_kind: "Trait".into(),
            item: "Trait".into(),
            method: "method".into(),
            name: "U".into(),
            kind: "GenericTypeParameter".into(),
            position: Some(1),
        },
        Output2 {
            item_kind: "Trait".into(),
            item: "Trait".into(),
            method: "method".into(),
            name: "V".into(),
            kind: "GenericTypeParameter".into(),
            position: Some(2),
        },
        Output2 {
            item_kind: "Trait".into(),
            item: "Trait".into(),
            method: "method".into(),
            name: "M".into(),
            kind: "GenericConstParameter".into(),
            position: Some(3),
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn enum_variant_positions() {
    get_test_data!(data, enum_variants_position);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Enum {
                    enum_name: name @output
                    variant {
                        variant_name: name @output
                        variant_position: position @output
                        variant_typename: __typename @output
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        enum_name: String,
        variant_name: String,
        variant_position: i64,
        variant_typename: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "First".into(),
            variant_position: 1,
            variant_typename: "PlainVariant".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Second".into(),
            variant_position: 2,
            variant_typename: "TupleVariant".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Third".into(),
            variant_position: 3,
            variant_typename: "StructVariant".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Fourth".into(),
            variant_position: 4,
            variant_typename: "PlainVariant".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Fifth".into(),
            variant_position: 5,
            variant_typename: "TupleVariant".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Sixth".into(),
            variant_position: 6,
            variant_typename: "StructVariant".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "A".into(),
            variant_position: 1,
            variant_typename: "PlainVariant".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "B".into(),
            variant_position: 2,
            variant_typename: "PlainVariant".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "C".into(),
            variant_position: 3,
            variant_typename: "PlainVariant".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "D".into(),
            variant_position: 4,
            variant_typename: "PlainVariant".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "E".into(),
            variant_position: 5,
            variant_typename: "PlainVariant".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn enum_variant_name_resolution_dynamic() {
    get_test_data!(data, enum_variants_position);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Enum {
                    enum_name: name @output

                    variant {
                        variant_name: name @tag @output
                    }

                    variant {
                        other_name: name @filter(op: "=", value: ["%variant_name"]) @output
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        enum_name: String,
        variant_name: String,
        other_name: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "First".into(),
            other_name: "First".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Second".into(),
            other_name: "Second".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Third".into(),
            other_name: "Third".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Fourth".into(),
            other_name: "Fourth".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Fifth".into(),
            other_name: "Fifth".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Sixth".into(),
            other_name: "Sixth".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "A".into(),
            other_name: "A".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "B".into(),
            other_name: "B".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "C".into(),
            other_name: "C".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "D".into(),
            other_name: "D".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            variant_name: "E".into(),
            other_name: "E".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn enum_variant_name_resolution_static() {
    get_test_data!(data, enum_variants_position);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Enum {
                    enum_name: name @output

                    variant {
                        name: name @filter(op: "one_of", value: ["$name"]) @output
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, Vec<&str>> =
        BTreeMap::from([("name", ["First", "Second", "Third", "A"].to_vec())]);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        enum_name: String,
        name: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            enum_name: "AllVariantTypes".into(),
            name: "First".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            name: "Second".into(),
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            name: "Third".into(),
        },
        Output {
            enum_name: "WithDiscriminants".into(),
            name: "A".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn variant_lookup_by_null_name_matches_nothing() {
    get_test_data!(data, enum_variants_position);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Enum {
                variant {
                    name @filter(op: "is_null") @output
                }
            }
        }
    }
}
"#;
    let mut rows = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        BTreeMap::<String, FieldValue>::new(),
    )
    .expect("failed to query variants by null name");
    assert_eq!(rows.next(), None);
}

#[test]
fn variant_lookup_ignores_null_and_duplicate_names_per_enum() {
    get_test_data!(data, enum_variant_imports);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Enum {
                enum_name: name @output
                variant {
                    name @filter(op: "one_of", value: ["$names"]) @output
                }
            }
        }
    }
}
"#;
    let names = vec![Some("Red"), None, Some("Cyan"), Some("Red")];

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        enum_name: String,
        name: String,
    }

    let mut results: Vec<Output> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        btreemap! { "names" => names },
    )
    .expect("failed to query enum variants by name")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();
    results.sort_unstable();
    assert_eq!(
        results,
        [
            Output {
                enum_name: "Colors".into(),
                name: "Red".into(),
            },
            Output {
                enum_name: "Primary".into(),
                name: "Red".into(),
            },
            Output {
                enum_name: "Secondary".into(),
                name: "Cyan".into(),
            },
        ]
    );
}

/// `type_generic_bounds` has fields on structs, a union, and an enum variant.
/// All three kinds of fields are represented as `StructField`.
#[test]
fn crate_item_excludes_fields() {
    get_test_data!(data, type_generic_bounds);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on StructField {
                name @output
            }
        }
    }
}
"#;
    let mut rows = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        BTreeMap::<String, FieldValue>::new(),
    )
    .expect("failed to query fields directly through Crate.item");
    assert_eq!(rows.next(), None);
}

#[test]
fn enum_struct_variant_fields() {
    get_test_data!(data, enum_variants_position);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Enum {
                    enum_name: name @output
                    variant {
                        ... on StructVariant {
                            variant_name: name @output
                            field {
                                struct_field_name: name @output
                                struct_field_position: position @output
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        enum_name: String,
        variant_name: String,
        struct_field_name: String,
        struct_field_position: i64,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Third".into(),
            struct_field_name: "x".into(),
            struct_field_position: 1,
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Third".into(),
            struct_field_name: "y".into(),
            struct_field_position: 2,
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Sixth".into(),
            struct_field_name: "name".into(),
            struct_field_position: 1,
        },
    ];

    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn enum_tuple_variant_fields() {
    get_test_data!(data, enum_variants_position);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Enum {
                    enum_name: name @output
                    variant {
                        ... on TupleVariant {
                            variant_name: name @output
                            field {
                                tuple_field_name: name @output
                                tuple_field_position: position @output
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        enum_name: String,
        variant_name: String,
        tuple_field_name: String,
        tuple_field_position: i64,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Second".into(),
            tuple_field_name: "0".into(),
            tuple_field_position: 1,
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Second".into(),
            tuple_field_name: "1".into(),
            tuple_field_position: 2,
        },
        Output {
            enum_name: "AllVariantTypes".into(),
            variant_name: "Fifth".into(),
            tuple_field_name: "0".into(),
            tuple_field_position: 1,
        },
    ];

    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn struct_field_positions() {
    get_test_data!(data, struct_fields_position);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Struct {
                    struct_name: name @output
                    struct_type @output
                    field {
                        field_name: name @output
                        field_position: position @output
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        struct_name: String,
        struct_type: String,
        field_name: String,
        field_position: i64,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            struct_name: "PlainStruct".into(),
            struct_type: "plain".into(),
            field_name: "first".into(),
            field_position: 1,
        },
        Output {
            struct_name: "PlainStruct".into(),
            struct_type: "plain".into(),
            field_name: "second".into(),
            field_position: 2,
        },
        Output {
            struct_name: "PlainStruct".into(),
            struct_type: "plain".into(),
            field_name: "third".into(),
            field_position: 3,
        },
        Output {
            struct_name: "TupleStruct".into(),
            struct_type: "tuple".into(),
            field_name: "0".into(),
            field_position: 1,
        },
        Output {
            struct_name: "TupleStruct".into(),
            struct_type: "tuple".into(),
            field_name: "1".into(),
            field_position: 2,
        },
        Output {
            struct_name: "TupleStruct".into(),
            struct_type: "tuple".into(),
            field_name: "2".into(),
            field_position: 3,
        },
        Output {
            struct_name: "ReprCStruct".into(),
            struct_type: "plain".into(),
            field_name: "a".into(),
            field_position: 1,
        },
        Output {
            struct_name: "ReprCStruct".into(),
            struct_type: "plain".into(),
            field_name: "b".into(),
            field_position: 2,
        },
        Output {
            struct_name: "ReprCStruct".into(),
            struct_type: "plain".into(),
            field_name: "c".into(),
            field_position: 3,
        },
        Output {
            struct_name: "ReprPackedStruct".into(),
            struct_type: "plain".into(),
            field_name: "x".into(),
            field_position: 1,
        },
        Output {
            struct_name: "ReprPackedStruct".into(),
            struct_type: "plain".into(),
            field_name: "y".into(),
            field_position: 2,
        },
        Output {
            struct_name: "ReprPackedStruct".into(),
            struct_type: "plain".into(),
            field_name: "z".into(),
            field_position: 3,
        },
        Output {
            struct_name: "ReprPackedWithAlignment".into(),
            struct_type: "plain".into(),
            field_name: "x".into(),
            field_position: 1,
        },
        Output {
            struct_name: "ReprPackedWithAlignment".into(),
            struct_type: "plain".into(),
            field_name: "y".into(),
            field_position: 2,
        },
        Output {
            struct_name: "ReprPackedWithAlignment".into(),
            struct_type: "plain".into(),
            field_name: "z".into(),
            field_position: 3,
        },
        Output {
            struct_name: "ReprCTupleStruct".into(),
            struct_type: "tuple".into(),
            field_name: "0".into(),
            field_position: 1,
        },
        Output {
            struct_name: "ReprCTupleStruct".into(),
            struct_type: "tuple".into(),
            field_name: "1".into(),
            field_position: 2,
        },
        Output {
            struct_name: "ReprCTupleStruct".into(),
            struct_type: "tuple".into(),
            field_name: "2".into(),
            field_position: 3,
        },
        Output {
            struct_name: "ReprTransparentStruct".into(),
            struct_type: "plain".into(),
            field_name: "inner".into(),
            field_position: 1,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn union_field_positions() {
    get_test_data!(data, union_fields_position);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Union {
                    union_name: name @output
                    field {
                        field_name: name @output
                        field_position: position @output
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        union_name: String,
        field_name: String,
        field_position: i64,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            union_name: "SimpleUnion".into(),
            field_name: "first".into(),
            field_position: 1,
        },
        Output {
            union_name: "SimpleUnion".into(),
            field_name: "second".into(),
            field_position: 2,
        },
        Output {
            union_name: "SimpleUnion".into(),
            field_name: "third".into(),
            field_position: 3,
        },
        Output {
            union_name: "UnionWithDifferentSizes".into(),
            field_name: "small".into(),
            field_position: 1,
        },
        Output {
            union_name: "UnionWithDifferentSizes".into(),
            field_name: "medium".into(),
            field_position: 2,
        },
        Output {
            union_name: "UnionWithDifferentSizes".into(),
            field_name: "large".into(),
            field_position: 3,
        },
        Output {
            union_name: "UnionWithCompoundTypes".into(),
            field_name: "int_array".into(),
            field_position: 1,
        },
        Output {
            union_name: "UnionWithCompoundTypes".into(),
            field_name: "float_array".into(),
            field_position: 2,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn non_exhaustive_attribute() {
    get_test_data!(data, non_exhaustive_attribute);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let enum_query = r#"
    {
        Crate {
            item {
                ... on Enum {
                    enum_name: name @output
                    enum_attrs: attrs @output

                    enum_attr_: attribute @optional {
                        raw: raw_attribute @output
                        content {
                            base @output
                        }
                    }

                    variant {
                        variant: name @output
                        variant_attrs: attrs @output

                        variant_attr_: attribute @optional {
                            raw: raw_attribute @output
                            content {
                                base @output
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct EnumOutput {
        enum_name: String,
        enum_attrs: Vec<String>,
        enum_attr_raw: Option<String>,
        enum_attr_base: Option<String>,
        variant: String,
        variant_attrs: Vec<String>,
        variant_attr_raw: Option<String>,
        variant_attr_base: Option<String>,
    }

    let mut results: Vec<EnumOutput> =
        trustfall::execute_query(&schema, adapter.clone(), enum_query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        EnumOutput {
            enum_name: "NonExhaustiveEnum".into(),
            enum_attrs: vec!["#[non_exhaustive]".into()],
            enum_attr_raw: Some("#[non_exhaustive]".into()),
            enum_attr_base: Some("non_exhaustive".into()),
            variant: "First".into(),
            variant_attrs: vec![],
            variant_attr_raw: None,
            variant_attr_base: None,
        },
        EnumOutput {
            enum_name: "MyEnum".into(),
            enum_attrs: vec![],
            enum_attr_raw: None,
            enum_attr_base: None,
            variant: "NonExhaustiveVariant".into(),
            variant_attrs: vec!["#[non_exhaustive]".into()],
            variant_attr_raw: Some("#[non_exhaustive]".into()),
            variant_attr_base: Some("non_exhaustive".into()),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);

    let struct_query = r#"
    {
        Crate {
            item {
                ... on Struct {
                    name @output
                    attrs @output

                    attr_: attribute @optional {
                        raw: raw_attribute @output
                        content {
                            base @output
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        attrs: Vec<String>,
        attr_raw: Option<String>,
        attr_base: Option<String>,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), struct_query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![Output {
        name: "NonExhaustive".into(),
        attrs: vec!["#[non_exhaustive]".into()],
        attr_raw: Some("#[non_exhaustive]".into()),
        attr_base: Some("non_exhaustive".into()),
    }];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Ensure that `#[derive(...)]` applies the `#[automatically_derived]` attribute,
/// since that's key for the correct behavior of some of our queries.
#[test]
fn automatically_derived() {
    get_test_data!(data, automatically_derived);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Struct {
                    impl {
                        attrs @output

                        implemented_trait {
                            instantiated_name @output
                            bare_name @filter(op: "one_of", value: ["$traits"])

                            trait {
                                canonical_path {
                                    canonical_path: path @output
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, Vec<&str>> = btreemap! {
        "traits" => vec!["Debug", "Clone", "Default", "PartialOrd", "Ord", "PartialEq", "Eq", "Hash"],
    };
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        instantiated_name: String,
        attrs: Vec<String>,
        canonical_path: Vec<String>,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            instantiated_name: "Clone".into(),
            attrs: vec!["#[automatically_derived]".into()],
            canonical_path: vec!["core".into(), "clone".into(), "Clone".into()],
        },
        Output {
            instantiated_name: "Debug".into(),
            attrs: vec!["#[automatically_derived]".into()],
            canonical_path: vec!["core".into(), "fmt".into(), "Debug".into()],
        },
        Output {
            instantiated_name: "Default".into(),
            attrs: vec!["#[automatically_derived]".into()],
            canonical_path: vec!["core".into(), "default".into(), "Default".into()],
        },
        Output {
            instantiated_name: "Eq".into(),
            attrs: vec!["#[automatically_derived]".into()],
            canonical_path: vec!["core".into(), "cmp".into(), "Eq".into()],
        },
        Output {
            instantiated_name: "Hash".into(),
            attrs: vec!["#[automatically_derived]".into()],
            canonical_path: vec!["core".into(), "hash".into(), "Hash".into()],
        },
        Output {
            instantiated_name: "Ord".into(),
            attrs: vec!["#[automatically_derived]".into()],
            canonical_path: vec!["core".into(), "cmp".into(), "Ord".into()],
        },
        Output {
            instantiated_name: "PartialEq".into(),
            attrs: vec!["#[automatically_derived]".into()],
            canonical_path: vec!["core".into(), "cmp".into(), "PartialEq".into()],
        },
        Output {
            instantiated_name: "PartialOrd".into(),
            attrs: vec!["#[automatically_derived]".into()],
            canonical_path: vec!["core".into(), "cmp".into(), "PartialOrd".into()],
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn drop_trait() {
    get_test_data!(data, drop_trait);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let query = r#"
    {
        Crate {
            item {
                ... on ImplOwner {
                    name @output

                    impl @fold @transform(op: "count") @output(name: "drop_impl_count") {
                        implemented_trait {
                            trait {
                                name @filter(op: "=", value: ["$drop"])
                                unsafe @filter(op: "=", value: ["$false"])
                                dyn_compatible @filter(op: "=", value: ["$true"])
                                canonical_path {
                                    path @filter(op: "=", value: ["$drop_path"])
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables = btreemap! {
        "drop" => FieldValue::from("Drop"),
        "drop_path" => FieldValue::from(vec!["core", "ops", "drop", "Drop"]),
        "false" => FieldValue::from(false),
        "true" => FieldValue::from(true),
    };

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        drop_impl_count: u64,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let expected_results = vec![
        Output {
            name: "EnumWithDrop".into(),
            drop_impl_count: 1,
        },
        Output {
            name: "EnumWithDropField".into(),
            drop_impl_count: 0,
        },
        Output {
            name: "PlainEnum".into(),
            drop_impl_count: 0,
        },
        Output {
            name: "ShadowDropEnum".into(),
            drop_impl_count: 0,
        },
        Output {
            name: "StructWithDrop".into(),
            drop_impl_count: 1,
        },
    ];

    similar_asserts::assert_eq!(expected_results, results);
}

/// Filtering by the built-in `Drop` path can skip the local impl before
/// traversing `ImplementedTrait.trait`. Matching the local path checks
/// that this edge resolves `shadow::Drop` to its own definition.
#[test]
fn impl_lookup_by_trait_path_finds_local_drop() {
    get_test_data!(data, drop_trait);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                name @output
                impl {
                    implemented_trait {
                        trait {
                            canonical_path {
                                path @filter(op: "=", value: ["$local_drop"])
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! { "local_drop" => vec!["drop_trait", "shadow", "Drop"] };
    let owners: Vec<_> = trustfall::execute_query(
        RustdocAdapter::schema(),
        Arc::new(&adapter),
        query,
        variables,
    )
    .expect("failed to query the local Drop impl")
    .map(|row| row["name"].clone())
    .collect();
    assert_eq!(owners, [FieldValue::from("ShadowDropEnum")]);
}

/// Built-in supertraits expose all three sealing properties: `Sized` is sealed,
/// while the other manually inlined built-in traits are unsealed.
#[test]
fn builtin_trait_sealing_through_supertraits() {
    get_test_data!(data, builtin_trait_sealing);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        path: Vec<String>,
        unconditionally_sealed: bool,
        sealed: bool,
        public_api_sealed: bool,
    }

    let query = r#"
    {
        Crate {
            item {
                ... on Trait {
                    owner: name @output
                    supertrait {
                        trait {
                            unconditionally_sealed @output
                            sealed @output
                            public_api_sealed @output
                            canonical_path {
                                path @output
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let mut expected_results = vec![
        Output {
            owner: "DerivedSupertraits".into(),
            path: ["core", "clone", "Clone"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "DerivedSupertraits".into(),
            path: ["core", "marker", "Copy"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "DerivedSupertraits".into(),
            path: ["core", "fmt", "Debug"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "DerivedSupertraits".into(),
            path: ["core", "cmp", "PartialEq"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "DerivedSupertraits".into(),
            path: ["core", "cmp", "Eq"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "DerivedSupertraits".into(),
            path: ["core", "cmp", "PartialOrd"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "DerivedSupertraits".into(),
            path: ["core", "cmp", "Ord"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "DerivedSupertraits".into(),
            path: ["core", "hash", "Hash"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "AutoSupertraits".into(),
            path: ["core", "marker", "Send"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "AutoSupertraits".into(),
            path: ["core", "marker", "Sync"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "AutoSupertraits".into(),
            path: ["core", "marker", "Unpin"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "AutoSupertraits".into(),
            path: ["core", "panic", "unwind_safe", "UnwindSafe"]
                .map(String::from)
                .into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "AutoSupertraits".into(),
            path: ["core", "panic", "unwind_safe", "RefUnwindSafe"]
                .map(String::from)
                .into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "DropSupertrait".into(),
            path: ["core", "ops", "drop", "Drop"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "SizedSupertrait".into(),
            path: ["core", "marker", "Sized"].map(String::from).into(),
            unconditionally_sealed: true,
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            owner: "Clone".into(),
            path: ["builtin_trait_sealing", "private", "Sealed"]
                .map(String::from)
                .into(),
            unconditionally_sealed: true,
            sealed: true,
            public_api_sealed: true,
        },
    ];

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Derived, automatic, and explicit implementations expose unsealed built-in traits
/// through the `implemented_trait` edge.
#[test]
fn builtin_trait_sealing_through_implemented_traits() {
    get_test_data!(data, builtin_trait_sealing);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        path: Vec<String>,
        unconditionally_sealed: bool,
        sealed: bool,
        public_api_sealed: bool,
    }

    let query = r#"
    {
        Crate {
            item {
                ... on ImplOwner {
                    owner: name @output
                    impl {
                        implemented_trait {
                            trait {
                                name @filter(op: "one_of", value: ["$impl_traits"])
                                unconditionally_sealed @output
                                sealed @output
                                public_api_sealed @output
                                canonical_path {
                                    path @output
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables = btreemap! {
        "impl_traits" => FieldValue::from(vec!["Clone", "Send", "Drop"]),
    };

    let mut expected_results = vec![
        Output {
            owner: "Derived".into(),
            path: ["core", "clone", "Clone"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "Derived".into(),
            path: ["core", "marker", "Send"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "Dropped".into(),
            path: ["core", "ops", "drop", "Drop"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "Dropped".into(),
            path: ["core", "marker", "Send"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
    ];

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Generic bounds expose the same sealing properties as other trait references,
/// including the distinction between sealed `Sized` and unsealed `Clone`.
#[test]
fn builtin_trait_sealing_through_generic_bounds() {
    get_test_data!(data, builtin_trait_sealing);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        path: Vec<String>,
        unconditionally_sealed: bool,
        sealed: bool,
        public_api_sealed: bool,
    }

    let query = r#"
    {
        Crate {
            item {
                ... on Function {
                    owner: name @output
                    generic_parameter {
                        ... on GenericTypeParameter {
                            type_bound {
                                trait {
                                    unconditionally_sealed @output
                                    sealed @output
                                    public_api_sealed @output
                                    canonical_path {
                                        path @output
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let mut expected_results = vec![
        Output {
            owner: "generic_bounds".into(),
            path: ["core", "clone", "Clone"].map(String::from).into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "generic_bounds".into(),
            path: ["core", "marker", "Sized"].map(String::from).into(),
            unconditionally_sealed: true,
            sealed: true,
            public_api_sealed: true,
        },
    ];

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Built-in supertraits do not themselves seal local traits, even for `Sized`.
/// Local traits named `Clone` or `Sized` retain their own sealing classification.
#[test]
fn builtin_trait_sealing_of_local_traits() {
    get_test_data!(data, builtin_trait_sealing);
    let adapter = RustdocAdapter::new(&data, None);
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        path: Vec<String>,
        unconditionally_sealed: bool,
        sealed: bool,
        public_api_sealed: bool,
    }

    let query = r#"
    {
        Crate {
            item {
                ... on Trait {
                    owner: name @output
                    unconditionally_sealed @output
                    sealed @output
                    public_api_sealed @output
                    canonical_path {
                        path @output
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let mut expected_results = vec![
        Output {
            owner: "DerivedSupertraits".into(),
            path: ["builtin_trait_sealing", "DerivedSupertraits"]
                .map(String::from)
                .into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "AutoSupertraits".into(),
            path: ["builtin_trait_sealing", "AutoSupertraits"]
                .map(String::from)
                .into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "DropSupertrait".into(),
            path: ["builtin_trait_sealing", "DropSupertrait"]
                .map(String::from)
                .into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "SizedSupertrait".into(),
            path: ["builtin_trait_sealing", "SizedSupertrait"]
                .map(String::from)
                .into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
        Output {
            owner: "Sealed".into(),
            path: ["builtin_trait_sealing", "private", "Sealed"]
                .map(String::from)
                .into(),
            unconditionally_sealed: true,
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            owner: "Clone".into(),
            path: ["builtin_trait_sealing", "shadow", "Clone"]
                .map(String::from)
                .into(),
            unconditionally_sealed: true,
            sealed: true,
            public_api_sealed: true,
        },
        Output {
            owner: "Sized".into(),
            path: ["builtin_trait_sealing", "shadow", "Sized"]
                .map(String::from)
                .into(),
            unconditionally_sealed: false,
            sealed: false,
            public_api_sealed: false,
        },
    ];

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn struct_repr_attributes() {
    get_test_data!(data, struct_fields_position);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Struct {
                    name @output
                    attrs @output

                    attr_: attribute {
                        raw: raw_attribute @output
                        content {
                            base @filter(op: "=", value: ["$repr"])
                            argument {
                                repr_kind: base @output
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = btreemap! {
        "repr" => "repr"
    };
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        attrs: Vec<String>,
        attr_raw: String,
        attr_repr_kind: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "ReprCStruct".into(),
            attrs: vec!["#[repr(C)]".into()],
            attr_raw: "#[repr(C)]".into(),
            attr_repr_kind: "C".into(),
        },
        Output {
            name: "ReprPackedStruct".into(),
            attrs: vec!["#[repr(packed(1))]".into()],
            attr_raw: "#[repr(packed(1))]".into(),
            attr_repr_kind: "packed".into(),
        },
        Output {
            name: "ReprPackedWithAlignment".into(),
            attrs: vec!["#[repr(packed(2))]".into()],
            attr_raw: "#[repr(packed(2))]".into(),
            attr_repr_kind: "packed".into(),
        },
        Output {
            name: "ReprCTupleStruct".into(),
            attrs: vec!["#[repr(C)]".into()],
            attr_raw: "#[repr(C)]".into(),
            attr_repr_kind: "C".into(),
        },
        Output {
            name: "ReprTransparentStruct".into(),
            attrs: vec!["#[repr(transparent)]".into()],
            attr_raw: "#[repr(transparent)]".into(),
            attr_repr_kind: "transparent".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn enum_repr_attributes() {
    get_test_data!(data, enum_discriminants);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Enum {
                    name @output
                    attrs @output

                    attr_: attribute {
                        raw: raw_attribute @output
                        content {
                            base @filter(op: "=", value: ["$repr"])
                            argument {
                                repr_kind: base @output
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = btreemap! {
        "repr" => "repr"
    };
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        attrs: Vec<String>,
        attr_raw: String,
        attr_repr_kind: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            name: "A".into(),
            attrs: vec!["#[repr(C)]".into()],
            attr_raw: "#[repr(C)]".into(),
            attr_repr_kind: "C".into(),
        },
        Output {
            name: "FieldlessWithDiscrimants".into(),
            attrs: vec!["#[repr(u8)]".into()],
            attr_raw: "#[repr(u8)]".into(),
            attr_repr_kind: "u8".into(),
        },
        Output {
            name: "FieldlessWithExplicitDiscriminants".into(),
            attrs: vec!["#[repr(u8)]".into()],
            attr_raw: "#[repr(u8)]".into(),
            attr_repr_kind: "u8".into(),
        },
        Output {
            name: "Fieldful".into(),
            attrs: vec!["#[repr(C, i64)]".into()],
            attr_raw: "#[repr(C, i64)]".into(),
            attr_repr_kind: "C".into(),
        },
        Output {
            name: "Fieldful".into(),
            attrs: vec!["#[repr(C, i64)]".into()],
            attr_raw: "#[repr(C, i64)]".into(),
            attr_repr_kind: "i64".into(),
        },
        Output {
            name: "Pathological".into(),
            attrs: vec!["#[repr(i128)]".into()],
            attr_raw: "#[repr(i128)]".into(),
            attr_repr_kind: "i128".into(),
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn method_self_receiver() {
    get_test_data!(data, method_self_receivers);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
    {
        Crate {
            item {
                ... on Struct {
                    struct_name: name @output
                    attrs @output

                    inherent_impl {
                        method {
                            method_name: name @output
                            receiver {
                                by_value @output
                                by_reference @output
                                by_mut_reference @output
                                kind @output
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let variables: BTreeMap<&str, &str> = BTreeMap::new();
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        struct_name: String,
        method_name: String,
        by_value: bool,
        by_reference: bool,
        by_mut_reference: bool,
        kind: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    let mut expected_results = vec![
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_explicit_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_ref".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref_to_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "&Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref_to_mut_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "&mut Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_ref_to_ref".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "&Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_ref_to_mut_ref".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "&mut Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref_to_nested_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "&&Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_value".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_value".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_const_pointer".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "*const Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_pointer".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "*mut Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_const_pointer_to_nested_ref".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "*const &&mut Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_const_pointer_to_ref".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "*const &Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_pointer_to_mut_ref".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "*mut &mut Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref_to_const_pointer".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "*const Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_ref_to_mut_pointer".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "*mut Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_nested_pointer".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "*const *mut Self".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_boxed_pointer".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<*const Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_pinned_mut_ref".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Pin<&mut Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref_pinned_mut_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Pin<&mut Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref_pinned_mut_ref_lifetime".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Pin<&mut Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_ref_pinned_mut_ref".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "Pin<&mut Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_ref_pinned_mut_ref_lifetime".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "Pin<&mut Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_boxed_value".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref_boxed_value".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_ref_boxed_value".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_rc_value".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Rc<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref_rc_value".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Rc<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_ref_rc_value".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "Rc<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_arc_value".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Arc<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_ref_arc_value".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Arc<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_mut_ref_arc_value".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "Arc<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_box_of_rc_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Rc<Box<Self>>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_renamed_rc_box".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Rc<Box<Self>>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_custom_receiver_value".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "CustomReceiver<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_other_receiver_value".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "CustomReceiver<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_custom_receiver_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "CustomReceiver<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_custom_receiver_mut_ref".into(),
            by_value: false,
            by_reference: false,
            by_mut_reference: true,
            kind: "CustomReceiver<Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_custom_receiver_with_ref_self".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "CustomReceiver<&Self>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_dyn_read_send_pointer_tag".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, *const (dyn Read + Send)>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_dyn_read_lifetime_ref_tag".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, &(dyn Read + 'a)>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_pinned_box".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Pin<Box<Self>>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_pinned_ref_arc".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Pin<&Arc<Self>>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_renamed_pinned_arc".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Pin<&Arc<Self>>".into(),
        },
        Output {
            struct_name: "Example".into(),
            method_name: "by_runtime_handle".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "<Threaded as Runtime>::Handle".into(),
        },
        Output {
            struct_name: "GenericExample".into(),
            method_name: "by_generic_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Self".into(),
        },
        Output {
            struct_name: "GenericExample".into(),
            method_name: "by_generic_value".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Self".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_boxed_reexport".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_concrete_ref".into(),
            by_value: false,
            by_reference: true,
            by_mut_reference: false,
            kind: "Self".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_other_instantiation".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "CustomReceiver<Reader<u16>>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_rows".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_callback".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_boxed_dyn_read".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_dyn_write_tag".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, Reader<Box<dyn Write + 'static>>>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_projected_handle".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_local_tag".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, Reader<<Local as Runtime>::Handle>>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_fixed_capacity_tag".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, Reader<u8, 8>>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_explicit_defaults".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Reader".into(),
            method_name: "by_omitted_const".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Tagged".into(),
            method_name: "by_boxed_self".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Tagged".into(),
            method_name: "by_omitted_tag".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Tagged".into(),
            method_name: "by_explicit_tag".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Tagged".into(),
            method_name: "by_other_tag".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, Tagged<Vec<T>, T>>".into(),
        },
        Output {
            struct_name: "Chain".into(),
            method_name: "by_chained_defaults".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Batch".into(),
            method_name: "by_explicit_row".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Batch".into(),
            method_name: "by_explicit_rows".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "Batch".into(),
            method_name: "by_other_element".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, Batch<Option<A>, Vec<A>>>".into(),
        },
        Output {
            struct_name: "Batch".into(),
            method_name: "by_other_container".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, Batch<Option<A>, Option<Option<A>>>>".into(),
        },
        Output {
            struct_name: "Stream".into(),
            method_name: "by_capacity".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, Stream<Reader<Vec<u8>, 8>>>".into(),
        },
        Output {
            struct_name: "BorrowedPair".into(),
            method_name: "by_default_object_lifetimes".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, BorrowedPair<'a, *mut dyn Read, *mut dyn Read>>".into(),
        },
        Output {
            struct_name: "BorrowedPair".into(),
            method_name: "by_named_object_lifetimes".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Box<Self>".into(),
        },
        Output {
            struct_name: "View".into(),
            method_name: "by_named_lifetime".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, Self>".into(),
        },
        Output {
            struct_name: "View".into(),
            method_name: "by_inferred_lifetime".into(),
            by_value: true,
            by_reference: false,
            by_mut_reference: false,
            kind: "Tagged<Self, View<'_>>".into(),
        },
    ];
    expected_results.sort_unstable();
    similar_asserts::assert_eq!(expected_results, results);
}

/// Rustdoc can print the two different frame sizes in `by_checksummed_tag` identically.
/// Filter for `Tagged<Self, Self>` so that wrongly equating them would select that method
/// along with `by_same_size`, which repeats the impl's const parameter.
#[test]
fn method_self_receiver_with_const_expression_tag() {
    get_test_data!(data, method_self_receivers);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Enum {
                inherent_impl {
                    method {
                        name @output
                        receiver {
                            kind @filter(op: "=", value: ["$kind"])
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! { "kind" => "Tagged<Self, Self>" };
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    let results: Vec<_> = trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
        .expect("failed to run query")
        .collect();
    assert_eq!(
        results,
        vec![btreemap! { Arc::from("name") => FieldValue::from("by_same_size") }],
    );
}

/// Looking up the inherited or blanket method through `Example` must preserve the
/// `Example` tag from its declaration. Check only the suffix on the impl method
/// because rustdoc can spell the blanket receiver's first argument as `Self` or `T`.
#[test]
fn method_self_receiver_on_default_and_blanket_trait_methods() {
    get_test_data!(data, method_self_receivers);
    let adapter = RustdocAdapter::new(&data, None);
    let query = r#"
{
    Crate {
        item {
            ... on Struct {
                name @filter(op: "=", value: ["$owner"])

                impl {
                    implemented_trait {
                        trait_name: bare_name @filter(op: "one_of", value: ["$traits"]) @output
                        trait {
                            method {
                                receiver {
                                    declared_kind: kind @output
                                }
                            }
                        }
                    }
                    method {
                        receiver {
                            kind @filter(op: "has_suffix", value: ["$tag"])
                        }
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "owner" => FieldValue::from("Example"),
        "traits" => FieldValue::from(vec!["BlanketRead", "TaggedRead"]),
        "tag" => FieldValue::from(", Example>"),
    };
    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        trait_name: String,
        declared_kind: String,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, Arc::new(&adapter), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                trait_name: "BlanketRead".into(),
                declared_kind: "Tagged<Self, Example>".into(),
            },
            Output {
                trait_name: "TaggedRead".into(),
                declared_kind: "Tagged<Self, Example>".into(),
            },
        ],
        results
    );
}

#[test]
fn generic_type_param_maybe_sized() {
    get_test_data!(data, generic_type_param_maybe_sized);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let top_level_query = r#"
{
    Crate {
        item {
            ... on GenericItem {
                # Only `Impl` is unnamed. A missing name on any other kind should fail this test.
                __typename @filter(op: "!=", value: ["$impl_kind"])
                name @output
                name @filter(op: "!=", value: ["$method_name"])

                generic_parameter {
                    ... on GenericTypeParameter {
                        generic_name: name @output
                        maybe_sized @output
                    }
                }
            }
        }
    }
}
"#;
    let impl_query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                inherent_impl {
                    generic_parameter {
                        ... on GenericTypeParameter {
                            generic_name: name @output
                            maybe_sized @output
                        }
                    }

                    method {
                        name @output
                    }
                }
            }
        }
    }
}
"#;
    let impl_owner_methods_query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                inherent_impl {
                    method {
                        name @output

                        generic_parameter {
                            ... on GenericTypeParameter {
                                generic_name: name @output
                                maybe_sized @output
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let trait_methods_query = r#"
{
    Crate {
        item {
            ... on Trait {
                method {
                    name @output

                    generic_parameter {
                        ... on GenericTypeParameter {
                            generic_name: name @output
                            maybe_sized @output
                        }
                    }
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, i64> = BTreeMap::default();
    let top_level_variables = btreemap! { "impl_kind" => "Impl", "method_name" => "method" };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        generic_name: String,
        maybe_sized: bool,
    }

    let mut results: Vec<Output> = trustfall::execute_query(
        &schema,
        adapter.clone(),
        top_level_query,
        top_level_variables,
    )
    .expect("failed to run top level query")
    .chain(
        trustfall::execute_query(&schema, adapter.clone(), impl_query, variables.clone())
            .expect("failed to run impl query"),
    )
    .chain(
        trustfall::execute_query(
            &schema,
            adapter.clone(),
            impl_owner_methods_query,
            variables.clone(),
        )
        .expect("failed to run impl owners query"),
    )
    .chain(
        trustfall::execute_query(
            &schema,
            adapter.clone(),
            trait_methods_query,
            variables.clone(),
        )
        .expect("failed to run trait methods query"),
    )
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();

    // Ensure that the results are in sorted order, and also that the aggregated bounds are sorted.
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "GenericStruct".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "GenericStruct".into(),
            generic_name: "U".into(),
            maybe_sized: false,
        },
        Output {
            name: "GenericStruct".into(),
            generic_name: "V".into(),
            maybe_sized: false,
        },
        Output {
            name: "GenericEnum".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "GenericEnum".into(),
            generic_name: "U".into(),
            maybe_sized: false,
        },
        Output {
            name: "GenericEnum".into(),
            generic_name: "V".into(),
            maybe_sized: false,
        },
        Output {
            name: "GenericUnion".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "GenericUnion".into(),
            generic_name: "U".into(),
            maybe_sized: false,
        },
        Output {
            name: "GenericUnion".into(),
            generic_name: "V".into(),
            maybe_sized: false,
        },
        Output {
            name: "GenericTrait".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "GenericTrait".into(),
            generic_name: "U".into(),
            maybe_sized: false,
        },
        Output {
            name: "GenericTrait".into(),
            generic_name: "V".into(),
            maybe_sized: false,
        },
        Output {
            name: "trait_method".into(),
            generic_name: "W".into(),
            maybe_sized: true,
        },
        Output {
            name: "trait_method".into(),
            generic_name: "X".into(),
            maybe_sized: false,
        },
        Output {
            name: "trait_method".into(),
            generic_name: "Y".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn1".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "generic_fn1".into(),
            generic_name: "U".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn1".into(),
            generic_name: "V".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn2".into(),
            generic_name: "T".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn3".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "generic_fn3a".into(),
            generic_name: "T".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn4".into(),
            generic_name: "T".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn5".into(),
            generic_name: "T".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn6".into(),
            generic_name: "T".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn7".into(),
            generic_name: "T".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn7a".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "generic_fn8".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "generic_fn8".into(),
            generic_name: "U".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn8".into(),
            generic_name: "V".into(),
            maybe_sized: false,
        },
        Output {
            name: "generic_fn9".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "impl_trait".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "impl_trait".into(),
            generic_name: "U".into(),
            maybe_sized: false,
        },
        Output {
            name: "impl_trait".into(),
            generic_name: "V".into(),
            maybe_sized: false,
        },
        Output {
            name: "impl_trait".into(),
            generic_name: "impl GenericTrait<T, U, V>".into(),
            maybe_sized: false,
        },
        Output {
            name: "impl_trait2".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "impl_trait2".into(),
            generic_name: "U".into(),
            maybe_sized: false,
        },
        Output {
            name: "impl_trait2".into(),
            generic_name: "V".into(),
            maybe_sized: false,
        },
        Output {
            name: "impl_trait2".into(),
            generic_name: "impl GenericTrait<T, U, V> + ?core::marker::Sized".into(),
            maybe_sized: true,
        },
        Output {
            name: "generic_method".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "generic_method".into(),
            generic_name: "U".into(),
            maybe_sized: false,
        },
        Output {
            name: "ImplNarrowing".into(),
            generic_name: "T".into(),
            maybe_sized: true,
        },
        Output {
            name: "taking_sized_t".into(),
            generic_name: "T".into(),
            maybe_sized: false,
        },
        Output {
            name: "ImplicitlySized".into(),
            generic_name: "T".into(),
            // See the note in the test crate.
            // Our `maybe_sized` analysis is local, which believes this to be `true`.
            // A smarter, global analysis would actually determine the correct answer is `false`.
            maybe_sized: true,
        },
        Output {
            name: "ImplicitlySizedFromBuiltInTrait".into(),
            generic_name: "T".into(),
            // See the note in the test crate.
            // Our `maybe_sized` analysis is local, which believes this to be `true`.
            // A smarter, global analysis would actually determine the correct answer is `false`.
            maybe_sized: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn rustdoc_ffi_exported_functions() {
    get_test_data!(data, ffi_exported_functions);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        ffi_exported_function {
            name @output
            export_name @output

            abi {
                abi: raw_name @output
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        export_name: String,
        abi: String,
    }

    let mut expected_results = vec![
        Output {
            name: "top_level_no_mangle_fn".into(),
            export_name: "top_level_no_mangle_fn".into(),
            abi: "C".into(),
        },
        Output {
            name: "top_level_export_name_fn".into(),
            export_name: "exported".into(),
            abi: "C-unwind".into(),
        },
        Output {
            name: "associated_fn".into(),
            export_name: "associated_fn".into(),
            abi: "C".into(),
        },
        Output {
            name: "assoc_exported_fn".into(),
            export_name: "assoc_exported".into(),
            abi: "C-unwind".into(),
        },
        Output {
            name: "method".into(),
            export_name: "method".into(),
            abi: "C".into(),
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results,);
}

#[test]
fn rustdoc_method_export_name() {
    get_test_data!(data, ffi_exported_functions);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                owner: name @output

                inherent_impl {
                    method {
                        name @output
                        export_name @filter(op: "is_not_null") @output

                        abi {
                            abi: raw_name @output
                        }
                    }
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        name: String,
        export_name: String,
        abi: String,
    }

    let mut expected_results = vec![
        Output {
            owner: "Example".into(),
            name: "associated_fn".into(),
            export_name: "associated_fn".into(),
            abi: "C".into(),
        },
        Output {
            owner: "Example".into(),
            name: "assoc_exported_fn".into(),
            export_name: "assoc_exported".into(),
            abi: "C-unwind".into(),
        },
        Output {
            owner: "Example".into(),
            name: "method".into(),
            export_name: "method".into(),
            abi: "C".into(),
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results,);
}

#[test]
fn target_feature() {
    get_test_data!(data, target_feature);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let top_level_query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                requires_feature {
                    feature: name @output
                    explicit @output
                    globally_enabled @output
                }
            }
        }
    }
}
"#;
    let impl_owner_inherent_methods = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                inherent_impl {
                    method {
                        name @output

                        requires_feature {
                            feature: name @output
                            explicit @output
                            globally_enabled @output
                        }
                    }
                }
            }
        }
    }
}
"#;
    let trait_methods_query = r#"
{
    Crate {
        item {
            ... on Trait {
                method {
                    name @output

                    requires_feature {
                        feature: name @output
                        explicit @output
                        globally_enabled @output
                    }
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, i64> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        feature: String,
        explicit: bool,
        globally_enabled: bool,
    }

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), top_level_query, variables.clone())
            .expect("failed to run top level query")
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    impl_owner_inherent_methods,
                    variables.clone(),
                )
                .expect("failed to run impl owner inherent methods query"),
            )
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    trait_methods_query,
                    variables.clone(),
                )
                .expect("failed to run trait methods query"),
            )
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();

    // Ensure that the results are in sorted order, and also that the aggregated bounds are sorted.
    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "top_level_fn".into(),
            feature: "sse2".into(),
            explicit: true,
            globally_enabled: true,
        },
        Output {
            name: "top_level_fn".into(),
            feature: "avx".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "top_level_fn".into(),
            feature: "sse".into(),
            explicit: false,
            globally_enabled: true,
        },
        Output {
            name: "top_level_fn".into(),
            feature: "sse3".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "top_level_fn".into(),
            feature: "sse4.1".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "top_level_fn".into(),
            feature: "sse4.2".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "top_level_fn".into(),
            feature: "ssse3".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "unsafe_top_level_fn".into(),
            feature: "sse2".into(),
            explicit: true,
            globally_enabled: true,
        },
        Output {
            name: "unsafe_top_level_fn".into(),
            feature: "avx".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "unsafe_top_level_fn".into(),
            feature: "avx2".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "unsafe_top_level_fn".into(),
            feature: "sse".into(),
            explicit: false,
            globally_enabled: true,
        },
        Output {
            name: "unsafe_top_level_fn".into(),
            feature: "sse3".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "unsafe_top_level_fn".into(),
            feature: "sse4.1".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "unsafe_top_level_fn".into(),
            feature: "sse4.2".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "unsafe_top_level_fn".into(),
            feature: "ssse3".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "implies_avx".into(),
            feature: "sse2".into(),
            explicit: true,
            globally_enabled: true,
        },
        Output {
            name: "implies_avx".into(),
            feature: "avx2".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "implies_avx".into(),
            feature: "avx".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "implies_avx".into(),
            feature: "sse".into(),
            explicit: false,
            globally_enabled: true,
        },
        Output {
            name: "implies_avx".into(),
            feature: "sse3".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "implies_avx".into(),
            feature: "sse4.1".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "implies_avx".into(),
            feature: "sse4.2".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "implies_avx".into(),
            feature: "ssse3".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "struct_method".into(),
            feature: "sse2".into(),
            explicit: true,
            globally_enabled: true,
        },
        Output {
            name: "struct_method".into(),
            feature: "avx".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "struct_method".into(),
            feature: "avx2".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "struct_method".into(),
            feature: "sse".into(),
            explicit: false,
            globally_enabled: true,
        },
        Output {
            name: "struct_method".into(),
            feature: "sse3".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "struct_method".into(),
            feature: "sse4.1".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "struct_method".into(),
            feature: "sse4.2".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "struct_method".into(),
            feature: "ssse3".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "unsafe_struct_method".into(),
            feature: "sse2".into(),
            explicit: true,
            globally_enabled: true,
        },
        Output {
            name: "unsafe_struct_method".into(),
            feature: "sse".into(),
            explicit: false,
            globally_enabled: true,
        },
        Output {
            name: "defaulted_trait_method".into(),
            feature: "sse".into(),
            explicit: false,
            globally_enabled: true,
        },
        Output {
            name: "defaulted_trait_method".into(),
            feature: "sse2".into(),
            explicit: true,
            globally_enabled: true,
        },
        Output {
            name: "multiple_attrs".into(),
            feature: "bmi1".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "multiple_attrs".into(),
            feature: "bmi2".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "multiple_enable_clauses".into(),
            feature: "bmi1".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "multiple_enable_clauses".into(),
            feature: "bmi2".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "globally_enabled_features_are_still_listed".into(),
            feature: "sse".into(),
            explicit: true,
            globally_enabled: true,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);

    let impl_owner_impld_methods = r#"
    {
        Crate {
            item {
                ... on ImplOwner {
                    impl {
                        implemented_trait {
                            bare_name @filter(op: "=", value: ["$trait_name"])
                        }

                        method {
                            name @output

                            requires_feature {
                                feature: name @output
                                explicit @output
                                globally_enabled @output
                            }
                        }
                    }
                }
            }
        }
    }
    "#;

    let mut trait_impl_variables: BTreeMap<&str, &str> = BTreeMap::default();
    trait_impl_variables.insert("trait_name", "Trait");

    let mut results: Vec<Output> = trustfall::execute_query(
        &schema,
        adapter.clone(),
        impl_owner_impld_methods,
        trait_impl_variables,
    )
    .expect("failed to run impl owner impld methods query")
    .map(|row| row.try_into_struct().expect("shape mismatch"))
    .collect();

    results.sort_unstable();

    // We write the results in the order the items appear in the test file,
    // and sort them afterward in order to compare with the (sorted) query results.
    // This makes it easier to verify that the expected data here is correct
    // by reading it side-by-side with the file.
    let mut expected_results = vec![
        Output {
            name: "defaulted_trait_method".into(),
            feature: "sse2".into(),
            explicit: true,
            globally_enabled: true,
        },
        Output {
            name: "defaulted_trait_method".into(),
            feature: "avx".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "defaulted_trait_method".into(),
            feature: "avx2".into(),
            explicit: true,
            globally_enabled: false,
        },
        Output {
            name: "defaulted_trait_method".into(),
            feature: "sse".into(),
            explicit: false,
            globally_enabled: true,
        },
        Output {
            name: "defaulted_trait_method".into(),
            feature: "sse3".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "defaulted_trait_method".into(),
            feature: "sse4.1".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "defaulted_trait_method".into(),
            feature: "sse4.2".into(),
            explicit: false,
            globally_enabled: false,
        },
        Output {
            name: "defaulted_trait_method".into(),
            feature: "ssse3".into(),
            explicit: false,
            globally_enabled: false,
        },
    ];
    expected_results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn feature_not_on_our_target_triple() {
    get_test_data!(data, feature_not_on_our_target_triple);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                requires_feature {
                    feature: name @output
                    explicit @filter(op: "=", value: ["$true"])
                    globally_enabled @output
                    valid_for_current_target @output
                }
            }
        }
    }
}
"#;

    let mut variables: BTreeMap<&str, bool> = BTreeMap::default();
    variables.insert("true", true);

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        feature: String,
        globally_enabled: bool,
        valid_for_current_target: bool,
    }

    let mut expected_results = vec![
        Output {
            name: "safe_fn".into(),
            feature: "leoncasa".into(),
            globally_enabled: false,
            valid_for_current_target: false,
        },
        Output {
            name: "unsafe_fn".into(),
            feature: "leoncasa".into(),
            globally_enabled: false,
            valid_for_current_target: false,
        },
        Output {
            name: "impossible_to_satisfy".into(),
            feature: "leoncasa".into(),
            globally_enabled: false,
            valid_for_current_target: false,
        },
        Output {
            name: "impossible_to_satisfy".into(),
            feature: "avx2".into(),
            globally_enabled: false,
            valid_for_current_target: cfg!(target_arch = "x86_64"),
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results,);
}

#[test]
fn function_parameters() {
    get_test_data!(data, function_params_and_return_value);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let functions_query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                parameter @fold {
                    params: name @output
                }
            }
        }
    }
}
"#;
    let methods_query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                inherent_impl {
                    method {
                        name @output

                        parameter @fold {
                            params: name @output
                        }
                    }
                }
            }
        }
    }
}
"#;
    let trait_methods_query = r#"
{
    Crate {
        item {
            ... on Trait {
                method {
                    name @output

                    parameter @fold {
                        params: name @output
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, bool> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        params: Vec<String>,
    }

    let mut expected_results = vec![
        Output {
            name: "add".into(),
            params: vec!["left".into(), "right".into()],
        },
        Output {
            name: "fn_returns_nothing".into(),
            params: vec![],
        },
        Output {
            name: "concrete_types".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "generic_identity".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "lifetime_ref".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "two_lifetimes".into(),
            params: vec!["first".into(), "second".into()],
        },
        Output {
            name: "const_array".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "path_types".into(),
            params: vec!["value".into(), "values".into()],
        },
        Output {
            name: "lifetime_const_path_args".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "composite_types".into(),
            params: vec!["tuple".into(), "raw".into()],
        },
        Output {
            name: "function_pointer".into(),
            params: vec!["callback".into()],
        },
        Output {
            name: "function_pointer_nested_generics".into(),
            params: vec!["callback".into()],
        },
        Output {
            name: "dyn_trait_lifetime".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "dyn_fn_two_arg".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "dyn_fn_pointer_output".into(),
            params: vec!["callback".into(), "callback_with_lifetime".into()],
        },
        Output {
            name: "impl_trait_param".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "generic_and_impl_trait_params".into(),
            params: vec!["generic".into(), "first".into(), "second".into()],
        },
        Output {
            name: "nested_impl_trait_params".into(),
            params: vec![
                "generic".into(),
                "borrowed".into(),
                "values".into(),
                "nested_tuple".into(),
            ],
        },
        Output {
            name: "nested_assoc_impl_trait_param".into(),
            params: vec!["value".into(), "other".into()],
        },
        Output {
            name: "impl_trait_numbering_baseline".into(),
            params: vec!["first".into(), "second".into()],
        },
        Output {
            name: "impl_trait_numbering_nested_first".into(),
            params: vec!["first".into(), "second".into()],
        },
        Output {
            name: "impl_trait_numbering_nested_second".into(),
            params: vec!["first".into(), "second".into()],
        },
        Output {
            name: "multiple_impl_traits_single_param".into(),
            params: vec!["pair".into(), "later".into()],
        },
        Output {
            name: "maybe_sized_impl_trait".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "impl_fn_bound".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "impl_fn_lifetime_bound".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "impl_fn_two_args_bound".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "impl_trait_lifetime_return".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "abi_variant_fn_pointers".into(),
            params: vec![
                "c_unwind".into(),
                "system".into(),
                "system_unwind".into(),
                "win64".into(),
                "sysv64".into(),
            ],
        },
        Output {
            name: "dyn_pointer_and_mut_ref".into(),
            params: vec!["pointer".into(), "borrowed".into()],
        },
        Output {
            name: "borrowed_opaque_return".into(),
            params: vec![],
        },
        Output {
            name: "raw_pointer_opaque_return".into(),
            params: vec![],
        },
        Output {
            name: "fn_bound_pointer_to_dyn_return".into(),
            params: vec![],
        },
        Output {
            name: "sorted_higher_ranked_return_bounds".into(),
            params: vec![],
        },
        Output {
            name: "repeated_higher_ranked_lifetime_name_return".into(),
            params: vec![],
        },
        Output {
            name: "raw_pointer_impl_trait".into(),
            params: vec!["value".into(), "mutable".into()],
        },
        Output {
            name: "slice_and_array_impl_trait".into(),
            params: vec!["value".into(), "array".into()],
        },
        Output {
            name: "unit_and_single_tuple".into(),
            params: vec!["unit".into(), "single".into()],
        },
        Output {
            name: "higher_ranked_fn_pointer".into(),
            params: vec!["callback".into()],
        },
        Output {
            name: "nested_higher_ranked_fn_pointer".into(),
            params: vec!["callback".into()],
        },
        Output {
            name: "unsafe_c_variadic_pointer".into(),
            params: vec!["callback".into()],
        },
        Output {
            name: "impl_trait_return".into(),
            params: vec![],
        },
        Output {
            name: "precise_capture_return".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "precise_capture_lifetime".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "precise_capture_const".into(),
            params: vec!["value".into()],
        },
        Output {
            name: "qualified_path_assoc_arg".into(),
            params: vec!["pair".into()],
        },
        Output {
            name: "generic_assoc_arg".into(),
            params: vec!["pair".into()],
        },
        Output {
            name: "parent_and_method".into(),
            params: vec![
                "self".into(),
                "owner".into(),
                "extra".into(),
                "method".into(),
            ],
        },
        Output {
            name: "parent_lifetime_const".into(),
            params: vec!["self".into(), "owner".into(), "method".into()],
        },
        Output {
            name: "add_method".into(),
            params: vec!["self".into(), "left".into(), "right".into()],
        },
        Output {
            name: "method_returns_nothing".into(),
            params: vec!["self".into()],
        },
        Output {
            name: "combine".into(),
            params: vec!["self".into(), "owner".into(), "method".into()],
        },
        Output {
            name: "pin_box_self".into(),
            params: vec!["self".into()],
        },
        Output {
            name: "add_trait_fn".into(),
            params: vec!["self".into(), "value".into()],
        },
        Output {
            name: "trait_fn_returns_nothing".into(),
            params: vec!["self".into()],
        },
        Output {
            name: "fn_output_dyn".into(),
            params: vec!["self".into()],
        },
        Output {
            name: "fn_output_dyn_single_bound".into(),
            params: vec!["self".into()],
        },
        Output {
            name: "combine_trait".into(),
            params: vec!["self".into(), "owner".into(), "method".into()],
        },
        Output {
            name: "self_qualified".into(),
            params: vec!["pair".into()],
        },
        Output {
            name: "default_combine".into(),
            params: vec!["self".into(), "owner".into(), "method".into()],
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), functions_query, variables.clone())
            .expect("failed to run top level query")
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    methods_query,
                    variables.clone(),
                )
                .expect("failed to run impl owner inherent methods query"),
            )
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    trait_methods_query,
                    variables.clone(),
                )
                .expect("failed to run trait methods query"),
            )
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();

    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn function_return_value() {
    get_test_data!(data, function_params_and_return_value);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let functions_query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                return_value {
                    is_unit @output
                }
            }
        }
    }
}
"#;
    let methods_query = r#"
{
    Crate {
        item {
            ... on ImplOwner {
                inherent_impl {
                    method {
                        name @output

                        return_value {
                            is_unit @output
                        }
                    }
                }
            }
        }
    }
}
"#;
    let trait_methods_query = r#"
{
    Crate {
        item {
            ... on Trait {
                method {
                    name @output

                    return_value {
                        is_unit @output
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, bool> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        is_unit: bool,
    }

    let mut expected_results = vec![
        Output {
            name: "add".into(),
            is_unit: false,
        },
        Output {
            name: "fn_returns_nothing".into(),
            is_unit: true,
        },
        Output {
            name: "concrete_types".into(),
            is_unit: false,
        },
        Output {
            name: "generic_identity".into(),
            is_unit: false,
        },
        Output {
            name: "lifetime_ref".into(),
            is_unit: false,
        },
        Output {
            name: "two_lifetimes".into(),
            is_unit: false,
        },
        Output {
            name: "const_array".into(),
            is_unit: false,
        },
        Output {
            name: "path_types".into(),
            is_unit: false,
        },
        Output {
            name: "lifetime_const_path_args".into(),
            is_unit: true,
        },
        Output {
            name: "composite_types".into(),
            is_unit: false,
        },
        Output {
            name: "function_pointer".into(),
            is_unit: false,
        },
        Output {
            name: "function_pointer_nested_generics".into(),
            is_unit: false,
        },
        Output {
            name: "dyn_trait_lifetime".into(),
            is_unit: false,
        },
        Output {
            name: "dyn_fn_two_arg".into(),
            is_unit: true,
        },
        Output {
            name: "dyn_fn_pointer_output".into(),
            is_unit: true,
        },
        Output {
            name: "impl_trait_param".into(),
            is_unit: false,
        },
        Output {
            name: "generic_and_impl_trait_params".into(),
            is_unit: false,
        },
        Output {
            name: "nested_impl_trait_params".into(),
            is_unit: false,
        },
        Output {
            name: "nested_assoc_impl_trait_param".into(),
            is_unit: false,
        },
        Output {
            name: "impl_trait_numbering_baseline".into(),
            is_unit: true,
        },
        Output {
            name: "impl_trait_numbering_nested_first".into(),
            is_unit: false,
        },
        Output {
            name: "impl_trait_numbering_nested_second".into(),
            is_unit: false,
        },
        Output {
            name: "multiple_impl_traits_single_param".into(),
            is_unit: true,
        },
        Output {
            name: "maybe_sized_impl_trait".into(),
            is_unit: true,
        },
        Output {
            name: "impl_fn_bound".into(),
            is_unit: true,
        },
        Output {
            name: "impl_fn_lifetime_bound".into(),
            is_unit: true,
        },
        Output {
            name: "impl_fn_two_args_bound".into(),
            is_unit: true,
        },
        Output {
            name: "impl_trait_lifetime_return".into(),
            is_unit: false,
        },
        Output {
            name: "abi_variant_fn_pointers".into(),
            is_unit: true,
        },
        Output {
            name: "dyn_pointer_and_mut_ref".into(),
            is_unit: true,
        },
        Output {
            name: "borrowed_opaque_return".into(),
            is_unit: false,
        },
        Output {
            name: "raw_pointer_opaque_return".into(),
            is_unit: false,
        },
        Output {
            name: "fn_bound_pointer_to_dyn_return".into(),
            is_unit: false,
        },
        Output {
            name: "sorted_higher_ranked_return_bounds".into(),
            is_unit: false,
        },
        Output {
            name: "repeated_higher_ranked_lifetime_name_return".into(),
            is_unit: false,
        },
        Output {
            name: "raw_pointer_impl_trait".into(),
            is_unit: true,
        },
        Output {
            name: "slice_and_array_impl_trait".into(),
            is_unit: true,
        },
        Output {
            name: "unit_and_single_tuple".into(),
            is_unit: true,
        },
        Output {
            name: "higher_ranked_fn_pointer".into(),
            is_unit: true,
        },
        Output {
            name: "nested_higher_ranked_fn_pointer".into(),
            is_unit: true,
        },
        Output {
            name: "unsafe_c_variadic_pointer".into(),
            is_unit: true,
        },
        Output {
            name: "impl_trait_return".into(),
            is_unit: false,
        },
        Output {
            name: "precise_capture_return".into(),
            is_unit: false,
        },
        Output {
            name: "precise_capture_lifetime".into(),
            is_unit: false,
        },
        Output {
            name: "precise_capture_const".into(),
            is_unit: false,
        },
        Output {
            name: "qualified_path_assoc_arg".into(),
            is_unit: true,
        },
        Output {
            name: "generic_assoc_arg".into(),
            is_unit: true,
        },
        Output {
            name: "parent_and_method".into(),
            is_unit: false,
        },
        Output {
            name: "parent_lifetime_const".into(),
            is_unit: false,
        },
        Output {
            name: "add_method".into(),
            is_unit: false,
        },
        Output {
            name: "method_returns_nothing".into(),
            is_unit: true,
        },
        Output {
            name: "combine".into(),
            is_unit: false,
        },
        Output {
            name: "pin_box_self".into(),
            is_unit: true,
        },
        Output {
            name: "add_trait_fn".into(),
            is_unit: false,
        },
        Output {
            name: "trait_fn_returns_nothing".into(),
            is_unit: true,
        },
        Output {
            name: "fn_output_dyn".into(),
            is_unit: false,
        },
        Output {
            name: "fn_output_dyn_single_bound".into(),
            is_unit: false,
        },
        Output {
            name: "combine_trait".into(),
            is_unit: false,
        },
        Output {
            name: "self_qualified".into(),
            is_unit: true,
        },
        Output {
            name: "default_combine".into(),
            is_unit: false,
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), functions_query, variables.clone())
            .expect("failed to run top level query")
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    methods_query,
                    variables.clone(),
                )
                .expect("failed to run impl owner inherent methods query"),
            )
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    trait_methods_query,
                    variables.clone(),
                )
                .expect("failed to run trait methods query"),
            )
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();

    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn function_parameter_normalized_type_signatures() {
    get_test_data!(data, function_params_and_return_value);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                parameter {
                    position @output
                    param_name: name @output
                    normalized_type_signature {
                        signature @output
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, bool> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        position: u64,
        param_name: String,
        signature: String,
    }

    let mut expected_results = vec![
        Output {
            name: "add".into(),
            position: 1,
            param_name: "left".into(),
            signature: "u64".into(),
        },
        Output {
            name: "add".into(),
            position: 2,
            param_name: "right".into(),
            signature: "u64".into(),
        },
        Output {
            name: "concrete_types".into(),
            position: 1,
            param_name: "value".into(),
            signature: "u64".into(),
        },
        Output {
            name: "generic_identity".into(),
            position: 1,
            param_name: "value".into(),
            signature: "T1".into(),
        },
        Output {
            name: "lifetime_ref".into(),
            position: 1,
            param_name: "value".into(),
            signature: "&'a str".into(),
        },
        Output {
            name: "two_lifetimes".into(),
            position: 1,
            param_name: "first".into(),
            signature: "&'a u8".into(),
        },
        Output {
            name: "two_lifetimes".into(),
            position: 2,
            param_name: "second".into(),
            signature: "&'b u8".into(),
        },
        Output {
            name: "const_array".into(),
            position: 1,
            param_name: "value".into(),
            signature: "[u8; C1]".into(),
        },
        Output {
            name: "path_types".into(),
            position: 1,
            param_name: "value".into(),
            signature: "::function_params_and_return_value::PublicType<u8>".into(),
        },
        Output {
            name: "path_types".into(),
            position: 2,
            param_name: "values".into(),
            signature: "::alloc::vec::Vec<::function_params_and_return_value::PublicType<u8>>"
                .into(),
        },
        Output {
            name: "lifetime_const_path_args".into(),
            position: 1,
            param_name: "value".into(),
            signature: "::function_params_and_return_value::LifetimeConst<'a, C1>".into(),
        },
        Output {
            name: "composite_types".into(),
            position: 1,
            param_name: "tuple".into(),
            signature: "(&'a [T1], *const T1, fn(T1) -> T1, [u8; C1])".into(),
        },
        Output {
            name: "composite_types".into(),
            position: 2,
            param_name: "raw".into(),
            signature: "*mut T1".into(),
        },
        Output {
            name: "function_pointer".into(),
            position: 1,
            param_name: "callback".into(),
            signature: "for<'b1> unsafe fn(&'b1 u8) -> &'b1 u8".into(),
        },
        Output {
            name: "function_pointer_nested_generics".into(),
            position: 1,
            param_name: "callback".into(),
            signature: "for<'b1> fn(&'a T1, &'b1 [T1; C1]) -> &'b1 T1".into(),
        },
        Output {
            name: "dyn_trait_lifetime".into(),
            position: 1,
            param_name: "value".into(),
            signature: "::alloc::boxed::Box<dyn ::core::marker::Send + ::core::marker::Sync + 'a>"
                .into(),
        },
        Output {
            name: "dyn_fn_two_arg".into(),
            position: 1,
            param_name: "value".into(),
            signature: "::alloc::boxed::Box<dyn ::core::ops::function::Fn(u8, u16) -> u32>".into(),
        },
        Output {
            name: "dyn_fn_pointer_output".into(),
            position: 1,
            param_name: "callback".into(),
            signature:
                "::alloc::boxed::Box<dyn ::core::ops::function::Fn() -> *const dyn ::core::marker::Send>"
                    .into(),
        },
        Output {
            name: "dyn_fn_pointer_output".into(),
            position: 2,
            param_name: "callback_with_lifetime".into(),
            signature:
                "::alloc::boxed::Box<dyn ::core::ops::function::Fn() -> *const (dyn ::core::marker::Send) + 'static>"
                    .into(),
        },
        Output {
            name: "impl_trait_param".into(),
            position: 1,
            param_name: "value".into(),
            signature: "IT1_1".into(),
        },
        Output {
            name: "generic_and_impl_trait_params".into(),
            position: 1,
            param_name: "generic".into(),
            signature: "T1".into(),
        },
        Output {
            name: "generic_and_impl_trait_params".into(),
            position: 2,
            param_name: "first".into(),
            signature: "IT2_1".into(),
        },
        Output {
            name: "generic_and_impl_trait_params".into(),
            position: 3,
            param_name: "second".into(),
            signature: "IT3_1".into(),
        },
        Output {
            name: "nested_impl_trait_params".into(),
            position: 1,
            param_name: "generic".into(),
            signature: "T1".into(),
        },
        Output {
            name: "nested_impl_trait_params".into(),
            position: 2,
            param_name: "borrowed".into(),
            signature: "&IT2_1".into(),
        },
        Output {
            name: "nested_impl_trait_params".into(),
            position: 3,
            param_name: "values".into(),
            signature: "::alloc::vec::Vec<IT3_1>".into(),
        },
        Output {
            name: "nested_impl_trait_params".into(),
            position: 4,
            param_name: "nested_tuple".into(),
            signature: "(IT4_1, T1)".into(),
        },
        Output {
            name: "nested_assoc_impl_trait_param".into(),
            position: 1,
            param_name: "value".into(),
            signature: "IT1_2".into(),
        },
        Output {
            name: "nested_assoc_impl_trait_param".into(),
            position: 2,
            param_name: "other".into(),
            signature: "IT2_1".into(),
        },
        Output {
            name: "impl_trait_numbering_baseline".into(),
            position: 1,
            param_name: "first".into(),
            signature: "IT1_1".into(),
        },
        Output {
            name: "impl_trait_numbering_baseline".into(),
            position: 2,
            param_name: "second".into(),
            signature: "IT2_1".into(),
        },
        Output {
            name: "impl_trait_numbering_nested_first".into(),
            position: 1,
            param_name: "first".into(),
            signature: "IT1_2".into(),
        },
        Output {
            name: "impl_trait_numbering_nested_first".into(),
            position: 2,
            param_name: "second".into(),
            signature: "IT2_1".into(),
        },
        Output {
            name: "impl_trait_numbering_nested_second".into(),
            position: 1,
            param_name: "first".into(),
            signature: "IT1_1".into(),
        },
        Output {
            name: "impl_trait_numbering_nested_second".into(),
            position: 2,
            param_name: "second".into(),
            signature: "IT2_2".into(),
        },
        Output {
            name: "multiple_impl_traits_single_param".into(),
            position: 1,
            param_name: "pair".into(),
            signature: "(IT1_1, IT1_2)".into(),
        },
        Output {
            name: "multiple_impl_traits_single_param".into(),
            position: 2,
            param_name: "later".into(),
            signature: "IT2_1".into(),
        },
        Output {
            name: "maybe_sized_impl_trait".into(),
            position: 1,
            param_name: "value".into(),
            signature: "&IT1_1".into(),
        },
        Output {
            name: "impl_fn_bound".into(),
            position: 1,
            param_name: "value".into(),
            signature: "IT1_1".into(),
        },
        Output {
            name: "impl_fn_lifetime_bound".into(),
            position: 1,
            param_name: "value".into(),
            signature: "IT1_1".into(),
        },
        Output {
            name: "impl_fn_two_args_bound".into(),
            position: 1,
            param_name: "value".into(),
            signature: "IT1_1".into(),
        },
        Output {
            name: "impl_trait_lifetime_return".into(),
            position: 1,
            param_name: "value".into(),
            signature: "&'a u8".into(),
        },
        Output {
            name: "abi_variant_fn_pointers".into(),
            position: 1,
            param_name: "c_unwind".into(),
            signature: "extern \"C-unwind\" fn(u8) -> u8".into(),
        },
        Output {
            name: "abi_variant_fn_pointers".into(),
            position: 2,
            param_name: "system".into(),
            signature: "extern \"system\" fn(u8) -> u8".into(),
        },
        Output {
            name: "abi_variant_fn_pointers".into(),
            position: 3,
            param_name: "system_unwind".into(),
            signature: "extern \"system-unwind\" fn(u8) -> u8".into(),
        },
        Output {
            name: "abi_variant_fn_pointers".into(),
            position: 4,
            param_name: "win64".into(),
            signature: "extern \"win64\" fn(u8) -> u8".into(),
        },
        Output {
            name: "abi_variant_fn_pointers".into(),
            position: 5,
            param_name: "sysv64".into(),
            signature: "extern \"sysv64\" fn(u8) -> u8".into(),
        },
        Output {
            name: "dyn_pointer_and_mut_ref".into(),
            position: 1,
            param_name: "pointer".into(),
            signature: "*const (dyn ::core::marker::Send + ::core::marker::Sync + 'a)".into(),
        },
        Output {
            name: "dyn_pointer_and_mut_ref".into(),
            position: 2,
            param_name: "borrowed".into(),
            signature: "&'a mut (dyn ::core::marker::Send + ::core::marker::Sync)".into(),
        },
        Output {
            name: "raw_pointer_impl_trait".into(),
            position: 1,
            param_name: "value".into(),
            signature: "*const IT1_1".into(),
        },
        Output {
            name: "raw_pointer_impl_trait".into(),
            position: 2,
            param_name: "mutable".into(),
            signature: "*mut IT2_1".into(),
        },
        Output {
            name: "slice_and_array_impl_trait".into(),
            position: 1,
            param_name: "value".into(),
            signature: "&[IT1_1]".into(),
        },
        Output {
            name: "slice_and_array_impl_trait".into(),
            position: 2,
            param_name: "array".into(),
            signature: "[IT2_1; 3]".into(),
        },
        Output {
            name: "unit_and_single_tuple".into(),
            position: 1,
            param_name: "unit".into(),
            signature: "()".into(),
        },
        Output {
            name: "unit_and_single_tuple".into(),
            position: 2,
            param_name: "single".into(),
            signature: "(IT2_1,)".into(),
        },
        Output {
            name: "higher_ranked_fn_pointer".into(),
            position: 1,
            param_name: "callback".into(),
            signature: "for<'b1> fn(&'b1 u8) -> &'b1 u8".into(),
        },
        Output {
            name: "nested_higher_ranked_fn_pointer".into(),
            position: 1,
            param_name: "callback".into(),
            signature: "for<'b1> fn(&'b1 (), for<'b2> fn(&'b2 ()))".into(),
        },
        Output {
            name: "unsafe_c_variadic_pointer".into(),
            position: 1,
            param_name: "callback".into(),
            signature: "unsafe extern \"C\" fn(u8, ...) -> u8".into(),
        },
        Output {
            name: "precise_capture_return".into(),
            position: 1,
            param_name: "value".into(),
            signature: "T1".into(),
        },
        Output {
            name: "precise_capture_lifetime".into(),
            position: 1,
            param_name: "value".into(),
            signature: "&'a T1".into(),
        },
        Output {
            name: "precise_capture_const".into(),
            position: 1,
            param_name: "value".into(),
            signature: "[u8; C1]".into(),
        },
        Output {
            name: "qualified_path_assoc_arg".into(),
            position: 1,
            param_name: "pair".into(),
            signature:
                "(<T1 as ::function_params_and_return_value::Provider>::Assoc<IT1_1>, IT1_2)".into(),
        },
        Output {
            name: "generic_assoc_arg".into(),
            position: 1,
            param_name: "pair".into(),
            signature: "(T1::Assoc<IT1_1>, IT1_2)".into(),
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Query every function in `assoc_constraint_order` so new fixture examples
/// require an expected output here by default. Associated-item constraints are
/// sorted before parameter-position `impl Trait` names are assigned, while
/// `impl Trait` occurrences in generic bounds are consumed but do not appear in
/// the normalized parameter type signature.
#[test]
fn function_parameter_normalized_type_signature_handles_assoc_constraint_impl_trait() {
    get_test_data!(data, assoc_constraint_order);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                parameter {
                    normalized_type_signature {
                        signature @output
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, bool> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Clone, Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
    }

    let expected_results = vec![
        Output {
            name: "a_then_b".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = IT1_1, B = IT1_2>>".into(),
        },
        Output {
            name: "b_then_a".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = IT1_1, B = IT1_2>>".into(),
        },
        Output {
            name: "bound_a_then_b".into(),
            signature: "T1".into(),
        },
        Output {
            name: "bound_b_then_a".into(),
            signature: "T1".into(),
        },
        Output {
            name: "same_synthetic_names".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = IT1_1, B = IT1_2>>".into(),
        },
        Output {
            name: "gat_bound_u8_then_u16".into(),
            signature: "T1".into(),
        },
        Output {
            name: "repeated_gat_bound_u8_then_u16".into(),
            signature: "T1".into(),
        },
        Output {
            name: "generic_bound_before_input_impl_trait".into(),
            signature: "IT1_1".into(),
        },
        Output {
            name: "generic_bound_before_input_impl_trait".into(),
            signature: "T1".into(),
        },
        Output {
            name: "top_level_assoc_bound_counts_hidden_impls".into(),
            signature: "(IT1_2, IT1_3)".into(),
        },
        Output {
            name: "assoc_constraint_args_count_before_outer_impl".into(),
            signature: "(IT1_3, IT1_4)".into(),
        },
        Output {
            name: "hrtb_bound_counts_before_later_impl".into(),
            signature: "(IT1_1, IT1_2)".into(),
        },
        Output {
            name: "hrtb_two_lifetime_bound_counts_before_later_impl".into(),
            signature: "(IT1_1, IT1_2)".into(),
        },
        Output {
            name: "lifetime_const_generic_arg_counts_before_later_impl".into(),
            signature: "(IT1_1, IT1_2)".into(),
        },
        Output {
            name: "complex_constraint_a_then_b".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = ::alloc::boxed::Box<dyn for<'b1> ::core::ops::function::Fn(&'b1 u8) -> &'b1 u8 + 'a>, B = IT1_1>>".into(),
        },
        Output {
            name: "complex_constraint_b_then_a".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = ::alloc::boxed::Box<dyn for<'b1> ::core::ops::function::Fn(&'b1 u8) -> &'b1 u8 + 'a>, B = IT1_1>>".into(),
        },
        Output {
            name: "constraint_type_shapes".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = (&'a [u8], [u8; C1]), B = IT1_1>>".into(),
        },
        Output {
            name: "constraint_function_pointer".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = fn(u8) -> u8, B = IT1_1>>".into(),
        },
        Output {
            name: "constraint_higher_ranked_function_pointer".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = for<'b1> fn(&'b1 u8) -> &'b1 u8, B = IT1_1>>".into(),
        },
        Output {
            name: "constraint_two_lifetime_function_pointer".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = for<'b1, 'b2> fn(&'b1 u8, &'b2 u8) -> &'b2 u8, B = IT1_1>>".into(),
        },
        Output {
            name: "constraint_higher_ranked_two_constraints_b_then_a".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = for<'b1> fn(&'b1 u8) -> &'b1 u8, B = for<'b2> fn(&'b2 u16) -> &'b2 u16>>".into(),
        },
        Output {
            name: "constraint_dyn_fn_trait_two_args".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = ::alloc::boxed::Box<dyn ::core::ops::function::Fn(u8, u16) -> u32>, B = IT1_1>>".into(),
        },
        Output {
            name: "constraint_qualified_path".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = <T1 as ::assoc_constraint_order::Provider>::Assoc<IT1_1>, B = IT1_2>>".into(),
        },
        Output {
            name: "where_bound_after_input_impl_trait".into(),
            signature: "IT1_1".into(),
        },
        Output {
            name: "where_bound_after_input_impl_trait".into(),
            signature: "T1".into(),
        },
        Output {
            name: "constraint_multiple_bounds".into(),
            signature: "IT1_2".into(),
        },
        Output {
            name: "constraint_mutable_reference".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = &'static mut IT1_1, B = IT1_2>>".into(),
        },
        Output {
            name: "constraint_raw_pointers".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = *const IT1_1, B = *mut IT1_2>>".into(),
        },
        Output {
            name: "constraint_slice_and_array".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = &'static [IT1_1], B = [IT1_2; 3]>>".into(),
        },
        Output {
            name: "constraint_single_tuple".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = (IT1_1,), B = IT1_2>>".into(),
        },
        Output {
            name: "constraint_dyn_multi_trait".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = ::alloc::boxed::Box<dyn ::core::marker::Send + ::core::marker::Sync + 'a>, B = IT1_1>>".into(),
        },
        Output {
            name: "constraint_dyn_multi_trait_reverse".into(),
            signature: "::alloc::boxed::Box<dyn ::assoc_constraint_order::AssocConstraintOrder<A = ::alloc::boxed::Box<dyn ::core::marker::Send + ::core::marker::Sync + 'a>, B = IT1_1>>".into(),
        },
    ];
    let mut sorted_expected_results = expected_results.clone();
    sorted_expected_results.sort_unstable();

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(sorted_expected_results, results);
}

#[test]
fn function_return_normalized_type_signature_handles_assoc_constraint_bound() {
    get_test_data!(data, assoc_constraint_order);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                return_value {
                    normalized_type_signature {
                        signature @output
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, FieldValue> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
    }

    let unit_return_functions = [
        "a_then_b",
        "b_then_a",
        "bound_a_then_b",
        "bound_b_then_a",
        "same_synthetic_names",
        "gat_bound_u8_then_u16",
        "repeated_gat_bound_u8_then_u16",
        "generic_bound_before_input_impl_trait",
        "top_level_assoc_bound_counts_hidden_impls",
        "assoc_constraint_args_count_before_outer_impl",
        "hrtb_bound_counts_before_later_impl",
        "hrtb_two_lifetime_bound_counts_before_later_impl",
        "lifetime_const_generic_arg_counts_before_later_impl",
        "complex_constraint_a_then_b",
        "complex_constraint_b_then_a",
        "constraint_type_shapes",
        "constraint_function_pointer",
        "constraint_higher_ranked_function_pointer",
        "constraint_two_lifetime_function_pointer",
        "constraint_higher_ranked_two_constraints_b_then_a",
        "constraint_dyn_fn_trait_two_args",
        "constraint_qualified_path",
        "where_bound_after_input_impl_trait",
        "constraint_multiple_bounds",
        "constraint_raw_pointers",
        "constraint_slice_and_array",
        "constraint_mutable_reference",
        "constraint_single_tuple",
        "constraint_dyn_multi_trait",
        "constraint_dyn_multi_trait_reverse",
    ];

    let mut expected_results = unit_return_functions
        .into_iter()
        .map(|name| Output {
            name: name.into(),
            signature: "()".into(),
        })
        .chain([
            Output {
                name: "return_assoc_constraint_bound".into(),
                signature:
                    "impl ::assoc_constraint_order::AssocConstraintOrder<A: ::core::clone::Clone + ::core::marker::Copy, B = u8>"
                        .into(),
            },
            Output {
                name: "return_generic_assoc_constraint_bound".into(),
                signature:
                    "impl ::assoc_constraint_order::GenericAssoc<u8, A: ::core::clone::Clone + ::core::marker::Copy>"
                        .into(),
            },
            Output {
                name: "return_gat_assoc_constraint_bound".into(),
                signature:
                    "impl ::assoc_constraint_order::HasGenericItem<Item<u8>: ::core::clone::Clone + ::core::marker::Copy>"
                        .into(),
            },
            Output {
                name: "return_nested_dyn_bound".into(),
                signature: "impl ::assoc_constraint_order::HasItem<Item = dyn ::assoc_constraint_order::RealTrait + ::core::marker::Send>".into(),
            },
            Output {
                name: "return_nested_parenthesized_dyn_bound".into(),
                signature: "impl ::assoc_constraint_order::HasItem<Item = fn() -> *const (dyn ::assoc_constraint_order::RealTrait + ::core::marker::Send)>".into(),
            },
            Output {
                name: "return_nested_opaque_bound_clone_then_copy".into(),
                signature: "impl ::assoc_constraint_order::HasItem<Item: ::assoc_constraint_order::Takes<impl ::core::clone::Clone, Witness = ()> + ::assoc_constraint_order::Takes<impl ::core::marker::Copy, Witness = ()>>".into(),
            },
            Output {
                name: "return_nested_opaque_bound_copy_then_clone".into(),
                signature: "impl ::assoc_constraint_order::HasItem<Item: ::assoc_constraint_order::Takes<impl ::core::clone::Clone, Witness = ()> + ::assoc_constraint_order::Takes<impl ::core::marker::Copy, Witness = ()>>".into(),
            },
            Output {
                name: "return_function_pointer_bound_safe_then_unsafe".into(),
                signature: "impl ::assoc_constraint_order::Takes<fn(u8) -> u8> + ::assoc_constraint_order::Takes<unsafe extern \"C\" fn(u8, ...) -> u8>".into(),
            },
            Output {
                name: "return_function_pointer_bound_unsafe_then_safe".into(),
                signature: "impl ::assoc_constraint_order::Takes<fn(u8) -> u8> + ::assoc_constraint_order::Takes<unsafe extern \"C\" fn(u8, ...) -> u8>".into(),
            },
            Output {
                name: "return_assoc_constraints_b_then_a".into(),
                signature: "impl ::assoc_constraint_order::AssocConstraintOrder<A = u8, B = u8>".into(),
            },
            Output {
                name: "return_const_arg_sort_key".into(),
                signature: "impl ::assoc_constraint_order::TakesConst<1> + ::assoc_constraint_order::TakesConst<2>".into(),
            },
            Output {
                name: "return_function_pointer_signature_sort_key".into(),
                signature: "impl ::assoc_constraint_order::Takes<fn(u16)> + ::assoc_constraint_order::Takes<fn(u8)>".into(),
            },
            Output {
                name: "return_function_pointer_header_sort_key".into(),
                signature: "impl ::assoc_constraint_order::Takes<fn(u8)> + ::assoc_constraint_order::Takes<unsafe fn(u8)>".into(),
            },
            Output {
                name: "return_function_pointer_abi_sort_key".into(),
                signature: "impl ::assoc_constraint_order::Takes<unsafe extern \"C\" fn(u8)> + ::assoc_constraint_order::Takes<unsafe extern \"C-unwind\" fn(u8)>".into(),
            },
        ])
        .collect::<Vec<_>>();
    expected_results.sort_unstable();

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn function_return_normalized_type_signatures() {
    get_test_data!(data, function_params_and_return_value);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                return_value {
                    normalized_type_signature {
                        signature @output
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, bool> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
    }

    let mut expected_results = vec![
        Output {
            name: "add".into(),
            signature: "u64".into(),
        },
        Output {
            name: "fn_returns_nothing".into(),
            signature: "()".into(),
        },
        Output {
            name: "concrete_types".into(),
            signature: "bool".into(),
        },
        Output {
            name: "generic_identity".into(),
            signature: "T1".into(),
        },
        Output {
            name: "lifetime_ref".into(),
            signature: "&'a str".into(),
        },
        Output {
            name: "two_lifetimes".into(),
            signature: "(&'a u8, &'b u8)".into(),
        },
        Output {
            name: "const_array".into(),
            signature: "[u8; C1]".into(),
        },
        Output {
            name: "path_types".into(),
            signature: "::core::option::Option<::function_params_and_return_value::PublicType<u8>>"
                .into(),
        },
        Output {
            name: "lifetime_const_path_args".into(),
            signature: "()".into(),
        },
        Output {
            name: "composite_types".into(),
            signature: "(&'a [T1], *mut T1)".into(),
        },
        Output {
            name: "function_pointer".into(),
            signature: "for<'b1> unsafe fn(&'b1 u8) -> &'b1 u8".into(),
        },
        Output {
            name: "function_pointer_nested_generics".into(),
            signature: "for<'b1> fn(&'a T1, &'b1 [T1; C1]) -> &'b1 T1".into(),
        },
        Output {
            name: "nested_higher_ranked_fn_pointer".into(),
            signature: "()".into(),
        },
        Output {
            name: "dyn_trait_lifetime".into(),
            signature: "::alloc::boxed::Box<dyn ::core::marker::Send + ::core::marker::Sync + 'a>"
                .into(),
        },
        Output {
            name: "dyn_fn_two_arg".into(),
            signature: "()".into(),
        },
        Output {
            name: "dyn_fn_pointer_output".into(),
            signature: "()".into(),
        },
        Output {
            name: "impl_trait_param".into(),
            signature: "::alloc::string::String".into(),
        },
        Output {
            name: "generic_and_impl_trait_params".into(),
            signature: "(T1, ::alloc::string::String)".into(),
        },
        Output {
            name: "nested_impl_trait_params".into(),
            signature: "T1".into(),
        },
        Output {
            name: "nested_assoc_impl_trait_param".into(),
            signature: "usize".into(),
        },
        Output {
            name: "impl_trait_numbering_baseline".into(),
            signature: "()".into(),
        },
        Output {
            name: "impl_trait_numbering_nested_first".into(),
            signature: "usize".into(),
        },
        Output {
            name: "impl_trait_numbering_nested_second".into(),
            signature: "usize".into(),
        },
        Output {
            name: "multiple_impl_traits_single_param".into(),
            signature: "()".into(),
        },
        Output {
            name: "maybe_sized_impl_trait".into(),
            signature: "()".into(),
        },
        Output {
            name: "impl_fn_bound".into(),
            signature: "()".into(),
        },
        Output {
            name: "impl_fn_lifetime_bound".into(),
            signature: "()".into(),
        },
        Output {
            name: "impl_fn_two_args_bound".into(),
            signature: "()".into(),
        },
        Output {
            name: "impl_trait_lifetime_return".into(),
            signature: "impl 'a + ::core::clone::Clone".into(),
        },
        Output {
            name: "abi_variant_fn_pointers".into(),
            signature: "()".into(),
        },
        Output {
            name: "dyn_pointer_and_mut_ref".into(),
            signature: "()".into(),
        },
        Output {
            name: "borrowed_opaque_return".into(),
            signature: "&'static (impl ::core::clone::Clone + ::core::marker::Copy)".into(),
        },
        Output {
            name: "raw_pointer_opaque_return".into(),
            signature: "*const (impl ::core::clone::Clone + ::core::marker::Copy)".into(),
        },
        Output {
            name: "fn_bound_pointer_to_dyn_return".into(),
            signature:
                "impl ::core::clone::Clone + ::core::ops::function::Fn() -> *const (dyn ::core::marker::Send + ::core::marker::Sync)"
                    .into(),
        },
        Output {
            name: "sorted_higher_ranked_return_bounds".into(),
            signature:
                "impl for<'b1> ::function_params_and_return_value::BinderTraitA<&'b1 ()> + for<'b2> ::function_params_and_return_value::BinderTraitB<&'b2 ()>"
                    .into(),
        },
        Output {
            name: "repeated_higher_ranked_lifetime_name_return".into(),
            signature:
                "impl for<'b1> ::function_params_and_return_value::BinderTraitA<&'b1 ()> + for<'b2> ::function_params_and_return_value::BinderTraitB<&'b2 ()>"
                    .into(),
        },
        Output {
            name: "raw_pointer_impl_trait".into(),
            signature: "()".into(),
        },
        Output {
            name: "slice_and_array_impl_trait".into(),
            signature: "()".into(),
        },
        Output {
            name: "unit_and_single_tuple".into(),
            signature: "()".into(),
        },
        Output {
            name: "higher_ranked_fn_pointer".into(),
            signature: "()".into(),
        },
        Output {
            name: "unsafe_c_variadic_pointer".into(),
            signature: "()".into(),
        },
        Output {
            name: "impl_trait_return".into(),
            signature: "impl ::core::iter::traits::iterator::Iterator<Item = u8>".into(),
        },
        Output {
            name: "precise_capture_return".into(),
            signature: "impl ::core::clone::Clone + use<T1>".into(),
        },
        Output {
            name: "precise_capture_lifetime".into(),
            signature: "impl ::core::clone::Clone + use<'a, T1>".into(),
        },
        Output {
            name: "precise_capture_const".into(),
            signature: "impl ::core::clone::Clone + use<C1>".into(),
        },
        Output {
            name: "qualified_path_assoc_arg".into(),
            signature: "()".into(),
        },
        Output {
            name: "generic_assoc_arg".into(),
            signature: "()".into(),
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

/// Query every function in the unstable `impl_trait_in_fn_trait_return` crate
/// so each fixture example has an expected normalized signature here.
#[test]
fn unstable_impl_trait_in_fn_trait_return_normalized_type_signatures() {
    get_test_data!(data, impl_trait_in_fn_trait_return);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                name @output

                return_value {
                    normalized_type_signature {
                        signature @output
                    }
                }
            }
        }
    }
}
"#;
    let variables: BTreeMap<&str, bool> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        name: String,
        signature: String,
    }

    let mut expected_results = vec![
        Output {
            name: "fn_bound_opaque_return".into(),
            signature:
                "impl ::core::clone::Clone + ::core::ops::function::Fn() -> (impl ::core::clone::Clone + ::core::marker::Copy)"
                    .into(),
        },
        Output {
            name: "fn_bound_opaque_return_first".into(),
            signature:
                "impl ::core::ops::function::Fn() -> (impl ::core::clone::Clone + ::core::marker::Copy) + ::impl_trait_in_fn_trait_return::Zed"
                    .into(),
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables)
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn method_normalized_type_signatures_include_parent_generics() {
    get_test_data!(data, function_params_and_return_value);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let inherent_query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @filter(op: "=", value: ["$inherent_owner"]) @output

                inherent_impl {
                    method {
                        method_name: name @filter(op: "one_of", value: ["$inherent_methods"]) @output

                        parameter {
                            position @output
                            param_name: name @output
                            normalized_type_signature {
                                param_signature: signature @output
                            }
                        }

                        return_value {
                            normalized_type_signature {
                                return_signature: signature @output
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let trait_query = r#"
{
    Crate {
        item {
            ... on Trait {
                owner: name @filter(op: "=", value: ["$trait_owner"]) @output

                method {
                    method_name: name @filter(op: "=", value: ["$trait_method"]) @output

                    parameter {
                        position @output
                        param_name: name @output
                        normalized_type_signature {
                            param_signature: signature @output
                        }
                    }

                    return_value {
                        normalized_type_signature {
                            return_signature: signature @output
                        }
                    }
                }
            }
        }
    }
}
"#;
    let trait_impl_query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @filter(op: "=", value: ["$trait_impl_owner"]) @output

                impl {
                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$trait_owner"])
                    }

                    method {
                        method_name: name @filter(op: "=", value: ["$trait_method"]) @output

                        parameter {
                            position @output
                            param_name: name @output
                            normalized_type_signature {
                                param_signature: signature @output
                            }
                        }

                        return_value {
                            normalized_type_signature {
                                return_signature: signature @output
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let default_trait_impl_query = r#"
{
    Crate {
        item {
            ... on Struct {
                owner: name @filter(op: "=", value: ["$default_trait_impl_owner"]) @output

                impl {
                    implemented_trait {
                        bare_name @filter(op: "=", value: ["$default_trait_owner"])
                    }

                    method {
                        method_name: name @filter(op: "=", value: ["$default_trait_method"]) @output

                        parameter {
                            position @output
                            param_name: name @output
                            normalized_type_signature {
                                param_signature: signature @output
                            }
                        }

                        return_value {
                            normalized_type_signature {
                                return_signature: signature @output
                            }
                        }
                    }
                }
            }
        }
    }
}
"#;
    let inherent_variables: BTreeMap<&str, FieldValue> = btreemap! {
        "inherent_owner" => "GenericExample".into(),
        "inherent_methods" => vec![FieldValue::String("combine".into()), FieldValue::String("pin_box_self".into())].into(),
    };
    let generic_pair_variables: BTreeMap<&str, FieldValue> = btreemap! {
        "inherent_owner" => "GenericPairExample".into(),
        "inherent_methods" => vec![FieldValue::String("parent_and_method".into())].into(),
    };
    let lifetime_const_variables: BTreeMap<&str, FieldValue> = btreemap! {
        "inherent_owner" => "LifetimeConstExample".into(),
        "inherent_methods" => vec![FieldValue::String("parent_lifetime_const".into())].into(),
    };
    let trait_variables = btreemap! {
        "trait_owner" => "GenericTrait",
        "trait_method" => "combine_trait",
    };
    let provider_trait_variables = btreemap! {
        "trait_owner" => "Provider",
        "trait_method" => "self_qualified",
    };
    let fn_output_trait_variables = btreemap! {
        "trait_owner" => "FnOutputTrait",
        "trait_method" => "fn_output_dyn",
    };
    let fn_output_trait_single_bound_variables = btreemap! {
        "trait_owner" => "FnOutputTrait",
        "trait_method" => "fn_output_dyn_single_bound",
    };
    let trait_impl_variables = btreemap! {
        "trait_owner" => "GenericTrait",
        "trait_method" => "combine_trait",
        "trait_impl_owner" => "ImplementsGenericTrait",
    };
    let default_trait_impl_variables = btreemap! {
        "default_trait_owner" => "DefaultGenericTrait",
        "default_trait_method" => "default_combine",
        "default_trait_impl_owner" => "UsesDefaultGenericTrait",
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        owner: String,
        method_name: String,
        position: u64,
        param_name: String,
        param_signature: String,
        return_signature: String,
    }

    let mut expected_results = vec![
        Output {
            owner: "GenericExample".into(),
            method_name: "combine".into(),
            position: 1,
            param_name: "self".into(),
            param_signature: "&Self".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "GenericExample".into(),
            method_name: "combine".into(),
            position: 2,
            param_name: "owner".into(),
            param_signature: "TO1".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "GenericExample".into(),
            method_name: "combine".into(),
            position: 3,
            param_name: "method".into(),
            param_signature: "T1".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "GenericExample".into(),
            method_name: "pin_box_self".into(),
            position: 1,
            param_name: "self".into(),
            param_signature: "::core::pin::Pin<::alloc::boxed::Box<Self>>".into(),
            return_signature: "()".into(),
        },
        Output {
            owner: "GenericPairExample".into(),
            method_name: "parent_and_method".into(),
            position: 1,
            param_name: "self".into(),
            param_signature: "&Self".into(),
            return_signature: "(TO1, TO2, T1)".into(),
        },
        Output {
            owner: "GenericPairExample".into(),
            method_name: "parent_and_method".into(),
            position: 2,
            param_name: "owner".into(),
            param_signature: "TO1".into(),
            return_signature: "(TO1, TO2, T1)".into(),
        },
        Output {
            owner: "GenericPairExample".into(),
            method_name: "parent_and_method".into(),
            position: 3,
            param_name: "extra".into(),
            param_signature: "TO2".into(),
            return_signature: "(TO1, TO2, T1)".into(),
        },
        Output {
            owner: "GenericPairExample".into(),
            method_name: "parent_and_method".into(),
            position: 4,
            param_name: "method".into(),
            param_signature: "T1".into(),
            return_signature: "(TO1, TO2, T1)".into(),
        },
        Output {
            owner: "LifetimeConstExample".into(),
            method_name: "parent_lifetime_const".into(),
            position: 1,
            param_name: "self".into(),
            param_signature: "&Self".into(),
            return_signature: "(&'o1 [u8; CO1], T1)".into(),
        },
        Output {
            owner: "LifetimeConstExample".into(),
            method_name: "parent_lifetime_const".into(),
            position: 2,
            param_name: "owner".into(),
            param_signature: "&'o1 [u8; CO1]".into(),
            return_signature: "(&'o1 [u8; CO1], T1)".into(),
        },
        Output {
            owner: "LifetimeConstExample".into(),
            method_name: "parent_lifetime_const".into(),
            position: 3,
            param_name: "method".into(),
            param_signature: "T1".into(),
            return_signature: "(&'o1 [u8; CO1], T1)".into(),
        },
        Output {
            owner: "GenericTrait".into(),
            method_name: "combine_trait".into(),
            position: 1,
            param_name: "self".into(),
            param_signature: "&Self".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "GenericTrait".into(),
            method_name: "combine_trait".into(),
            position: 2,
            param_name: "owner".into(),
            param_signature: "TO1".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "GenericTrait".into(),
            method_name: "combine_trait".into(),
            position: 3,
            param_name: "method".into(),
            param_signature: "T1".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "Provider".into(),
            method_name: "self_qualified".into(),
            position: 1,
            param_name: "pair".into(),
            param_signature: "(Self::Assoc<IT1_1>, IT1_2)".into(),
            return_signature: "()".into(),
        },
        Output {
            owner: "FnOutputTrait".into(),
            method_name: "fn_output_dyn".into(),
            position: 1,
            param_name: "self".into(),
            param_signature: "&Self".into(),
            return_signature:
                "impl ::core::clone::Clone + ::core::ops::function::Fn() -> (dyn ::core::marker::Send + ::core::marker::Sync)"
                    .into(),
        },
        Output {
            owner: "FnOutputTrait".into(),
            method_name: "fn_output_dyn_single_bound".into(),
            position: 1,
            param_name: "self".into(),
            param_signature: "&Self".into(),
            return_signature:
                "impl ::core::ops::function::Fn() -> (dyn ::core::marker::Send + ::core::marker::Sync)"
                    .into(),
        },
        Output {
            owner: "ImplementsGenericTrait".into(),
            method_name: "combine_trait".into(),
            position: 1,
            param_name: "self".into(),
            param_signature: "&Self".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "ImplementsGenericTrait".into(),
            method_name: "combine_trait".into(),
            position: 2,
            param_name: "owner".into(),
            param_signature: "TO1".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "ImplementsGenericTrait".into(),
            method_name: "combine_trait".into(),
            position: 3,
            param_name: "method".into(),
            param_signature: "T1".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "UsesDefaultGenericTrait".into(),
            method_name: "default_combine".into(),
            position: 1,
            param_name: "self".into(),
            param_signature: "&mut Self".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "UsesDefaultGenericTrait".into(),
            method_name: "default_combine".into(),
            position: 2,
            param_name: "owner".into(),
            param_signature: "TO1".into(),
            return_signature: "(TO1, T1)".into(),
        },
        Output {
            owner: "UsesDefaultGenericTrait".into(),
            method_name: "default_combine".into(),
            position: 3,
            param_name: "method".into(),
            param_signature: "T1".into(),
            return_signature: "(TO1, T1)".into(),
        },
    ];
    expected_results.sort_unstable();

    let mut results: Vec<Output> =
        trustfall::execute_query(&schema, adapter.clone(), inherent_query, inherent_variables)
            .expect("failed to run inherent method query")
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    inherent_query,
                    generic_pair_variables,
                )
                .expect("failed to run generic pair inherent method query"),
            )
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    inherent_query,
                    lifetime_const_variables,
                )
                .expect("failed to run lifetime const inherent method query"),
            )
            .chain(
                trustfall::execute_query(&schema, adapter.clone(), trait_query, trait_variables)
                    .expect("failed to run trait method query"),
            )
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    trait_query,
                    provider_trait_variables,
                )
                .expect("failed to run provider trait method query"),
            )
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    trait_query,
                    fn_output_trait_variables,
                )
                .expect("failed to run FnOutputTrait method query"),
            )
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    trait_query,
                    fn_output_trait_single_bound_variables,
                )
                .expect("failed to run FnOutputTrait single-bound method query"),
            )
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    trait_impl_query,
                    trait_impl_variables,
                )
                .expect("failed to run trait impl method query"),
            )
            .chain(
                trustfall::execute_query(
                    &schema,
                    adapter.clone(),
                    default_trait_impl_query,
                    default_trait_impl_variables,
                )
                .expect("failed to run default trait impl method query"),
            )
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();

    results.sort_unstable();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn function_parameter_normalized_type_signature_lint_shape() {
    get_test_data!(data, function_params_and_return_value);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Function {
                importable_path {
                    path @filter(op: "=", value: ["$path"])
                    public_api @filter(op: "=", value: ["$true"])
                }

                parameter {
                    position @filter(op: "=", value: ["$position"])
                    normalized_type_signature {
                        signature @output
                    }
                }
            }
        }
    }
}
"#;
    let variables = btreemap! {
        "path" => FieldValue::List(vec![
            FieldValue::String("function_params_and_return_value".into()),
            FieldValue::String("path_types".into()),
        ].into()),
        "position" => FieldValue::Uint64(2),
        "true" => FieldValue::Boolean(true),
    };

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        signature: String,
    }

    let expected_results = vec![Output {
        signature: "::alloc::vec::Vec<::function_params_and_return_value::PublicType<u8>>".into(),
    }];

    let results: Vec<Output> = trustfall::execute_query(&schema, adapter.clone(), query, variables)
        .expect("failed to run query")
        .map(|row| row.try_into_struct().expect("shape mismatch"))
        .collect();

    similar_asserts::assert_eq!(expected_results, results);
}

#[test]
fn rustdoc_trait_has_generic_associated_types() {
    get_test_data!(data, generic_associated_types);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on Trait {
                trait_name: name @output
                associated_type {
                    type_name: name @output
                    generic_parameter {
                        generic_name: name @output
                        generic_kind: __typename @output
                    }
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialOrd, Ord, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        trait_name: String,
        type_name: String,
        generic_name: String,
        generic_kind: String,
    }

    let mut results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();
    results.sort_unstable();

    similar_asserts::assert_eq!(
        vec![
            Output {
                trait_name: "ConstGenericTrait".into(),
                type_name: "ConstTrait".into(),
                generic_name: "N".into(),
                generic_kind: "GenericConstParameter".into(),
            },
            Output {
                trait_name: "LifetimeGenericTrait".into(),
                type_name: "Item".into(),
                generic_name: "'a".into(),
                generic_kind: "GenericLifetimeParameter".into(),
            },
            Output {
                trait_name: "TypeGenericTrait".into(),
                type_name: "Item".into(),
                generic_name: "T".into(),
                generic_kind: "GenericTypeParameter".into(),
            },
            Output {
                trait_name: "TypeLifetimeGenericTrait".into(),
                type_name: "Item".into(),
                generic_name: "'a".into(),
                generic_kind: "GenericLifetimeParameter".into(),
            },
            Output {
                trait_name: "TypeLifetimeGenericTrait".into(),
                type_name: "Item".into(),
                generic_name: "T".into(),
                generic_kind: "GenericTypeParameter".into(),
            },
        ],
        results
    );
}

/// Both the trait and the associated type are named `ConstTrait` and take
/// a const parameter `N`. Check the item kind to distinguish them.
#[test]
fn crate_item_excludes_generic_associated_types() {
    get_test_data!(data, generic_associated_types);
    let adapter = RustdocAdapter::new(&data, None);
    let adapter = Arc::new(&adapter);

    let query = r#"
{
    Crate {
        item {
            ... on GenericItem {
                item_kind: __typename @output
                item_name: name @output
                generic_parameter {
                    generic_name: name @output
                    generic_kind: __typename @output
                }
            }
        }
    }
}
"#;

    let variables: BTreeMap<&str, &str> = BTreeMap::default();

    let schema =
        Schema::parse(include_str!("../rustdoc_schema.graphql")).expect("schema failed to parse");

    #[derive(Debug, PartialEq, Eq, serde::Deserialize)]
    struct Output {
        item_kind: String,
        item_name: String,
        generic_name: String,
        generic_kind: String,
    }

    let results: Vec<_> =
        trustfall::execute_query(&schema, adapter.clone(), query, variables.clone())
            .expect("failed to run query")
            .map(|row| row.try_into_struct().expect("shape mismatch"))
            .collect();

    similar_asserts::assert_eq!(
        vec![Output {
            item_kind: "Trait".into(),
            item_name: "ConstTrait".into(),
            generic_name: "N".into(),
            generic_kind: "GenericConstParameter".into(),
        }],
        results
    );
}
