use std::collections::BTreeSet;

use rustdoc_types::{ItemEnum, WherePredicate};
use trustfall::{
    FieldValue,
    provider::{
        AsVertex, ContextIterator, ContextOutcomeIterator, accessor_property, field_property,
        resolve_property_with,
    },
};

use crate::attributes::{Attribute, structured_attr_to_arc_str};

use super::{
    RustdocAdapter,
    impl_coverage::{ImplCoverage, impl_coverage},
    rust_type_name, unquote_other_abi,
    vertex::Vertex,
};

pub(super) fn resolve_crate_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "root" => {
            resolve_property_with(contexts, field_property!(as_crate, root, { root.0.into() }))
        }
        "crate_version" => {
            resolve_property_with(contexts, field_property!(as_crate, crate_version))
        }
        "includes_private" => {
            resolve_property_with(contexts, field_property!(as_crate, includes_private))
        }
        "format_version" => {
            resolve_property_with(contexts, field_property!(as_crate, format_version))
        }
        _ => unreachable!("Crate property {property_name}"),
    }
}

pub(super) fn resolve_item_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
    adapter: &'a RustdocAdapter<'a>,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "id" => resolve_property_with(
            contexts,
            field_property!(as_item, id, { id.0.to_string().into() }),
        ),
        "crate_id" => resolve_property_with(contexts, field_property!(as_item, crate_id)),
        "name" => resolve_property_with(contexts, field_property!(as_item, name)),
        "docs" => resolve_property_with(contexts, field_property!(as_item, docs)),
        "attrs" => resolve_property_with(
            contexts,
            field_property!(as_item, attrs, {
                attrs
                    .iter()
                    .map(structured_attr_to_arc_str)
                    .collect::<Vec<_>>()
                    .into()
            }),
        ),
        "deprecated" => resolve_property_with(
            contexts,
            field_property!(as_item, deprecation, { deprecation.is_some().into() }),
        ),
        "doc_hidden" => resolve_property_with(
            contexts,
            field_property!(as_item, attrs, {
                attrs.iter().any(Attribute::is_doc_hidden).into()
            }),
        ),
        "public_api_eligible" => resolve_property_with(contexts, move |vertex| {
            let item = vertex.as_item().expect("vertex was not an Item");
            adapter
                .crate_at_origin(vertex.origin)
                .own_crate
                .public_api_eligible(item)
                .into()
        }),
        "visibility_limit" => resolve_property_with(contexts, |vertex| {
            let item = vertex.as_item().expect("not an item");
            match &item.visibility {
                rustdoc_types::Visibility::Public => "public".into(),
                rustdoc_types::Visibility::Default => "default".into(),
                rustdoc_types::Visibility::Crate => "crate".into(),
                rustdoc_types::Visibility::Restricted { parent: _, path } => {
                    format!("restricted ({path})").into()
                }
            }
        }),
        _ => unreachable!("Item property {property_name}"),
    }
}

pub(super) fn resolve_module_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "is_stripped" => resolve_property_with(contexts, field_property!(as_module, is_stripped)),
        _ => unreachable!("Module property {property_name}"),
    }
}

pub(super) fn resolve_struct_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "struct_type" => resolve_property_with(contexts, |vertex| {
            let struct_vertex = vertex.as_struct().expect("not a struct");
            match struct_vertex.kind {
                rustdoc_types::StructKind::Plain { .. } => "plain",
                rustdoc_types::StructKind::Tuple(..) => "tuple",
                rustdoc_types::StructKind::Unit => "unit",
            }
            .into()
        }),
        "fields_stripped" => resolve_property_with(contexts, |vertex| {
            let struct_vertex = vertex.as_struct().expect("not a struct");
            match struct_vertex.kind {
                rustdoc_types::StructKind::Plain {
                    has_stripped_fields,
                    ..
                } => has_stripped_fields.into(),
                _ => FieldValue::Null,
            }
        }),
        _ => unreachable!("Struct property {property_name}"),
    }
}

pub(super) fn resolve_struct_field_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "position" => resolve_property_with(contexts, |vertex| {
            let (index, _) = vertex.as_positioned_item().expect("not a PositionedItem");
            (index as i64).into()
        }),
        _ => unreachable!("StructField property {property_name}"),
    }
}

pub(super) fn resolve_span_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "filename" => resolve_property_with(
            contexts,
            field_property!(as_span, filename, {
                filename.to_str().expect("non-representable path").into()
            }),
        ),
        "begin_line" => resolve_property_with(
            contexts,
            field_property!(as_span, begin, { (begin.0 as u64).into() }),
        ),
        "begin_column" => resolve_property_with(
            contexts,
            field_property!(as_span, begin, { (begin.1 as u64).into() }),
        ),
        "end_line" => resolve_property_with(
            contexts,
            field_property!(as_span, end, { (end.0 as u64).into() }),
        ),
        "end_column" => resolve_property_with(
            contexts,
            field_property!(as_span, end, { (end.1 as u64).into() }),
        ),
        _ => unreachable!("Span property {property_name}"),
    }
}

pub(super) fn resolve_enum_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "variants_stripped" => {
            resolve_property_with(contexts, field_property!(as_enum, has_stripped_variants))
        }
        _ => unreachable!("Enum property {property_name}"),
    }
}

pub(super) fn resolve_union_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "fields_stripped" => {
            resolve_property_with(contexts, field_property!(as_union, has_stripped_fields))
        }
        _ => unreachable!("Union property {property_name}"),
    }
}

pub(super) fn resolve_enum_variant_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "position" => resolve_property_with(contexts, |vertex| {
            let variant = vertex.as_variant().expect("not a Variant vertex");
            variant.position().into()
        }),
        _ => unreachable!("EnumVariant property {property_name}"),
    }
}

pub(super) fn resolve_path_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "path" => resolve_property_with(contexts, |vertex| {
            vertex.as_path().expect("not a path").into()
        }),
        _ => unreachable!("Path property {property_name}"),
    }
}

pub(super) fn resolve_importable_path_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "path" => resolve_property_with(contexts, |vertex| {
            vertex
                .as_importable_path()
                .expect("not an importable path")
                .path
                .components
                .iter()
                .map(ToString::to_string)
                .collect::<Vec<_>>()
                .into()
        }),
        "visibility_limit" => resolve_property_with(contexts, |_| "public".into()),
        "doc_hidden" => resolve_property_with(
            contexts,
            field_property!(as_importable_path, modifiers, {
                modifiers.doc_hidden.into()
            }),
        ),
        "deprecated" => resolve_property_with(
            contexts,
            field_property!(as_importable_path, modifiers, {
                modifiers.deprecated.into()
            }),
        ),
        "public_api" => {
            resolve_property_with(contexts, accessor_property!(as_importable_path, public_api))
        }
        _ => unreachable!("ImportablePath property {property_name}"),
    }
}

pub(super) fn resolve_function_like_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
    adapter: &'a RustdocAdapter<'a>,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "const" => resolve_property_with(contexts, move |vertex| {
            let item = vertex.as_item().expect("FunctionLike not an item");
            let func = vertex.as_function().expect("FunctionLike not a function");

            adapter
                .crate_at_origin(vertex.origin)
                .own_crate
                .effective_function_constness(item, func)
                .into()
        }),
        "async" => resolve_property_with(
            contexts,
            field_property!(as_function, header, { header.is_async.into() }),
        ),
        "unsafe" => resolve_property_with(
            contexts,
            field_property!(as_function, header, { header.is_unsafe.into() }),
        ),
        "c_variadic" => resolve_property_with(
            contexts,
            field_property!(as_function, sig, { sig.is_c_variadic.into() }),
        ),
        "has_body" => resolve_property_with(contexts, move |vertex| {
            let function = vertex.as_function().expect("FunctionLike not a function");

            adapter
                .crate_at_origin(vertex.origin)
                .own_crate
                .effective_function_has_body(function)
                .into()
        }),
        "signature" => resolve_property_with(contexts, move |vertex| {
            let item = vertex.as_item().expect("FunctionLike not an item");
            let func = vertex.as_function().expect("FunctionLike not a function");

            let effective_constness = adapter
                .crate_at_origin(vertex.origin)
                .own_crate
                .effective_function_constness(item, func);

            rust_type_name::function_signature_with_constness(
                func,
                item.name
                    .as_ref()
                    .expect("FunctionLike does not have a name"),
                effective_constness,
            )
            .into()
        }),
        _ => unreachable!("FunctionLike property {property_name}"),
    }
}

pub(super) fn resolve_exportable_function_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "export_name" => resolve_property_with(contexts, move |vertex| {
            let item = vertex.as_item().expect("not an Item vertex");
            crate::exported_name::item_export_name(item).into()
        }),
        _ => unreachable!("ExportableFunction property {property_name}"),
    }
}

pub(super) fn resolve_function_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    _contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    #[expect(
        clippy::match_single_binding,
        reason = "we'll add more properties here eventually"
    )]
    match property_name {
        _ => unreachable!("Function property {property_name}"),
    }
}

pub(super) fn resolve_receiver_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    adapter: &'a RustdocAdapter<'a>,
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "by_value" => resolve_property_with(contexts, |vertex| {
            let receiver = vertex.as_receiver().expect("not a Receiver");
            receiver.by_value().into()
        }),
        "by_reference" => resolve_property_with(contexts, |vertex| {
            let receiver = vertex.as_receiver().expect("not a Receiver");
            receiver.by_reference().into()
        }),
        "by_mut_reference" => resolve_property_with(contexts, |vertex| {
            let receiver = vertex.as_receiver().expect("not a Receiver");
            receiver.by_mut_reference().into()
        }),
        "kind" => resolve_property_with(contexts, move |vertex| {
            let receiver = vertex.as_receiver().expect("not a Receiver");
            let crate_ = adapter.crate_at_origin(vertex.origin).own_crate.inner;
            receiver.kind(crate_).as_ref().into()
        }),
        _ => unreachable!("Receiver property {property_name}"),
    }
}

pub(super) fn resolve_function_parameter_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "name" => resolve_property_with(contexts, |vertex| {
            vertex
                .as_function_parameter()
                .expect("not a function parameter")
                .name
                .into()
        }),
        "position" => resolve_property_with(contexts, |vertex| {
            let position = vertex
                .as_function_parameter()
                .expect("not a function parameter")
                .position;

            FieldValue::Uint64(position.get() as u64)
        }),
        _ => unreachable!("FunctionParameter property {property_name}"),
    }
}

pub(super) fn resolve_return_value_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "is_unit" => resolve_property_with(contexts, |vertex| {
            vertex
                .as_return_value()
                .expect("not a return value")
                .type_
                .is_none()
                .into()
        }),
        _ => unreachable!("ReturnValue property {property_name}"),
    }
}

pub(super) fn resolve_normalized_type_signature_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
    adapter: &'a RustdocAdapter<'a>,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "signature" => resolve_property_with(contexts, move |vertex| {
            let origin = vertex.origin;
            let normalized_type_signature = vertex
                .as_normalized_type_signature()
                .expect("not a NormalizedTypeSignature");
            let crate_ = adapter.crate_at_origin(origin);

            super::normalize::fn_param_or_return_type_signature(
                crate_,
                normalized_type_signature.context,
                normalized_type_signature.component,
                normalized_type_signature.type_,
            )
            .into()
        }),
        _ => unreachable!("NormalizedTypeSignature property {property_name}"),
    }
}

pub(super) fn resolve_function_abi_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "name" => resolve_property_with(contexts, |vertex| {
            let abi = vertex.as_function_abi().expect("not a FunctionAbi");
            let name = raw_abi_name(abi);
            name.strip_suffix("-unwind").unwrap_or(name).into()
        }),
        "raw_name" => resolve_property_with(contexts, |vertex| {
            let abi = vertex.as_function_abi().expect("not a FunctionAbi");
            raw_abi_name(abi).into()
        }),
        "unwind" => resolve_property_with(contexts, |vertex| {
            let abi = vertex.as_function_abi().expect("not a FunctionAbi");
            abi_unwind(abi).into()
        }),
        _ => unreachable!("FunctionAbi property {property_name}"),
    }
}

fn raw_abi_name(abi: &rustdoc_types::Abi) -> &str {
    // Known implemented Rust ABIs:
    // https://github.com/rust-lang/rust/blob/3ef0c22cdb86ac42dc6b8f0f1ec36857daa6f2a1/compiler/rustc_abi/src/extern_abi.rs#L181-L220
    match abi {
        rustdoc_types::Abi::Rust => "Rust",
        rustdoc_types::Abi::C { unwind: false } => "C",
        rustdoc_types::Abi::C { unwind: true } => "C-unwind",
        rustdoc_types::Abi::Cdecl { unwind: false } => "cdecl",
        rustdoc_types::Abi::Cdecl { unwind: true } => "cdecl-unwind",
        rustdoc_types::Abi::Stdcall { unwind: false } => "stdcall",
        rustdoc_types::Abi::Stdcall { unwind: true } => "stdcall-unwind",
        rustdoc_types::Abi::Fastcall { unwind: false } => "fastcall",
        rustdoc_types::Abi::Fastcall { unwind: true } => "fastcall-unwind",
        rustdoc_types::Abi::Aapcs { unwind: false } => "aapcs",
        rustdoc_types::Abi::Aapcs { unwind: true } => "aapcs-unwind",
        rustdoc_types::Abi::Win64 { unwind: false } => "win64",
        rustdoc_types::Abi::Win64 { unwind: true } => "win64-unwind",
        rustdoc_types::Abi::SysV64 { unwind: false } => "sysv64",
        rustdoc_types::Abi::SysV64 { unwind: true } => "sysv64-unwind",
        rustdoc_types::Abi::System { unwind: false } => "system",
        rustdoc_types::Abi::System { unwind: true } => "system-unwind",
        rustdoc_types::Abi::Other(o) => unquote_other_abi(o),
    }
}

/// Whether the ABI permits unwinding across a call, or `None` if unknown.
pub(crate) fn abi_unwind(abi: &rustdoc_types::Abi) -> Option<bool> {
    // See how `rustc` determines whether an ABI permits unwinding.
    // https://github.com/rust-lang/rust/blob/3ef0c22cdb86ac42dc6b8f0f1ec36857daa6f2a1/compiler/rustc_middle/src/ty/layout.rs#L1354-L1383
    match abi {
        rustdoc_types::Abi::Rust => Some(true),
        rustdoc_types::Abi::C { unwind }
        | rustdoc_types::Abi::Cdecl { unwind }
        | rustdoc_types::Abi::Stdcall { unwind }
        | rustdoc_types::Abi::Fastcall { unwind }
        | rustdoc_types::Abi::Aapcs { unwind }
        | rustdoc_types::Abi::Win64 { unwind }
        | rustdoc_types::Abi::SysV64 { unwind }
        | rustdoc_types::Abi::System { unwind } => Some(*unwind),
        rustdoc_types::Abi::Other(other) => other_abi_unwind(other),
    }
}

pub(super) fn other_abi_unwind(abi: &str) -> Option<bool> {
    match unquote_other_abi(abi) {
        name if name.ends_with("-unwind") => Some(true),
        "rust-call" | "rust-cold" | "rust-intrinsic" | "rust-preserve-none" | "tail" => Some(true),
        "C-cmse-nonsecure-call"
        | "C-cmse-nonsecure-entry"
        | "Swift"
        | "amdgpu-kernel"
        | "avr-interrupt"
        | "avr-non-blocking-interrupt"
        | "cmse-nonsecure-call"
        | "cmse-nonsecure-entry"
        | "custom"
        | "efiapi"
        | "gpu-kernel"
        | "llvm-intrinsic"
        | "msp430-interrupt"
        | "platform-intrinsic"
        | "ptx-kernel"
        | "riscv-interrupt-m"
        | "riscv-interrupt-s"
        | "rust-invalid"
        | "thiscall"
        | "unadjusted"
        | "vectorcall"
        | "wasm"
        | "x86-interrupt" => Some(false),
        _ => None,
    }
}

pub(super) fn resolve_impl_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
    adapter: &'a RustdocAdapter<'a>,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "unsafe" => resolve_property_with(contexts, field_property!(as_impl, is_unsafe)),
        "negative" => resolve_property_with(contexts, field_property!(as_impl, is_negative)),
        "synthetic" => resolve_property_with(contexts, field_property!(as_impl, is_synthetic)),
        "inherent_with_private_self_type" => resolve_property_with(contexts, move |vertex| {
            let impl_ = vertex.as_impl().expect("expected an Impl vertex");
            adapter
                .crate_at_origin(vertex.origin)
                .own_crate
                .inherent_with_private_self_type(impl_)
                .into()
        }),
        "applies_to_all_owner_instantiations" => resolve_property_with(contexts, move |vertex| {
            let impl_ = vertex.as_impl().expect("expected an Impl vertex");
            let crate_ = &adapter.crate_at_origin(vertex.origin).own_crate;
            match impl_coverage(impl_, crate_) {
                ImplCoverage::All => true.into(),
                ImplCoverage::NotAll => false.into(),
                ImplCoverage::Unknown => FieldValue::Null,
            }
        }),
        "unresolved_provided_method_names" => resolve_property_with(contexts, move |vertex| {
            let impl_ = vertex.as_impl().expect("expected an Impl vertex");
            // Rustdoc can list trait defaults on negative impls, which supply no methods.
            if impl_.is_negative || impl_.provided_trait_methods.is_empty() {
                return FieldValue::List([].into());
            }

            let index = &adapter.crate_at_origin(vertex.origin).own_crate.inner.index;
            let trait_path = impl_
                .trait_
                .as_ref()
                .expect("inherent impl listed trait methods");
            let trait_items = index.get(&trait_path.id).map_or(&[][..], |item| {
                let ItemEnum::Trait(trait_) = &item.inner else {
                    unreachable!("implemented trait was not a trait: {item:?}");
                };
                trait_.items.as_slice()
            });

            let mut names: BTreeSet<_> = impl_
                .provided_trait_methods
                .iter()
                .map(String::as_str)
                .collect();
            // Rustdoc can list a provided method even when the impl overrides it.
            // A trait method declaration resolves the name
            // even if standard-library stability rules hide that default from the `method` edge.
            for id in impl_.items.iter().chain(trait_items) {
                if let Some(item) = index.get(id)
                    && matches!(item.inner, ItemEnum::Function(_))
                {
                    names.remove(item.name.as_deref().expect("method had no name"));
                }
            }
            names.into_iter().collect()
        }),
        _ => unreachable!("Impl property {property_name}"),
    }
}

pub(super) fn resolve_attribute_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "raw_attribute" => {
            resolve_property_with(contexts, accessor_property!(as_attribute, raw_attribute))
        }
        "is_inner" => resolve_property_with(contexts, accessor_property!(as_attribute, is_inner)),
        _ => unreachable!("Attribute property {property_name}"),
    }
}

pub(super) fn resolve_attribute_meta_item_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "raw_item" => resolve_property_with(
            contexts,
            accessor_property!(as_attribute_meta_item, raw_item),
        ),
        "base" => resolve_property_with(contexts, accessor_property!(as_attribute_meta_item, base)),
        "assigned_item" => resolve_property_with(
            contexts,
            accessor_property!(as_attribute_meta_item, assigned_item),
        ),
        _ => unreachable!("AttributeMetaItem property {property_name}"),
    }
}

pub(super) fn resolve_raw_type_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "name" => resolve_property_with(contexts, |vertex| {
            let type_vertex = vertex.as_raw_type().expect("not a RawType");
            super::rust_type_name::rust_type_name(type_vertex).into()
        }),
        _ => unreachable!("RawType property {property_name}"),
    }
}

pub(super) fn resolve_trait_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
    adapter: &'a RustdocAdapter<'a>,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "unsafe" => resolve_property_with(contexts, field_property!(as_trait, is_unsafe)),
        "object_safe" | "dyn_compatible" => {
            resolve_property_with(contexts, field_property!(as_trait, is_dyn_compatible))
        }
        "unconditionally_sealed" | "sealed" => resolve_property_with(contexts, move |vertex| {
            let trait_item = vertex.as_item().expect("not an Item");
            let origin = vertex.origin;

            adapter
                .crate_at_origin(origin)
                .own_crate
                .is_trait_sealed(&trait_item.id)
                .into()
        }),
        "public_api_sealed" => resolve_property_with(contexts, move |vertex| {
            let trait_item = vertex.as_item().expect("not an Item");
            let origin = vertex.origin;

            adapter
                .crate_at_origin(origin)
                .own_crate
                .is_trait_public_api_sealed(&trait_item.id)
                .into()
        }),
        _ => unreachable!("Trait property {property_name}"),
    }
}

pub(super) fn resolve_implemented_trait_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
    adapter: &'a RustdocAdapter<'a>,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "name" | "bare_name" => resolve_property_with(contexts, move |vertex| {
            let origin_crate = adapter.crate_at_origin(vertex.origin);
            let impld = vertex
                .as_implemented_trait()
                .expect("not an ImplementedTrait");

            if let Some(item) = impld.resolved_item {
                // We have the full item already. Use the original declaration name.
                item.name.clone().into()
            } else if let Some(summary) = origin_crate.own_crate.inner.paths.get(&impld.path.id) {
                // The item is from a foreign crate.
                // The last component of the canonical path should match its declaration name,
                // so use that.
                summary
                    .path
                    .last()
                    .unwrap_or_else(|| {
                        panic!("empty path for id {} in vertex {vertex:?}", impld.path.id.0)
                    })
                    .clone()
                    .into()
            } else if let Some((_, last)) = impld.path.path.rsplit_once("::") {
                // For some reason, we didn't find the item either locally or
                // in the `paths` section of the rustdoc JSON.
                //
                // Use the name in the `implemented_trait` portion itself.
                // That name seems to be sensitive to how the source represents the item:
                // it might be a full path, or just a name, or anything in between.
                // If it's a path, grab its last component (this block).
                // Otherwise, fall through to the `else` block to return it as-is.
                last.to_string().into()
            } else {
                impld.path.path.clone().into()
            }
        }),
        "instantiated_name" => resolve_property_with(contexts, |vertex| {
            let impld = vertex
                .as_implemented_trait()
                .expect("not an ImplementedTrait");

            super::rust_type_name::implemented_trait_instantiated_name(impld).into()
        }),
        "trait_id" => resolve_property_with(contexts, |vertex| {
            let impld = vertex
                .as_implemented_trait()
                .expect("not an ImplementedTrait");

            impld.path.id.0.to_string().into()
        }),
        _ => unreachable!("ImplementedTrait property {property_name}"),
    }
}

pub(crate) fn resolve_static_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "mutable" => resolve_property_with(contexts, field_property!(as_static, is_mutable)),
        "unsafe" => resolve_property_with(contexts, field_property!(as_static, is_unsafe)),
        "export_name" => resolve_property_with(contexts, |vertex| {
            let item = vertex.as_item().expect("not an Item");
            crate::exported_name::item_export_name(item).into()
        }),
        _ => unreachable!("Static property {property_name}"),
    }
}

pub(crate) fn resolve_associated_type_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
    adapter: &'a RustdocAdapter<'a>,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "has_default" => resolve_property_with(contexts, move |vertex| {
            let item = vertex.as_item().expect("AssociatedType not an item");

            adapter
                .crate_at_origin(vertex.origin)
                .own_crate
                .effective_assoc_type_has_default(item)
                .into()
        }),
        _ => unreachable!("AssociatedType property {property_name}"),
    }
}

pub(crate) fn resolve_associated_constant_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
    adapter: &'a RustdocAdapter<'a>,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "default" => resolve_property_with(contexts, move |vertex| {
            let item = vertex.as_item().expect("AssociatedConstant not an item");

            adapter
                .crate_at_origin(vertex.origin)
                .own_crate
                .effective_assoc_const_default(item)
                .map(ToString::to_string)
                .into()
        }),
        _ => unreachable!("AssociatedConstant property {property_name}"),
    }
}

pub(crate) fn resolve_constant_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "expr" => resolve_property_with(
            contexts,
            field_property!(as_item, inner, {
                let ItemEnum::Constant { const_: c, .. } = &inner else {
                    unreachable!("expected to have a Constant")
                };
                c.expr.clone().into()
            }),
        ),
        "value" => resolve_property_with(
            contexts,
            field_property!(as_item, inner, {
                let ItemEnum::Constant { const_: c, .. } = &inner else {
                    unreachable!("expected to have a Constant")
                };
                c.value.clone().into()
            }),
        ),
        "is_literal" => resolve_property_with(
            contexts,
            field_property!(as_item, inner, {
                let ItemEnum::Constant { const_: c, .. } = &inner else {
                    unreachable!("expected to have a Constant")
                };
                c.is_literal.into()
            }),
        ),
        _ => unreachable!("Constant property {property_name}"),
    }
}

pub(crate) fn resolve_discriminant_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "value" => resolve_property_with(contexts, |vertex| {
            vertex
                .as_discriminant()
                .expect("vertex was not a Discriminant")
                .0
                .to_string()
                .into()
        }),
        "explicit" => resolve_property_with(contexts, |vertex| {
            vertex
                .as_discriminant()
                .expect("vertex was not a Discriminant")
                .1
                .into()
        }),
        _ => unreachable!("Discriminant property {property_name}"),
    }
}

pub(crate) fn resolve_feature_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "name" => resolve_property_with(contexts, |vertex| {
            vertex
                .as_feature()
                .expect("vertex was not a Feature")
                .inner
                .key
                .into()
        }),
        _ => unreachable!("Feature property {property_name}"),
    }
}

pub(crate) fn resolve_derive_macro_helper_attribute_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "name" => resolve_property_with(contexts, |vertex| {
            vertex
                .as_derive_helper_attr()
                .expect("vertex was not a DeriveMacroHelperAttribute")
                .to_string()
                .into()
        }),
        _ => unreachable!("DeriveMacroHelperAttribute property {property_name}"),
    }
}

pub(crate) fn resolve_generic_parameter_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "name" => resolve_property_with(contexts, |vertex| {
            let (_, generic) = vertex
                .as_generic_parameter()
                .expect("vertex was not a GenericParameter");

            generic.name.clone().into()
        }),
        "position" => resolve_property_with(contexts, |vertex| {
            let position = vertex
                .as_generic_parameter_position()
                .expect("vertex was not a GenericParameter");

            match position {
                None => FieldValue::NULL,
                Some(x) => FieldValue::Uint64(x.get() as u64),
            }
        }),
        _ => unreachable!("GenericParameter property {property_name}"),
    }
}

pub(crate) fn resolve_generic_type_parameter_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
    adapter: &'a RustdocAdapter<'a>,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "has_default" => resolve_property_with(contexts, |vertex| {
            let (_, generic) = vertex
                .as_generic_parameter()
                .expect("vertex was not a GenericTypeParameter");

            match &generic.kind {
                rustdoc_types::GenericParamDefKind::Type { default, .. } => {
                    default.is_some().into()
                }
                _ => unreachable!("vertex was not a GenericTypeParameter: {vertex:?}"),
            }
        }),
        "synthetic" => resolve_property_with(contexts, |vertex| {
            let (_, generic) = vertex
                .as_generic_parameter()
                .expect("vertex was not a GenericTypeParameter");

            match &generic.kind {
                rustdoc_types::GenericParamDefKind::Type { is_synthetic, .. } => {
                    (*is_synthetic).into()
                }
                _ => unreachable!("vertex was not a GenericTypeParameter: {vertex:?}"),
            }
        }),
        "maybe_sized" => resolve_property_with(contexts, move |vertex| {
            let (generics, param) = vertex
                .as_generic_parameter()
                .expect("vertex was not a GenericTypeParameter");

            let sized_trait_id = adapter.crate_at_origin(vertex.origin).own_crate.sized_trait;

            let mut maybe_sized = false;

            match &param.kind {
                rustdoc_types::GenericParamDefKind::Type { bounds, .. } => {
                    for bound in bounds {
                        if let rustdoc_types::GenericBound::TraitBound {
                            trait_, modifier, ..
                        } = bound
                        {
                            if trait_.id == sized_trait_id {
                                match modifier {
                                    rustdoc_types::TraitBoundModifier::None => {
                                        // The generic includes an explicit `Sized` bound.
                                        // It is definitely sized, even if it also has `?Sized`.
                                        return false.into();
                                    }
                                    rustdoc_types::TraitBoundModifier::Maybe => {
                                        // The generic includes a `?Sized` bound relaxation.
                                        // But it still might *not* be `?Sized` since it might
                                        // include an explicit `Sized` bound too.
                                        maybe_sized = true;
                                    }
                                    _ => {} // Other modifiers don't apply here.
                                }
                            }
                        }
                    }
                }
                _ => unreachable!("vertex was not a GenericTypeParameter: {vertex:?}"),
            }

            for predicate in &generics.where_predicates {
                if let WherePredicate::BoundPredicate {
                    type_: rustdoc_types::Type::Generic(generic_name),
                    bounds: where_bounds,
                    ..
                } = &predicate
                {
                    if generic_name.as_str() == param.name {
                        for bound in where_bounds {
                            if let rustdoc_types::GenericBound::TraitBound {
                                trait_,
                                modifier,
                                ..
                            } = bound
                            {
                                if trait_.id == sized_trait_id {
                                    match modifier {
                                        rustdoc_types::TraitBoundModifier::None => {
                                            // The generic includes an explicit `Sized` bound.
                                            // It is definitely sized, even if it also has `?Sized`.
                                            return false.into();
                                        }
                                        rustdoc_types::TraitBoundModifier::Maybe => {
                                            // The generic includes a `?Sized` bound relaxation.
                                            // But it still might *not* be `?Sized` since it might
                                            // include an explicit `Sized` bound too.
                                            maybe_sized = true;
                                        }
                                        _ => {} // Other modifiers don't apply here.
                                    }
                                }
                            }
                        }
                    }
                }
            }

            maybe_sized.into()
        }),
        _ => unreachable!("GenericTypeParameter property {property_name}"),
    }
}

pub(crate) fn resolve_generic_const_parameter_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "has_default" => resolve_property_with(contexts, |vertex| {
            let (_, generic) = vertex
                .as_generic_parameter()
                .expect("vertex was not a GenericConstParameter");

            match &generic.kind {
                rustdoc_types::GenericParamDefKind::Const { default, .. } => {
                    default.is_some().into()
                }
                _ => unreachable!("vertex was not a GenericConstParameter: {vertex:?}"),
            }
        }),
        _ => unreachable!("GenericConstParameter property {property_name}"),
    }
}

pub(crate) fn resolve_required_target_feature_property<'a, V: AsVertex<Vertex<'a>> + 'a>(
    contexts: ContextIterator<'a, V>,
    property_name: &str,
) -> ContextOutcomeIterator<'a, V, FieldValue> {
    match property_name {
        "name" => resolve_property_with(contexts, |vertex| {
            let feature = vertex
                .as_required_target_feature()
                .expect("vertex was not a RequiredTargetFeature");
            feature.name.into()
        }),
        "explicit" => resolve_property_with(contexts, |vertex| {
            let feature = vertex
                .as_required_target_feature()
                .expect("vertex was not a RequiredTargetFeature");
            feature.explicit.into()
        }),
        "globally_enabled" => resolve_property_with(contexts, |vertex| {
            let feature = vertex
                .as_required_target_feature()
                .expect("vertex was not a RequiredTargetFeature");
            feature.globally_enabled().into()
        }),
        "valid_for_current_target" => resolve_property_with(contexts, |vertex| {
            let feature = vertex
                .as_required_target_feature()
                .expect("vertex was not a RequiredTargetFeature");
            feature.valid_for_current_target().into()
        }),
        _ => unreachable!("RequiredTargetFeature property {property_name}"),
    }
}
