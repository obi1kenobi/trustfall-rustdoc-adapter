use rustdoc_types::{
    AssocItemConstraintKind, Crate, GenericArg, GenericArgs, GenericBound, GenericParamDef,
    GenericParamDefKind, Id, ItemEnum, ItemKind, Path, Term, Type, Visibility,
};

use crate::{adapter::positional_generic_arguments, hashtables::HashSet};

/// What rustdoc establishes about the declared visibility of structs, enums,
/// and unions in a type.
#[derive(Debug, PartialEq, Eq)]
pub(crate) enum TypePrivacy {
    /// At least one component names a type declared with non-public visibility.
    ContainsPrivateType,
    /// The analysis classified every component of the declared type and found no private type.
    NoPrivateType,
    /// The analysis found no private type and left at least one component unclassified.
    Unknown,
}

impl TypePrivacy {
    /// Classifies the type as declared. A generic parameter contributes no private
    /// type of its own, regardless of how it is later substituted.
    ///
    /// For omitted type arguments, the analysis follows the defaults in the type declaration,
    /// including any further omitted type arguments those defaults use.
    pub(crate) fn of(ty: &Type, crate_: &Crate) -> Self {
        let mut pending = vec![ty];

        // A tuple like `(Inner, Inner)` queues both occurrences of `Inner`.
        // If `Inner` has a defaulted parameter, we only need to check its default once.
        // If each default in a chain repeats this pattern, expanding both occurrences
        // doubles the number of visits at each level.
        //
        // The key pairs the declaring type's ID with the parameter's index in its declaration.
        // For `Pair<A = u8, B = u16>`, `Pair<u32>` omits only `B` (index 1),
        // while `Pair` also omits `A` (index 0).
        let mut visited_defaults: HashSet<(Id, usize)> = HashSet::default();
        let mut result = Self::NoPrivateType;

        while let Some(ty) = pending.pop() {
            match ty {
                Type::ResolvedPath(path) => {
                    let generics = if let Some(item) = crate_.index.get(&path.id) {
                        let generics = match &item.inner {
                            ItemEnum::Struct(s) => &s.generics,
                            ItemEnum::Enum(e) => &e.generics,
                            ItemEnum::Union(u) => &u.generics,
                            _ => {
                                // A type alias can name a public type even when the alias or one of its
                                // arguments is private. Only descend into known structs, enums, and unions.
                                result = Self::Unknown;
                                continue;
                            }
                        };
                        if item.visibility != Visibility::Public {
                            return Self::ContainsPrivateType;
                        }
                        Some(generics)
                    } else {
                        // A path summary can identify a struct, enum, or union,
                        // so we can check its supplied arguments.
                        let kind = crate_.paths.get(&path.id).map(|summary| summary.kind);
                        if !matches!(
                            kind,
                            Some(ItemKind::Struct | ItemKind::Enum | ItemKind::Union)
                        ) {
                            result = Self::Unknown;
                            continue;
                        }
                        None
                    };

                    let args = positional_generic_arguments(path)
                        .expect("structs, enums, and unions take positional generic arguments");
                    for arg in args {
                        match arg {
                            GenericArg::Type(ty) => pending.push(ty),
                            GenericArg::Infer => result = Self::Unknown,
                            GenericArg::Lifetime(_) | GenericArg::Const(_) => {}
                        }
                    }
                    if let Some(decl) = generics {
                        // A default can refer to an earlier type parameter. We check that
                        // parameter's argument separately, whether supplied or defaulted,
                        // so we can inspect the default as written.
                        for (position, default) in omitted_type_defaults(&decl.params, args) {
                            if visited_defaults.insert((path.id, position)) {
                                pending.push(default);
                            }
                        }
                    } else {
                        // The path summary has no generic parameter list. Without it, we can't
                        // tell whether any type arguments were omitted or inspect their defaults.
                        result = Self::Unknown;
                    }
                }
                Type::Tuple(types) => pending.extend(types),
                Type::Array { type_, .. }
                | Type::Slice(type_)
                | Type::BorrowedRef { type_, .. }
                | Type::RawPointer { type_, .. } => pending.push(type_),
                Type::FunctionPointer(pointer) => {
                    pending.extend(pointer.sig.inputs.iter().map(|(_, ty)| ty));
                    pending.extend(&pointer.sig.output);
                }
                // A bound on `dyn Trait` or `impl Trait` can explicitly name a private type.
                // Leave the result unknown otherwise, since a supertrait or a defaulted argument
                // may introduce a private type.
                Type::DynTrait(object) => {
                    for bound in &object.traits {
                        push_explicit_trait_types(&bound.trait_, crate_, &mut pending);
                    }
                    result = Self::Unknown;
                }
                Type::ImplTrait(bounds) => {
                    for bound in bounds {
                        if let GenericBound::TraitBound { trait_, .. } = bound {
                            push_explicit_trait_types(trait_, crate_, &mut pending);
                        }
                    }
                    result = Self::Unknown;
                }
                Type::Generic(_) | Type::Primitive(_) => {}
                // Rustdoc records `_` without its inferred type.
                Type::Infer
                // We do not resolve associated types from impls or bounds.
                // When a projection stays abstract, we do not check its components' visibility.
                | Type::QualifiedPath { .. }
                // Unstable pattern types are outside the scope of this check.
                | Type::Pat { .. } => {
                    result = Self::Unknown;
                }
            }
        }

        result
    }
}

fn push_explicit_trait_types<'a>(path: &'a Path, crate_: &Crate, pending: &mut Vec<&'a Type>) {
    let Some(args) = path.args.as_deref() else {
        return;
    };
    let is_trait = match crate_.index.get(&path.id) {
        Some(item) => matches!(item.inner, ItemEnum::Trait(_)),
        None => crate_
            .paths
            .get(&path.id)
            .is_some_and(|summary| summary.kind == ItemKind::Trait),
    };
    if !is_trait {
        // Trait aliases can discard type arguments. With `trait AsDebug<T> = Debug`,
        // a `dyn AsDebug<Private>` self type reduces to `dyn Debug`.
        return;
    }

    match args {
        GenericArgs::AngleBracketed { args, constraints } => {
            for arg in args {
                if let GenericArg::Type(ty) = arg {
                    pending.push(ty);
                }
            }
            for constraint in constraints {
                if let AssocItemConstraintKind::Equality(Term::Type(ty)) = &constraint.binding {
                    pending.push(ty);
                }
            }
        }
        GenericArgs::Parenthesized { inputs, output } => {
            pending.extend(inputs);
            pending.extend(output);
        }
        GenericArgs::ReturnTypeNotation => {
            unreachable!("return type notation applies to an associated function, not a trait")
        }
    }
}

fn omitted_type_defaults<'a>(
    params: &'a [GenericParamDef],
    args: &[GenericArg],
) -> impl Iterator<Item = (usize, &'a Type)> {
    // Lifetimes can be elided independently of the type and const arguments.
    // Each remaining argument occupies one position, including an explicit `_`.
    let supplied = args
        .iter()
        .filter(|arg| !matches!(arg, GenericArg::Lifetime(_)))
        .count();
    params
        .iter()
        .enumerate()
        .filter(|(_, p)| !matches!(p.kind, GenericParamDefKind::Lifetime { .. }))
        .skip(supplied)
        .filter_map(|(position, p)| match &p.kind {
            GenericParamDefKind::Type { default, .. } => Some((
                position,
                default
                    .as_ref()
                    .expect("an omitted type argument must have a default"),
            )),
            _ => None,
        })
}
