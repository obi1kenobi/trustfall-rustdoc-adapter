#![feature(trait_alias, type_alias_impl_trait)]

pub struct Reader<T>(T);

struct Private;

impl Private {
    pub const PRIVATE_OWNER: () = ();
}

impl Reader<Private> {
    pub const PRIVATE_ARGUMENT: () = ();
}

#[expect(private_interfaces)]
pub struct WithPrivateDefault<const N: usize, T = Option<Private>>([T; N]);

impl WithPrivateDefault<8> {
    pub const PRIVATE_DEFAULT: () = ();
}

impl WithPrivateDefault<8, u8> {
    pub const OVERRIDDEN_PRIVATE_DEFAULT: () = ();
}

#[expect(private_interfaces)]
pub struct WithNestedDefault<T = WithPrivateDefault<8>>(T);

impl WithNestedDefault {
    pub const NESTED_PRIVATE_DEFAULT: () = ();
}

#[expect(private_interfaces)]
pub struct TwoDefaults<A = Private, B = u8>(A, B);

pub type PublicDefaults = (TwoDefaults<u16>, TwoDefaults<u32>);
#[expect(private_interfaces)]
pub type ExplicitProjection = (
    TwoDefaults<u16>,
    TwoDefaults<<std::iter::Once<Private> as Iterator>::Item>,
    TwoDefaults<u32>,
);

impl Reader<(TwoDefaults<u16>, TwoDefaults, TwoDefaults<u32>)> {
    pub const DIFFERENT_OMITTED_ARGUMENTS: () = ();
}

pub(crate) enum CrateOnly {}

impl Reader<CrateOnly> {
    pub const CRATE_VISIBLE_ARGUMENT: () = ();
}

mod inner {
    pub struct Public;

    mod nested {
        pub(super) union Restricted {
            pub byte: u8,
        }
    }

    impl super::Reader<Option<&'static nested::Restricted>> {
        pub const NESTED_RESTRICTED_ARGUMENT: () = ();
    }
}

// Rust infers `Reader`'s type argument in `Reader::INFERRED_PUBLIC_ARGUMENT`,
// so downstream code can use the constant without naming `inner::Public`.
impl Reader<Option<&'static inner::Public>> {
    pub const INFERRED_PUBLIC_ARGUMENT: () = ();
}

impl Reader<fn(&[Private])> {
    pub const PRIVATE_CALLBACK_INPUT: () = ();
}

impl Reader<fn() -> ([*const Private; 2], usize)> {
    pub const PRIVATE_CALLBACK_RETURN: () = ();
}

pub trait Tag<T> {}

impl Reader<&'static dyn Tag<Private>> {
    pub const PRIVATE_TRAIT_ARGUMENT: () = ();
}

impl Reader<&'static dyn Iterator<Item = Private>> {
    pub const PRIVATE_ITERATOR_ITEM: () = ();
}

impl Reader<&'static dyn Iterator<Item = u8>> {
    pub const PUBLIC_ITERATOR_ITEM: () = ();
}

impl Reader<&'static dyn Fn(u8, Private)> {
    pub const PRIVATE_FN_INPUT: () = ();
}

impl Reader<&'static dyn Fn() -> Private> {
    pub const PRIVATE_FN_OUTPUT: () = ();
}

impl Reader<&'static dyn Fn(u8) -> u16> {
    pub const PUBLIC_FN_INPUT_AND_OUTPUT: () = ();
}

// The alias discards its argument, so downstream code can use the constant
// without naming `Private`.
pub trait AsDebug<T> = std::fmt::Debug;

impl Reader<&'static dyn AsDebug<Private>> {
    pub const UNUSED_TRAIT_ALIAS_ARGUMENT: () = ();
}

#[expect(private_interfaces)]
pub type PrivateItem = Reader<impl Send + Iterator<Item = Private>>;

#[define_opaque(PrivateItem)]
pub fn private_item() -> PrivateItem {
    Reader(std::iter::empty::<Private>())
}

// The opaque alias exposes `Item = Private` in the self type.
impl PrivateItem {
    pub const PRIVATE_OPAQUE_ITEM: () = ();
}

impl Iterator for Private {
    type Item = u8;

    fn next(&mut self) -> Option<u8> {
        None
    }
}

pub type PublicItem = Reader<impl Iterator<Item = u8>>;

#[define_opaque(PublicItem)]
pub fn public_item() -> PublicItem {
    Reader(Private)
}

// The opaque alias exposes `Item = u8` and hides the private iterator type.
// Downstream code can use `Reader::PUBLIC_OPAQUE_ITEM`.
impl PublicItem {
    pub const PUBLIC_OPAQUE_ITEM: () = ();
}

impl<T> Reader<T> {
    pub const GENERIC: () = ();
}

#[doc(hidden)]
impl Reader<u8> {
    pub const HIDDEN_IMPL: () = ();
}

pub trait Limit {
    const TRAIT_CONSTANT: ();
}

impl Limit for Reader<Private> {
    const TRAIT_CONSTANT: () = ();
}
