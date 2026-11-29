#![feature(auto_traits, negative_impls, sized_hierarchy)]

use core::marker::{MetaSized, PhantomData, PointeeSized};

pub trait Decode {}

// `CopyReader` declares a positive `Transferable` impl, `Reader` declares a negative impl,
// and the compiler infers the impl for `Plain`.
pub auto trait Transferable {}

#[derive(Clone, Copy, PartialEq)]
pub enum Plain {
    Unit,
}

impl Decode for Plain {}
impl DecodeWithDefault for Plain {}

impl Plain
where
    Plain: Copy,
{
    pub fn plain_where_copy() {}
}

pub trait CopyMarker: Copy {}

// The unused lifetime places no bound on `T`. This blanket impl still proves
// `CopyMarker` for every `T: Copy`.
impl<'unused, T: Copy> CopyMarker for T {}

pub struct CopyReader<T: Copy>(pub T);
impl<T: Copy> Transferable for CopyReader<T> {}

impl<T: Copy + CopyMarker> CopyReader<T> {
    pub fn owner_already_requires_copy() {}
}

pub struct MarkedReader<T: CopyMarker>(pub T);

impl<T: CopyMarker + Copy> MarkedReader<T> {
    pub fn copy_implied_by_marker() {}
}

pub struct Reader<T>(pub T);

impl<T> Decode for Reader<T> {}
impl<T> !Transferable for Reader<T> {}

impl<T: CopyMarker> Reader<T> {
    pub fn conditional_blanket_reader() {}
}

pub trait DecodeWithDefault<A = &'static Self> {}

// The default supplies `&'static Reader<T>`, so this impl requires `T: 'static`.
// A `Reader` holding a short-lived reference is legal but cannot use this impl.
impl<T> DecodeWithDefault for Reader<T> {}

impl Reader<u8> {
    pub fn byte_reader() {}
}

impl<U> Reader<Vec<U>> {
    pub fn vector_reader() {}
}

impl Reader<()> {
    pub fn unit_reader() {}
}

impl<U> Reader<&U> {
    pub fn reference_reader() {}
}

impl<T> Reader<T>
where
    T: Sized,
{
    pub fn explicitly_sized() {}
}

impl<U: Copy> Reader<U> {
    pub fn copy_reader() {}
}

#[expect(
    drop_bounds,
    reason = "exercise an explicit Drop bound in rustdoc JSON"
)]
impl<T: Drop> Reader<T> {
    pub fn drop_reader() {}
}

// Give each bound its own impl so recognizing one cannot mask a missing exclusion for another.
macro_rules! reader_impls {
    ($($method:ident: $bound:path),+ $(,)?) => {
        $(
            impl<T: $bound> Reader<T> {
                pub fn $method() {}
            }
        )+
    };
}

reader_impls! {
    clone_reader: Clone,
    unwind_safe_reader: core::panic::UnwindSafe,
    debug_reader: core::fmt::Debug,
    hash_reader: core::hash::Hash,
    eq_reader: Eq,
    ord_reader: Ord,
    partial_eq_reader: PartialEq,
    partial_ord_reader: PartialOrd,
    send_reader: Send,
    sync_reader: Sync,
    unpin_reader: Unpin,
    ref_unwind_safe_reader: core::panic::RefUnwindSafe,
    display_reader: core::fmt::Display,
    from_str_reader: core::str::FromStr,
    error_reader: core::error::Error,
    iterator_reader: Iterator,
    into_iterator_reader: IntoIterator,
    double_ended_iterator_reader: DoubleEndedIterator,
    exact_size_iterator_reader: ExactSizeIterator,
    fused_iterator_reader: core::iter::FusedIterator,
    deref_reader: core::ops::Deref,
    deref_mut_reader: core::ops::DerefMut,
    future_reader: core::future::Future,
}

pub mod local {
    pub trait Sized {}
    impl Sized for u8 {}

    pub trait Copy {}
    impl Copy for &'static mut u8 {}
}

impl<U: local::Sized> Reader<U> {
    pub fn locally_sized_reader() {}
}

impl<T: local::Copy> Reader<T> {
    pub fn locally_copy_reader() {}
}

impl<T: local::Sized + Copy> Reader<T> {
    pub fn local_sized_and_standard_copy_reader() {}
}

pub trait Byte {
    type Value;
}

impl<T> Byte for T {
    type Value = T;
}

impl<T: Byte> Reader<T> {
    pub fn blanket_byte_reader() {}
}

pub trait MarkerFor<V = u8> {}
impl<T> MarkerFor<u16> for T {}
impl MarkerFor<u8> for u8 {}

// The blanket impl supplies `MarkerFor<u16>`, while this bound selects the default `u8`.
impl<T: MarkerFor> Reader<T> {
    pub fn default_marker_reader() {}
}

pub struct StaticReader<T: 'static>(pub T);

// Every legal `T` is `'static` and therefore implements `Any`. This crate's rustdoc
// omits the trait definition and the blanket impl declaration from `core`,
// so the query returns `null` for this impl.
impl<T: core::any::Any> StaticReader<T> {
    pub fn external_blanket_reader() {}
}

// The blanket `Byte` impl makes `u8: Byte<Value = T>` require `T = u8`.
// The fixed impl below covers that sole legal argument. The adapter cannot
// prove this from a bound on `u8`.
pub struct OnlyByte<T>(pub T)
where
    u8: Byte<Value = T>;

impl OnlyByte<u8> {
    pub fn only_byte() {}
}

// Here the bound is on `T` itself. Proving that only `u8` is legal requires
// using the blanket impl's `Value = T` to resolve the inline constraint `Value = u8`.
pub struct OnlyByteInline<T: Byte<Value = u8>>(pub T);

impl OnlyByteInline<u8> {
    pub fn only_byte_inline() {}
}

pub struct Mapped<T: Byte>(pub T);

impl<T: Byte> Mapped<T> {
    pub fn any_associated_value() {}
}

impl<T: Byte<Value = u8>> Mapped<T> {
    pub fn requires_byte_value() {}
}

pub struct Pair<A, B = u8>(pub A, pub B);

impl<A, B> Decode for &Pair<A, B> {}

impl<X, Y> Pair<Y, X> {
    pub fn swapped_parameters() {}
}

impl<X> Pair<X, X> {
    pub fn repeated_parameter() {}
}

impl<X> Pair<X, u8> {
    pub fn fixed_second_parameter() {}
}

impl<X> Pair<X> {
    pub fn default_second_parameter() {}
}

impl<X, Y> Pair<Vec<X>, Y> {
    pub fn wrapped_first_parameter() {}
}

impl<X, Y: Copy> Pair<X, Y> {
    pub fn copy_second_parameter() {}
}

impl<X: PartialEq<X>, Y> Pair<Y, X> {
    pub fn compare_second_with_itself() {}
}

impl<X: PartialOrd<X>, Y> Pair<Y, X> {
    pub fn order_second_with_itself() {}
}

impl<X, Y: PartialEq<X>> Pair<X, Y> {
    pub fn compare_second_with_first() {}
}

impl<X, Y: PartialOrd<X>> Pair<X, Y> {
    pub fn order_second_with_first() {}
}

pub struct PairWithCopy<A: Copy, B>(pub A, pub B);

impl<A: Copy + PartialEq<B>, B> PairWithCopy<A, B> {
    pub fn compare_copy_first_with_second() {}
}

impl<A: Copy, B: PartialOrd<A>> PairWithCopy<A, B> {
    pub fn order_second_with_copy_first() {}
}

pub trait RelatedTo<T> {}
impl RelatedTo<u16> for u8 {}
impl RelatedTo<u8> for u8 {}
impl RelatedTo<u8> for u16 {}
impl RelatedTo<u32> for u8 {}

pub struct Related<A, B>(pub A, pub B)
where
    A: RelatedTo<B>;

impl<X, Y: RelatedTo<X>> Related<Y, X> {
    pub fn matching_relation() {}
}

impl<X: Copy, Y: RelatedTo<X>> Related<Y, X> {
    pub fn copy_related_argument() {}
}

impl<X, Y: RelatedTo<X>> Related<Y, X>
where
    X: RelatedTo<Y>,
{
    pub fn additional_reverse_relation() {}
}

// `Related<u16, u8>` meets the owner's bound, but `u16: RelatedTo<u16>` does not hold.
impl<X, Y: RelatedTo<X> + RelatedTo<Y>> Related<Y, X> {
    pub fn also_requires_relation_to_self() {}
}

pub union Widths<const N: usize, const M: usize> {
    pub first: [u8; N],
    pub second: [u8; M],
}

impl<const N: usize> Decode for Widths<N, N> {}

impl<const A: usize, const B: usize> Widths<B, A> {
    pub fn independent_widths() {}
}

pub type Width = usize;

impl<const A: Width, const B: usize> Widths<A, B> {
    pub fn aliased_const_parameter_type() {}
}

impl<const N: usize> Widths<N, N> {
    pub fn equal_widths() {}
}

#[derive(Default)]
pub struct Slot<T>(pub T);

impl<T> core::ops::Deref for Slot<T> {
    type Target = T;

    fn deref(&self) -> &T {
        &self.0
    }
}

impl DecodeWithDefault for Slot<u8> {}

impl core::fmt::LowerExp for Slot<u8> {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        core::fmt::LowerExp::fmt(&self.0, f)
    }
}

#[derive(Clone, PartialEq)]
pub struct View<'a, 'b>(pub &'a u8, pub &'b u8);

impl Default for View<'_, '_> {
    fn default() -> Self {
        Self(&0, &0)
    }
}

impl core::fmt::LowerExp for View<'_, '_> {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write!(f, "({:e}, {:e})", self.0, self.1)
    }
}

impl View<'_, '_> {
    pub fn independent_lifetimes() {}
}

impl<'a> View<'a, 'a> {
    pub fn equal_lifetimes() {}
}

impl View<'static, '_> {
    pub fn static_lifetime() {}
}

// The next two impls accept any choice of `'unused`.
impl<'unused: 'unused> View<'_, '_> {
    pub fn reflexive_unmapped_lifetime_bound() {}
}

impl<'unused> View<'_, '_>
where
    'static: 'unused,
{
    pub fn static_outlives_unmapped_lifetime() {}
}

// These bounds require `'a: 'b` through the intermediate lifetime.
impl<'a: 'middle, 'middle: 'b, 'b> View<'a, 'b> {
    pub fn requires_outlives_through_middle() {}
}

pub struct Reborrow<'long, 'short>(pub &'short &'long u8)
where
    &'long u8: 'short;

// The impl accepts every legal reborrow. Rustdoc records the owner's outlives
// bound on a reference type, which the predicate comparison cannot represent.
impl<'a, 'b> Reborrow<'a, 'b> {
    pub fn every_reborrow() {}
}

pub trait Marked<'a, const N: usize> {}
impl<'a, const N: usize> Marked<'a, N> for u8 {}

pub struct Window<'short, 'long: 'short, T: 'long, const N: usize>(pub &'short (), pub &'long T)
where
    T: Marked<'short, N>;

impl<'a, 'b, U, const K: usize> Window<'a, 'b, U, K>
where
    'b: 'a,
    U: 'b + Marked<'a, K>,
{
    pub fn matching_outlives_and_trait_arguments() {}
}

impl<'a: 'b, 'b: 'a, U: 'b + Marked<'a, K>, const K: usize> Window<'a, 'b, U, K> {
    pub fn also_requires_reverse_lifetime() {}
}

pub struct Buffer<'a, T, const N: usize, U>(pub &'a [T; N], pub U);

impl<'b, V, W, const M: usize> Buffer<'b, W, M, V> {
    pub fn mixed_parameters() {}
}

impl<'a, T, const N: usize> Buffer<'a, T, N, u8> {
    pub fn fixed_buffer_argument() {}
}

impl<'a, T, U> Buffer<'a, T, 2, U> {
    pub fn two_elements() {}
}

pub trait HasValue<V>: Byte<Value = V> {}
impl<T> HasValue<T> for T {}

// The blanket `Byte` impl sets `Value = Self` for sized types, so `T: HasValue<U>`
// forces `U = T`. Proving that the impl with repeated `T` covers every legal pair
// would require inferring this equality from the associated type.
pub struct MatchingBuffer<'a, T: HasValue<U>, Tag, U, const N: usize = 1> {
    pub data: &'a [T; N],
    pub tag: Tag,
    pub value: U,
}

impl<'a, T, Tag, const N: usize> MatchingBuffer<'a, T, Tag, T, N> {
    pub fn matching_buffer_arguments() {}
}

// `Tag` can vary independently of `T` and `U`. Reusing either parameter
// in the tag position excludes buffers with a different tag type.
impl<'a, T: HasValue<U>, U, const N: usize> MatchingBuffer<'a, T, T, U, N> {
    pub fn tag_matches_first() {}
}

impl<'a, T: HasValue<U>, U, const N: usize> MatchingBuffer<'a, T, U, U, N> {
    pub fn tag_matches_last() {}
}

// The `HasValue<U>` bound leaves `N` free to vary. Omitting `N` fixes it to the
// default of `1`, excluding buffers of length `2`.
impl<'a, T: HasValue<U>, Tag, U> MatchingBuffer<'a, T, Tag, U> {
    pub fn default_buffer_length() {}
}

pub struct MaybeSized<T: ?Sized>(pub T);

impl<T: Copy> Decode for MaybeSized<T> {}

impl<U> MaybeSized<U>
where
    U: ?Sized,
{
    pub fn also_for_str() {}
}

impl<U> MaybeSized<U> {
    pub fn sized_only() {}
}

pub fn check_sized_and_unsized_instantiations() {
    MaybeSized::<u8>::also_for_str();
    MaybeSized::<u8>::sized_only();
    MaybeSized::<str>::also_for_str();
}

impl<U: ?Sized + Byte> MaybeSized<U> {
    pub fn sized_blanket() {}
}

pub trait UnrestrictedMarker {}
impl<T: ?Sized> UnrestrictedMarker for T {}

impl<U: ?Sized + UnrestrictedMarker> MaybeSized<U> {
    pub fn unsized_blanket() {}
}

// The explicit `Sized` bound restores the requirement relaxed by `?Sized`,
// so the implicitly sized impl below covers every legal argument.
pub struct RestoredSized<T: ?Sized>(pub T)
where
    T: Sized;

// The unused lifetime has no position in the self type and adds no bound
// for the comparison with the owner's requirements.
impl<'unused, U> RestoredSized<U> {
    pub fn requires_sized() {}
}

pub struct ForMetaSized<T: MetaSized>(pub PhantomData<T>);

impl<T> ForMetaSized<T> {
    pub fn narrowed_meta_sized() {}
}

pub struct ForPointeeSized<T: PointeeSized>(pub PhantomData<T>);

impl<T> ForPointeeSized<T> {
    pub fn narrowed_pointee_sized() {}
}

impl<T: ?Sized> ForPointeeSized<T> {
    pub fn relaxed_pointee_sized() {}
}

pub const ONE: usize = 1;
pub const TWO: usize = 2;

pub trait Bound<const N: usize> {}
impl<T> Bound<1> for T {}
impl Bound<2> for u8 {}

// `ConstBound<u16>` is legal, but `u16` lacks the `Bound<2>` required by the impl.
// Rustdoc 1.102.0-nightly (2026-11-11) prints both const expressions as `{ _ }`.
// Comparing their spelling would incorrectly report that the impl covers every `ConstBound<T>`.
pub struct ConstBound<T: Bound<{ 0 + ONE }>>(pub T);

impl<T: Bound<{ 0 + TWO }>> ConstBound<T> {
    pub fn different_const_bounds() {}
}

pub type ByteAlias = u8;
pub trait ReadByte {}
impl ReadByte for ByteAlias {}

pub trait DecodeFrom<Source, Context: Copy = &'static Source> {}

impl<T> DecodeFrom<T, u8> for Reader<T> {}
impl<T: Copy> DecodeFrom<T, T> for CopyReader<T> {}
impl<T: Copy> DecodeFrom<T, T> for MaybeSized<T> {}

// The omitted second argument is `&'static T`, so a `Slot` holding a short-lived
// reference is legal but cannot use this impl.
impl<T> DecodeFrom<T> for Slot<T> {}

pub trait CompareWith<Other> {}

// The qualified self type and rustdoc's expansion of `Self` use different
// path spellings for the same `Reader<T>`.
impl<T> CompareWith<Self> for crate::Reader<T> {}

// The argument names the same declaration as the self type, but `&'static T`
// restricts this impl to `Slot<T>` where `T: 'static`.
impl<T> CompareWith<Slot<&'static T>> for Slot<T> {}

// Both paths take `T`. The `T: 'static` bound on `LocalKey` excludes
// a legal `CopyReader` holding a short-lived shared reference.
impl<T: Copy> CompareWith<std::thread::LocalKey<T>> for CopyReader<T> {}

impl<T: ?Sized> CompareWith<&'static T> for MaybeSized<T> {}
impl CompareWith<&'static str> for Pair<u8, u16> {}

pub trait BorrowFrom<Source> {}

impl<T> BorrowFrom<&'static str> for Reader<T> {}
impl<'a, 'b> BorrowFrom<&'a mut u8> for View<'a, 'b> {}
impl<'a, T> BorrowFrom<&'a str> for Slot<T> {}
impl<T: ?Sized> BorrowFrom<&str> for MaybeSized<T> {}
impl<T> BorrowFrom<&'static T> for Pair<u8, T> {}

pub trait TextFormat<'a, Unit, const WIDTH: usize, const QUOTED: bool, const SEP: char> {}

impl<'b, T, U, const N: usize> TextFormat<'b, U, N, true, ','> for Buffer<'b, T, N, U> {}
impl<T> TextFormat<'static, u8, 4, false, '\t'> for Reader<T> {}
impl<'a, T> TextFormat<'a, T, 4, false, ','> for Slot<T> {}
impl<const N: usize> TextFormat<'static, u8, N, true, ','> for View<'_, '_> {}
impl<T: Copy> TextFormat<'_, T, 4, false, ','> for CopyReader<T> {}

impl<T: Copy> TextFormat<'static, T, { ONE + TWO }, false, ','> for MaybeSized<T> {}
impl<'a: 'static, A: 'a, B> TextFormat<'a, A, 4, false, ','> for Pair<A, B> {}

pub trait DecodeFixed<Source: ?Sized> {}
pub struct Header;
pub union Word {
    pub bits: u32,
    pub bytes: [u8; 4],
}
pub struct Token<A: 'static = ()>(pub A);

impl<T> DecodeFixed<()> for Reader<T> {}
impl<T> DecodeFixed<[u8]> for Reader<T> {}
impl<T> DecodeFixed<&[u8]> for Reader<T> {}
impl<T> DecodeFixed<Header> for Reader<T> {}
impl<T> DecodeFixed<Plain> for Reader<T> {}
impl<T> DecodeFixed<Word> for Reader<T> {}
impl<T> DecodeFixed<String> for Reader<T> {}
impl<T> DecodeFixed<Token> for Reader<T> {}

impl<T> DecodeFixed<(&'static T, u8)> for Slot<T> {}
impl<T> DecodeFixed<[&'static T]> for Slot<T> {}
impl<T> DecodeFixed<&'static [T]> for Slot<T> {}
impl<T> DecodeFixed<Token<T>> for Slot<T> {}
impl<'a, 'b> DecodeFixed<Reborrow<'a, 'b>> for View<'a, 'b> {}
