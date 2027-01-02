//! Keep every inherent method in this crate free of `#[target_feature]`
//! and give it an ABI that permits unwinding. The adapter can then skip
//! searches for required target features or `unwind = false` on `inherent_impl`
//! but must still find `fast` through `impl`.

pub struct Foo;

impl Foo {
    pub fn ordinary() {}

    // If both inherent methods used the Rust ABI, the lookup test would pass
    // even if the adapter treated every non-Rust ABI as non-unwinding.
    pub extern "C-unwind" fn c_unwind() {}
}

pub trait Accelerated {
    unsafe extern "C" fn fast();
}

impl Accelerated for Foo {
    #[target_feature(enable = "sse2")]
    unsafe extern "C" fn fast() {}
}
