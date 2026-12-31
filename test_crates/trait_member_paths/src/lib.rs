#![no_std]

mod inner {
    pub trait Parser {
        type Parsed;
        const MAX_LEN: usize;
        fn parse(input: &str) -> Self::Parsed;
    }
}

#[doc(hidden)]
pub use inner::Parser as HiddenParser;
pub use inner::*;
