pub struct MultiMethodOwner;

impl MultiMethodOwner {
    pub fn first(&self) {}

    pub fn second(&self) {}
}

pub trait PointerMethods {
    fn first() {}
}

impl PointerMethods for *const MultiMethodOwner {}

pub struct Source;

pub trait ReadFrom<T> {
    fn read() {}
}

impl ReadFrom<Source> for MultiMethodOwner {}
