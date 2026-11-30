pub trait Decode {
    fn read();
}

impl Decode for String {
    fn read() {}
}
