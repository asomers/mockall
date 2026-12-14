#![no_implicit_prelude]

extern crate mockall;

#[mockall::automock]
trait Foo {
    fn foo(&self) -> u32;
}

#[test]
fn test_foo() {
    let mut mock = MockFoo::new();
    mock.expect_foo().return_const(42u32);
    ::std::assert_eq!(mock.foo(), 42);
}
