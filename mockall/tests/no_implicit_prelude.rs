#![no_implicit_prelude]
#![allow(dead_code, non_camel_case_types)]

extern crate mockall;

struct Box;
struct Option;
struct Result;
struct Vec;
struct String;
struct Some;
struct None;
struct Send;
struct Sync;
struct Clone;
struct Default;
struct std;
struct core;

#[mockall::automock]
trait Foo {
    fn foo(&self) -> u32;
    fn bar() -> u32;
}

mockall::mock! {
    Bar {
        fn bar(&self) -> u32;
    }
}

#[mockall::automock]
trait SliceFoo {
    #[mockall::concretize]
    fn foo<P: ::core::fmt::Debug>(&self, values: &[P]) -> u32;
}

#[test]
fn test_foo() {
    let mut mock = MockFoo::new();
    mock.expect_foo().return_const(42u32);
    ::std::assert_eq!(mock.foo(), 42);
}

#[test]
fn test_bar() {
    let ctx = MockFoo::bar_context();
    ctx.expect().returning(|| 42);
    ::std::assert_eq!(42, MockFoo::bar());
}

#[test]
fn test_mock_macro() {
    let mut mock = MockBar::new();
    mock.expect_bar().return_const(42u32);
    ::std::assert_eq!(mock.bar(), 42);
}

#[test]
fn concretized_slice() {
    let mut mock = MockSliceFoo::new();

    mock.expect_foo().return_const(42u32);

    ::std::assert_eq!(mock.foo(&[1u32, 2, 3]), 42);
}
