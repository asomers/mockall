// vim: tw=80
//! Edge case tests for spy: different impl types with same spy
#![deny(warnings)]

use mockall::*;

trait Computable {
    fn compute(&self, x: u32) -> u32;
}

struct Doubler;
impl Computable for Doubler {
    fn compute(&self, x: u32) -> u32 {
        x * 2
    }
}

struct Tripler;
impl Computable for Tripler {
    fn compute(&self, x: u32) -> u32 {
        x * 3
    }
}

spy! {
    Calc {
    }
    impl Computable for Calc {
        fn compute(&self, x: u32) -> u32;
    }
}

#[test]
fn into_spy_with_different_impl_types() {
    use mockall::IntoSpy;
    let spy_doubler: SpyCalc<_> = Doubler.into_spy();
    assert_eq!(spy_doubler.compute(5), 10);

    let spy_tripler: SpyCalc<_> = Tripler.into_spy();
    assert_eq!(spy_tripler.compute(5), 15);
}

#[test]
fn different_impl_types_same_spy() {
    let spy_doubler = SpyCalc::new(Doubler);
    assert_eq!(spy_doubler.compute(5), 10);

    let spy_tripler = SpyCalc::new(Tripler);
    assert_eq!(spy_tripler.compute(5), 15);
}

#[test]
fn override_with_different_impls() {
    let mut spy = SpyCalc::new(Doubler);
    spy.expect_compute()
        .returning(|x| x + 1);
    assert_eq!(spy.compute(5), 6);

    let mut spy2 = SpyCalc::new(Tripler);
    spy2.expect_compute()
        .returning(|x| x + 1);
    assert_eq!(spy2.compute(5), 6);
}

mod non_copy_args {
    use super::*;

    #[autospy]
    trait Measure {
        fn len(&self, s: String) -> usize;
    }

    struct Real;
    impl Measure for Real {
        fn len(&self, s: String) -> usize {
            s.len()
        }
    }

    #[test]
    fn delegates() {
        let spy = SpyMeasure::new(Real);
        assert_eq!(spy.len("abc".to_owned()), 3);
    }
}

mod reference_returns {
    use super::*;

    #[autospy]
    trait Holder {
        fn get(&self) -> &u32;
        fn get_mut(&mut self) -> &mut u32;
    }

    struct Real(u32);
    impl Holder for Real {
        fn get(&self) -> &u32 {
            &self.0
        }
        fn get_mut(&mut self) -> &mut u32 {
            &mut self.0
        }
    }

    #[test]
    fn delegates() {
        let mut spy = SpyHolder::new(Real(1));
        *spy.get_mut() = 2;
        assert_eq!(*spy.get(), 2);
    }

    #[test]
    fn calling_real() {
        let mut spy = SpyHolder::new(Real(1));
        spy.expect_get()
            .times(1)
            .calling_real();
        assert_eq!(*spy.get(), 1);
    }
}

mod closure_args {
    use super::*;

    #[autospy]
    trait Apply {
        fn apply<F: Fn(u32) -> u32 + 'static>(&self, f: F) -> u32;
    }

    struct Real;
    impl Apply for Real {
        fn apply<F: Fn(u32) -> u32 + 'static>(&self, f: F) -> u32 {
            f(1)
        }
    }

    #[test]
    fn delegates() {
        let spy = SpyApply::new(Real);
        assert_eq!(spy.apply(|x| x + 1), 2);
    }

    #[test]
    fn overrides() {
        let mut spy = SpyApply::new(Real);
        spy.expect_apply()
            .returning(|f| f(10));
        assert_eq!(spy.apply(|x| x + 1), 11);
    }
}

mod concretized_args {
    use super::*;
    use std::path::Path;

    #[autospy]
    trait PathLen {
        #[concretize]
        fn len<P: AsRef<Path>>(&self, p: P) -> usize;
    }

    struct Real;
    impl PathLen for Real {
        fn len<P: AsRef<Path>>(&self, p: P) -> usize {
            p.as_ref().as_os_str().len()
        }
    }

    #[test]
    fn delegates() {
        let spy = SpyPathLen::new(Real);
        assert_eq!(spy.len(String::from("ab")), 2);
    }
}

mod verification {
    use super::*;
    use mockall::predicate::*;

    #[test]
    #[should_panic(expected = "No matching expectation found")]
    fn never_with_other_expectations() {
        let mut spy = SpyCalc::new(Doubler);
        spy.expect_compute()
            .with(eq(1))
            .never();
        spy.expect_compute()
            .with(eq(2))
            .return_const(0u32);
        spy.compute(1);
    }

    #[test]
    #[should_panic(expected = "No matching expectation found")]
    fn too_many_calls_with_other_expectations() {
        let mut spy = SpyCalc::new(Doubler);
        spy.expect_compute()
            .with(eq(1))
            .times(1)
            .return_const(0u32);
        spy.expect_compute()
            .with(eq(2))
            .return_const(0u32);
        spy.compute(1);
        spy.compute(1);
    }

    #[test]
    fn unmatched_args_delegate() {
        let mut spy = SpyCalc::new(Doubler);
        spy.expect_compute()
            .with(eq(1))
            .return_const(0u32);
        assert_eq!(spy.compute(5), 10);
    }
}

mod associated_types {
    use super::*;

    #[autospy(type Item=u32;)]
    trait Source {
        type Item;
        fn next(&self) -> Self::Item;
    }

    struct Real;
    impl Source for Real {
        type Item = u32;
        fn next(&self) -> u32 {
            7
        }
    }

    #[test]
    fn delegates() {
        let spy = SpySource::new(Real);
        assert_eq!(spy.next(), 7);
    }
}

mod generic_and_static_methods {
    use super::*;

    #[autospy]
    trait Echo {
        fn echo<T: 'static>(&self, t: T) -> T;
        fn name() -> &'static str where Self: Sized;
    }

    struct Real;
    impl Echo for Real {
        fn echo<T: 'static>(&self, t: T) -> T {
            t
        }
        fn name() -> &'static str {
            "real"
        }
    }

    #[test]
    fn delegates() {
        let spy = SpyEcho::new(Real);
        assert_eq!(spy.echo(5u8), 5);
        assert_eq!(Real::name(), "real");
    }

    #[test]
    fn overrides() {
        let mut spy = SpyEcho::new(Real);
        spy.expect_echo::<u8>()
            .return_const(42u8);
        assert_eq!(spy.echo(5u8), 42);
        assert_eq!(spy.echo(5u16), 5);
    }
}
