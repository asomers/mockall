// vim: tw=80
//! Spies on methods that name `Self` in their signatures
#![deny(warnings)]

use futures::executor::block_on;
use mockall::*;

mod trait_spy {
    use super::*;

    #[autospy]
    trait Shape {
        fn same(&self, other: &Self) -> bool;
        fn absorb(&mut self, other: Self);
        fn swap_with(&mut self, other: &mut Self);
        fn scaled(&self, by: u32) -> Self;
        fn grown(self, by: u32) -> Self;
        fn halved(self) -> Option<Self> where Self: Sized;
        fn try_scaled(&self, by: u32) -> Result<Self, String>
            where Self: Sized;
        async fn copied(&self) -> Self;
        fn unit() -> Self where Self: Sized;
        fn size(&self) -> u32;
    }

    struct Square(u32);
    impl Shape for Square {
        fn same(&self, other: &Self) -> bool {
            self.0 == other.0
        }
        fn absorb(&mut self, other: Self) {
            self.0 += other.0;
        }
        fn swap_with(&mut self, other: &mut Self) {
            std::mem::swap(&mut self.0, &mut other.0);
        }
        fn scaled(&self, by: u32) -> Self {
            Square(self.0 * by)
        }
        fn grown(self, by: u32) -> Self {
            Square(self.0 + by)
        }
        fn halved(self) -> Option<Self> {
            (self.0 % 2 == 0).then_some(Square(self.0 / 2))
        }
        fn try_scaled(&self, by: u32) -> Result<Self, String> {
            if by > 0 {
                Ok(Square(self.0 * by))
            } else {
                Err("zero".to_owned())
            }
        }
        async fn copied(&self) -> Self {
            Square(self.0)
        }
        fn unit() -> Self {
            Square(1)
        }
        fn size(&self) -> u32 {
            self.0
        }
    }

    #[test]
    fn passes_real_objects() {
        let mut a = SpyShape::new(Square(2));
        let mut b = SpyShape::new(Square(3));
        assert!(!a.same(&b));
        a.swap_with(&mut b);
        assert_eq!((a.size(), b.size()), (3, 2));
        a.absorb(b);
        assert_eq!(a.size(), 5);
    }

    #[test]
    fn returns_spies() {
        let a = SpyShape::new(Square(2));
        assert_eq!(a.scaled(3).size(), 6);
        assert_eq!(a.try_scaled(3).unwrap().size(), 6);
        assert_eq!(a.try_scaled(0).err().unwrap(), "zero");
        assert_eq!(block_on(a.copied()).size(), 2);
        assert_eq!(a.grown(1).size(), 3);
        assert_eq!(SpyShape::new(Square(4)).halved().unwrap().size(), 2);
        assert!(SpyShape::new(Square(3)).halved().is_none());
    }

    #[test]
    fn consumed_spy_keeps_expectations() {
        let mut a = SpyShape::new(Square(3));
        a.expect_size()
            .times(2)
            .return_const(99u32);
        let a = a.grown(1);
        assert_eq!(a.size(), 99);
        let a = a.halved().unwrap();
        assert_eq!(a.size(), 99);
    }

    #[test]
    fn overrides() {
        let mut a = SpyShape::new(Square(1));
        a.expect_scaled()
            .returning(|by| SpyShape::new(Square(by + 100)));
        a.expect_same()
            .withf(|other| other.size() == 7)
            .return_const(true);
        assert_eq!(a.scaled(1).size(), 101);
        assert!(a.same(&SpyShape::new(Square(7))));
        assert!(!a.same(&SpyShape::new(Square(8))));
    }

    #[test]
    fn static_method() {
        let ctx = SpyShape::<Square>::unit_context();
        ctx.expect()
            .returning(|| SpyShape::new(Square::unit()));
        assert_eq!(SpyShape::<Square>::unit().size(), 1);
    }
}

mod struct_spy {
    use super::*;

    pub struct Money(u32);

    #[autospy]
    impl Money {
        pub fn same(&self, other: &Self) -> bool {
            self.0 == other.0
        }
        pub fn plus(&self, other: Self) -> Self {
            Money(self.0 + other.0)
        }
        pub fn doubled(self) -> Self {
            Money(self.0 * 2)
        }
        pub fn minus(&self, other: &Self) -> Option<Self> {
            self.0.checked_sub(other.0).map(Money)
        }
        pub fn value(&self) -> u32 {
            self.0
        }
    }

    #[test]
    fn delegates() {
        let a: SpyMoney = Money(5).into_spy();
        let b: SpyMoney = Money(3).into_spy();
        assert!(!a.same(&b));
        assert_eq!(a.minus(&b).unwrap().value(), 2);
        assert!(b.minus(&a).is_none());
        assert_eq!(a.plus(b).value(), 8);
        assert_eq!(a.doubled().value(), 10);
    }

    #[test]
    fn consumed_spy_keeps_expectations() {
        let mut a: SpyMoney = Money(5).into_spy();
        a.expect_value()
            .times(1)
            .return_const(1u32);
        assert_eq!(a.doubled().value(), 1);
    }

    #[test]
    fn overrides() {
        let mut a: SpyMoney = Money(5).into_spy();
        a.expect_plus()
            .returning(|other| other);
        assert_eq!(a.plus(Money(3).into_spy()).value(), 3);
    }
}

#[allow(clippy::needless_arbitrary_self_type)]
mod typed_receiver {
    use super::*;

    #[autospy]
    trait Parcel {
        fn open(self: Box<Self>) -> u32;
        fn repack(self: Box<Self>, extra: u32) -> Self;
        fn weigh(self: &Self, other: &Self) -> u32;
    }

    struct Real(u32);
    impl Parcel for Real {
        fn open(self: Box<Self>) -> u32 {
            self.0
        }
        fn repack(self: Box<Self>, extra: u32) -> Self {
            Real(self.0 + extra)
        }
        fn weigh(self: &Self, other: &Self) -> u32 {
            self.0 + other.0
        }
    }

    #[test]
    fn delegates() {
        let spy = Box::new(SpyParcel::new(Real(1)));
        assert_eq!(spy.weigh(&SpyParcel::new(Real(4))), 5);
        assert_eq!(Box::new(spy.repack(2)).open(), 3);
    }

    #[test]
    fn overrides() {
        let mut spy = Box::new(SpyParcel::new(Real(1)));
        spy.expect_open()
            .return_const(9u32);
        assert_eq!(spy.open(), 9);
    }
}
