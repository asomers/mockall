// vim: tw=80
//! Spies on methods that return `impl Trait`
#![deny(warnings)]

use futures::{Future, Stream, StreamExt, executor::block_on, future, stream};
use mockall::*;

mod trait_future {
    use super::*;

    #[autospy]
    trait Service {
        fn get(&self, x: u32) -> impl Future<Output = u32>;
        fn greet(&self, greeting: &str, name: &str)
            -> impl Future<Output = String> + Send;
    }

    struct Real(u32);
    impl Service for Real {
        fn get(&self, x: u32) -> impl Future<Output = u32> {
            future::lazy(move |_| self.0 + x)
        }
        fn greet(&self, greeting: &str, name: &str)
            -> impl Future<Output = String> + Send
        {
            future::ready(format!("{greeting} {name}"))
        }
    }

    #[test]
    fn delegates() {
        let spy = SpyService::new(Real(1));
        assert_eq!(block_on(spy.get(2)), 3);
        assert_eq!(block_on(spy.greet("hi", "bob")), "hi bob");
    }

    #[test]
    fn overrides() {
        let mut spy = SpyService::new(Real(1));
        spy.expect_get()
            .returning(|x| Box::pin(future::ready(x * 10)));
        assert_eq!(block_on(spy.get(2)), 20);
        assert_eq!(block_on(spy.greet("hi", "bob")), "hi bob");
    }

    #[test]
    fn calling_real() {
        let mut spy = SpyService::new(Real(1));
        spy.expect_greet()
            .withf(|_, name| name == "bob")
            .times(1)
            .calling_real();
        assert_eq!(block_on(spy.greet("hi", "bob")), "hi bob");
    }
}

mod trait_other {
    use super::*;

    #[autospy]
    trait Source {
        fn items(&self) -> impl Iterator<Item = u32>;
        fn stream(&self) -> impl Stream<Item = u32>;
        fn into_items(self) -> impl Iterator<Item = u32>;
    }

    struct Real(Vec<u32>);
    impl Source for Real {
        fn items(&self) -> impl Iterator<Item = u32> {
            self.0.iter().copied()
        }
        fn stream(&self) -> impl Stream<Item = u32> {
            stream::iter(self.0.iter().copied())
        }
        fn into_items(self) -> impl Iterator<Item = u32> {
            self.0.into_iter()
        }
    }

    #[test]
    fn delegates() {
        let spy = SpySource::new(Real(vec![1, 2]));
        assert_eq!(spy.items().collect::<Vec<_>>(), [1, 2]);
        assert_eq!(block_on(spy.stream().collect::<Vec<_>>()), [1, 2]);
        assert_eq!(spy.into_items().collect::<Vec<_>>(), [1, 2]);
    }

    #[test]
    fn overrides() {
        let mut spy = SpySource::new(Real(vec![1, 2]));
        spy.expect_items()
            .returning(|| Box::new([7].into_iter()));
        spy.expect_stream()
            .returning(|| Box::pin(stream::iter([8])));
        assert_eq!(spy.items().collect::<Vec<_>>(), [7]);
        assert_eq!(block_on(spy.stream().collect::<Vec<_>>()), [8]);
    }
}

mod struct_impl {
    use super::*;

    pub struct Counter(u32);

    #[autospy]
    impl Counter {
        pub fn get(&self, x: u32) -> impl Future<Output = u32> {
            future::ready(self.0 + x)
        }
        pub fn upto(&self) -> impl Iterator<Item = u32> {
            0..self.0
        }
    }

    #[test]
    fn delegates() {
        let spy = SpyCounter::new(Counter(3));
        assert_eq!(block_on(spy.get(1)), 4);
        assert_eq!(spy.upto().collect::<Vec<_>>(), [0, 1, 2]);
    }

    #[test]
    fn overrides() {
        let mut spy = SpyCounter::new(Counter(3));
        spy.expect_get()
            .returning(|_| Box::pin(future::ready(0)));
        spy.expect_upto()
            .returning(|| Box::new(5..6));
        assert_eq!(block_on(spy.get(1)), 0);
        assert_eq!(spy.upto().collect::<Vec<_>>(), [5]);
    }
}
