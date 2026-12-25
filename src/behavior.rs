use crate::*;

#[macro_export]
macro_rules! parallel_any {
    ($($args:expr),+ $(,)?) => {
        $crate::FutureEx::not($crate::FutureEx::map(
            $crate::recursive_try_zip!(true, $($args),+),
            |x| x.is_ok(),
        ))
    };
}

#[macro_export]
macro_rules! parallel_all {
    ($($args:expr),+ $(,)?) => {
        $crate::FutureEx::map($crate::recursive_try_zip!(false, $($args),+), |x| x.is_ok())
    };
}

#[macro_export]
macro_rules! recursive_try_zip {
    ($inv:expr, $head:expr $(,)?) => { async {($head.await ^ $inv).then_some(()).ok_or(()) } };
    ($inv:expr, $head:expr, $($tail:expr),+  $(,)?) => {
        $crate::future::try_zip($crate::recursive_try_zip!($inv, $head), $crate::recursive_try_zip!($inv, $($tail),+))
    };
}

#[macro_export]
macro_rules! reactive_sequence {
    ($x:expr $(,)?) => { $x };
    ($x:expr, $($rest:expr),+ $(,)?) => {
        async {
            $x.await
                && $crate::future::or(
                    async {
                        loop {
                            $crate::future::yield_now().await;
                            if !$x.await {
                                break false;
                            }
                        }
                    },
                    $crate::reactive_sequence!($($rest),+),
                )
                .await
        }
    };
}

#[macro_export]
macro_rules! reactive_selector {
    ($x:expr $(,)?) => { $x };
    ($x:expr, $($rest:expr),+ $(,)?) => {
        async {
            $x.await
                || $crate::future::or(
                    async {
                        loop {
                            $crate::future::yield_now().await;
                            if $x.await {
                                break true;
                            }
                        }
                    },
                    $crate::reactive_selector!($($rest),+),
                )
                .await
        }
    };
}

pub async fn repeat_until<O: PartialEq, F: Future<Output = O>>(
    attempts: usize,
    value: Option<O>,
    f: impl Fn() -> F,
) -> bool {
    for _ in 0..attempts {
        let res = f().await;
        if let Some(val) = &value {
            if res == *val {
                return true;
            }
        }
        future::yield_now().await
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;
    use core::cell::Cell;
    use future::block_on;

    #[test]
    fn parallel_any_macro() {
        async fn root(a: bool, b: bool) -> bool {
            parallel_any!(ready(a), ready(b)).await
        }
        assert!(!block_on(root(false, false)));
        assert!(block_on(root(false, true)));
        assert!(block_on(root(true, false)));
        assert!(block_on(root(true, true)));
    }

    #[test]
    fn parallel_all_macro() {
        async fn root(a: bool, b: bool) -> bool {
            parallel_all!(ready(a), ready(b),).await
        }
        assert!(!block_on(root(false, false)));
        assert!(!block_on(root(false, true)));
        assert!(!block_on(root(true, false)));
        assert!(block_on(root(true, true)));
    }

    #[test]
    fn reactive_sequence_macro() {
        async fn root(a: bool, b: bool) -> bool {
            reactive_sequence!(ready(a), ready(b),).await
        }
        assert!(!block_on(root(false, false)));
        assert!(!block_on(root(false, true)));
        assert!(!block_on(root(true, false)));
        assert!(block_on(root(true, true)));
    }

    #[test]
    fn reactive_selector_macro() {
        async fn root(a: bool, b: bool) -> bool {
            reactive_selector!(ready(a), ready(b)).await
        }
        assert!(!block_on(root(false, false)));
        assert!(block_on(root(false, true)));
        assert!(block_on(root(true, false)));
        assert!(block_on(root(true, true)));
    }

    #[test]
    fn reactive_sequence_polls_rest_after_single_guard_eval() {
        async fn tick(calls: &Cell<usize>, result: bool) -> bool {
            calls.set(calls.get() + 1);
            result
        }

        let a_calls = Cell::new(0);
        let b_calls = Cell::new(0);
        assert!(block_on(reactive_sequence!(
            tick(&a_calls, true),
            tick(&b_calls, true),
        )));
        assert_eq!(a_calls.get(), 1);
        assert_eq!(b_calls.get(), 1);

        let guard_once = Cell::new(true);
        let b_polled = Cell::new(false);
        let res = block_on(reactive_sequence!(
            async {
                let v = guard_once.get();
                guard_once.set(false);
                v
            },
            async {
                b_polled.set(true);
                true
            },
        ));
        assert!(res);
        assert!(b_polled.get());
    }

    #[test]
    fn reactive_selector_polls_rest_after_single_guard_eval() {
        async fn tick(calls: &Cell<usize>, result: bool) -> bool {
            calls.set(calls.get() + 1);
            result
        }

        let a_calls = Cell::new(0);
        let b_calls = Cell::new(0);
        assert!(block_on(reactive_selector!(
            tick(&a_calls, false),
            tick(&b_calls, true),
        )));
        assert_eq!(a_calls.get(), 1);
        assert_eq!(b_calls.get(), 1);

        let guard_once = Cell::new(false);
        let b_polled = Cell::new(false);
        let res = block_on(reactive_selector!(
            async {
                let v = guard_once.get();
                guard_once.set(true);
                v
            },
            async {
                b_polled.set(true);
                false
            },
        ));
        assert!(!res);
        assert!(b_polled.get());
    }

    #[test]
    fn reactive_macros_abort_when_guard_flips() {
        let seq_guard = Cell::new(true);
        let seq_done = Cell::new(false);
        let seq_res = block_on(reactive_sequence!(
            async {
                let v = seq_guard.get();
                seq_guard.set(false);
                v
            },
            async {
                future::yield_now().await;
                seq_done.set(true);
                true
            },
        ));
        assert!(!seq_res);
        assert!(!seq_done.get());

        let sel_guard = Cell::new(false);
        let sel_done = Cell::new(false);
        let sel_res = block_on(reactive_selector!(
            async {
                let v = sel_guard.get();
                sel_guard.set(true);
                v
            },
            async {
                future::yield_now().await;
                sel_done.set(true);
                false
            },
        ));
        assert!(sel_res);
        assert!(!sel_done.get());
    }

    #[test]
    fn run_until_macro() {
        async fn count_down(x: &Cell<u8>) -> bool {
            if x.get() == 0 {
                true
            } else {
                x.set(x.get() - 1);
                false
            }
        }

        let x = Cell::new(3);
        assert!(block_on(repeat_until(100, Some(true), || count_down(&x))));
        x.set(3);
        assert!(block_on(repeat_until(4, Some(true), || count_down(&x))));
        x.set(3);
        assert!(!block_on(repeat_until(3, Some(true), || count_down(&x))));
        assert_eq!(x.get(), 0);
    }
}
