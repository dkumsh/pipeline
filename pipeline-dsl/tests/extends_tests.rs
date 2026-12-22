//! `extensible` / `extends` / `disable`.

use pipeline_dsl::{Value, pipeline, stage};

mod basic {
    use super::*;

    #[pipeline(name = "Base", external = "raw", extensible)]
    pub mod base {
        use super::*;

        #[stage]
        pub fn load(raw: &Value<f64>, price: &mut Value<f64>) {
            price.set(*raw.get().unwrap());
        }
        #[stage]
        pub fn add_fee(price: &Value<f64>, total: &mut Value<f64>) {
            total.set(price.get().unwrap() + 5.0);
        }
        #[stage]
        pub fn report(total: &Value<f64>, #[unused] text: &mut Value<String>) {
            text.set(total.get().unwrap().to_string());
        }
    }

    #[pipeline(name = "Everything", extends = "base")]
    mod everything {}

    #[pipeline(name = "Added", extends = "self::base", disable = "report")]
    mod added {
        use super::*;
        #[stage]
        pub fn tax(total: &Value<f64>, #[unused] tax: &mut Value<f64>) {
            tax.set(total.get().unwrap() * 0.2);
        }
    }

    #[pipeline(name = "Replaced", extends = "crate::basic::base", disable = "add_fee")]
    mod replaced {
        use super::*;
        #[stage]
        pub fn add_fee(price: &Value<f64>, total: &mut Value<f64>) {
            total.set(price.get().unwrap() + 1.0);
        }
    }

    #[pipeline(
        name = "Fed",
        extends = "base",
        disable = "load, add_fee",
        external = "total"
    )]
    mod fed {}

    // `total` is free for a new meaning once every base stage using it is gone.
    #[pipeline(name = "Retyped", extends = "base", disable = "add_fee, report")]
    mod retyped {
        use super::*;
        #[stage]
        pub fn total(price: &Value<f64>, #[unused] total: &mut Value<String>) {
            total.set(format!("<{}>", price.get().unwrap()));
        }
    }

    #[test]
    fn base_is_unchanged() {
        let mut p = Base::new();
        p.raw.set(100.0);
        p.compute().unwrap();
        assert_eq!(p.text.get().unwrap(), "105");
        assert_eq!(p.pipeline_vars, ["price", "raw", "text", "total"]);
    }

    #[test]
    fn extending_without_changes_reproduces_the_base() {
        let mut p = Everything::default();
        p.raw.set(100.0);
        p.compute().unwrap();
        assert_eq!(p.text.get().unwrap(), "105");
        assert!(!p.raw.is_updated() && !p.total.is_updated());
    }

    #[test]
    fn add_and_disable() {
        let mut p = Added::new();
        p.raw.set(100.0);
        p.compute().unwrap();
        assert_eq!(p.total.get(), Ok(&105.0));
        assert_eq!(p.tax.get(), Ok(&21.0));
        assert_eq!(p.pipeline_vars, ["price", "raw", "tax", "total"]);
        assert!(!Added::diagram_json().contains("report"));
        assert!(Added::diagram_json().contains("add_fee"));
    }

    #[test]
    fn replace_a_stage() {
        let mut p = Replaced::new();
        p.raw.set(100.0);
        p.compute().unwrap();
        assert_eq!(p.text.get().unwrap(), "101");
    }

    #[test]
    fn feed_a_disabled_output() {
        let mut p = Fed::new();
        p.total.set(7.0);
        p.compute().unwrap();
        assert_eq!(p.text.get().unwrap(), "7");
        assert!(!p.total.is_updated(), "external slots are reset");
        assert_eq!(p.pipeline_vars, ["text", "total"]);
    }

    #[test]
    fn retype_a_freed_slot() {
        let mut p = Retyped::new();
        p.raw.set(3.0);
        p.compute().unwrap();
        assert_eq!(p.total.get().unwrap(), "<3>");
    }
}

/// Slot types come through aliases, so the derived module need not name them.
mod foreign_types {
    mod inner {
        use pipeline_dsl::{Value, pipeline, stage};

        pub mod cfg {
            pub struct Cfg(pub u32);
        }

        // The `cfg` slot must not shadow the `cfg` module in the aliases.
        #[pipeline(name = "Inner", args = "cfg", extensible)]
        pub mod base {
            use super::*;
            #[stage]
            pub fn produce(cfg: &cfg::Cfg, #[unused] out: &mut Value<Vec<cfg::Cfg>>) {
                out.set(vec![super::cfg::Cfg(cfg.0 + 1)]);
            }
        }
    }

    #[pipeline_dsl::pipeline(name = "Outer", extends = "inner::base")]
    mod outer {}

    #[test]
    fn types_need_not_be_in_scope() {
        let mut p = Outer::new(inner::cfg::Cfg(1));
        p.compute().unwrap();
        assert_eq!(p.out.get().unwrap()[0].0, 2);
    }
}

mod generics {
    use super::*;
    use std::ops::{Add, Mul};

    pub trait Num: Copy + Default + Add<Output = Self> + Mul<Output = Self> {
        type Wide: Copy + Default;
        fn from_u8(v: u8) -> Self;
        fn widen(self) -> Self::Wide;
    }
    impl Num for f32 {
        type Wide = f64;
        fn from_u8(v: u8) -> Self {
            v.into()
        }
        fn widen(self) -> f64 {
            self.into()
        }
    }
    impl Num for u32 {
        type Wide = u64;
        fn from_u8(v: u8) -> Self {
            v.into()
        }
        fn widen(self) -> u64 {
            self.into()
        }
    }

    pub struct Hist<T, const N: usize>(pub [T; N]);
    impl<T: Default + Copy, const N: usize> Default for Hist<T, N> {
        fn default() -> Self {
            Hist([T::default(); N])
        }
    }

    // `raw` uses T, `ticks` uses nothing, `hist` uses both, `wide` is `T::Wide`.
    #[pipeline(
        name = "Base",
        generics = "<T: Num, const N: usize>",
        external = "raw",
        extensible
    )]
    pub mod base {
        use super::*;
        #[stage]
        pub fn fill<T: Num, const N: usize>(
            raw: &Value<T>,
            #[skip_reset] hist: &mut Hist<T, N>,
            #[state] ticks: &mut u32,
        ) {
            hist.0 = [*raw.get().unwrap(); N];
            *ticks += 1;
        }
        #[stage]
        pub fn total<T: Num, const N: usize>(
            hist: &Hist<T, N>,
            sum: &mut Value<T>,
            #[unused] wide: &mut Value<T::Wide>,
        ) {
            let s = hist.0.iter().fold(T::default(), |a, b| a + *b);
            sum.set(s);
            wide.set(s.widen());
        }
        #[stage]
        pub fn show<T: Num>(sum: &Value<T>, #[unused] seen: &mut Value<bool>) {
            seen.set(sum.is_valid());
        }
    }

    #[pipeline(
        name = "Generic",
        generics = "<U: Num, const M: usize>",
        extends = "base<U, M>",
        disable = "show"
    )]
    mod generic {
        use super::*;
        #[stage]
        pub fn double<U: Num>(sum: &Value<U>, #[unused] twice: &mut Value<U>) {
            twice.set(*sum.get().unwrap() * U::from_u8(2));
        }
    }

    #[pipeline(name = "Fixed", extends = "base<u32, 4>")]
    mod fixed {
        use super::*;
        #[stage]
        pub fn halve(sum: &Value<u32>, #[unused] half: &mut Value<u32>) {
            half.set(sum.get().unwrap() / 2);
        }
    }

    // One parameter bound, the other forwarded, and one of its own.
    #[pipeline(
        name = "Partial",
        generics = "<const M: usize, L: From<u32>>",
        extends = "base<u32, M>"
    )]
    mod partial {
        use super::*;
        #[stage]
        pub fn label<L: From<u32>>(sum: &Value<u32>, #[unused] label: &mut Value<L>) {
            label.set(L::from(*sum.get().unwrap()));
        }
    }

    #[test]
    fn stay_generic() {
        let mut p = Generic::<f32, 8>::new();
        p.raw.set(1.5);
        p.compute().unwrap();
        assert_eq!(p.sum.get(), Ok(&12.0));
        assert_eq!(p.wide.get(), Ok(&12.0f64));
        assert_eq!(p.twice.get(), Ok(&24.0));
    }

    #[test]
    fn fix_all_parameters() {
        let mut p = Fixed::new();
        p.raw.set(3);
        p.compute().unwrap();
        assert_eq!(p.hist.0.len(), 4);
        assert_eq!(p.half.get(), Ok(&6));
        assert_eq!(p.seen.get(), Ok(&true));
    }

    #[test]
    fn fix_some_parameters() {
        let mut p = Partial::<2, u64>::new();
        p.raw.set(3);
        p.compute().unwrap();
        assert_eq!(p.label.get(), Ok(&6u64));
    }
}

mod inputs {
    use super::*;
    use std::ops::ControlFlow;

    #[derive(Debug, PartialEq)]
    pub enum BaseError {
        Negative,
        Core,
    }
    impl From<pipeline::Error> for BaseError {
        fn from(_: pipeline::Error) -> Self {
            BaseError::Core
        }
    }
    #[derive(Debug, PartialEq)]
    pub enum MyError {
        Base(BaseError),
        Core,
    }
    impl From<BaseError> for MyError {
        fn from(e: BaseError) -> Self {
            MyError::Base(e)
        }
    }
    impl From<pipeline::Error> for MyError {
        fn from(_: pipeline::Error) -> Self {
            MyError::Core
        }
    }

    pub struct Ctx<'a> {
        pub log: &'a mut Vec<String>,
    }
    pub trait Sink {
        fn put(&mut self, s: &str);
    }
    impl Sink for &mut Vec<String> {
        fn put(&mut self, s: &str) {
            self.push(s.to_string());
        }
    }
    pub struct Limits(pub i32);

    #[pipeline(
        name = "Base",
        args = "offset, limit",
        context = "ctx, sink, limits",
        external = "raw",
        error = "BaseError",
        controlflow_break = "&'static str",
        reset_on_break = "true",
        extensible
    )]
    pub mod base {
        use super::*;
        #[stage]
        pub fn check(
            raw: &Value<i32>,
            limit: &i32,
            checked: &mut Value<i32>,
        ) -> Result<ControlFlow<&'static str>, BaseError> {
            let v = *raw.get()?;
            if v < 0 {
                return Err(BaseError::Negative);
            }
            if v > *limit {
                return Ok(ControlFlow::Break("limit"));
            }
            checked.set(v);
            Ok(ControlFlow::Continue(()))
        }
        #[stage]
        pub fn shift(
            checked: &Value<i32>,
            offset: &i32,
            shifted: &mut Value<i32>,
            ctx: &mut Ctx<'_>,
        ) {
            shifted.set(checked.get().unwrap() + offset);
            ctx.log.push("shift".into());
        }
        #[stage]
        pub fn emit(shifted: &Value<i32>, sink: &mut dyn Sink, _limits: &Limits) {
            sink.put(&shifted.get().unwrap().to_string());
        }
    }

    #[pipeline(name = "Same", extends = "base")]
    mod same {
        use super::*;
        // Reads an inherited context; `limits` escalates to `&mut`.
        #[stage]
        pub fn note(shifted: &Value<i32>, limits: &mut Limits, _ctx: &Ctx<'_>) {
            limits.0 += shifted.get().unwrap();
        }
    }

    // Drops `offset`, `sink` and `limits` (unused), adds its own arg and
    // context, and overrides the error type.
    #[pipeline(
        name = "Trimmed",
        extends = "base",
        disable = "shift, emit",
        args = "scale",
        context = "hits",
        error = "MyError",
        reset_on_break = "false"
    )]
    mod trimmed {
        use super::*;
        #[stage]
        pub fn scale(
            checked: &Value<i32>,
            scale: &i32,
            #[unused] out: &mut Value<i32>,
            hits: &mut u32,
        ) {
            out.set(checked.get().unwrap() * scale);
            *hits += 1;
        }
    }

    #[test]
    fn inherits_every_input_kind() {
        let mut log = Vec::new();
        let mut lines = Vec::new();
        let mut limits = Limits(0);
        let mut p = Same::new(10, 100);
        let mut run = |p: &mut Same, raw| {
            let mut sink = &mut lines;
            p.raw.set(raw);
            p.compute(&mut Ctx { log: &mut log }, &mut sink, &mut limits)
        };
        assert_eq!(run(&mut p, 5), Ok(ControlFlow::Continue(())));
        assert_eq!(run(&mut p, 500), Ok(ControlFlow::Break("limit")));
        assert!(!p.raw.is_updated(), "reset_on_break is inherited");
        assert_eq!(run(&mut p, -1), Err(BaseError::Negative));
        assert_eq!(limits.0, 15);
        assert_eq!(log, ["shift"]);
        assert_eq!(lines, ["15"]);
    }

    #[test]
    fn drops_unused_inputs_and_overrides_the_error() {
        let mut hits = 0;
        let mut p = Trimmed::new(100, 3);
        p.raw.set(5);
        assert_eq!(p.compute(&mut hits), Ok(ControlFlow::Continue(())));
        assert_eq!((p.out.get(), hits), (Ok(&15), 1));
        p.raw.set(-1);
        assert_eq!(
            p.compute(&mut hits),
            Err(MyError::Base(BaseError::Negative))
        );
        p.raw.set(101);
        assert_eq!(p.compute(&mut hits), Ok(ControlFlow::Break("limit")));
        assert!(p.raw.is_updated(), "reset_on_break is overridden");
    }
}

mod scheduling {
    use super::*;

    /// `is_updated()` only through the trait, which `derived` does not import.
    pub mod custom {
        use pipeline_dsl::{Error, Reset, Updated};
        #[derive(Default)]
        pub struct Cell(pub u32, pub bool);
        impl Reset for Cell {
            type Error = Error;
            fn reset(&mut self) -> Result<(), Error> {
                self.1 = false;
                Ok(())
            }
        }
        impl Updated for Cell {
            fn is_updated(&self) -> bool {
                self.1
            }
        }
    }

    mod home {
        use super::custom::Cell;
        use pipeline_dsl::{Updated, Value, pipeline, stage};

        #[pipeline(name = "Base", external = "input", stats, extensible)]
        pub mod base {
            use super::*;
            #[stage(skip_when_clean)]
            pub fn square(input: &Cell, sq: &mut Value<u32>, #[state] runs: &mut u32) {
                sq.set(input.0 * input.0);
                *runs += 1;
            }
            #[stage]
            pub fn accumulate(sq: &Value<u32>, #[prev] acc: &Value<u32>, next: &mut Value<u32>) {
                next.set(acc.get_valid().unwrap_or(&0) + sq.get().unwrap());
            }
            #[stage]
            pub fn commit(#[rename = "next"] n: &Value<u32>, #[rename = "acc"] a: &mut Value<u32>) {
                a.set(*n.get().unwrap());
            }
        }

        #[test]
        fn trait_is_used() {
            assert!(!Cell::default().is_updated());
        }
    }

    #[pipeline(name = "Derived", extends = "home::base", stats)]
    mod derived {
        use super::*;
        #[stage(skip_when_clean)]
        pub fn watch(#[prev] acc: &Value<u32>, #[unused] seen: &mut Value<u32>) {
            seen.set(*acc.get_valid().unwrap_or(&0));
        }
    }

    // Closing the feedback loop differently.
    #[pipeline(name = "Halving", extends = "home::base", disable = "commit")]
    mod halving {
        use super::*;
        #[stage]
        pub fn commit(next: &Value<u32>, acc: &mut Value<u32>) {
            acc.set(next.get().unwrap() / 2);
        }
    }

    #[test]
    fn feedback_skip_state_and_stats_are_inherited() {
        let mut p = Derived::new();
        p.collect_stats(true);
        p.input = custom::Cell(3, true);
        p.compute().unwrap();
        assert_eq!(p.acc.get(), Ok(&9));
        assert!(!p.seen.is_valid(), "acc was clean before the first write");
        p.compute().unwrap();
        assert_eq!(p.acc.get(), Ok(&18));
        assert_eq!(p.seen.get(), Ok(&9));
        assert_eq!(p.runs, 1);
        let stats: Vec<_> = p
            .stats()
            .iter()
            .map(|s| (&*s.name, s.ran, s.skipped))
            .collect();
        assert_eq!(
            stats,
            [
                ("square", 1, 1),
                ("accumulate", 2, 0),
                ("commit", 2, 0),
                ("watch", 1, 1)
            ]
        );
    }

    #[test]
    fn replace_the_writer_of_a_prev_slot() {
        let mut p = Halving::new();
        p.input = custom::Cell(4, true);
        p.compute().unwrap();
        assert_eq!(p.acc.get(), Ok(&8));
        p.compute().unwrap();
        assert_eq!(p.acc.get(), Ok(&12));
    }
}

/// A derived pipeline can itself be a base.
mod chain {
    use super::*;

    pub mod a {
        use super::*;
        #[derive(Debug, Default)]
        pub struct Hidden<T>(pub T);
        #[pipeline(
            name = "A",
            generics = "<T: Copy + 'static>",
            context = "log",
            external = "x",
            extensible
        )]
        pub mod base {
            use super::*;
            #[stage]
            pub fn first<T: Copy + 'static>(
                x: &Value<T>,
                y: &mut Value<Hidden<T>>,
                log: &mut Vec<&'static str>,
            ) {
                y.set(Hidden(*x.get().unwrap()));
                log.push("first");
            }
            #[stage]
            pub fn last<T: Copy + 'static>(y: &Value<Hidden<T>>, #[unused] done: &mut Value<T>) {
                done.set(y.get().unwrap().0);
            }
        }
    }

    pub mod b {
        use super::*;
        #[pipeline(
            name = "B",
            generics = "<S: Copy + 'static>",
            extends = "super::a::base<S>",
            extensible
        )]
        pub mod middle {
            use super::*;
            #[stage]
            pub fn second<S: Copy + 'static>(done: &Value<S>, #[unused] pair: &mut Value<(S, S)>) {
                let d = *done.get().unwrap();
                pair.set((d, d));
            }
        }
    }

    // `first` comes from A, `second` from B; `last` (from A) is replaced.
    #[pipeline(name = "C", extends = "b::middle<u8>", disable = "last")]
    mod c {
        use super::*;
        #[stage]
        pub fn last(#[rename = "y"] h: &Value<super::a::Hidden<u8>>, done: &mut Value<u8>) {
            done.set(h.get().unwrap().0 + 1);
        }
    }

    #[test]
    fn three_levels() {
        let mut log = Vec::new();
        let mut b = b::B::<char>::new();
        b.x.set('q');
        b.compute(&mut log).unwrap();
        assert_eq!(b.pair.get(), Ok(&('q', 'q')));

        let mut c = C::new();
        c.x.set(1);
        c.compute(&mut log).unwrap();
        assert_eq!(c.pair.get(), Ok(&(2, 2)));
        assert_eq!(log, ["first", "first"]);
    }
}

/// A derived pipeline may come before its base in the source.
mod order {
    #[pipeline_dsl::pipeline(name = "Early", extends = "super::order::late::base")]
    mod early {}

    mod late {
        use pipeline_dsl::{Value, pipeline, stage};
        #[pipeline(name = "Late", extensible)]
        pub mod base {
            use super::*;
            #[stage]
            pub fn one(#[unused] out: &mut Value<u8>) {
                out.set(1);
            }
        }
    }

    #[test]
    fn source_order_does_not_matter() {
        let mut p = Early::new();
        p.compute().unwrap();
        assert_eq!(p.out.get(), Ok(&1));
    }
}
