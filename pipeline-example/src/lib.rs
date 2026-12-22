//! Base pipelines for the `extend_*` examples. They live in this library so the
//! examples (separate crates) extend them across a crate boundary, which is why
//! they are `extensible = "pub"`.

pub mod pricing {
    use pipeline_dsl::{Value, pipeline, stage};

    /// Fee added to every price.
    pub struct Fees {
        pub flat: f64,
    }

    /// `raw` → `load` → `price` → `add_fee` → `total` → `report` → `text`
    #[pipeline(name = "Pricing", args = "fees", external = "raw", extensible = "pub")]
    pub mod base {
        use super::*;

        #[stage]
        pub fn load(raw: &Value<f64>, price: &mut Value<f64>) {
            price.set(*raw.get().unwrap_or(&0.0));
        }

        #[stage]
        pub fn add_fee(price: &Value<f64>, fees: &Fees, total: &mut Value<f64>) {
            total.set(price.get().unwrap_or(&0.0) + fees.flat);
        }

        #[stage]
        pub fn report(total: &Value<f64>, #[unused] text: &mut Value<String>) {
            text.set(format!("total = {}", total.get().unwrap_or(&0.0)));
        }
    }
}

pub mod averaging {
    use pipeline_dsl::{Value, pipeline, stage};

    /// The last `N` samples.
    pub struct Window<T, const N: usize> {
        pub samples: [T; N],
        next: usize,
    }

    impl<T: Copy + Default, const N: usize> Default for Window<T, N> {
        fn default() -> Self {
            Window {
                samples: [T::default(); N],
                next: 0,
            }
        }
    }

    impl<T: Copy, const N: usize> Window<T, N> {
        pub fn push(&mut self, sample: T) {
            self.samples[self.next % N] = sample;
            self.next += 1;
        }
    }

    /// Keep `N` samples and sum them.
    #[pipeline(
        name = "Averaging",
        generics = "<T: Copy + Default + core::iter::Sum<T>, const N: usize>",
        external = "sample",
        extensible = "pub"
    )]
    pub mod base {
        use super::*;

        #[stage]
        pub fn store<T: Copy + Default, const N: usize>(
            sample: &Value<T>,
            #[state] window: &mut Window<T, N>,
            samples: &mut Value<[T; N]>,
        ) {
            if let Some(&s) = sample.get_valid() {
                window.push(s);
            }
            samples.set(window.samples);
        }

        #[stage]
        pub fn sum<T: Copy + core::iter::Sum<T>, const N: usize>(
            samples: &Value<[T; N]>,
            #[unused] sum: &mut Value<T>,
        ) {
            if let Some(s) = samples.get_valid() {
                sum.set(s.iter().copied().sum());
            }
        }
    }
}
