//! Extend a generic pipeline: stay generic, fix every parameter, or fix some.
//!
//! Run: `cargo run --example extend_generics`

use pipeline_dsl::{Value, pipeline, stage};

// Stay generic. Bounds are not copied from the base: declare what it needs.
#[pipeline(
    name = "Peak",
    generics = "<T: Copy + Default + PartialOrd + core::iter::Sum<T>, const N: usize>",
    extends = "pipeline_example::averaging::base<T, N>"
)]
mod peak {
    use super::*;

    #[stage]
    pub fn peak<T: Copy + PartialOrd, const N: usize>(
        samples: &Value<[T; N]>,
        #[unused] peak: &mut Value<T>,
    ) {
        let max = |a, b| if b > a { b } else { a };
        if let Some(&p) = samples.get_valid()
            && let Some(p) = p.into_iter().reduce(max)
        {
            peak.set(p);
        }
    }
}

// Fix every parameter: `Mean` is not generic.
#[pipeline(name = "Mean", extends = "pipeline_example::averaging::base<f64, 4>")]
mod mean {
    use super::*;

    #[stage]
    pub fn mean(sum: &Value<f64>, #[unused] mean: &mut Value<f64>) {
        mean.set(sum.get().unwrap_or(&0.0) / 4.0);
    }
}

// Fix the sample type and leave the window length open.
#[pipeline(
    name = "Counts",
    generics = "<const LEN: usize>",
    extends = "pipeline_example::averaging::base<u32, LEN>"
)]
mod counts {}

fn main() -> Result<(), pipeline_dsl::Error> {
    let mut peak = Peak::<i64, 2>::new();
    let mut mean = Mean::new();
    let mut counts = Counts::<3>::new();
    for n in 1..=4u32 {
        peak.sample.set(-i64::from(n));
        peak.compute()?;
        mean.sample.set(f64::from(n));
        mean.compute()?;
        counts.sample.set(n);
        counts.compute()?;
    }
    println!(
        "[Peak<i64, 2>] peak = {}, sum = {}",
        peak.peak.get()?,
        peak.sum.get()?
    );
    println!("[Mean]         mean = {}", mean.mean.get()?);
    println!("[Counts<3>]    sum  = {}", counts.sum.get()?);

    assert_eq!((peak.peak.get()?, peak.sum.get()?), (&-3, &-7));
    assert_eq!(mean.mean.get()?, &2.5);
    assert_eq!(counts.sum.get()?, &9);
    Ok(())
}
