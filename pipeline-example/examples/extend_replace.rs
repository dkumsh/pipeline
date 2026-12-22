//! Two ways to deal with the output of a disabled stage that is still read:
//! write it from another stage, or let the caller feed it.
//!
//! Run: `cargo run --example extend_replace`

use pipeline_dsl::{Value, pipeline, stage};

// Same name, new body. Nothing uses `fees` any more, so `new()` does not take it.
#[pipeline(
    name = "PercentFee",
    extends = "pipeline_example::pricing::base",
    disable = "add_fee"
)]
mod percent_fee {
    use super::*;

    #[stage]
    pub fn add_fee(price: &Value<f64>, total: &mut Value<f64>) {
        total.set(price.get().unwrap_or(&0.0) * 1.5);
    }
}

// Keep only `report`; the caller sets `total`.
#[pipeline(
    name = "ReportOnly",
    extends = "pipeline_example::pricing::base",
    disable = "load, add_fee",
    external = "total"
)]
mod report_only {}

fn main() -> Result<(), pipeline_dsl::Error> {
    let mut percent = PercentFee::new();
    percent.raw.set(100.0);
    percent.compute()?;
    println!("[replaced] {}", percent.text.get()?);

    let mut report = ReportOnly::new();
    report.total.set(42.0);
    report.compute()?;
    println!("[fed]      {}", report.text.get()?);

    assert_eq!(percent.text.get()?, "total = 150");
    assert_eq!(report.text.get()?, "total = 42");
    Ok(())
}
