//! Extend a pipeline from another crate: add one stage, disable another.
//!
//! Run: `cargo run --example extend_add_disable`

use pipeline_dsl::{Value, pipeline, stage};
use pipeline_example::pricing::{Fees, Pricing};

#[pipeline(
    name = "Taxed",
    extends = "pipeline_example::pricing::base",
    disable = "report"
)]
mod taxed {
    use super::*;

    #[stage]
    pub fn tax(total: &Value<f64>, #[unused] tax: &mut Value<f64>) {
        tax.set(total.get().unwrap_or(&0.0) * 0.2);
    }
}

fn main() -> Result<(), pipeline_dsl::Error> {
    let mut base = Pricing::new(Fees { flat: 5.0 });
    base.raw.set(100.0);
    base.compute()?;
    println!("[base]    {}", base.text.get()?);

    // `fees` is still a constructor argument: `add_fee` is inherited.
    let mut taxed = Taxed::new(Fees { flat: 5.0 });
    taxed.raw.set(100.0);
    taxed.compute()?;
    println!(
        "[derived] total = {}, tax = {}",
        taxed.total.get()?,
        taxed.tax.get()?
    );

    assert_eq!(base.text.get()?, "total = 105");
    assert_eq!((taxed.total.get()?, taxed.tax.get()?), (&105.0, &21.0));
    assert!(!Taxed::diagram_json().contains("report"));
    Ok(())
}
