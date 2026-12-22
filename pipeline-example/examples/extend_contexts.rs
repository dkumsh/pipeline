//! Extend a pipeline that has a borrowing context, a custom error type and an
//! early exit. All three are inherited; the derived pipeline adds a context.
//!
//! Run: `cargo run --example extend_contexts`

use pipeline_dsl::{Value, pipeline, stage};
use std::ops::ControlFlow;

#[derive(Debug, thiserror::Error)]
pub enum OrderError {
    #[error("negative quantity {0}")]
    Negative(i64),
    #[error(transparent)]
    Value(#[from] pipeline_dsl::Error),
}

pub struct Audit<'a> {
    lines: &'a mut Vec<String>,
}

#[derive(Default)]
pub struct Metrics {
    accepted: u32,
}

// `Audit<'_>` must show its lifetime in an extensible pipeline.
#[pipeline(
    name = "Orders",
    context = "audit",
    external = "quantity",
    error = "OrderError",
    controlflow_break = "&'static str",
    reset_on_break = "true",
    extensible
)]
mod orders {
    use super::*;

    #[stage]
    pub fn validate(
        quantity: &Value<i64>,
        valid: &mut Value<i64>,
    ) -> Result<ControlFlow<&'static str>, OrderError> {
        match *quantity.get()? {
            0 => Ok(ControlFlow::Break("empty order")),
            q if q < 0 => Err(OrderError::Negative(q)),
            q => {
                valid.set(q);
                Ok(ControlFlow::Continue(()))
            }
        }
    }

    #[stage]
    pub fn record(valid: &Value<i64>, audit: &mut Audit<'_>) -> Result<(), OrderError> {
        audit.lines.push(format!("accepted {}", valid.get()?));
        Ok(())
    }
}

#[pipeline(name = "MeteredOrders", extends = "orders", context = "metrics")]
mod metered_orders {
    use super::*;

    #[stage]
    pub fn count(_valid: &Value<i64>, metrics: &mut Metrics) {
        metrics.accepted += 1;
    }
}

fn main() {
    let mut lines = Vec::new();
    let mut metrics = Metrics::default();
    let mut orders = MeteredOrders::new();

    let mut results = Vec::new();
    for quantity in [3, 0, -1, 4] {
        orders.quantity.set(quantity);
        // Inherited contexts come first, then the pipeline's own.
        let result = orders.compute(&mut Audit { lines: &mut lines }, &mut metrics);
        let text = match result {
            Ok(ControlFlow::Continue(())) => "ok".to_string(),
            Ok(ControlFlow::Break(why)) => format!("stopped: {why}"),
            Err(e) => format!("error: {e}"),
        };
        println!("quantity {quantity:>2} -> {text}");
        results.push(text);
    }
    println!("audit = {lines:?}, accepted = {}", metrics.accepted);

    assert_eq!(
        results,
        [
            "ok",
            "stopped: empty order",
            "error: negative quantity -1",
            "ok"
        ]
    );
    assert_eq!(lines, ["accepted 3", "accepted 4"]);
    assert_eq!(metrics.accepted, 2);
}
