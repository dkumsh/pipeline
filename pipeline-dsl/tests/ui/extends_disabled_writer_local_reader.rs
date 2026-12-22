#![allow(unused_variables)]

use pipeline_dsl::{Value, pipeline, stage};

#[pipeline(name = "Base", external = "raw", extensible)]
mod base {
    use super::*;

    #[stage]
    pub fn load(raw: &Value<u32>, price: &mut Value<u32>) {}
    #[stage]
    pub fn add_fee(price: &Value<u32>, total: &mut Value<u32>) {}
    #[stage]
    pub fn report(total: &Value<u32>, #[unused] text: &mut Value<String>) {}
}

#[pipeline(name = "Derived", extends = "base", disable = "add_fee, report")]
mod derived {
    use super::*;

    #[stage]
    pub fn tax(total: &Value<u32>, #[unused] tax: &mut Value<u32>) {}
}

fn main() {}
