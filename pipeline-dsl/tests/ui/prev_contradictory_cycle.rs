use pipeline_dsl::pipeline;

#[pipeline(name = "P")]
mod p {
    use pipeline::value::Value;
    use pipeline_dsl::stage;

    #[stage]
    pub fn b(z: &Value<u32>, x: &mut Value<u32>, y: &mut Value<u32>) {}

    #[stage]
    pub fn c(#[prev] x: &Value<u32>, y: &Value<u32>, z: &mut Value<u32>) {}
}

fn main() {}
