use pipeline_dsl::pipeline;

#[pipeline(name = "P")]
mod p {
    use pipeline::value::Value;
    use pipeline_dsl::stage;

    #[stage]
    pub fn a(#[prev] #[unused] x: &Value<u32>, #[unused] y: &mut Value<u32>) {}
}

fn main() {}
