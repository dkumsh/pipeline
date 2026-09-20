use pipeline_dsl::pipeline;

#[pipeline(name = "P")]
mod p {
    use pipeline::value::Value;
    use pipeline_dsl::stage;

    #[stage]
    pub fn a(#[prev] x: &Value<u32>, #[rename = "x"] x_out: &mut Value<u32>) {}
}

fn main() {}
