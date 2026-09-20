use pipeline_dsl::pipeline;

#[pipeline(name = "P", context = "db")]
mod p {
    use pipeline::value::Value;
    use pipeline_dsl::stage;

    #[stage]
    pub fn a(#[prev] db: &u32, #[unused] y: &mut Value<u32>) {}
}

fn main() {}
