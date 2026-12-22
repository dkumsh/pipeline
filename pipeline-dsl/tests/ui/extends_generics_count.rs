#![allow(unused_variables)]

use pipeline_dsl::{Value, pipeline, stage};

#[pipeline(name = "Base", generics = "<T: Clone, const N: usize>", external = "raw", extensible)]
mod base {
    use super::*;

    #[stage]
    pub fn load<T: Clone, const N: usize>(raw: &Value<T>, #[unused] out: &mut Value<[T; N]>) {}
}

#[pipeline(name = "Derived", generics = "<T: Clone>", extends = "base<T>")]
mod derived {}

fn main() {}
