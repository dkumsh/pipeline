//! Extend a pipeline that itself extends another one, with feedback
//! (`#[prev]`), `skip_when_clean`, `#[state]` and stats inherited on the way.
//!
//! Run: `cargo run --example extend_chain`

use pipeline_dsl::{Value, pipeline, stage};

// Level 1: `level` follows `target`, moving half of the distance each cycle.
#[pipeline(name = "Follow", external = "target", extensible)]
mod follow {
    use super::*;

    #[stage(skip_when_clean)]
    pub fn accept(target: &Value<f64>, goal: &mut Value<f64>, #[state] changes: &mut u32) {
        goal.set(*target.get_valid().unwrap_or(&0.0));
        *changes += 1;
    }

    #[stage]
    pub fn step(#[prev] level: &Value<f64>, goal: &Value<f64>, step: &mut Value<f64>) {
        let level = level.get_valid().unwrap_or(&0.0);
        step.set((goal.get().unwrap_or(&0.0) - level) / 2.0);
    }

    #[stage]
    pub fn apply(
        step: &Value<f64>,
        #[skip_reset] total_moved: &mut Value<f64>,
        level: &mut Value<f64>,
    ) {
        let step = step.get().unwrap_or(&0.0);
        total_moved.set(total_moved.get_valid().unwrap_or(&0.0) + step.abs());
        level.set(level.get_valid().unwrap_or(&0.0) + step);
    }

    #[stage]
    pub fn observe(total_moved: &Value<f64>, #[unused] moved: &mut Value<bool>) {
        moved.set(total_moved.is_valid());
    }
}

// Level 2: add an alarm. `extensible` makes this a base too.
#[pipeline(name = "Alarmed", extends = "follow", extensible)]
mod alarmed {
    use super::*;

    #[stage]
    pub fn alarm(level: &Value<f64>, #[unused] alarm: &mut Value<bool>) {
        alarm.set(*level.get().unwrap_or(&0.0) > 6.0);
    }
}

// Level 3: replace a level 1 stage; `alarm` comes from level 2.
#[pipeline(name = "Capped", extends = "alarmed", disable = "step, observe", stats)]
mod capped {
    use super::*;

    #[stage]
    pub fn step(#[prev] level: &Value<f64>, goal: &Value<f64>, step: &mut Value<f64>) {
        let level = level.get_valid().unwrap_or(&0.0);
        step.set((goal.get().unwrap_or(&0.0) - level).clamp(-3.0, 3.0));
    }
}

fn main() -> Result<(), pipeline_dsl::Error> {
    let mut alarmed = Alarmed::new();
    let mut capped = Capped::new();
    capped.collect_stats(true);
    alarmed.target.set(8.0);
    capped.target.set(8.0);

    let mut levels = Vec::new();
    for cycle in 1..=3 {
        alarmed.compute()?;
        capped.compute()?;
        let row = (*alarmed.level.get()?, *capped.level.get()?);
        println!("cycle {cycle}: halving = {}, capped = {}", row.0, row.1);
        levels.push(row);
    }
    for s in capped.stats() {
        println!("{:<7} ran {} skipped {}", s.name, s.ran, s.skipped);
    }

    assert_eq!(levels, [(4.0, 3.0), (6.0, 6.0), (7.0, 8.0)]);
    assert_eq!(alarmed.alarm.get()?, &true);
    assert_eq!(capped.alarm.get()?, &true);
    // `target` changed once, so the inherited `skip_when_clean` stage ran once.
    let accept = &capped.stats()[0];
    assert_eq!(
        (accept.name.as_str(), accept.ran, accept.skipped),
        ("accept", 1, 2)
    );
    assert_eq!(capped.changes, 1);
    Ok(())
}
