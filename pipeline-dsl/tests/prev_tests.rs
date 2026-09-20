//! `#[prev]` previous-epoch reads: feedback across `compute()` calls.
use pipeline::value::Value;
use pipeline_dsl::pipeline;
use std::ops::ControlFlow;

// Writer defined first so registration order would put it first; the WAR edge
// from `#[prev]` must still schedule the reader before it.
#[pipeline(name = "Feedback")]
mod feedback_mod {
    use pipeline::value::Value;
    use pipeline_dsl::stage;

    #[stage]
    pub fn step(seen: &Value<u32>, state: &mut Value<u32>) {
        state.set(*seen.get_valid().unwrap() + 1);
    }

    #[stage]
    pub fn observe(#[prev] state: &Value<u32>, seen: &mut Value<u32>, #[state] log: &mut Vec<u32>) {
        let v = *state.get_valid().unwrap();
        log.push(v);
        seen.set(v);
    }
}

#[test]
fn prev_breaks_false_cycle_and_state_advances() {
    let mut p = Feedback::new();
    p.state.set(0);
    for _ in 0..3 {
        p.compute().unwrap();
    }
    assert_eq!(p.log, vec![0, 1, 2]);
    assert_eq!(p.state.get_valid(), Some(&3));
}

#[pipeline(name = "Bracket")]
mod bracket_mod {
    use pipeline::value::Value;
    use pipeline_dsl::stage;

    #[stage]
    pub fn after(state: &Value<u32>, #[unused] post: &mut Value<u32>) {
        post.set(*state.get_valid().unwrap());
    }

    #[stage]
    pub fn update(pre: &Value<u32>, state: &mut Value<u32>) {
        state.set(*pre.get_valid().unwrap() + 1);
    }

    #[stage]
    pub fn before(#[prev] state: &Value<u32>, pre: &mut Value<u32>) {
        pre.set(*state.get_valid().unwrap());
    }
}

#[test]
fn prev_and_current_readers_bracket_the_writer() {
    let mut p = Bracket::new();
    p.state.set(10);
    p.compute().unwrap();
    assert_eq!(p.pre.get_valid(), Some(&10));
    assert_eq!(p.post.get_valid(), Some(&11));
    p.compute().unwrap();
    assert_eq!(p.pre.get_valid(), Some(&11));
    assert_eq!(p.post.get_valid(), Some(&12));
}

#[pipeline(name = "PrevSkip", external = "trigger")]
mod prev_skip_mod {
    use pipeline::value::Value;
    use pipeline_dsl::stage;

    #[stage(skip_when_clean)]
    pub fn observe(#[prev] state: &Value<u32>, out: &mut Value<u32>, #[state] runs: &mut u32) {
        *runs += 1;
        out.set(*state.get_valid().unwrap());
    }

    #[stage]
    pub fn maybe_step(trigger: &Value<bool>, _out: &Value<u32>, state: &mut Value<u32>) {
        if trigger.get_valid() == Some(&true) {
            let v = *state.get_valid().unwrap();
            state.set(v + 1);
        }
    }
}

#[test]
fn skip_when_clean_prev_reader_wakes_after_previous_epoch_write() {
    let mut p = PrevSkip::new();
    p.state.set(0);

    p.trigger.set(true);
    p.compute().unwrap();
    assert_eq!(p.runs, 1);
    assert!(p.state.is_updated());

    p.trigger.set(false);
    p.compute().unwrap();
    assert_eq!(p.runs, 2);
    assert_eq!(p.out.get_valid(), Some(&1));
    assert!(!p.state.is_updated());

    p.compute().unwrap();
    assert_eq!(p.runs, 2);

    p.trigger.set(true);
    p.compute().unwrap();
    assert_eq!(p.runs, 2);
    p.trigger.set(false);
    p.compute().unwrap();
    assert_eq!(p.runs, 3);
    assert_eq!(p.out.get_valid(), Some(&2));
}

#[test]
fn reset_all_clears_prev_slots_too() {
    let mut p = PrevSkip::new();
    p.state.set(0);
    p.trigger.set(true);
    p.compute().unwrap();
    assert!(p.state.is_updated());
    p.reset_all().unwrap();
    assert!(!p.state.is_updated());
    p.trigger.set(false);
    p.compute().unwrap();
    assert_eq!(p.runs, 1);
}

#[pipeline(name = "SkippedWriter", external = "input")]
mod skipped_writer_mod {
    use pipeline::value::Value;
    use pipeline_dsl::stage;

    #[stage(skip_when_clean)]
    pub fn observe(
        #[prev] state: &Value<u32>,
        #[unused] out: &mut Value<u32>,
        #[state] runs: &mut u32,
    ) {
        *runs += 1;
        out.set(*state.get_valid().unwrap());
    }

    #[stage(skip_when_clean)]
    pub fn step(input: &Value<u32>, state: &mut Value<u32>) {
        state.set(*input.get_valid().unwrap());
    }
}

#[test]
fn skipped_writer_still_resets_at_its_position() {
    let mut p = SkippedWriter::new();
    p.state.set(0);
    p.input.set(5);
    p.compute().unwrap();
    p.compute().unwrap();
    assert_eq!(p.runs, 2);
    assert!(!p.state.is_updated());
    p.compute().unwrap();
    p.compute().unwrap();
    assert_eq!(p.runs, 2);
    assert_eq!(p.out.get_valid(), Some(&5));
}

#[derive(Debug, PartialEq)]
pub struct Stopped;

#[pipeline(
    name = "Breaking",
    external = "gate_early, gate_late",
    controlflow_break = "Stopped",
    reset_on_break = "true"
)]
mod breaking_mod {
    use super::Stopped;
    use pipeline::value::Value;
    use pipeline_dsl::stage;
    use std::ops::ControlFlow;

    #[stage]
    pub fn guard(gate_early: &Value<bool>, tick: &mut Value<u32>) -> ControlFlow<Stopped> {
        if gate_early.get_valid() == Some(&true) {
            return ControlFlow::Break(Stopped);
        }
        tick.set(1);
        ControlFlow::Continue(())
    }

    #[stage]
    pub fn observe(_tick: &Value<u32>, #[prev] state: &Value<u32>, out: &mut Value<u32>) {
        out.set(*state.get_valid().unwrap());
    }

    #[stage]
    pub fn step(out: &Value<u32>, state: &mut Value<u32>) {
        state.set(*out.get_valid().unwrap() + 1);
    }

    #[stage]
    pub fn late_guard(
        gate_late: &Value<bool>,
        state: &Value<u32>,
        #[unused] last: &mut Value<u32>,
    ) -> ControlFlow<Stopped> {
        last.set(*state.get_valid().unwrap());
        if gate_late.get_valid() == Some(&true) {
            return ControlFlow::Break(Stopped);
        }
        ControlFlow::Continue(())
    }
}

#[test]
fn break_before_writer_position_keeps_prev_slot_dirty() {
    let mut p = Breaking::new();
    p.state.set(0);
    p.gate_early.set(false);
    p.gate_late.set(false);
    assert_eq!(p.compute().unwrap(), ControlFlow::Continue(()));
    assert!(p.state.is_updated());

    p.gate_early.set(true);
    assert_eq!(p.compute().unwrap(), ControlFlow::Break(Stopped));
    assert!(p.state.is_updated());
    assert!(!p.tick.is_updated());
}

#[test]
fn break_after_writer_position_keeps_new_dirtiness() {
    let mut p = Breaking::new();
    p.state.set(0);
    p.gate_early.set(false);
    p.gate_late.set(true);
    assert_eq!(p.compute().unwrap(), ControlFlow::Break(Stopped));
    assert_eq!(p.state.get_valid(), Some(&1));
    assert!(p.state.is_updated());
    assert!(!p.tick.is_updated());
    assert!(!p.last.is_updated());

    p.gate_late.set(false);
    assert_eq!(p.compute().unwrap(), ControlFlow::Continue(()));
    assert_eq!(p.out.get_valid(), Some(&1));
    assert_eq!(p.state.get_valid(), Some(&2));
}

#[pipeline(name = "SkipReset")]
mod skip_reset_mod {
    use pipeline::value::Value;
    use pipeline_dsl::stage;

    #[stage(skip_when_clean)]
    pub fn observe(#[prev] state: &Value<u32>, out: &mut Value<u32>, #[state] runs: &mut u32) {
        *runs += 1;
        out.set(*state.get_valid().unwrap());
    }

    #[stage]
    pub fn hold(_out: &Value<u32>, #[skip_reset] _state: &mut Value<u32>) {}
}

#[test]
fn skip_reset_suppresses_the_pre_writer_reset() {
    let mut p = SkipReset::new();
    p.state.set(7);
    for _ in 0..3 {
        p.compute().unwrap();
        assert!(p.state.is_updated());
    }
    assert_eq!(p.runs, 3);
}

#[test]
fn diagrams_mark_prev_edges() {
    let json = Feedback::diagram_json();
    assert_eq!(json.matches("\"kind\":\"prev\"").count(), 1, "{json}");
    assert!(
        json.contains(r#"{"from":"$state","kind":"prev","to":"observe"}"#),
        "{json}"
    );
    assert!(Feedback::html_diagram().contains("\"kind\":\"prev\""));
    let puml = Feedback::puml_diagram();
    assert!(puml.contains("\"$state\" ..> observe : prev"), "{puml}");
    assert!(puml.contains("\"$seen\" --> step"), "{puml}");
}
