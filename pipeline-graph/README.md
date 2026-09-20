# pipeline-graph

The **dynamic**, runtime-wired front-end of the
[`pipeline`](https://github.com/dkumsh/pipeline) family. Where
[`pipeline-dsl`] derives the dataflow graph from function signatures at compile
time, `pipeline-graph` lets you assemble the same shape of graph **at runtime** —
decide which stages exist, pick their implementations, and wire them — while
reusing the same value layer and the same wiring rules.

## Setup

A single dependency — `pipeline-graph` re-exports the value layer:

```toml
[dependencies]
pipeline-graph = "0.8"
```

(Optionally also depend on `pipeline-core` to refer to the value types under the
shared `pipeline::` name; they're the same re-exported types.)

## Quick start

```rust
use pipeline_graph::{Flow, Graph, Input, Output, Value, Vector};

let mut g = Graph::named("TelemetryMonitor"); // Graph::new() defaults to "pipeline"
let leaves = g.slot::<Vector<u32>>("leaves");
let synths = g.slot::<Vector<u32>>("synths");
let total  = g.slot::<Value<u32>>("total");
g.external(leaves); // caller-fed; its dirty flags are cleared each cycle

// Stages take their ports as separate args — like a static `#[stage]`.
g.stage("synthesize", (Input(leaves), Output(synths)),
    |l: &Vector<u32>, s: &mut Vector<u32>| {
        for i in 0..l.len() {
            if let Some(v) = l.get_valid(i) { s.push_committed(*v * 10); }
        }
        Ok(Flow::Continue)
    });
g.stage("sum", (Input(synths), Output(total)),
    |s: &Vector<u32>, t: &mut Value<u32>| {
        t.set(s.as_slice().iter().sum());
        Ok(Flow::Continue)
    });

let mut p = g.build().expect("valid graph"); // validates + topologically sorts
p.set(leaves, Vector::from_vec(vec![1, 2, 3]));
p.compute().unwrap();
assert_eq!(p.get(total).get_valid(), Some(&60));
```

## What you get

- **Typed handles (`Slot<T>`)** — value type-safety is a compile-time property;
  no `Any`, no downcast.
- **`Input`/`Output`/`Prev` ports** — a stage receives exactly the references it
  declares, as separate args (closures *and* free `fn`s). `Prev(slot)` reads the
  slot as it was at the start of the cycle (feedback, below).
- **`build()`** — validates single-writer, missing-producer, intra-stage
  disjointness, and acyclicity, then topologically sorts (registration order
  doesn't matter).
- **Per-cycle reset**, **`Flow::Break`** early-exit, **runtime reconfiguration**
  (choose stages/implementations/wiring at runtime), `dot()`, and
  interactive HTML diagrams.
- **Optional graph name** via `Graph::named("...")`, carried into the built
  `Pipeline` for diagram/reporting APIs.

```rust
std::fs::create_dir_all("target/graph")?;
let json = p.diagram_json();
p.write_html_to_file("target/graph/runtime_graph.html")?;
```

### Demand-driven scheduling (opt-in)

By default every stage runs each `compute()`. Register a stage with
`Graph::stage_skip_when_clean(...)` instead and the engine **skips it in any
cycle where none of its declared `Input` slots changed** (`is_updated()`). A
skipped stage doesn't run and doesn't write, so the "unchanged" status
propagates to its dependents — and because `Value`/`Vector` mark a value→invalid
transition dirty, a *becoming-invalid* input wakes its consumers too. The body
must be a **pure function of its declared inputs** (per-stage private state is
fine — capture it in the closure, the runtime analogue of `#[state]`); don't mark
a stage skippable if it has must-run side effects or is a source with no dirty
input to trigger it.

```rust
g.stage_skip_when_clean("refine", (Input(src), Output(dst)),
    |s: &Vector<u32>, d: &mut Vector<u32>| { /* recompute from s */ Ok(Flow::Continue) });
```

Optionally measure it: `p.collect_stats(true)` turns on per-stage counters
(off by default — no overhead, no clock reads otherwise), and `p.stats()` returns
a borrowed `&[StageStats]` (`{ name, ran, skipped, time }`, registration order) —
a zero-work slice you can cheaply poll from your loop to see how often each stage
actually does work. `p.reset_stats()` zeroes the counters and starts a fresh
window; `p.stats_age()` gives the monotonic time since that reset, so you can turn
counts into rates (`stage.ran / age`) or utilization (`stage.time / age`).

(Enabling this means every `slot::<T>` now also requires `T: Updated` so the
engine can query its dirtiness — `Value`/`Vector`/`Buckets` satisfy it; a custom
slot type must `impl Updated`. `arg` and context are unaffected.)

### Feedback across cycles: `Prev(slot)`

An iterative algorithm reads its state, computes, and mutates that same state for
the *next* `compute()`. With `Input`/`Output` alone that is a cycle and `build()`
rejects it. Declare the read as `Prev(slot)` instead: the stage observes the
slot's value from the **start** of this cycle and is ordered **before** the
slot's writer (a write-after-read edge, `reader -> writer`). Each `compute()` is
one iteration and still a DAG; the loop is closed by the state persisting
between calls.

```rust
g.stage("search",  (Prev(residual), Output(path)),      search);
g.stage("augment", (Input(path),    Output(residual)),  augment);
```

- A `Prev` slot must have a stage writer (`GraphError::PrevWithoutWriter`
  otherwise). A slot may have both `Prev` readers (before the writer) and `Input`
  readers (after it); a stage needing both orderings is a real cycle.
- **Dirtiness follows the ordering.** A slot with `Prev` readers is reset at its
  writer's position (before the writer's skip check, whether or not the writer
  runs) instead of at the end of the cycle, so a write in cycle N is dirty for its
  `Prev` readers in cycle N+1 and a `stage_skip_when_clean` reader wakes exactly
  when the state changed. A `Break` before the writer's position leaves the slot
  dirty.
- Seed the initial state with `Graph::set` / `Pipeline::get_mut` before the first
  `compute()`.
- `dot()` draws a `Prev` read dashed and labelled `prev`; `diagram_json()` marks
  it with `"kind": "prev"`.

Design notes: [`docs/previous-epoch-reads-rfc.md`](../docs/previous-epoch-reads-rfc.md).

### Interactive HTML diagram

`write_html_to_file` renders the live graph as a standalone, self-contained
page (via [`pipeline-diagram`]): pan/zoom, click a node for details, and a
slide-out pane with vis-network's layout/physics controls. The
`telemetry_monitor` example below produces this — stages are green boxes, values
are blue ellipses, and the footer records when it was generated:

![Interactive dependency graph generated by the telemetry_monitor example](https://raw.githubusercontent.com/dkumsh/pipeline/main/pipeline-graph/doc/telemetry_monitor.png)

See `examples/telemetry_monitor.rs` for a complete worked example and
`doc/design.md` for concepts, design decisions, and the type-erasure chapter.

## Wrapping in a typed facade

`build()` returns the opaque `Pipeline`; you also hold the `Slot<T>` handles it
was built from. When a graph's shape has stabilized, wrap both in your own
newtype — it's the natural home for the (private) slots and lets you expose
exactly the read-only / read-write surface you want. A `Deref` to `Pipeline`
gives you `compute()` / `stats()` / `get()` for free:

```rust
use pipeline_graph::{Flow, Graph, GraphError, Input, Output, Pipeline, Slot, Value};

pub struct Monitor {
    inner: Pipeline,
    reading: Slot<Value<f64>>, // private handles — callers can't reach the nodes
    out: Slot<Value<f64>>,
}

impl Monitor {
    pub fn new() -> Result<Self, GraphError> {
        let mut g = Graph::named("Monitor");
        let reading = g.slot::<Value<f64>>("reading");
        let out = g.slot::<Value<f64>>("out");
        g.external(reading);
        g.stage("scale", (Input(reading), Output(out)),
            |r: &Value<f64>, o: &mut Value<f64>| {
                o.set(r.get_valid().copied().unwrap_or(0.0) / 100.0);
                Ok(Flow::Continue)
            });
        Ok(Self { inner: g.build()?, reading, out })
    }

    pub fn feed(&mut self, x: f64) { self.inner.get_mut(self.reading).set(x); } // R/W you sanction
    pub fn out(&self) -> Option<&f64> { self.inner.get(self.out).get_valid() }   // R/O
}

// `monitor.compute()`, `monitor.stats()`, … come through Deref. These two impls
// are pure boilerplate; if you'd rather not hand-write them, derive them with
// the `derive_more` crate — put `#[deref]`/`#[deref_mut]` on `inner`:
//
//     #[derive(derive_more::Deref, derive_more::DerefMut)]
//     pub struct Monitor {
//         #[deref] #[deref_mut] inner: Pipeline,
//         reading: Slot<Value<f64>>,
//         out: Slot<Value<f64>>,
//     }
//
// The rest — the slots, `new()`, and the accessors — stays in the `impl`, since
// that's the part that's actually yours to decide.
impl std::ops::Deref for Monitor {
    type Target = Pipeline;
    fn deref(&self) -> &Pipeline { &self.inner }
}
impl std::ops::DerefMut for Monitor {
    fn deref_mut(&mut self) -> &mut Pipeline { &mut self.inner }
}
```

There's deliberately no generic `build::<Monitor>()`: the slot→field mapping is
your code (the slots are values you hold), so the wrapper *is* that mapping. If a
graph's shape is fully fixed at compile time, the static
[`pipeline-dsl`](https://crates.io/crates/pipeline-dsl) front-end gives you this
typed, named-field pipeline directly.

## Safety

The two front-ends are **not** equivalent on safety, and the difference is
deliberate:

- [`pipeline-dsl`] (static) is **fully checked at compile time** and contains no
  `unsafe`. Mis-wiring is a compile error.
- `pipeline-graph` (dynamic) trades that for runtime flexibility. Wiring is
  validated at `build()` (single-writer, missing-producer, disjointness,
  acyclicity) rather than by the compiler, and the type-erased node store uses a
  **small, encapsulated `unsafe` core**. Its soundness rests on a compile-time
  slot-type invariant plus the `build()` validation, and is exercised under
  Miri (`just miri`). Your *stage code* is ordinary safe Rust.

If a fixed, compile-time graph fits your problem, prefer the static front-end —
you get stronger guarantees for free.

## Related crates

Part of the **pipeline** family — a shared value layer with two front-ends:

| Crate | What it is |
|---|---|
| [`pipeline-core`] | the value layer (`Value`/`Vector`/`Buckets` + `Reset`), imported as `pipeline` |
| [`pipeline-dsl`] | **static** front-end: derive the graph at compile time with `#[pipeline]`/`#[stage]` |
| [`pipeline-graph`] | **dynamic** front-end: wire the graph at runtime (`Graph`, `Input`/`Output`/`Prev`) |

Graph fixed and known at compile time? Prefer [`pipeline-dsl`] — its compile-time
checks and zero runtime wiring cost.

[`pipeline-core`]: https://crates.io/crates/pipeline-core
[`pipeline-dsl`]: https://crates.io/crates/pipeline-dsl
[`pipeline-graph`]: https://crates.io/crates/pipeline-graph
[`pipeline-diagram`]: https://crates.io/crates/pipeline-diagram

## License

MIT OR Apache-2.0.
