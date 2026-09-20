# RFC: Previous-Epoch Reads for `pipeline-dsl` and `pipeline-graph`

## Status

**Accepted and implemented** (unreleased at the time of writing; see `CHANGELOG.md`).

Surface: `#[prev]` parameter attribute in `pipeline-dsl`, `Prev(slot)` port in
`pipeline-graph`, `kind: "prev"` edges in `pipeline-diagram`. Tests:
`pipeline-dsl/tests/prev_tests.rs`, `pipeline-dsl/tests/ui/prev_*.rs`,
`pipeline-graph/tests/graph.rs` (`Prev(slot)` section).

This document proposes a first-class **previous-epoch read** dependency for the `pipeline` project.

The feature is intended for iterative and stateful computations whose logical dataflow contains feedback across calls to `compute()`, while each individual `compute()` remains a deterministic acyclic execution epoch.

Typical examples include:

- iterative optimization algorithms;
- graph solvers such as min-cost flow;
- control loops;
- simulations;
- rolling state machines;
- fixed-point iterations;
- filters and estimators.

The proposal covers both front-ends:

- `pipeline-dsl`: compile-time graph construction from stage signatures;
- `pipeline-graph`: runtime graph construction from typed slots and ports.

The goal is to keep their graph semantics symmetric while leaving `pipeline-core` unchanged.

---

## 1. Motivation

Consider an iterative solver with two stages:

```rust
fn search(
    residual: &ResidualGraph,
    path: &mut Value<Path>,
) {
    // Find an augmenting path in the current residual graph.
}

fn augment(
    path: &Value<Path>,
    residual: &mut ResidualGraph,
) {
    // Update the residual graph for the next solver iteration.
}
```

Semantically, one solver iteration is:

```text
Residual[n]
    |
    v
  search
    |
    v
   Path
    |
    v
 augment
    |
    v
Residual[n+1]
```

The next call to `compute()` starts from `Residual[n+1]`.

However, ordinary dependency analysis sees:

- `search` reads `residual`;
- `augment` writes `residual`;
- `search` writes `path`;
- `augment` reads `path`.

With ordinary same-epoch dataflow semantics, that produces:

```text
search --path--> augment
   ^               |
   |---residual----|
```

and therefore a cycle.

The cycle is only apparent. `search` must read `Residual[n]`, while `augment` writes `Residual[n+1]` for the **next** call to `compute()`.

The missing concept is therefore not a general cyclic scheduler. It is a way to say:

> This read observes the value from the previous compute epoch and must happen before the stage that mutates that slot for the next epoch.

For the example above, the correct same-epoch ordering is:

```text
search --path--> augment
   \______________^
      WAR on residual
```

That is a **write-after-read anti-dependency**:

```text
reader(residual) -> writer(residual)
```

The resulting logical execution is:

```text
compute N                         compute N+1

Residual[n]                       Residual[n+1]
    |                                  |
    v                                  v
  search                             search
    |                                  |
    v                                  v
 augment                            augment
    |
    +------ state carries forward ---->
```

The same pattern appears in many stateful computations:

```text
State[n] -> update -> State[n+1]
```

A previous-epoch read is therefore a general graph primitive, not a solver-specific special case.

---

## 2. Core semantic model

The central rule is simple.

For an ordinary read of slot `X`:

```text
writer(X) -> reader(X)
```

The reader observes the value produced by the writer in the **current** `compute()` epoch.

For a previous-epoch read of slot `X`:

```text
reader_prev(X) -> writer(X)
```

The reader observes the value that existed at the **start** of the current `compute()` epoch, before the writer mutates it for the next epoch.

In other words:

```text
normal read:      RAW dependency   W -> R
previous read:    WAR dependency   R -> W
```

The pipeline remains a normal DAG after these dependency edges are constructed.

No general cyclic scheduler is introduced.

---

## 3. Why the edge must be reversed, not dropped

A previous-epoch dependency must **not** simply be omitted from the topological sort.

If the edge were dropped, nothing would order the reader relative to the writer. The reader might run before or after the writer depending on tie-breaking, such as stage declaration order.

That would make results sensitive to unrelated source reordering and would reproduce the weak semantics of hidden context state under a stronger-sounding feature name.

The correct rule is to reverse the ordinary producer dependency:

```text
ordinary:   writer -> reader
previous:   reader -> writer
```

This guarantees that previous-epoch readers observe the old value deterministically.

---

## 4. A writer may still read what it mutates

This proposal does not change ordinary Rust semantics inside a stage.

For example:

```rust
fn augment(residual: &mut ResidualGraph) {
    let before = residual.total_capacity();
    residual.apply_augmentation();
    let after = residual.total_capacity();

    // Both reads are intentional and valid.
}
```

Whether a stage reads before or after its own mutation is an implementation detail of that stage and does not affect graph construction.

The new feature only changes the dependency relationship **between stages**.

---

## 5. Reader-side spelling

The most direct DSL spelling is a parameter annotation:

```rust
#[prev]
```

Example:

```rust
#[stage]
fn search(
    #[prev] residual: &ResidualGraph,
    path: &mut Value<Path>,
) {
    // ...
}

#[stage]
fn augment(
    path: &Value<Path>,
    residual: &mut ResidualGraph,
) {
    // ...
}
```

Dependency analysis produces:

```text
search --path--> augment
search --------> augment   // WAR from #[prev] residual
```

This reader-side spelling is precise because it describes the actual semantic intent:

> this read sees the value from the previous epoch.


---

## 6. Same slot, both before and after the writer

Reader-side semantics naturally allow a slot to be observed both before and after a writer in the same epoch.

Example:

```rust
fn before(
    #[prev] state: &State,
) {
    // Sees State[n].
}

fn update(
    state: &mut State,
) {
    // Produces State[n+1] in place.
}

fn after(
    state: &State,
) {
    // Normal read: sees the updated value.
}
```

The graph is:

```text
before -> update -> after
   WAR      RAW
```

No `current` / `next` type system is required.

If a downstream stage needs an explicitly derived value from the update, the writer can also publish it through an ordinary pipeline output.

---

## 7. Example: iterative min-cost-flow solver

A solver can naturally use repeated calls to `compute()`:

```rust
loop {
    match solver.compute()? {
        ControlFlow::Continue(()) => {}
        ControlFlow::Break(result) => return Ok(result),
    }
}
```

One `compute()` is one solver iteration.

A possible pipeline is:

```text
check_done
    |
    v
shortest_path
    |
    v
bottleneck
    |
    v
augment
    |
    v
update_potentials
```

Persistent state may include:

- residual capacities;
- node potentials;
- remaining quantity;
- accumulated cost;
- flow assignments.

Transient values may include:

- distances;
- parent edges / shortest path;
- bottleneck quantity;
- diagnostics.

Example DSL:

```rust
#[pipeline(
    name = "McfSolver",
    reset_on_break = true,
)]
mod solver {
    use super::*;

    #[stage(controlflow_break)]
    fn check_done(
        #[prev] remaining: &Remaining,
    ) -> ControlFlow<SolveResult> {
        if remaining.is_zero() {
            ControlFlow::Break(SolveResult::Solved)
        } else {
            ControlFlow::Continue(())
        }
    }

    #[stage]
    fn shortest_path(
        #[prev] residual: &ResidualGraph,
        #[prev] potentials: &Potentials,
        path: &mut Value<Path>,
        distances: &mut Vector<Cost>,
    ) {
        // ...
    }

    #[stage]
    fn bottleneck(
        #[prev] residual: &ResidualGraph,
        path: &Value<Path>,
        quantity: &mut Value<Qty>,
    ) {
        // ...
    }

    #[stage]
    fn augment(
        path: &Value<Path>,
        quantity: &Value<Qty>,
        residual: &mut ResidualGraph,
        remaining: &mut Remaining,
    ) {
        // ...
    }

    #[stage]
    fn update_potentials(
        distances: &Vector<Cost>,
        potentials: &mut Potentials,
    ) {
        // ...
    }
}
```

The important property is that `check_done`, `shortest_path`, and `bottleneck` read previous-epoch state and therefore must execute before the corresponding writers.

Termination may be checked at the beginning of the next `compute()` call. No special "read-next" semantics are necessary.

---

## 8. Dirtiness and validity

The ordering rule makes delayed dirtiness straightforward and allows the existing `pipeline-core` model to remain unchanged.

Assume a slot `X` was written during epoch `N` and is therefore dirty when epoch `N+1` begins.

All `#[prev]` readers of `X` are ordered before its writer:

```text
X dirty from previous epoch
        |
        +--> prev reader A
        +--> prev reader B
        +--> prev reader C
                    |
                    v
                reset X
                    |
                    v
                writer X
```

The rule is:

> If a slot has previous-epoch readers, reset its dirty state immediately before its writer executes, and exclude that slot from the ordinary end-of-cycle reset.

This yields the desired behavior without any new delayed-dirty bit, generation counter, or boundary promotion mechanism.

### 8.1 `skip_when_clean`

`skip_when_clean` works unchanged.

During epoch `N+1`, previous-epoch readers see the dirty state produced in epoch `N`.

Immediately before the writer runs, the slot is reset. If the writer changes it again, ordinary `Value` / `Vector` / `Buckets` logic marks it dirty for epoch `N+2`.

Therefore:

```text
write in N
    -> dirty visible to prev readers in N+1
    -> reset just before writer in N+1
    -> writer may make dirty for N+2
```

### 8.2 Break before the writer

If `ControlFlow::Break` occurs before the writer executes, the pre-writer reset also does not happen.

The slot remains dirty, so previous-epoch readers will run again on the next `compute()`.

That behavior is conservative and correct.

### 8.3 External writes between computes

An external `set()` / `commit()` between calls to `compute()` naturally marks the slot dirty.

Previous-epoch readers observe that dirtiness on the next compute call, after which the same pre-writer reset rule applies.

No special external-write semantics are required.

### 8.4 Validity

Validity semantics remain unchanged.

For `Value<T>`, initialization and validity are runtime state. Existing runtime errors such as `UninitialisedValue` continue to cover missing initial state.

This RFC does not introduce a compile-time promise that a previous-epoch value is initialized before the first `compute()`.

---

## 9. `ControlFlow`

Previous-epoch reads compose naturally with the existing early-exit model.

For iterative solvers, a clean convention is:

```text
ControlFlow::Continue
    => current solver iteration completed; caller may invoke compute() again

ControlFlow::Break(result)
    => solver reached a terminal state
```

A termination stage can inspect previous-epoch state near the beginning of a compute epoch.

Example:

```text
compute N:
    inspect State[n]
    perform iteration
    produce State[n+1]

compute N+1:
    inspect State[n+1]
    ...
```

The dirty-reset rule above also handles early `Break` correctly.

---

## 10. Symmetric support in `pipeline-graph`

`pipeline-graph` can and should support the same semantic.

The natural runtime counterpart of `#[prev]` is a previous-value input port, for example:

```rust
Prev(slot)
```

or:

```rust
Input::Prev(slot)
```

Example:

```rust
let residual = g.slot::<ResidualGraph>("residual");
let path = g.slot::<Path>("path");

g.stage(
    "search",
    (Prev(residual), Output(path)),
    search,
);

g.stage(
    "augment",
    (Input(path), Output(residual)),
    augment,
);
```

Dependency construction becomes symmetric with the DSL:

```text
Input(slot):      writer(slot) -> reader
Prev(slot):       reader -> writer(slot)
```

The existing single-writer rule remains unchanged.


---

## 11. Dependency construction

The feature can be modeled without a new cyclic scheduler.

For each slot `X` with a single writer `W`:

- ordinary reader `R` adds `W -> R`;
- previous reader `P` adds `P -> W`.

All resulting edges participate in the ordinary topological sort.

Cycle detection therefore continues to work unchanged after dependency construction.

### 11.1 Honest cycle detection

If a stage is required to run both before and after the same writer through different dependency paths, the graph may become cyclic.

That is not a false positive. It means the requested same-epoch semantics are contradictory.

The user should then split the state or publish an explicit intermediate value.

This is preferable to hiding temporal behavior behind tie-breaking.

### 11.2 Validation of `#[prev]` / `Prev(slot)`

The previous-epoch annotation is meaningful only for a read dependency that can be paired with a stage writer. The implementation should reject invalid or meaningless uses early.

For `pipeline-dsl`, reject `#[prev]` when it is applied to:

- an `&mut` parameter;
- a `#[state]` parameter;
- constructor arguments / pipeline args;
- context parameters;
- a parameter also marked `#[unused]`.

For both front-ends, a stage must not `#[prev]`-read a slot it also writes (reachable in the DSL only through `#[rename]`; in the runtime graph it falls under intra-stage disjointness).

For both front-ends, a previous-epoch read of a slot with **no stage writer** should be rejected. An external-only slot has no pipeline writer whose mutation defines the epoch boundary, so `#[prev]` / `Prev(slot)` would add no ordering semantics and is better treated as a configuration error.

The single-writer invariant remains unchanged.

---

## 12. Reset scheduling

The execution engine needs one lifecycle extension.

For a slot `X` with at least one `#[prev]` / `Prev(slot)` reader and exactly one stage writer `W`:

1. previous readers execute while `X` still carries the dirty state established before the current epoch;
2. when execution reaches the **scheduled position of `W`**, reset `X` immediately **before evaluating whether `W` will run or be skipped**;
3. if `W` runs, it may mark `X` dirty again for the next epoch;
4. `X` is excluded from the normal internal end-of-epoch reset.

The reset belongs to the writer's scheduled position, not to execution of the writer body. This distinction is required for `skip_when_clean`.

### 12.1 Writer skipped by `skip_when_clean`

Suppose `W` is `skip_when_clean` and does not execute its body in the current epoch. The pre-writer reset must still happen before the skip check.

Otherwise a dirty bit originating in an earlier epoch would remain set and could:

- spuriously re-trigger previous-epoch readers in later epochs;
- make a normal reader scheduled after `W` observe stale dirtiness even though `W` did not perform a new write.

Conceptually, the scheduled writer position behaves as:

```text
reset previous-read output slots
        |
        v
evaluate skip_when_clean
        |
        +--> skipped
        |
        +--> execute writer body
```

In `pipeline-graph`, this reset must therefore occur before the existing stage skip decision. The generated `pipeline-dsl` code must follow the same ordering.

### 12.2 Break before the writer position

If `ControlFlow::Break` occurs before execution reaches the writer's scheduled position, the pre-writer reset does not happen.

The slot remains dirty, so previous-epoch readers run again on the next `compute()`. This is conservative and correct because the transition point for the slot was never reached.

### 12.3 Break after the writer position

If execution reaches the writer position, the slot is reset there and may subsequently be dirtied by the writer. A later `Break` must **not** clear that dirty state as part of ordinary per-cycle cleanup; the next epoch's previous readers must be able to observe it.

This requires distinguishing internal per-cycle cleanup from the public `reset_all()` API.

### 12.4 Internal end-of-epoch reset vs public `reset_all()`

The implementation should introduce or generate an internal end-of-epoch reset operation used by:

- normal successful completion of `compute()`;
- the `reset_on_break` path.

This internal reset excludes slots that have previous-epoch readers and a stage writer, because those slots are reset at their writer positions instead.

The public `reset_all()` method should retain its explicit, literal meaning and reset **all** resettable pipeline values, including slots participating in previous-epoch reads. A caller invoking `reset_all()` is explicitly requesting a full reset rather than normal epoch advancement.

Thus:

```text
internal end-of-epoch reset:
    excludes prev-read slots with stage writers

public reset_all():
    clears everything according to existing public reset semantics
```

`reset_on_break = true` must use the internal end-of-epoch reset, not the public full reset semantics.

(`pipeline-graph` exposes no public full reset today, so only the internal end-of-epoch behaviour applies there.)

### 12.5 External writes

An external `set()` / `commit()` between calls to `compute()` naturally marks the slot dirty. Previous-epoch readers observe that dirtiness on the next compute call. The pre-writer reset then occurs at the writer's scheduled position exactly as for an internally produced dirty value.

### 12.6 `#[skip_reset]`

If the project already exposes `#[skip_reset]` for a slot, combining it with previous-epoch reads should mean **no automatic reset anywhere** for that slot. In particular, the pre-writer reset is also suppressed.

This keeps `#[skip_reset]` semantically strong and predictable rather than making it apply only to the end-of-epoch reset.

---

## 13. Why this must ship as one change

It is unsafe to implement only the WAR ordering and postpone reset scheduling.

If a writer marks a previous-read slot dirty and the ordinary end-of-cycle reset clears it immediately, then a `skip_when_clean` previous reader in the next epoch will silently miss the update.

Likewise, if the pre-writer reset is performed only when the writer body actually runs, a skipped writer can leave stale dirtiness behind and repeatedly re-trigger previous readers.

Therefore the minimum complete feature is one atomic semantic change containing all of:

1. previous-read WAR ordering (`reader -> writer`);
2. reset at the writer's scheduled position, before its skip check;
3. exclusion of such slots from the internal end-of-epoch reset;
4. use of that internal reset on both normal completion and `reset_on_break`;
5. preservation of the public full-reset behavior of `reset_all()`.

There is no useful or safe "phase 1" that ships only the graph-ordering part.

---

## 14. Diagram support

Previous-epoch dependencies should be visible in generated diagrams.

Suggested rendering:

- normal RAW dependency: solid producer edge;
- previous-epoch WAR dependency: dashed or specially labeled anti-dependency;
- label: `prev`, `previous epoch`, or `WAR`.

Example:

```text
Residual[n]
    |
    +----> Search ----> Path ----> Augment
             \____________________^
                   prev / WAR
```

Diagrams should make clear that the edge constrains same-epoch ordering while the underlying state persists into the next compute epoch.

Both `pipeline-dsl` and `pipeline-graph` should ideally emit the same dependency metadata.

---

## 15. Why not simply allow cycles?

General cycle support would require a much larger execution model:

- how many times may a stage run per `compute()`?
- when does a strongly connected component converge?
- what prevents infinite loops?
- when are dirty flags reset inside a cycle?
- what ordering exists among cyclic stages?

Previous-epoch reads avoid all of these questions.

Each call to `compute()` remains:

1. finite;
2. deterministic;
3. topologically ordered;
4. compatible with current sequential execution;
5. easy to reason about.

Iteration remains explicit at the caller level.

---

## 16. Why not hide state in context or `#[state]`?

A feedback value can sometimes be hidden inside a context object or stage-private state.

That works mechanically, but it removes a real dependency from the graph.

The pipeline then loses some or all of:

- compile-time/runtime wiring validation;
- graph visualization;
- explicit ordering;
- observability;
- composability;
- independent stage testing against declared inputs.

Previous-epoch reads keep the state transition explicit while preserving normal DAG execution.

---

## 17. Why this is useful beyond solvers

### Controller

```text
state[n] -> controller -> state[n+1]
```

### Simulation

```text
world[n] -> physics_step -> world[n+1]
```

### Iterative optimizer

```text
parameters[n] -> iteration -> parameters[n+1]
```

### Filter

```text
filter_state[n] + measurement[n]
              |
              v
             step
              |
              v
filter_state[n+1]
```

### Stateful protocol/model logic

A stage graph can express one deterministic transition per `compute()` while retaining persistent state across calls.

---

## 18. Compatibility and migration

The feature should be additive.

Existing pipelines without `#[prev]` / `Prev(slot)` retain their current dependency and reset semantics.

The existing single-writer invariant remains unchanged.

No changes are required to `pipeline-core` container APIs.

The only semantic additions are:

- a new kind of reader dependency;
- adjusted dirty-reset scheduling for slots that participate in previous-epoch reads.

---

## 19. Recommended implementation

Implement the complete semantic in one change.

### 19.1 Shared graph semantics

Extend the internal dependency representation to distinguish at least:

```rust
enum DependencyKind {
    ReadAfterWrite,   // writer -> reader
    WriteAfterRead,   // previous reader -> writer
}
```

Both kinds participate in normal topological sorting.

### 19.2 DSL

Add parameter-level syntax:

```rust
#[prev]
```

Version 1 should expose only the reader-side spelling. Slot-level sugar should be deferred until there is demonstrated demand.

Validate the misuse cases listed in section 11.2.

### 19.3 Runtime graph

Add a runtime port such as:

```rust
Prev(slot)
```

or:

```rust
Input::Prev(slot)
```

### 19.4 Reset scheduling

For slots with previous readers and a stage writer:

- schedule reset at the writer's position **before the writer's skip check**;
- perform that reset even when the writer body is skipped;
- do not perform it if execution exits before reaching the writer position;
- exclude the slot from the internal end-of-epoch reset;
- use the internal reset on both normal completion and `reset_on_break`;
- keep public `reset_all()` as a full explicit reset;
- suppress the pre-writer reset as well when `#[skip_reset]` applies.

### 19.5 Diagrams and introspection

Expose dependency kind so diagrams and debugging tools can distinguish RAW and WAR edges.

---

## 20. Minimal acceptance tests

### 20.1 Ordinary cycle remains rejected

```text
A writes X, reads Y
B writes Y, reads X
```

with ordinary reads must still fail graph validation.

### 20.2 Previous read breaks the iterative false cycle

```text
A prev-reads X, writes Y
B reads Y, writes X
```

must build successfully and execute:

```text
A -> B
```

### 20.3 State advances across compute calls

Given initial `X = 0`:

```text
compute #1: prev reader sees 0; writer changes X to 1
compute #2: prev reader sees 1; writer changes X to 2
compute #3: prev reader sees 2; writer changes X to 3
```

### 20.4 Pre-write and post-write readers

Given:

```text
Prev(X) reader A
Writer(X) B
Input(X) reader C
```

execution must be:

```text
A -> B -> C
```

### 20.5 Single writer remains enforced

Two writers of the same slot must still be rejected.

### 20.6 `skip_when_clean` sees previous-epoch updates

A previous reader using `skip_when_clean` must run when the slot was changed by the writer in the prior epoch and skip when it was not changed.

### 20.7 Reset occurs at the writer position before skip evaluation

Verify that previous readers observe dirty state and the slot is reset when execution reaches the writer position **before** evaluating `skip_when_clean`.

Cover both cases:

- writer body executes and may establish new dirtiness;
- writer body is skipped and stale dirtiness does not leak into a later epoch.

### 20.8 Break before writer preserves dirtiness

If a stage returns `Break` before the writer executes, the slot must remain dirty so previous readers run again on the next `compute()`.

### 20.9 Break after writer preserves newly produced dirtiness

If the writer position was reached and the writer dirtied the slot, a later `Break` with `reset_on_break = true` must not clear that dirtiness through internal end-of-epoch cleanup.

### 20.10 Public `reset_all()` remains a full reset

Calling the public `reset_all()` explicitly must reset previous-read slots as well as ordinary slots.

### 20.11 `#[skip_reset]` suppresses the pre-writer reset

A slot configured with `#[skip_reset]` must not be reset at the writer position or at end of epoch.

### 20.12 Invalid `#[prev]` uses are rejected

Cover at least:

- `#[prev]` on `&mut`;
- `#[prev]` on `#[state]`;
- `#[prev]` on args/context;
- `#[prev]` combined with `#[unused]`;
- `#[prev]` / `Prev(slot)` on a slot with no stage writer.

### 20.13 External writes

An external `set()` / `commit()` between compute calls must be observed by previous readers on the next call.

### 20.14 Runtime/static parity

Equivalent graphs expressed through `pipeline-dsl` and `pipeline-graph` must produce the same execution order, dirty behavior, and state evolution.

### 20.15 Diagram representation

Graph output must distinguish ordinary RAW dependencies from previous-epoch WAR dependencies.

---

## 21. Recommendation

Implement previous-epoch reads as a **shared graph semantic** across `pipeline-dsl` and `pipeline-graph`.

The preferred conceptual model is:

```text
pipeline-core
    owns values, validity, dirtiness, and reset primitives

pipeline-dsl
    declares normal reads and #[prev] reads statically

pipeline-graph
    declares Input(slot) and Prev(slot) dynamically

dependency builder
    normal read   => writer -> reader   (RAW)
    previous read => reader -> writer   (WAR)

execution engine
    topologically executes the resulting DAG
    resets previous-read slots at the writer position before skip evaluation
    excludes them from internal end-of-epoch reset
```

The key invariant is concise:

> **Every `compute()` is a DAG. A previous-epoch read observes the slot value from the start of the epoch by running before that slot's writer. The writer mutates the state in place for the next epoch.**

This gives iterative algorithms explicit, analyzable feedback semantics without introducing a cyclic scheduler, double buffering, cloning, or a second dirtiness mechanism.
