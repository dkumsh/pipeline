## Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.9.2] - 2026-12-22

### Added

- `pipeline-dsl`: **pipeline extension**. `#[pipeline(extends = "path::to::base",
  disable = "stage_a, stage_b")]` builds an independent pipeline from one marked
  `extensible` (or `extensible = "pub"` for use from other crates): it inherits
  the base's stages and inputs, leaves out the disabled stages, and adds or
  replaces stages from its own module. Generic bases are supported
  (`extends = "base<T, 4>"`), and a derived pipeline can be a base itself. A
  disabled stage whose output is still read is a compile error.

## [0.9.1] - 2026-09-20

### Fixed

- `pipeline-graph`: `build()` now rejects a stage `Output` on a caller-fed slot
  (`Graph::external` / `Graph::arg`) with the new `GraphError::WriterOnCallerFed`,
  matching the static DSL's `external`-with-writer error and the documented
  "produced by no stage" role. Previously such a graph built; with a `Prev`
  reader on the slot the end-of-cycle reset (`External`) or the never-dirty glue
  (`Arg`) silently hid the writer's update from that reader.

### Changed

- `pipeline_graph::GraphError` gains the `WriterOnCallerFed` variant; an
  exhaustive `match` on it needs a new arm. Cargo treats 0.9.0 → 0.9.1 as
  compatible, and a graph that hits the new error was already misbehaving.

## [0.9.0] - 2026-09-20

### Added

- **Previous-epoch reads** (feedback across `compute()` calls), a shared graph
  semantic in both front-ends. An iterative algorithm that reads its state and
  mutates it for the next cycle no longer has to be expressed as a cycle:
  - `pipeline-dsl`: `#[prev]` parameter attribute on a `&T` slot read. The read
    is ordered **before** the slot's writer (a write-after-read edge) instead of
    after it, and observes the value from the start of the cycle. Compile errors
    for `#[prev]` on `&mut`, `#[state]`, `args`, `context`, `external`, with
    `#[unused]`, or on a slot the same stage writes.
  - `pipeline-graph`: `Prev(slot)` port (`Access::Prev`), same ordering rule;
    `GraphError::PrevWithoutWriter` for a `Prev` read of an unwritten slot.
  - Dirtiness follows the ordering: a slot with previous-epoch readers is reset
    at its writer's scheduled position (before the writer's skip check, even if
    the writer is skipped) and excluded from the end-of-cycle reset, so a write in
    cycle N stays dirty for its previous-epoch readers in cycle N+1 and
    `skip_when_clean` readers wake exactly when the state changed. A `Break`
    before the writer's position leaves the slot dirty. `#[skip_reset]` also
    suppresses the pre-writer reset.
  - `pipeline-dsl`: the generated `compute()` and `reset_on_break` now use an
    internal per-cycle reset that skips `#[prev]` slots; the public `reset_all()`
    keeps clearing every output.
  - `pipeline-diagram`: `Edge` gains `kind: EdgeKind` (`Data` / `Prev`) with
    `Edge::data` / `Edge::prev` constructors; `graph_json` emits
    `"kind": "prev"` for previous-epoch edges, and the HTML template renders them
    dashed with a `prev` label and keeps them out of layer assignment. The
    macro's PlantUML output uses a dashed `..>` arrow; the runtime `dot()` uses
    `style=dashed, label="prev"`.
  - Design: `docs/previous-epoch-reads-rfc.md`.

### Changed

- Public enums `pipeline_graph::Access` and `pipeline_graph::GraphError` gain a
  variant, and `pipeline_diagram::Edge` gains a field — exhaustive matches and
  struct literals on those types need updating. Behaviour of existing pipelines
  (no `#[prev]` / `Prev`) is unchanged.

## [0.8.2] - 2026-08-28

### Fixed

- `pipeline-core`: `Value<T>: Default` no longer requires `T: Default`. The impl
  is hand-written (`Value::new()`) instead of derived, matching `Vector` and
  `Buckets`. The derived bound leaked into `#[pipeline]`, which builds its fields
  with `Default` — ruling out any payload with a real constructor (a journal, a
  connection, a position) as a `Value` slot.

## [0.8.1] - 2026-06-25

### Added

- `pipeline-core`: `par_update2` — a parallel, in-place scatter over two
  `Vector`s at a caller-supplied set of distinct slot indices. Each slot's
  closure gets `&mut` to both vectors' values; touched slots are marked
  valid+dirty. Gated behind the new opt-in `parallel` feature (pulls in
  `rayon`), so default builds stay dependency-light with no `unsafe` compiled.
  Re-exported from `pipeline-dsl` under the same `parallel` feature. Intended
  for sparse fan-out stages whose per-slot work is heavy enough to amortize
  rayon's fork-join overhead.

## [0.8.0] - 2026-06-07

### Added

- `pipeline-dsl`: demand-driven scheduling + optional stats, mirroring
  `pipeline-graph`. `#[stage(skip_when_clean)]` makes the generated `compute()`
  skip a stage in any cycle where none of its input slots changed (`is_updated()`);
  a stage whose only inputs are `args`/`context` is a compile error. `args` are
  excluded from the dirty check. The bare `#[pipeline(stats)]` flag generates
  per-stage stats — `collect_stats(bool)`, `stats() -> &[StageStats]`,
  `reset_stats()`, `stats_age()` — with zero fields/overhead when not requested.
- `pipeline-core`: `StageStats` moved here (re-exported by both front-ends) so the
  type is shared.
- `pipeline-graph`: opt-in **demand-driven scheduling**. `Graph::stage_skip_when_clean`
  registers a stage the engine may skip in any cycle where none of its declared
  `Input` slots changed (`is_updated()`); a skipped stage doesn't run and doesn't
  write, so "unchanged" propagates to dependents (and a valid→invalid transition,
  now dirty, wakes consumers). The body must be a pure function of its declared
  inputs. Plain `Graph::stage` is unchanged (always runs).
- `pipeline-graph`: optional per-stage stats. `Pipeline::collect_stats(bool)`
  toggles collection (off by default — no counter writes, no clock reads on the
  hot path; `compute` monomorphizes into a stats / no-stats flavor), and
  `Pipeline::stats() -> &[StageStats]` returns a borrowed slice (no per-call
  allocation) of per-stage `{ name, ran, skipped, time }` in registration order.
  `Pipeline::reset_stats()` zeroes the counters and starts a fresh window;
  `Pipeline::stats_age()` reports the monotonic time since that reset (for
  turning counts into rates / utilization).
- `pipeline-core`: `Updated` trait (`is_updated()`) — the read-side mirror of
  `Reset`, implemented by `Value` / `Vector` / `Buckets`, letting an engine query
  dirtiness generically.

### Changed

- `pipeline-graph`: `Graph::slot::<T>` now also requires `T: Updated` (every node
  carries an `is_updated` glue for the skip check). The built-in slot types
  (`Value`/`Vector`/`Buckets`) satisfy it, so this is transparent; **potentially
  breaking** only for a custom slot type, which must now `impl Updated` alongside
  `Default + Reset`. `arg::<T>` and `context` are unaffected.
- `pipeline-dsl`: `args` (constructor config) and `#[state]` fields of the
  generated struct are now **private** instead of `pub` — they're
  pipeline-internal. Stage outputs and `external` inputs stay `pub`. In-crate
  code (the module defining the pipeline) can still reach them, e.g. to seed
  state post-`new()`; **potentially breaking** only for downstream crates that
  read/wrote those fields.
- `pipeline-core`: `Value` now tracks **two orthogonal bits** — validity
  (`Option<T>`) and dirtiness — mirroring a `Vector` slot, instead of the old
  three/four-way `State` enum (the public `State` type is removed; nothing in
  the API surfaced it). Consequently `Value::invalidate()` now marks the cell
  **dirty** (`is_updated()` reports the valid→invalid transition), matching
  `Vector::invalidate`, so a "became invalid" signal propagates to readers that
  schedule on dirtiness. `reset()` just clears the dirty bit (validity persists);
  invalidating an already-empty cell stays a no-op (no spurious dirty).

## [0.7.0] - 2026-06-07

### Changed

- `pipeline-dsl`: a pipeline with no `args` now also gets a generated
  `impl Default`. **Potentially breaking**: if you already hand-wrote
  `impl Default` for such a pipeline, it now conflicts (E0119) — remove your impl
  or use `#[pipeline(constructor = "manual")]` (which suppresses both the
  generated `new()` and `Default`).

### Added

- `pipeline-dsl`: `#[state]` stage-parameter attribute — per-stage-private,
  persistent, plain-`T` scratch the pipeline owns and exactly one stage mutates
  (`&mut T`). Unlike a slot it is off the dataflow graph: never reset, never read
  by another stage, and hidden from `dot()`/`html_diagram()`. Requires `&mut T`;
  sharing one state across stages, or colliding with an arg/context/external/slot
  name, is a compile error. (The dynamic `pipeline-graph` front-end needs no
  equivalent — its closure stages capture private state directly.)
- `pipeline-dsl`: smarter constructor generation. The generated `new()` now
  bounds each `Default`-initialized field by `Default` (a non-`Default` field
  gives a clear `T: Default is not satisfied` error instead of one buried in
  generated code), a pipeline with no `args` also derives `Default`, and
  `#[pipeline(constructor = "manual")]` suppresses the generated `new()`/`Default`
  so you can write your own (e.g. for a field whose type is not `Default`).

## [0.6.0] - 2026-06-06

### Added

- Added `pipeline-diagram`, a shared, standalone HTML renderer (`render_html`,
  plus an optional `graph_json` helper) used by both the static macro front-end
  and the dynamic runtime graph front-end.
- `pipeline-graph` now exposes runtime HTML diagram generation via
  `Pipeline::diagram_json()`, `Pipeline::html_diagram()`, and
  `Pipeline::write_html_to_file(...)`.
- The rendered diagram is interactive (vis-network 9: pan/zoom, click-for-detail,
  a slide-out layout/physics controls pane) and records an optional
  `metadata.generated_at` timestamp in its footer.

## [0.5.0] - 2026-06-06

### Changed (front-ends are now single-dependency)

- A `#[pipeline]` / `pipeline-graph` user now depends on **only the front-end
  crate**; each re-exports the value layer.
  - `pipeline-macros` now emits `pipeline_dsl::…` paths (was `pipeline::…`), so
    the macro's generated code resolves its runtime support through
    `pipeline-dsl` rather than requiring a direct `pipeline-core` dependency.
  - `pipeline-dsl` re-exports the value layer + `Reset`/`Error`
    (`pipeline_dsl::Vector`); `pipeline-graph` re-exports the value layer
    (`pipeline_graph::Vector`).
  - The shared `pipeline::Vector` name still works **if** you also depend on
    `pipeline-core` directly — the same re-exported types.
- `pipeline-dsl` now exact-pins `pipeline-macros` (`=0.5.0`): the macro's emitted
  paths are coupled to the front-end's re-exports, so they move in lockstep.

> Minor bump (not 0.4.1) on purpose: the changed macro emission is incompatible
> with the already-published `pipeline-dsl 0.4.0` (which doesn't re-export the
> needed items). A minor bump isolates the new, self-consistent crate set;
> `0.4.0` users on `^0.4` are unaffected.

## [0.4.0] - 2026-06-06

### Added

- **`pipeline-graph`** — a new crate: a dynamic, runtime-wired counterpart to the
  static `#[pipeline]` macro. Assemble the dataflow graph at runtime (`Graph`,
  typed `Slot<T>` handles, `Input`/`Output` ports, `stage`), with the same wiring
  rules enforced at `build()` (single-writer, missing-producer, disjointness,
  acyclicity) and the same `pipeline-core` value layer. Type-erased node store
  with a small encapsulated `unsafe` core, validated under Miri (`just miri`).
  Includes a `telemetry_monitor` example and `doc/design.md`.

### Changed (breaking — workspace restructure)

- Split into a layered set of crates over a shared value layer:
  - **`pipeline-core`** (lib `pipeline`) — the value layer (`Value`/`Vector`/
    `Buckets`) and `Reset`/`Error`. Now also root-re-exports the value types, so
    `pipeline::Vector` works alongside `pipeline::value::Vector`.
  - **`pipeline-macros`** — the `#[pipeline]`/`#[stage]` proc macros (renamed
    from `pipeline-dsl-macros`).
  - **`pipeline-dsl`** (lib `pipeline_dsl`) — the static front-end; re-exports the
    macros. **Macros import moves: `use pipeline::{pipeline, stage}` → `use
    pipeline_dsl::{pipeline, stage}`.** Value types come from `pipeline`
    (`pipeline-core`), which a `#[pipeline]` user must depend on directly.
  - **`pipeline-graph`** (lib `pipeline_graph`) — the dynamic front-end; depends
    only on `pipeline-core` (no macros pulled in); value types from
    `pipeline::{Value, Vector}`.

## [0.3.4] - 2026-06-04

### Added

- `Vector::with_invalid_slots(len)` (where `V: Default`) — bulk constructor that
  pre-allocates `len` slots all starting **invalid** and **clean**. The backing
  storage is allocated so `commit(i, ..)` for `i < len` won't panic, but each
  slot reads as `None` via `get_valid` until committed. Mirror of `from_fill`,
  whose slots start valid; useful for an externally-fed buffer of known size
  populated incrementally.

## [0.3.3] - 2026-06-04

### Fixed

- `external = "..."` fields now have their per-cycle dirty state cleared at the
  end of each `compute()`, like stage outputs. In 0.3.2 they were excluded from
  reset, so dirty flags set by the caller accumulated across cycles instead of
  being cleared. (0.3.2 is yanked.)

## [0.3.2] - 2026-06-04

### Added

- `external = "a, b"` pipeline-header attribute — declares externally-fed
  fields. Each becomes a `Default`-initialized `pub` member that no stage writes
  and the caller populates between `compute()` runs, satisfying missing-producer
  detection without the misleading `#[unused]` or forcing the field into `new()`
  via `args`. A field declared `external` that is also written by a stage is
  rejected at compile time.

## [0.3.1] - 2026-06-03

### Added

- `Vector::is_updated_at(index) -> bool` — per-slot dirty test. O(1)
  bit read against the internal dirty bitmap. Mirrors `is_valid`'s
  shape and returns `false` for out-of-bounds indices. Lets downstream
  code answer "is slot N dirty this cycle?" without materialising the
  `iter_updated_indices()` output into a parallel set.

## [0.3.0] - 2026-05-30

### Added

- `Vector::update<F: FnOnce(&mut V)>(index, f)` — in-place mutation
  closure that marks the slot valid + dirty. Useful for large `V`
  to avoid the full-struct move that `Vector::commit(i, value)` does.
- `Vector::iter_updated_indices()` — yields only the `usize` indices
  of dirty slots, in ascending order. Skips the validity check and
  data lookup that `iter_updated_valid` performs; useful for driving
  a parallel walk over another `Vector` or external array keyed by
  the same slot.
- `Vector::from_vec(Vec<V>)` and `Vector::from_fill(value, len)` —
  bulk constructors. Every slot starts **valid** and **clean** (no
  dirty bits set), matching the "loaded from saved state" pattern.
- `Vector::as_slice() -> &[V]` — returns the full underlying slice
  regardless of per-slot validity / dirty state.

### Changed

- `Vector` internals now use bare `Vec<u64>` bitsets for dirty + valid
  tracking, plus a `dirty_count: usize` for O(1) `is_updated`. The
  previous design carried a parallel `Vec<usize>` of dirty indices
  plus an `all_updated` short-circuit; both are gone. No public API
  changes.
- `Vector::iter_updated_valid` now always yields slots in **ascending
  index order**. Previously it yielded in insertion order when only
  some slots were dirty, and in index order once every slot was
  dirty — an inconsistency the new implementation removes.

### Removed

- `bitvec` dependency. Pipeline no longer pulls it in.
