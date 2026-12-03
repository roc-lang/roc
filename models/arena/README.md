# Roc Scoped Arena & Stack Promotion Formal Model (Lean 4)

Mechanized Lean 4 soundness proof for Roc's scoped stack/arena inference and bump allocator (`src/lir/escape_arena.zig` and `src/builtins/scoped_arena.zig`), structured after `models/arc/` on `compiler-models`.

Every theorem is checked directly by the Lean 4 kernel with **zero `sorry`**, **zero `native_decide`**, and **zero custom axioms**.

## Structure

- `tools/optable.zig`: Auto-extracts `RcEffect`, `observesRefcount()`, and `mutatesMemory()` for every `LowLevel` enum member in `src/base/LowLevel.zig` into `lean/RocArena/OpTable.lean`.
- `lean/RocArena/Syntax.lean`: Exact Lean mirrors of `OpInfo`, `EscapeState`, `StorageDecision`, `isArenaCompatibleLowLevel`, `alignUp`, small-step operational semantics (`Step`, `StepStar`, `StateInvariant`), and the all-heap reference machine (`HeapStep`, `HeapStepStar`, `eraseState`).
- `lean/RocArena/OpTable.lean`: Generated table of all `LowLevel` operations (535 ops).
- `lean/RocArena/OpAudit.lean`: Pure kernel `decide` theorems over all 535 extracted ops verifying that `isArenaCompatibleLowLevel` never admits refcount-observing, memory-mutating, uniqueness-checking, consuming, or argument-sharing ops, restricts `retainResult` to non-pointer targets (`box_unbox_borrowed`, `list_get_unsafe`), and unconditionally rejects raw pointer ops, `crash`, consuming unbox, and in-place mutators.
- `lean/RocArena/Theorems.lean`:
  1. **Escape semilattice laws:** commutativity, associativity, idempotence, identity, reflexivity, antisymmetry, transitivity, least-upper-bound, and monotonicity of `EscapeState`.
  2. **Bump-arena arithmetic (`ScopedArena`):** `alignUp_ge`, `alignUp_dvd`, `alignUp_minimal`, `alignUp_mono`, `fast_path_in_bounds`, `slow_path_max_pad_sufficient` (proving `alignment - slab_alignment` intra-slab padding is exact whenever `slab_alignment | payload_start` and `slab_alignment | alignment`), and `slow_path_slab_capacity_sufficient`.
  3. **Small-step operational soundness (S1-S5):** `initState_invariant`, `step_preserves_invariant`, `multistep_preserves_invariant`, `no_uaf_on_live_deref`, `no_dangling_interior_ptr`, `no_interior_heap_leak_on_teardown`, `no_rc_op_on_non_heap`, `caller_arena_return_survives_teardown`, and `stack_slot_unique_occupancy`.
  4. **All-heap value-preserving simulation:** `step_simulates_heap`, `multistep_simulates_heap`, and `promoted_observable_equiv`.
- `lean/Main.lean`: Summary executable printing extracted op counts and verified theorem suites.
- `run.sh`: Automation script to regenerate `OpTable.lean` (`./run.sh optable`) or run the full drift check, `sorry`/axiom ban, `lake build`, `#print axioms` audit, and `rocarena` summary (`./run.sh check`).

## Usage

```bash
# Regenerate OpTable.lean after editing src/base/LowLevel.zig:
./models/arena/run.sh optable

# Run full verification (OpTable sync check + zero sorry/axiom audit + lake build + rocarena):
./models/arena/run.sh check
```
