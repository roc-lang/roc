# Roc scoped arena and stack promotion: Lean 4 model

Kernel-checked theorems about an abstract machine for stack promotion and a single
mark/reset bump arena, plus consistency checks on the `LowLevel` op table.

Every theorem is checked by the Lean 4 kernel with no `sorry`, no `native_decide`
and no axioms beyond Lean's standard three (`propext`, `Classical.choice`,
`Quot.sound`). `run.sh check` enforces that.

## What this does and does not establish

**It does not model the escape analysis.** Nothing here reads a program, computes
an escape state, chooses a `StorageDecision`, or runs `verifyPlan`. The machine
executes a list of actions; the facts an analysis has to establish appear as
premises of the step rules and are assumed. The safety theorems have the form "if
every step's premises hold, then ...". They say which obligations are sufficient.
They do not say that `src/lir/escape_arena.zig` meets them.

At the time of writing no compiler pass consumes `escape_arena.Plan`, so there is
also no generated code whose scope events could be compared with the machine's.

## Layout

- `tools/optable.zig` emits `lean/RocArena/OpTable.lean`: the `RcEffect` row,
  `observesRefcount()` and `mutatesMemory()` of every `LowLevel` op in
  `src/base/LowLevel.zig`.
- `tools/compat_verdicts.zig` emits `lean/RocArena/OpVerdict.lean`: the verdicts of
  the compiler's own `isArenaCompatibleLowLevel`. `run.sh` cuts that function's
  source text out of `src/lir/escape_arena.zig` and compiles it against
  `LowLevel.zig`.
- `lean/RocArena/Syntax.lean`: definitions. The escape lattice, the Lean copy of
  `isArenaCompatibleLowLevel`, `alignUp`, the promoted machine (`Step`, `Run`,
  `StateInvariant`) and the all-heap reference interpreter (`heapNext`, `heapRun`).
- `lean/RocArena/Theorems.lean`: lattice laws, `alignUp` arithmetic, machine safety,
  agreement with the reference interpreter, regression theorems.
- `lean/RocArena/OpAudit.lean`: `decide` checks over the two generated tables.
- `lean/Main.lean`: prints table counts and what is covered.
- `run.sh`: `optable` regenerates both generated files; `check` runs everything.

## The machine

- Storage is `heap`, a stack slot `stack f site` of activation `f`, or `arena pos`.
  There is **one** arena. A cell's arena position is the cursor at allocation.
- The scope stack holds, innermost first, `procOwn f mark` (an activation that took
  a mark), `procCaller f` (an activation handed its caller's region: no mark) and
  `loop f l mark`.
- Arena allocation always goes to the cursor and bumps it. `proc_scoped_arena`,
  `loop_iter_arena` and `callee_return_arena_candidate` are placed identically; a
  decision cannot pick a region (`placement`).
- Entering an own-region activation or a loop takes a mark. A loop backedge resets
  to the loop's mark. Leaving a loop or an own-region activation resets to its mark
  and pops it. Leaving a caller-region activation pops it and releases its stack
  slots but does **not** reset the arena; its arena cells die at the reset of
  whichever enclosing scope owns the mark below them.
- Release only clears a cell's `live` flag. Cells are immutable after allocation.
- Locals live in one flat environment. A local going out of scope is the explicit
  `kill` action. A frame-replacing tail call is `ret` followed by `enterProc`.
- `rc x` counts one refcount operation against the cell `x` points to. Refcount
  values and heap frees are not modelled.
- A read through a pointer to released memory is a step (`readStale`) that yields an
  arbitrary value. The theorems show it never fires from a reachable state.

## Premises the rules assume

Each row is a premise that no theorem derives. "Static check" names the place in
`verifyPlan` (`src/lir/escape_arena.zig`) that checks a related property of the
LIR value-flow graph. No theorem connects those static checks to the run-time
premise, in Lean or elsewhere.

| Premise | Rule | Obligation | Static check in `verifyPlan` |
|---|---|---|---|
| `hEnvDead`, `hCellDead` over `isArenaFrom m` | `loopNext`, `exitLoop` | At every backedge and exit of a loop, no live local and no surviving live cell points to an arena cell at or above the loop's mark. This covers everything allocated since the mark, whatever its decision. | `verifierCheckLoopIterationBounded` for `loop_iter_arena` sites and `loop_iter` caller-arena calls; `proc_scoped_arena` sites and `proc_scope` calls inside a cycle are rejected (`PromotedAllocationLoopCarried`, `InvalidCallerArenaCall`). |
| `hEnvDead`, `hCellDead` over `isFrameOrArenaFrom f m` | `retOwn` | When an own-region activation exits, nothing live (the returned value and the caller's locals included) points into its stack slots or the arena at or above its mark. | Forward closure reaching `ret` or an external sink is rejected (`PromotedAllocationEscapes`); per-parameter summaries are re-derived (`SummaryNotSound`). |
| `hEnvDead`, `hCellDead` over `isFrameSlot f` | `retCaller` | When a caller-region activation exits, nothing live points into its stack slots. | Same escape check for `stack_promote` sites. |
| `hEnvDead`, `hCellDead` over `slotPred st` | `allocScalar`, `allocBox` | When a stack-promoted site runs again in the same activation, nothing live points to the slot's previous occupant. | `verifierCheckStackSlotReuse` for `stack_promote` sites inside a cycle. |
| `hClosure` | `allocBox` | A stack or arena cell never holds a pointer to a heap cell (S4). | Undirected storage-class component must contain no heap source, parameter or tainted local (`PromotedAllocationHeapTainted`). |
| `hHeap` | `rc` | No refcount operation is executed on a stack or arena cell (the strict form of S3). | Operands of `incref`, `decref`, `decref_if_initialized`, `free` and of ops rejected by `isArenaCompatibleLowLevel` are marked tainted, which rejects promotion of anything in their component. |
| `hTop` | `retOwn`, `retCaller`, `loopNext`, `exitLoop` | Scope exits and backedges match the innermost open scope (last in, first out). | None. This is a code-generation obligation. |
| `hFresh`, `hFrame`, `hPlace` | `enterProcOwn`, `enterProcCaller`, `enterLoop`, allocation | Activation ids are fresh, a loop belongs to the innermost activation, and a stack-promoted allocation happens inside an activation. | None. Code-generation obligations. |
| `ownRegion` flag of `enterProc` | `enterProcOwn`, `enterProcCaller` | Which callees are handed their caller's region is an input. | `isCallerArenaCallee` and the `CallerArenaCall` checks (`InvalidCallerArenaCall`); not connected to the model. |
| placement of `kill` | `kill` | The environment contains exactly the locals that are still live, so "no live local" above means what liveness analysis says. | None in the model. |

## Rules S1 to S5 of `tools/verify_arena/verify_storage_rules.py`

- **S1 (holder lifetime):** assumed, as the release premises above. Not derived.
- **S2 (innermost allocation):** built into the machine (allocation is always at the
  cursor of the one arena, scopes are last in, first out). Derived consequences:
  `marks_nested`, `arena_cells_disjoint_below_cursor`,
  `own_region_return_resets_to_mark`, `caller_region_return_keeps_arena`,
  `loop_backedge_resets_to_mark`.
- **S3 (no refcount traffic on promoted memory):** assumed as `hHeap`. The state
  form `promoted_cells_see_no_rc_traffic` is proved from it.
- **S4 (closure):** assumed as `hClosure`. The state form
  `promoted_cell_holds_no_heap_ptr` is proved from it.
- **S5 (death-edge release):** not modelled. Closure forbids every promoted cell,
  frame slots included, from pointing to a heap cell, so the case S5 governs cannot
  arise in this machine. A design that lets a frame object own a counted object is
  outside the model.

## Theorems

Safety, for states reachable from `initState` (so: given every premise above along
the run):

| Theorem | Statement |
|---|---|
| `step_preserves_invariant`, `run_preserves_invariant`, `reachable_invariant` | Every step, hence every run, preserves `StateInvariant`. |
| `read_returns_live_payload` | Every `read` step returns the payload of a live cell in active storage; `readStale` never fires. |
| `no_dangling_interior_ptr` | Every live cell's pointer payload targets a live cell in active storage. |
| `promoted_cell_holds_no_heap_ptr` | A live stack or arena cell never points to a heap cell. |
| `rc_step_targets_live_heap` | An `rc` step targets a live heap cell and changes only that cell's count (liveness derived, heap storage assumed). |
| `promoted_cells_see_no_rc_traffic` | No refcount operation has ever been executed on a stack or arena cell. |
| `stack_slot_unique_occupancy` | At most one live cell occupies a stack slot. |
| `arena_cells_disjoint_below_cursor` | At most one live cell occupies an arena position, and it is below the cursor. |
| `marks_nested` | Marks on the scope stack are ordered and at most the cursor. |
| `own_region_return_resets_to_mark` | An own-region `ret` pops the scope, moves the cursor down to the mark, kills the callee's slots and every arena cell at or above the mark, and leaves all other cells untouched. |
| `caller_region_return_keeps_arena` | A caller-region `ret` pops the scope and kills the callee's slots; the cursor and every arena cell are unchanged and every local still points to a valid cell. |
| `loop_backedge_resets_to_mark` | A backedge keeps the loop open, moves the cursor down to the loop's mark and kills exactly the arena cells at or above it. |

Agreement with the reference interpreter. `heapNext` is a function: every
allocation is a heap cell, nothing is freed, scope events do nothing, storage
decisions are ignored.

| Theorem | Statement |
|---|---|
| `step_simulates_heap` | From a state satisfying the invariant, a promoted step on action `a` equals, after erasure, the reference step on `a`. |
| `run_simulates_heap`, `promoted_observable_equiv` | For every promoted run from `initState`, the reference interpreter runs the same action list without getting stuck and ends with the same locals, the same payload at every address and the same refcount traffic. |

This is one direction only. A promoted run exists only while the premises hold; the
theorem does not say that a program the reference interpreter can run can also be
run promoted.

Regression theorems, kept so the agreement statement cannot silently become vacuous:

| Theorem | Statement |
|---|---|
| `heap_cells_persist`, `heap_run_cells_persist` | The reference interpreter never frees or rewrites an allocated cell. |
| `heap_read_exact`, `stale_read_not_simulated` | A reference read binds exactly the stored payload; binding anything else is not a reference step. |
| `witnessGood_reachable`, `unguarded_reset_breaks_agreement` | From a concrete reachable state, applying a loop reset without its premises breaks the invariant, enables a stale read, and that read is not a reference step. |

Three mutations were also tried by hand and each breaks the build: `hHeap := True`
in `rc`, `hEnvDead := True` in `loopNext`, `hClosure := True` in `allocBox`.

Other parts:

- **Escape lattice:** `EscapeState.join` and `leq` form a join-semilattice with
  least element `none`. Nothing is proved about the transfer functions or the
  fixpoint that use it.
- **`alignUp` arithmetic:** over unbounded `Nat`, on a div/mul `alignUp` that
  accepts any positive alignment. `fast_path_in_bounds` says a slice that passes
  the fit test lies inside `[cursor, endPos)` and starts aligned;
  `slow_path_max_pad_sufficient` and `slow_path_slab_capacity_sufficient` bound the
  padding when the slab alignment divides both the payload start and the requested
  alignment. `src/builtins/scoped_arena.zig` computes `(cursor +| mask) & ~mask`
  and `(payload_start + max_pad) & ~mask` on `usize`; nothing here relates those
  expressions to `alignUp` or covers overflow. That is the subject of the
  bitvector checks in `tools/verify_arena/verify_arena.py`, not of this package.

## Op table checks

- `lean_predicate_agrees_with_zig`: the Lean copy of `isArenaCompatibleLowLevel`
  gives the same verdict as the function compiled from `escape_arena.zig`, for all
  535 ops, on twelve `RcEffect` rows each (the table row, the default row, and one
  row per field with only that field set) and both target kinds. This is agreement
  on 12 840 inputs, not equality on every `RcEffect`.
- `run.sh check` regenerates `OpTable.lean` and `OpVerdict.lean` and fails if
  either differs from the checked-in file. A change to the Zig predicate changes
  `OpVerdict.lean`; a change to the Lean predicate breaks
  `lean_predicate_agrees_with_zig`.
- `arena_compat_general_branch_is_definitional`: for any op name outside the six
  the predicate special-cases, and for any row, compatibility implies the audited
  field facts by definition. So the `arena_compat_never_*` checks say something
  about the table only for those six rows (`box_box`, `box_alloc_zeroed`,
  `list_with_capacity`, `str_with_capacity`, `box_unbox_borrowed`,
  `list_get_unsafe`). `arena_compat_rejects_critical_unsafe_ops` and the two
  pinning checks depend on the table rows of the ops they name.
- The compiler passes the per-statement `RcEffect` row (`store.stmtRow(s.rc_effect)`)
  to the predicate, and the IR lets a statement carry a row other than its op's
  table row (some passes build rows directly instead of calling `op.rcEffect()`).
  The audits here read table rows only.
- Whether an op's `RcEffect` row describes what the op really does is checked by
  `src/eval/rc_conformance.zig`, not here. Which arguments a result may alias is not
  covered by `RcEffect` at all.

## Not modelled

The escape analysis and `verifyPlan`; program syntax, control flow and joins;
pointer stores into existing cells; heap frees and refcount values; S5; object
sizes, alignment and the slab chain (an arena cell is one position); erased,
hosted and external calls; the per-activation scoping of local names.

## Usage

```bash
# After editing src/base/LowLevel.zig or isArenaCompatibleLowLevel:
./models/arena/run.sh optable

# Generated-file sync, source scan, lake build, axiom audit, summary:
./models/arena/run.sh check
```
