/-
  RocArena.OpAudit:
  Kernel `decide` checks over the `LowLevel` table extracted from
  `src/base/LowLevel.zig` (`RocArena.OpTable`) and over the verdicts of the
  compiler's own `isArenaCompatibleLowLevel` (`RocArena.OpVerdict`).

  Read these with `arena_compat_general_branch_is_definitional` in mind: for every
  op name outside the six special-cased names, the field facts below follow from
  the definition of the Lean predicate for ANY row, so the table adds nothing
  there. The checks carry table content only for the six special-cased rows and
  for the named ops pinned at the end.
-/

import RocArena.Syntax
import RocArena.OpTable
import RocArena.OpVerdict

-- The tables have more than 530 rows, which exceeds Lean's default `maxRecDepth`
-- (512) during kernel reduction of `List.all`.
set_option maxRecDepth 8192

namespace RocArena

/-! ## Agreement of the Lean predicate with the Zig predicate -/

/-- The `OpInfo` rows on which both predicates are compared for one op: its table
    row, the all-default row, and one row per `RcEffect` field with only that field
    set. Same rows, same order, as `probeRows` in `tools/compat_verdicts.zig`.
    `observesRefcount` and `mutatesMemory` are properties of the op, not of the
    `RcEffect` row, so every probe row keeps the table's values for them. -/
def probeRows (info : OpInfo) : List OpInfo :=
  let z : OpInfo :=
    { mayAllocate := false, mayRetainOrRelease := false, uniqCheck := 0, consume := 0,
      aliasConsumed := 0, retain := 0, retainResult := false, borrowsArgs := 0,
      sharesArgs := 0, resultUnique := false,
      observesRefcount := info.observesRefcount, mutatesMemory := info.mutatesMemory }
  [ info, z,
    { z with mayAllocate := true },
    { z with mayRetainOrRelease := true },
    { z with uniqCheck := 1 },
    { z with consume := 1 },
    { z with aliasConsumed := 1 },
    { z with retain := 1 },
    { z with retainResult := true },
    { z with borrowsArgs := 1 },
    { z with sharesArgs := 1 },
    { z with resultUnique := true } ]

/-- Verdicts of the Lean predicate in the layout of `zigCompatVerdicts`. -/
def leanCompatVerdicts (name : String) (info : OpInfo) : List Bool :=
  (probeRows info).flatMap (fun row =>
    [isArenaCompatibleLowLevel name row false, isArenaCompatibleLowLevel name row true])

/-- The Lean copy of `isArenaCompatibleLowLevel` returns the same verdict as the
    function compiled from the source text in `src/lir/escape_arena.zig`, for every
    op, on all twelve probe rows and both target kinds. This is agreement on those
    12 840 inputs, not a proof that the two functions are equal on every `RcEffect`. -/
theorem lean_predicate_agrees_with_zig :
    opTable.length = zigCompatVerdicts.length ∧
    (opTable.zip zigCompatVerdicts).all (fun (row, verdict) =>
      row.1 == verdict.1 && verdict.2 == leanCompatVerdicts row.1 row.2) = true := by
  decide

/-! ## What the general branch gives by definition -/

/-- For any op name outside the six special-cased names and ANY row, compatibility
    implies every field fact audited below. No table is involved. -/
theorem arena_compat_general_branch_is_definitional (op : String) (info : OpInfo)
    (targetIsPtr : Bool)
    (hFresh : isFreshAllocOp op = false) (hProj : isBorrowedProjectionOp op = false)
    (h : isArenaCompatibleLowLevel op info targetIsPtr = true) :
    info.observesRefcount = false ∧ info.mutatesMemory = false ∧ info.uniqCheck = 0 ∧
    info.consume = 0 ∧ info.sharesArgs = 0 ∧ info.retain = 0 ∧ info.mayAllocate = false ∧
    info.retainResult = false ∧ info.mayRetainOrRelease = false := by
  unfold isArenaCompatibleLowLevel at h
  simp [hFresh, hProj] at h
  obtain ⟨_, ⟨ho, hm⟩, ⟨⟨⟨⟨⟨ha, hr⟩, hu⟩, hc⟩, hre⟩, hs⟩, hrr⟩ := h
  exact ⟨ho, hm, hu, hc, hs, hre, ha, hrr, hr⟩

/-! ## Table checks

Given the theorem above, each `arena_compat_never_*` check below says something
about the table only for the four fresh-allocation rows and the two borrowed
projection rows. -/

/-- Sanity check: the extracted table is not empty or truncated to a handful of rows. -/
theorem optable_populated : opTable.length ≥ 500 := by
  decide

/-- No compatible op observes a refcount. Table content: the six special-cased rows have
    `observesRefcount = false`. -/
theorem arena_compat_never_observes_refcount :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || !info.observesRefcount) &&
      (!isArenaCompatibleLowLevel name info true  || !info.observesRefcount)) = true := by
  decide

/-- No compatible op mutates memory in place. Table content: the six special-cased rows
    have `mutatesMemory = false`. -/
theorem arena_compat_never_mutates_memory :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || !info.mutatesMemory) &&
      (!isArenaCompatibleLowLevel name info true  || !info.mutatesMemory)) = true := by
  decide

/-- No compatible op performs a runtime uniqueness check. Table content: the six
    special-cased rows have `uniqCheck = 0`. -/
theorem arena_compat_never_checks_uniqueness :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || info.uniqCheck == 0) &&
      (!isArenaCompatibleLowLevel name info true  || info.uniqCheck == 0)) = true := by
  decide

/-- No compatible op consumes an argument. Table content: the six special-cased rows have
    `consume = 0`. -/
theorem arena_compat_never_consumes_args :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || info.consume == 0) &&
      (!isArenaCompatibleLowLevel name info true  || info.consume == 0)) = true := by
  decide

/-- No compatible op's result shares an argument's allocation. Table content: the six
    special-cased rows have `sharesArgs = 0`. -/
theorem arena_compat_never_shares_args :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || info.sharesArgs == 0) &&
      (!isArenaCompatibleLowLevel name info true  || info.sharesArgs == 0)) = true := by
  decide

/-- For a pointer target no compatible op has `retainResult = true`. Table content: the
    four fresh-allocation rows have `retainResult = false` (the borrowed projections are
    rejected for pointer targets by the predicate itself). -/
theorem arena_compat_retain_result_requires_non_ptr :
    opTable.all (fun (name, info) =>
      !isArenaCompatibleLowLevel name info true || !info.retainResult) = true := by
  decide

/-- A compatible op with `mayAllocate = true` is one of the four fresh-allocation ops.
    Table content: the two borrowed projection rows have `mayAllocate = false`. -/
theorem arena_compat_may_allocate_only_fresh_alloc :
    opTable.all (fun (name, info) =>
      ((!isArenaCompatibleLowLevel name info false || !info.mayAllocate) || isFreshAllocOp name) &&
      ((!isArenaCompatibleLowLevel name info true  || !info.mayAllocate) || isFreshAllocOp name)) = true := by
  decide

/-- A compatible op with `retain ≠ 0` is one of the four fresh-allocation ops. Table
    content: the two borrowed projection rows have `retain = 0`. This does not say that
    a fresh-allocation op's retain of its payload is harmless; that is the closure
    obligation (`hClosure` in `RocArena.Syntax`). -/
theorem arena_compat_retain_args_only_fresh_alloc :
    opTable.all (fun (name, info) =>
      ((!isArenaCompatibleLowLevel name info false || info.retain == 0) || isFreshAllocOp name) &&
      ((!isArenaCompatibleLowLevel name info true  || info.retain == 0) || isFreshAllocOp name)) = true := by
  decide

/-- A compatible op with `mayRetainOrRelease = true` is special-cased by name. This one
    has no table content: it exempts exactly the names the predicate special-cases. -/
theorem arena_compat_may_rc_strictly_bounded :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || !info.mayRetainOrRelease ||
        isFreshAllocOp name || isBorrowedProjectionOp name) &&
      (!isArenaCompatibleLowLevel name info true || !info.mayRetainOrRelease ||
        isFreshAllocOp name)) = true := by
  decide

/-- Helper: lookup an op by name in `opTable` and verify `isArenaCompatibleLowLevel`
    returns `false` for both `targetIsPtr = false` and `targetIsPtr = true`. -/
def opRejectedForBothTargetKinds (target : String) : Bool :=
  match opTable.find? (fun p => p.1 == target) with
  | some (name, info) =>
      !isArenaCompatibleLowLevel name info false &&
      !isArenaCompatibleLowLevel name info true
  | none => false

/-- Named ops that must exist in the table and be rejected for both target kinds: raw
    pointer ops, `crash`, consuming unbox, in-place mutators, uniqueness queries and
    reallocating list/str builtins. This depends on the table rows of the thirteen names
    that are not rejected by name. -/
theorem arena_compat_rejects_critical_unsafe_ops :
    [ "ptr_alloca",
      "ptr_store",
      "ptr_load",
      "ptr_cast",
      "crash",
      "box_unbox",
      "box_prepare_update",
      "list_set",
      "list_set_in_place_unsafe",
      "list_append_unsafe",
      "list_replace_unsafe",
      "str_concat",
      "str_append",
      "str_join_with",
      "list_owned_unique",
      "list_map_can_reuse",
      "list_map_prepare_reuse",
      "list_map_extract_unsafe"
    ].all opRejectedForBothTargetKinds = true := by
  decide

/-- Pin borrowed projections: `box_unbox_borrowed` and `list_get_unsafe` MUST exist
    in `opTable`, be accepted for non-pointer targets (`false`), and be rejected for
    pointer-carrying targets (`true`). -/
def borrowedProjectionChecked (target : String) : Bool :=
  match opTable.find? (fun p => p.1 == target) with
  | some (name, info) =>
      isArenaCompatibleLowLevel name info false &&
      !isArenaCompatibleLowLevel name info true
  | none => false

theorem arena_compat_borrowed_projections_exact :
    ["box_unbox_borrowed", "list_get_unsafe"].all borrowedProjectionChecked = true := by
  decide

/-- Pin fresh allocation ops: all four redirectable alloc ops MUST exist in `opTable`
    and be accepted by `isArenaCompatibleLowLevel`. -/
def freshAllocChecked (target : String) : Bool :=
  match opTable.find? (fun p => p.1 == target) with
  | some (name, info) =>
      isArenaCompatibleLowLevel name info false &&
      isArenaCompatibleLowLevel name info true
  | none => false

theorem arena_compat_fresh_allocs_present :
    ["box_box", "box_alloc_zeroed", "list_with_capacity", "str_with_capacity"].all
      freshAllocChecked = true := by
  decide

end RocArena
