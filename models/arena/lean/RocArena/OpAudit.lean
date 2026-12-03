/-
  RocArena.OpAudit:
  Exhaustive Lean 4 kernel-checked audit over EVERY `LowLevel` op auto-extracted
  from `src/base/LowLevel.zig` into `RocArena.OpTable`.

  All theorems below are checked directly by the Lean 4 kernel (`by decide`) with
  zero `sorry` and zero `native_decide` trust axioms.
-/

import RocArena.Syntax
import RocArena.OpTable

-- `opTable` has >530 ops, exceeding Lean's default `maxRecDepth` (512) during
-- kernel reduction of `List.all`. Raising `maxRecDepth` keeps every proof pure
-- kernel `decide` with zero `native_decide` trust axioms.
set_option maxRecDepth 4096

namespace RocArena

/-- Sanity check: the extracted `LowLevel` table covers the full compiler op set. -/
theorem optable_populated : opTable.length ≥ 500 := by
  decide

/-- No arena-compatible op ever observes a refcount header (`observesRefcount = false`). -/
theorem arena_compat_never_observes_refcount :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || !info.observesRefcount) &&
      (!isArenaCompatibleLowLevel name info true  || !info.observesRefcount)) = true := by
  decide

/-- No arena-compatible op ever mutates memory in place (`mutatesMemory = false`). -/
theorem arena_compat_never_mutates_memory :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || !info.mutatesMemory) &&
      (!isArenaCompatibleLowLevel name info true  || !info.mutatesMemory)) = true := by
  decide

/-- No arena-compatible op ever performs a runtime uniqueness check (`uniqCheck == 0`). -/
theorem arena_compat_never_checks_uniqueness :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || info.uniqCheck == 0) &&
      (!isArenaCompatibleLowLevel name info true  || info.uniqCheck == 0)) = true := by
  decide

/-- No arena-compatible op ever consumes an argument (`consume == 0`). -/
theorem arena_compat_never_consumes_args :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || info.consume == 0) &&
      (!isArenaCompatibleLowLevel name info true  || info.consume == 0)) = true := by
  decide

/-- No arena-compatible op ever shares/aliases an argument (`sharesArgs == 0`). -/
theorem arena_compat_never_shares_args :
    opTable.all (fun (name, info) =>
      (!isArenaCompatibleLowLevel name info false || info.sharesArgs == 0) &&
      (!isArenaCompatibleLowLevel name info true  || info.sharesArgs == 0)) = true := by
  decide

/-- An arena-compatible op with `retainResult = true` is allowed ONLY when the
    projected target carries no pointers (`targetIsPtr = false`, so the retain is a
    zero-RC no-op on scalars). -/
theorem arena_compat_retain_result_requires_non_ptr :
    opTable.all (fun (name, info) =>
      !isArenaCompatibleLowLevel name info true || !info.retainResult) = true := by
  decide

/-- An arena-compatible op with `mayAllocate = true` is strictly one of the four
    redirectable fresh-allocation ops (`box_box`, `box_alloc_zeroed`,
    `list_with_capacity`, `str_with_capacity`). -/
theorem arena_compat_may_allocate_only_fresh_alloc :
    opTable.all (fun (name, info) =>
      ((!isArenaCompatibleLowLevel name info false || !info.mayAllocate) || isFreshAllocOp name) &&
      ((!isArenaCompatibleLowLevel name info true  || !info.mayAllocate) || isFreshAllocOp name)) = true := by
  decide

/-- An arena-compatible op with `retain > 0` is strictly a fresh-allocation op
    (specifically `box_box`, whose retain of its payload is elided under S4 closure). -/
theorem arena_compat_retain_args_only_fresh_alloc :
    opTable.all (fun (name, info) =>
      ((!isArenaCompatibleLowLevel name info false || info.retain == 0) || isFreshAllocOp name) &&
      ((!isArenaCompatibleLowLevel name info true  || info.retain == 0) || isFreshAllocOp name)) = true := by
  decide

/-- An arena-compatible op with `mayRetainOrRelease = true` is either a fresh-allocation
    op (redirected under S4) or a borrowed projection into a non-pointer target. -/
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

/-- Pin critical unsafe ops: raw pointer ops, `crash`, consuming unbox, in-place
    mutators, uniqueness queries, and reallocating list/str builtins MUST all exist
    in `opTable` and be unconditionally rejected by `isArenaCompatibleLowLevel`. -/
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
