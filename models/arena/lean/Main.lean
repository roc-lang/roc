import RocArena

open RocArena

/-- Prints table counts. Reaching this binary means `lake build` succeeded, so every
    theorem in the package was accepted by the Lean kernel; the lines below only name
    what those theorems cover. -/
def main : IO Unit := do
  let total := opTable.length
  let compatScalar := (opTable.filter (fun (n, i) => isArenaCompatibleLowLevel n i false)).length
  let compatPtr := (opTable.filter (fun (n, i) => isArenaCompatibleLowLevel n i true)).length
  IO.println s!"RocArena Lean 4 model: build succeeded, all theorems kernel-checked"
  IO.println s!"  LowLevel ops in extracted table:          {total}"
  IO.println s!"  arena-compatible, non-pointer target:     {compatScalar}"
  IO.println s!"  arena-compatible, pointer target:         {compatPtr}"
  IO.println s!"  Zig predicate verdict rows compared:      {zigCompatVerdicts.length}"
  IO.println s!"Covered:"
  IO.println s!"  escape lattice laws"
  IO.println s!"  alignUp arithmetic over Nat (not machine integers)"
  IO.println s!"  single-arena mark/reset machine: invariant preserved GIVEN the Step premises"
  IO.println s!"  agreement with the all-heap reference interpreter on the same actions"
  IO.println s!"  Lean copy of isArenaCompatibleLowLevel agrees with the Zig function on every op"
  IO.println s!"Not covered: the escape analysis and verifyPlan in src/lir/escape_arena.zig."
  IO.println s!"See models/arena/README.md for the list of assumed obligations."
