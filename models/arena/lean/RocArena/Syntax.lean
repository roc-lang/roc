/-
  RocArena.Syntax:
  Definitions: the escape semilattice, the LowLevel arena-compatibility predicate,
  `alignUp` on `Nat`, a small-step machine for stack/arena promotion over ONE
  last-in-first-out bump arena with mark/reset, and an all-heap reference
  interpreter. The escape analysis itself (`src/lir/escape_arena.zig`) is not
  modelled here.
-/

namespace RocArena

/-- RC and memory-effect metadata of one `LowLevel` op, as emitted by
    `models/arena/tools/optable.zig` from `src/base/LowLevel.zig`. -/
structure OpInfo where
  mayAllocate : Bool
  mayRetainOrRelease : Bool
  uniqCheck : Nat
  consume : Nat
  aliasConsumed : Nat
  retain : Nat
  retainResult : Bool
  borrowsArgs : Nat
  sharesArgs : Nat
  resultUnique : Bool
  observesRefcount : Bool
  mutatesMemory : Bool
  deriving Repr, Inhabited, BEq, DecidableEq

/-- Hand transcription of `EscapeState` in `src/lir/escape_arena.zig`: two bits recording
    whether a value may return (`mayReturn`) or escape externally (`escapesExtern`).
    Only the lattice laws are proved about it; the analysis that computes it is not
    modelled. -/
structure EscapeState where
  mayReturn : Bool := false
  escapesExtern : Bool := false
  deriving Repr, Inhabited, BEq, DecidableEq

namespace EscapeState

def none : EscapeState := { mayReturn := false, escapesExtern := false }
def returnsOnly : EscapeState := { mayReturn := true, escapesExtern := false }
def external : EscapeState := { mayReturn := false, escapesExtern := true }
def top : EscapeState := { mayReturn := true, escapesExtern := true }

def join (a b : EscapeState) : EscapeState :=
  { mayReturn := a.mayReturn || b.mayReturn
    escapesExtern := a.escapesExtern || b.escapesExtern }

def leq (a b : EscapeState) : Bool :=
  (!a.mayReturn || b.mayReturn) && (!a.escapesExtern || b.escapesExtern)

end EscapeState

/-- Hand transcription of `StorageDecision` in `src/lir/escape_arena.zig` (a loop is
    named by a `Nat`). It labels allocation actions; `placement` says where each
    decision puts a cell. How a decision is chosen is not modelled. -/
inductive StorageDecision where
  | stackPromote
  | procScopedArena
  | loopIterArena (loopId : Nat)
  | calleeReturnArenaCandidate
  | heap
  deriving Repr, Inhabited, BEq, DecidableEq

/-- The four allocation ops that `isArenaCompatibleLowLevel` accepts by name. -/
def isFreshAllocOp (op : String) : Bool :=
  op == "box_box" ||
  op == "box_alloc_zeroed" ||
  op == "list_with_capacity" ||
  op == "str_with_capacity"

/-- The two borrowing projections that `isArenaCompatibleLowLevel` accepts by name when
    the target layout carries no pointers. -/
def isBorrowedProjectionOp (op : String) : Bool :=
  op == "box_unbox_borrowed" ||
  op == "list_get_unsafe"

/-- The five ops that `isArenaCompatibleLowLevel` rejects by name. -/
def isRawPtrOrCrashOp (op : String) : Bool :=
  op == "ptr_alloca" ||
  op == "ptr_store" ||
  op == "ptr_load" ||
  op == "ptr_cast" ||
  op == "crash"

/-- Hand transcription of `isArenaCompatibleLowLevel` in `src/lir/escape_arena.zig`.
    `lean_predicate_agrees_with_zig` in `RocArena.OpAudit` checks it against the function
    compiled from that file's source text, on every op. -/
def isArenaCompatibleLowLevel (op : String) (rc : OpInfo) (targetIsPtr : Bool) : Bool :=
  if isFreshAllocOp op then
    true
  else if isBorrowedProjectionOp op then
    !targetIsPtr
  else if isRawPtrOrCrashOp op then
    false
  else if rc.observesRefcount || rc.mutatesMemory then
    false
  else
    !rc.mayAllocate &&
    !rc.mayRetainOrRelease &&
    rc.uniqCheck == 0 &&
    rc.consume == 0 &&
    rc.retain == 0 &&
    rc.sharesArgs == 0 &&
    !rc.retainResult

/-- Round `addr` up to the next multiple of `align`, on unbounded `Nat`, by division
    and multiplication, for any positive `align`. `src/builtins/scoped_arena.zig`
    computes `(cursor +| mask) & ~mask` on `usize` for power-of-two alignments; nothing
    here relates the two expressions or covers overflow. -/
def alignUp (addr align : Nat) : Nat :=
  if align == 0 then addr
  else ((addr + align - 1) / align) * align

/-! ## Machine model: one LIFO bump arena with mark/reset, frame slots, and the heap

The promoted machine below has NO program syntax and NO analysis. A run is a list of
`Action`s (the program's observable operations plus scope events). Every premise of a
`Step` rule that is not derived from `StateInvariant` is an obligation on whoever emits
the actions (the escape analysis and code generator); `models/arena/README.md` lists
each one. -/

/-- Runtime backing storage of an allocated cell.
    There is ONE bump arena: an arena cell is identified by its bump position. -/
inductive CellStorage where
  | heap
  | stack (frameId siteId : Nat)
  | arena (pos : Nat)
  deriving Repr, Inhabited, BEq, DecidableEq

/-- Runtime values: scalar words or cell addresses. -/
inductive Val where
  | scalar (n : Nat)
  | ptr (addr : Nat)
  deriving Repr, Inhabited, BEq, DecidableEq

/-- A single allocated cell in the store. Cells are immutable after allocation;
    release only clears `live`. -/
structure Cell where
  storage : CellStorage
  live : Bool
  val : Val
  deriving Repr, Inhabited, BEq, DecidableEq

/-- One entry of the scope stack (innermost first). -/
inductive Scope where
  /-- Procedure activation `f` that took arena mark `mark` at entry and resets to it at exit. -/
  | procOwn (f mark : Nat)
  /-- Procedure activation `f` that was handed its caller's region: no mark, no reset at exit. -/
  | procCaller (f : Nat)
  /-- Loop `l` of activation `f`; `mark` is the arena cursor at loop entry. -/
  | loop (f l mark : Nat)
  deriving Repr, DecidableEq

/-- The activation a scope entry opens, if it is a procedure entry. -/
def Scope.frame? : Scope → Option Nat
  | .procOwn f _ => some f
  | .procCaller f => some f
  | .loop _ _ _ => none

/-- Whether activation `f` is on the scope stack. -/
def frameLive (scopes : List Scope) (f : Nat) : Bool :=
  scopes.any (fun sc => sc.frame? == some f)

/-- The innermost procedure activation. -/
def currentFrame : List Scope → Option Nat
  | [] => none
  | .procOwn f _ :: _ => some f
  | .procCaller f :: _ => some f
  | .loop _ _ _ :: rest => currentFrame rest

/-- Marks on the scope stack are nested: each is at most the cursor in force when the
    next-inner mark (or the current cursor) was taken. -/
def MarksOK : List Scope → Nat → Prop
  | [], _ => True
  | .procOwn _ m :: rest, top => m ≤ top ∧ MarksOK rest m
  | .loop _ _ m :: rest, top => m ≤ top ∧ MarksOK rest m
  | .procCaller _ :: rest, top => MarksOK rest top

/-- Machine state of promoted execution. -/
structure RegionState where
  /-- Next fresh cell address. -/
  nextAddr : Nat
  store : Nat → Option Cell
  /-- Live locals. Local names are global to the run (each activation uses fresh names);
      a local going out of scope is the explicit `kill` action. -/
  env : Nat → Option Val
  /-- Number of refcount operations executed on each address. -/
  rcOps : Nat → Nat
  /-- Bump cursor of the single arena. -/
  arenaTop : Nat
  /-- Scope stack, innermost first. -/
  scopes : List Scope

/-- Initial empty machine state. -/
def initState : RegionState :=
  { nextAddr := 0
    store := fun _ => none
    env := fun _ => none
    rcOps := fun _ => 0
    arenaTop := 0
    scopes := [] }

/-- Whether storage `st` is backed by active memory under scope stack `scopes` and
    arena cursor `top`. -/
def RegionLiveAt (scopes : List Scope) (top : Nat) : CellStorage → Prop
  | .heap => True
  | .stack f _ => frameLive scopes f = true
  | .arena pos => pos < top

/-- Whether storage `st` is backed by active memory in state `s`. -/
abbrev RegionLive (s : RegionState) (st : CellStorage) : Prop :=
  RegionLiveAt s.scopes s.arenaTop st

/-- A cell address `a` is valid iff it exists in `s.store`, is marked live,
    and its backing storage is active. -/
def CellValid (s : RegionState) (a : Nat) : Prop :=
  ∃ c, s.store a = some c ∧ c.live = true ∧ RegionLive s c.storage

/-- Safety invariant of promoted execution. -/
structure StateInvariant (s : RegionState) : Prop where
  /-- All allocated addresses are strictly below `nextAddr`. -/
  freshBounds : ∀ a c, s.store a = some c → a < s.nextAddr
  /-- Every local holding a pointer targets a live cell in active storage. -/
  liveEnv : ∀ x a, s.env x = some (.ptr a) → CellValid s a
  /-- Every live cell's interior pointer targets a live cell in active storage. -/
  liveChildren : ∀ a c child,
    s.store a = some c → c.live = true → c.val = .ptr child → CellValid s child
  /-- No live non-heap cell points to a `.heap` cell. -/
  arenaClosure : ∀ a c child,
    s.store a = some c → c.live = true → c.storage ≠ .heap → c.val = .ptr child →
    ∃ cc, s.store child = some cc ∧ cc.storage ≠ .heap
  /-- At most one live cell occupies any stack slot or any arena position. -/
  slotUnique : ∀ a1 a2 c1 c2,
    s.store a1 = some c1 → s.store a2 = some c2 →
    c1.live = true → c2.live = true →
    c1.storage = c2.storage → c1.storage ≠ .heap →
    a1 = a2
  /-- Every live cell sits in active storage (a live arena cell is below the cursor,
      a live stack cell belongs to an activation on the scope stack). -/
  liveRegion : ∀ a c, s.store a = some c → c.live = true → RegionLive s c.storage
  /-- Refcount operations have only ever been executed on heap cells. -/
  rcOnlyHeap : ∀ a, s.rcOps a ≠ 0 → ∃ c, s.store a = some c ∧ c.storage = .heap
  /-- Arena marks on the scope stack are nested below the cursor. -/
  marksOK : MarksOK s.scopes s.arenaTop

/-- Store helper: update a single address. -/
def storeSet (st : Nat → Option Cell) (a : Nat) (c : Cell) : Nat → Option Cell :=
  fun k => if k == a then some c else st k

/-- Store helper: mark every cell matching predicate `p` dead (`live := false`). -/
def storeKillWhere (st : Nat → Option Cell) (p : CellStorage → Bool) : Nat → Option Cell :=
  fun k =>
    match st k with
    | none => none
    | some c => if p c.storage then some { c with live := false } else some c

/-- Environment helper: bind or unbind one local. -/
def envSet (e : Nat → Option Val) (x : Nat) (v : Option Val) : Nat → Option Val :=
  fun k => if k == x then v else e k

/-- Storage predicate: the stack slot `(f, site)`. -/
def isStackSlot (f site : Nat) : CellStorage → Bool
  | .stack f' site' => f' == f && site' == site
  | _ => false

/-- Storage predicate: any stack slot of activation `f`. -/
def isFrameSlot (f : Nat) : CellStorage → Bool
  | .stack f' _ => f' == f
  | _ => false

/-- Storage predicate: every arena position at or above mark `m`. -/
def isArenaFrom (m : Nat) : CellStorage → Bool
  | .arena pos => decide (m ≤ pos)
  | _ => false

/-- Storage predicate: activation `f`'s stack slots and the arena at or above mark `m`. -/
def isFrameOrArenaFrom (f m : Nat) (st : CellStorage) : Bool :=
  isFrameSlot f st || isArenaFrom m st

/-- Storage released as a side effect of allocating into `st`: the previous occupant
    of a stack slot. Arena and heap allocation release nothing. -/
def slotPred : CellStorage → CellStorage → Bool
  | .stack f site => isStackSlot f site
  | _ => fun _ => false

/-- Release obligation (locals): no local still points into storage matching `p`. -/
def NoLocalInto (s : RegionState) (p : CellStorage → Bool) : Prop :=
  ∀ x a c, s.env x = some (.ptr a) → s.store a = some c → p c.storage = false

/-- Release obligation (cells): no surviving live cell points into storage matching `p`. -/
def NoSurvivorInto (s : RegionState) (p : CellStorage → Bool) : Prop :=
  ∀ pa cp a c, s.store pa = some cp → cp.live = true → p cp.storage = false →
    cp.val = .ptr a → s.store a = some c → p c.storage = false

/-- Release every cell whose storage matches `p`, and install a new scope stack and cursor. -/
def teardown (s : RegionState) (p : CellStorage → Bool) (scopes' : List Scope) (top' : Nat) :
    RegionState :=
  { s with store := storeKillWhere s.store p, scopes := scopes', arenaTop := top' }

/-- Arena cursor after allocating into `st`: only arena allocation bumps it. -/
def bumpTop (st : CellStorage) (top : Nat) : Nat :=
  match st with
  | .arena _ => top + 1
  | _ => top

/-- Allocate a fresh cell in storage `st` holding `v` and bind `dst` to it. -/
def pureAlloc (s : RegionState) (dst : Nat) (st : CellStorage) (v : Val) : RegionState :=
  { s with
    nextAddr := s.nextAddr + 1
    store := storeSet s.store s.nextAddr { storage := st, live := true, val := v }
    env := envSet s.env dst (some (.ptr s.nextAddr))
    arenaTop := bumpTop st s.arenaTop }

/-- Allocation step: release the previous occupant of a reused stack slot, then allocate. -/
def allocInto (s : RegionState) (dst : Nat) (st : CellStorage) (v : Val) : RegionState :=
  pureAlloc (teardown s (slotPred st) s.scopes s.arenaTop) dst st v

/-- Where a storage decision places an allocation.
    `stackPromote` uses slot `site` of the innermost activation. All three arena
    decisions bump the SAME arena at its cursor: the decision only records which
    reset is expected to release the cell, it cannot choose a region. -/
def placement (scopes : List Scope) (top : Nat) : StorageDecision → Nat → Option CellStorage
  | .heap, _ => some .heap
  | .stackPromote, site => (currentFrame scopes).map (fun f => .stack f site)
  | .procScopedArena, _ => some (.arena top)
  | .loopIterArena _, _ => some (.arena top)
  | .calleeReturnArenaCandidate, _ => some (.arena top)

/-- Program actions. Both the promoted machine (`Step`) and the all-heap reference
    interpreter (`heapNext`) execute the same actions. -/
inductive Action where
  /-- `dst := alloc(scalar n)` at an allocation site with storage decision `d`. -/
  | allocScalar (dst n : Nat) (d : StorageDecision) (site : Nat)
  /-- `dst := alloc(box holding the pointer in local src)`. -/
  | allocBox (dst src : Nat) (d : StorageDecision) (site : Nat)
  /-- `dst := n`. -/
  | const (dst n : Nat)
  /-- `dst := src`. -/
  | copy (dst src : Nat)
  /-- Local `x` goes out of scope (its last use has passed). -/
  | kill (x : Nat)
  /-- `dst := *src`. -/
  | read (dst src : Nat)
  /-- A refcount operation on the cell local `x` points to. -/
  | rc (x : Nat)
  /-- Enter activation `f`; `ownRegion = false` means it was handed its caller's region. -/
  | enterProc (f : Nat) (ownRegion : Bool)
  /-- Leave activation `f` (also the release half of a frame-replacing tail call). -/
  | ret (f : Nat)
  | enterLoop (f l : Nat)
  /-- Loop backedge: start the next iteration of loop `l`. -/
  | loopNext (f l : Nat)
  | exitLoop (f l : Nat)

/-- Small-step semantics of promoted execution.

    Premises named `hEnvDead`, `hCellDead`, `hClosure` and `hHeap` are obligations on
    the emitter of the actions; nothing in this model derives them. `readStale` models
    a use-after-free read (it yields an arbitrary value); the theorems show it never
    fires from a reachable state. -/
inductive Step : RegionState → Action → RegionState → Prop where
  | allocScalar (s : RegionState) (dst n site : Nat) (d : StorageDecision) (st : CellStorage)
      (hPlace : placement s.scopes s.arenaTop d site = some st)
      (hEnvDead : NoLocalInto s (slotPred st))
      (hCellDead : NoSurvivorInto s (slotPred st)) :
      Step s (.allocScalar dst n d site) (allocInto s dst st (.scalar n))

  | allocBox (s : RegionState) (dst src child site : Nat) (d : StorageDecision)
      (st : CellStorage)
      (hPlace : placement s.scopes s.arenaTop d site = some st)
      (hSrc : s.env src = some (.ptr child))
      (hClosure : st ≠ .heap → ∀ cc, s.store child = some cc → cc.storage ≠ .heap)
      (hEnvDead : NoLocalInto s (slotPred st))
      (hCellDead : NoSurvivorInto s (slotPred st)) :
      Step s (.allocBox dst src d site) (allocInto s dst st (.ptr child))

  | const (s : RegionState) (dst n : Nat) :
      Step s (.const dst n) { s with env := envSet s.env dst (some (.scalar n)) }

  | copy (s : RegionState) (dst src : Nat) :
      Step s (.copy dst src) { s with env := envSet s.env dst (s.env src) }

  | kill (s : RegionState) (x : Nat) :
      Step s (.kill x) { s with env := envSet s.env x none }

  /-- Read through a pointer to a live cell in active storage: yields its payload. -/
  | read (s : RegionState) (dst src a : Nat) (c : Cell)
      (hEnv : s.env src = some (.ptr a))
      (hCell : s.store a = some c)
      (hLive : c.live = true)
      (hRegion : RegionLive s c.storage) :
      Step s (.read dst src) { s with env := envSet s.env dst (some c.val) }

  /-- Read through a pointer to released or absent memory: yields an arbitrary value. -/
  | readStale (s : RegionState) (dst src a : Nat) (garbage : Val)
      (hEnv : s.env src = some (.ptr a))
      (hStale : ¬ CellValid s a) :
      Step s (.read dst src) { s with env := envSet s.env dst (some garbage) }

  /-- Refcount operation. `hHeap` is the S3 obligation: the emitter never issues a
      refcount operation on a promoted cell. -/
  | rc (s : RegionState) (x a : Nat) (c : Cell)
      (hEnv : s.env x = some (.ptr a))
      (hCell : s.store a = some c)
      (hHeap : c.storage = .heap) :
      Step s (.rc x) { s with rcOps := fun k => if k == a then s.rcOps a + 1 else s.rcOps k }

  /-- Enter an activation that takes its own arena mark. -/
  | enterProcOwn (s : RegionState) (f : Nat)
      (hFresh : frameLive s.scopes f = false) :
      Step s (.enterProc f true) { s with scopes := .procOwn f s.arenaTop :: s.scopes }

  /-- Enter an activation that allocates into its caller's region: no mark is taken. -/
  | enterProcCaller (s : RegionState) (f : Nat)
      (hFresh : frameLive s.scopes f = false) :
      Step s (.enterProc f false) { s with scopes := .procCaller f :: s.scopes }

  /-- Leave an own-region activation: its stack slots die and the arena resets to its mark. -/
  | retOwn (s : RegionState) (f m : Nat) (rest : List Scope)
      (hTop : s.scopes = .procOwn f m :: rest)
      (hEnvDead : NoLocalInto s (isFrameOrArenaFrom f m))
      (hCellDead : NoSurvivorInto s (isFrameOrArenaFrom f m)) :
      Step s (.ret f) (teardown s (isFrameOrArenaFrom f m) rest m)

  /-- Leave a caller-region activation: its stack slots die, the arena is NOT reset. -/
  | retCaller (s : RegionState) (f : Nat) (rest : List Scope)
      (hTop : s.scopes = .procCaller f :: rest)
      (hEnvDead : NoLocalInto s (isFrameSlot f))
      (hCellDead : NoSurvivorInto s (isFrameSlot f)) :
      Step s (.ret f) (teardown s (isFrameSlot f) rest s.arenaTop)

  /-- Enter a loop of the innermost activation: take a mark. -/
  | enterLoop (s : RegionState) (f l : Nat)
      (hFrame : currentFrame s.scopes = some f) :
      Step s (.enterLoop f l) { s with scopes := .loop f l s.arenaTop :: s.scopes }

  /-- Loop backedge: reset the arena to the loop's mark, keep the loop open. -/
  | loopNext (s : RegionState) (f l m : Nat) (rest : List Scope)
      (hTop : s.scopes = .loop f l m :: rest)
      (hEnvDead : NoLocalInto s (isArenaFrom m))
      (hCellDead : NoSurvivorInto s (isArenaFrom m)) :
      Step s (.loopNext f l) (teardown s (isArenaFrom m) s.scopes m)

  /-- Loop exit: reset the arena to the loop's mark and pop the loop. -/
  | exitLoop (s : RegionState) (f l m : Nat) (rest : List Scope)
      (hTop : s.scopes = .loop f l m :: rest)
      (hEnvDead : NoLocalInto s (isArenaFrom m))
      (hCellDead : NoSurvivorInto s (isArenaFrom m)) :
      Step s (.exitLoop f l) (teardown s (isArenaFrom m) rest m)

/-- A run of the promoted machine over a list of actions. -/
inductive Run : RegionState → List Action → RegionState → Prop where
  | nil (s : RegionState) : Run s [] s
  | cons {s1 s2 s3 : RegionState} {act : Action} {rest : List Action} :
      Step s1 act s2 → Run s2 rest s3 → Run s1 (act :: rest) s3

/-! ## All-heap reference interpreter

A deterministic function of the action list. Every allocation is an ordinary heap
cell, nothing is ever freed, and scope events do nothing. It ignores storage
decisions and sites, so agreement with it means storage class is unobservable. -/

/-- Reference machine state. -/
structure HeapState where
  nextAddr : Nat
  store : Nat → Option Val
  env : Nat → Option Val
  rcOps : Nat → Nat

/-- Reference allocation. -/
def heapAlloc (h : HeapState) (dst : Nat) (v : Val) : HeapState :=
  { h with
    nextAddr := h.nextAddr + 1
    store := fun a => if a == h.nextAddr then some v else h.store a
    env := envSet h.env dst (some (.ptr h.nextAddr)) }

/-- One step of the reference interpreter; `none` means the action is not executable. -/
def heapNext (h : HeapState) : Action → Option HeapState
  | .allocScalar dst n _ _ => some (heapAlloc h dst (.scalar n))
  | .allocBox dst src _ _ =>
      match h.env src with
      | some (.ptr child) => some (heapAlloc h dst (.ptr child))
      | _ => none
  | .const dst n => some { h with env := envSet h.env dst (some (.scalar n)) }
  | .copy dst src => some { h with env := envSet h.env dst (h.env src) }
  | .kill x => some { h with env := envSet h.env x none }
  | .read dst src =>
      match h.env src with
      | some (.ptr a) =>
          match h.store a with
          | some v => some { h with env := envSet h.env dst (some v) }
          | none => none
      | _ => none
  | .rc x =>
      match h.env x with
      | some (.ptr a) =>
          some { h with rcOps := fun k => if k == a then h.rcOps a + 1 else h.rcOps k }
      | _ => none
  | .enterProc _ _ => some h
  | .ret _ => some h
  | .enterLoop _ _ => some h
  | .loopNext _ _ => some h
  | .exitLoop _ _ => some h

/-- Run the reference interpreter over a list of actions. -/
def heapRun (h : HeapState) : List Action → Option HeapState
  | [] => some h
  | act :: rest =>
      match heapNext h act with
      | some h' => heapRun h' rest
      | none => none

/-- Initial reference state. -/
def heapInit : HeapState :=
  { nextAddr := 0, store := fun _ => none, env := fun _ => none, rcOps := fun _ => 0 }

/-- Forget storage classes, liveness, the arena cursor and the scope stack: keep the
    locals, every cell's payload (released cells included) and the refcount traffic. -/
def eraseState (s : RegionState) : HeapState :=
  { nextAddr := s.nextAddr
    store := fun a => (s.store a).map (fun c => c.val)
    env := s.env
    rcOps := s.rcOps }

end RocArena
