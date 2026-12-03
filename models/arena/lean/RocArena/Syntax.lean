/-
  RocArena.Syntax:
  Formal syntax, escape semilattice, LowLevel arena-compatibility predicate,
  bump-arena alignment arithmetic, and small-step operational semantics for
  scoped stack/arena promotion in Roc's LIR (`src/lir/escape_arena.zig` and
  `src/builtins/scoped_arena.zig`).
-/

namespace RocArena

/-- Extracted RC and memory-effect metadata for one `LowLevel` op in
    `src/base/LowLevel.zig`. Field names match `models/arena/tools/optable.zig`. -/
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

/-- Exact mirror of `EscapeState` in `src/lir/escape_arena.zig`:
    a 2-bit join-semilattice tracking whether a value may return (`mayReturn`)
    or escape externally (`escapesExtern`). -/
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

/-- Exact mirror of `StorageDecision` in `src/lir/escape_arena.zig`. -/
inductive StorageDecision where
  | stackPromote
  | procScopedArena
  | loopIterArena (loopId : Nat)
  | calleeReturnArenaCandidate
  | heap
  deriving Repr, Inhabited, BEq, DecidableEq

/-- Fresh container allocation ops that can be redirected to a stack slot or scoped arena.
    Mirrors `classifyAllocStmt` / `isArenaCompatibleLowLevel` in `src/lir/escape_arena.zig`. -/
def isFreshAllocOp (op : String) : Bool :=
  op == "box_box" ||
  op == "box_alloc_zeroed" ||
  op == "list_with_capacity" ||
  op == "str_with_capacity"

/-- Borrowing projections whose `retain_result` is a zero-RC no-op when the target
    layout carries no pointers (`!targetIsPtr`). -/
def isBorrowedProjectionOp (op : String) : Bool :=
  op == "box_unbox_borrowed" ||
  op == "list_get_unsafe"

/-- Raw pointer ops and `crash`, never compatible with stack/arena promotion. -/
def isRawPtrOrCrashOp (op : String) : Bool :=
  op == "ptr_alloca" ||
  op == "ptr_store" ||
  op == "ptr_load" ||
  op == "ptr_cast" ||
  op == "crash"

/-- Exact mirror of `isArenaCompatibleLowLevel` in `src/lir/escape_arena.zig`. -/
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

/-- Round `addr` up to the next multiple of `align` (matches `std.mem.alignForward`
    in `src/builtins/scoped_arena.zig` for any positive alignment `align > 0`). -/
def alignUp (addr align : Nat) : Nat :=
  if align == 0 then addr
  else ((addr + align - 1) / align) * align

/-! ## Small-Step Operational Semantics of Scoped Stack/Arena Promotion -/

/-- Runtime backing storage of an allocated cell. -/
inductive CellStorage where
  | heap
  | stack (frameId siteId : Nat)
  | procArena (regionId : Nat)
  | loopArena (frameId loopId : Nat)
  deriving Repr, Inhabited, BEq, DecidableEq

/-- Runtime values: scalar words or cell addresses. -/
inductive Val where
  | scalar (n : Nat)
  | ptr (addr : Nat)
  deriving Repr, Inhabited, BEq, DecidableEq

/-- A single allocated container cell in the store. -/
structure Cell where
  storage : CellStorage
  live : Bool
  val : Val
  deriving Repr, Inhabited, BEq, DecidableEq

/-- Machine state for scoped stack/arena execution. -/
structure RegionState where
  nextAddr : Nat
  store : Nat → Option Cell
  env : Nat → Option Val
  liveFrames : Nat → Bool
  liveProcArenas : Nat → Bool
  liveLoopArenas : Nat → Nat → Bool

/-- Initial empty machine state. -/
def initState : RegionState :=
  { nextAddr := 0
    store := fun _ => none
    env := fun _ => none
    liveFrames := fun _ => false
    liveProcArenas := fun _ => false
    liveLoopArenas := fun _ _ => false }

/-- Whether the region backing `st` is currently active. -/
def RegionLive (s : RegionState) : CellStorage → Prop
  | .heap => True
  | .stack f _ => s.liveFrames f = true
  | .procArena r => s.liveProcArenas r = true
  | .loopArena f l => s.liveFrames f = true ∧ s.liveLoopArenas f l = true

/-- A cell address `a` is valid iff it exists in `s.store`, is marked live,
    and its backing region is active. -/
def CellValid (s : RegionState) (a : Nat) : Prop :=
  ∃ c, s.store a = some c ∧ c.live = true ∧ RegionLive s c.storage

/-- Core safety invariants preserved by every step of promoted execution:
    - `freshBounds`: all allocated addresses are strictly below `nextAddr`.
    - `liveEnv`: every live local pointer targets a live cell in an active region (S1/S2/S3).
    - `liveChildren`: every live container's interior pointer targets a live cell in an active region.
    - `arenaClosure`: no live non-heap cell points to a `.heap` cell (S4: zero interior heap leaks on bulk teardown).
    - `stackSlotUnique`: at most one live cell occupies any `(frameId, siteId)` stack slot at a time. -/
structure StateInvariant (s : RegionState) : Prop where
  freshBounds : ∀ a c, s.store a = some c → a < s.nextAddr
  liveEnv : ∀ x a, s.env x = some (.ptr a) → CellValid s a
  liveChildren : ∀ a c child,
    s.store a = some c → c.live = true → c.val = .ptr child → CellValid s child
  arenaClosure : ∀ a c child,
    s.store a = some c → c.live = true → c.storage ≠ .heap → c.val = .ptr child →
    ∃ cc, s.store child = some cc ∧ cc.storage ≠ .heap
  stackSlotUnique : ∀ a1 a2 c1 c2 f site,
    s.store a1 = some c1 → s.store a2 = some c2 →
    c1.live = true → c2.live = true →
    c1.storage = .stack f site → c2.storage = .stack f site →
    a1 = a2

/-- Store helper: update a single address. -/
def storeSet (st : Nat → Option Cell) (a : Nat) (c : Cell) : Nat → Option Cell :=
  fun k => if k == a then some c else st k

/-- Store helper: mark every cell matching predicate `p` dead (`live := false`). -/
def storeKillWhere (st : Nat → Option Cell) (p : CellStorage → Bool) : Nat → Option Cell :=
  fun k =>
    match st k with
    | none => none
    | some c => if p c.storage then some { c with live := false } else some c

/-- Environment helper: bind one local. -/
def envSet (e : Nat → Option Val) (x : Nat) (v : Option Val) : Nat → Option Val :=
  fun k => if k == x then v else e k

/-- Predicate matching a specific stack slot `(f, site)`. -/
def isStackSlot (f site : Nat) : CellStorage → Bool
  | .stack f' site' => f' == f && site' == site
  | _ => false

/-- Predicate matching a specific loop-iteration arena `(f, l)`. -/
def isLoopArena (f l : Nat) : CellStorage → Bool
  | .loopArena f' l' => f' == f && l' == l
  | _ => false

/-- Predicate matching all regions torn down when exiting frame `f` with
    frame-owned proc arena `ownR` (its stack slots, its loop arenas, and `ownR`). -/
def isFrameOrOwnArena (f ownR : Nat) : CellStorage → Bool
  | .stack f' _ => f' == f
  | .loopArena f' _ => f' == f
  | .procArena r' => r' == ownR
  | .heap => false

/-- Predicate matching a fresh frame `f` (any stack slot or loop arena of `f`). -/
def isFrameStorage (f : Nat) : CellStorage → Bool
  | .stack f' _ => f' == f
  | .loopArena f' _ => f' == f
  | _ => false

/-- Predicate matching a specific proc arena `r`. -/
def isProcArena (r : Nat) : CellStorage → Bool
  | .procArena r' => r' == r
  | _ => false

/-- Helper: if allocating into a stack slot `(f, site)`, mark any prior occupant dead. -/
def killStackIfNeeded (st : CellStorage) (store : Nat → Option Cell) : Nat → Option Cell :=
  match st with
  | .stack f site => storeKillWhere store (isStackSlot f site)
  | _ => store

/-- Small-step transition relation modeling all allocation, read, RC, loop-reset,
    procedure-return (including caller-arena specialization), and tail-call teardown
    steps admitted by a certified `escape_arena.Plan`. -/
inductive Step : RegionState → RegionState → Prop where
  /-- Allocate a fresh scalar-payload cell in active storage `st`.
      If `st = .stack f site`, S3 boundary deadness guarantees no live local or
      surviving cell points to the previous occupant of `(f, site)`, which is
      overwritten (marked dead) on slot reuse. -/
  | allocScalar (s : RegionState) (dst n : Nat) (st : CellStorage)
      (hReg : RegionLive s st)
      (hStackDeadEnv : ∀ f site x a c,
        st = .stack f site → s.env x = some (.ptr a) → s.store a = some c →
        c.storage ≠ .stack f site)
      (hStackDeadChild : ∀ f site p cp a c,
        st = .stack f site → s.store p = some cp → cp.live = true →
        cp.storage ≠ .stack f site → cp.val = .ptr a → s.store a = some c →
        c.storage ≠ .stack f site) :
      Step s { s with
        nextAddr := s.nextAddr + 1
        store := storeSet (killStackIfNeeded st s.store) s.nextAddr
          { storage := st, live := true, val := .scalar n }
        env := envSet s.env dst (some (.ptr s.nextAddr)) }

  /-- Allocate a fresh container cell holding pointer `child` in active storage `st`.
      S4 (`hClosure`) enforces that non-heap containers only hold non-heap children,
      guaranteed by bidirectional `heap_tainted` propagation and pure caller-arena callees. -/
  | allocContainer (s : RegionState) (dst child : Nat) (st : CellStorage)
      (hReg : RegionLive s st)
      (hChild : ∃ cc, s.store child = some cc ∧ cc.live = true ∧ RegionLive s cc.storage ∧
        (∀ f site, st = .stack f site → cc.storage ≠ .stack f site))
      (hClosure : st ≠ .heap → ∃ cc, s.store child = some cc ∧ cc.storage ≠ .heap)
      (hStackDeadEnv : ∀ f site x a c,
        st = .stack f site → s.env x = some (.ptr a) → s.store a = some c →
        c.storage ≠ .stack f site)
      (hStackDeadChild : ∀ f site p cp a c,
        st = .stack f site → s.store p = some cp → cp.live = true →
        cp.storage ≠ .stack f site → cp.val = .ptr a → s.store a = some c →
        c.storage ≠ .stack f site) :
      Step s { s with
        nextAddr := s.nextAddr + 1
        store := storeSet (killStackIfNeeded st s.store) s.nextAddr
          { storage := st, live := true, val := .ptr child }
        env := envSet s.env dst (some (.ptr s.nextAddr)) }

  /-- Copy a local's value (or assign a scalar) into `dst`. -/
  | assignVal (s : RegionState) (dst : Nat) (v : Val)
      (hValid : ∀ a, v = .ptr a → CellValid s a) :
      Step s { s with env := envSet s.env dst (some v) }

  /-- Kill a dead local from the live environment. -/
  | killLocal (s : RegionState) (x : Nat) :
      Step s { s with env := envSet s.env x none }

  /-- Read a scalar payload from a live cell (arena-compatible read: works on
      `.heap`, `.stack`, `.procArena`, or `.loopArena`). -/
  | readScalar (s : RegionState) (src dst a n : Nat) (c : Cell)
      (hEnv : s.env src = some (.ptr a))
      (hCell : s.store a = some c)
      (hLive : c.live = true)
      (hVal : c.val = .scalar n) :
      Step s { s with env := envSet s.env dst (some (.scalar n)) }

  /-- Execute an RC / uniqueness / mutating operation on local `x`.
      Certified plans ensure every RC-bearing op runs strictly on `.heap` cells. -/
  | rcOp (s : RegionState) (x a : Nat) (c : Cell)
      (hEnv : s.env x = some (.ptr a))
      (hCell : s.store a = some c)
      (hLive : c.live = true)
      (hHeap : c.storage = .heap) :
      Step s s

  /-- Open a fresh loop-iteration arena `(f, l)` inside active frame `f`. -/
  | enterLoop (s : RegionState) (f l : Nat)
      (hFrame : s.liveFrames f = true)
      (hInactive : s.liveLoopArenas f l = false)
      (hNoStale : ∀ a c, s.store a = some c → c.live = true → c.storage ≠ .loopArena f l) :
      Step s { s with
        liveLoopArenas := fun f' l' => if f' == f && l' == l then true else s.liveLoopArenas f' l' }

  /-- Reset loop-iteration arena `(f, l)` at a natural loop backedge or exit
      (`ScopedArena.resetRetainingFirstSlab` / `reset`).
      Guarded by S3: no live local and no surviving non-loop cell points into `(f, l)`. -/
  | loopReset (s : RegionState) (f l : Nat) (keepOpen : Bool)
      (hActive : s.liveLoopArenas f l = true)
      (hDeadEnv : ∀ x a c, s.env x = some (.ptr a) → s.store a = some c → c.storage ≠ .loopArena f l)
      (hDeadChild : ∀ p cp a c,
        s.store p = some cp → cp.live = true → cp.storage ≠ .loopArena f l →
        cp.val = .ptr a → s.store a = some c → c.storage ≠ .loopArena f l) :
      Step s { s with
        store := storeKillWhere s.store (isLoopArena f l)
        liveLoopArenas := fun f' l' => if f' == f && l' == l then keepOpen else s.liveLoopArenas f' l' }

  /-- Enter a procedure frame `f` with a fresh procedure-scoped arena `r`. -/
  | enterProc (s : RegionState) (f r : Nat)
      (hFrameFresh : s.liveFrames f = false)
      (hArenaFresh : s.liveProcArenas r = false)
      (hNoStaleFrame : ∀ a c, s.store a = some c → c.live = true → isFrameStorage f c.storage = false)
      (hNoStaleArena : ∀ a c, s.store a = some c → c.live = true → c.storage ≠ .procArena r) :
      Step s { s with
        liveFrames := fun f' => if f' == f then true else s.liveFrames f'
        liveProcArenas := fun r' => if r' == r then true else s.liveProcArenas r' }

  /-- Return `retVal` from frame `f` (tearing down `f`, its stack slots, its loop
      arenas, and its own proc arena `ownR`) into a caller environment `callerEnv`.
      Supports `CallerArenaCall`: `retVal` may point into an active caller proc
      arena `callerR ≠ ownR`, which stays live across teardown! -/
  | procReturn (s : RegionState) (f ownR retDst : Nat) (retVal : Val)
      (callerEnv : Nat → Option Val)
      (hFrameActive : s.liveFrames f = true)
      (hCallerEnvValid : ∀ x a, callerEnv x = some (.ptr a) →
        ∃ c, s.store a = some c ∧ c.live = true ∧ RegionLive s c.storage ∧
          isFrameOrOwnArena f ownR c.storage = false)
      (hRetValid : ∀ a, retVal = .ptr a →
        ∃ c, s.store a = some c ∧ c.live = true ∧ RegionLive s c.storage ∧
          isFrameOrOwnArena f ownR c.storage = false)
      (hNoEscapeChild : ∀ p cp a c,
        s.store p = some cp → cp.live = true → isFrameOrOwnArena f ownR cp.storage = false →
        cp.val = .ptr a → s.store a = some c → isFrameOrOwnArena f ownR c.storage = false) :
      Step s { s with
        store := storeKillWhere s.store (isFrameOrOwnArena f ownR)
        env := envSet callerEnv retDst (some retVal)
        liveFrames := fun f' => if f' == f then false else s.liveFrames f'
        liveProcArenas := fun r' => if r' == ownR then false else s.liveProcArenas r'
        liveLoopArenas := fun f' l' => if f' == f then false else s.liveLoopArenas f' l' }

  /-- Frame tail-call teardown (`frame_tail`): frees caller frame `f` and `ownR`
      while handing `argVal` to the tail callee. Guarded by S1: `argVal` and no
      surviving cell point into `f` or `ownR`. -/
  | tailCallTeardown (s : RegionState) (f ownR argDst : Nat) (argVal : Val)
      (hFrameActive : s.liveFrames f = true)
      (hArgValid : ∀ a, argVal = .ptr a →
        ∃ c, s.store a = some c ∧ c.live = true ∧ RegionLive s c.storage ∧
          isFrameOrOwnArena f ownR c.storage = false)
      (hNoEscapeChild : ∀ p cp a c,
        s.store p = some cp → cp.live = true → isFrameOrOwnArena f ownR cp.storage = false →
        cp.val = .ptr a → s.store a = some c → isFrameOrOwnArena f ownR c.storage = false) :
      Step s { s with
        store := storeKillWhere s.store (isFrameOrOwnArena f ownR)
        env := envSet (fun _ => none) argDst (some argVal)
        liveFrames := fun f' => if f' == f then false else s.liveFrames f'
        liveProcArenas := fun r' => if r' == ownR then false else s.liveProcArenas r'
        liveLoopArenas := fun f' l' => if f' == f then false else s.liveLoopArenas f' l' }

/-- Reflexive-transitive closure of `Step`. -/
inductive StepStar : RegionState → RegionState → Prop where
  | refl (s : RegionState) : StepStar s s
  | tail {s1 s2 s3 : RegionState} : StepStar s1 s2 → Step s2 s3 → StepStar s1 s3

/-! ## All-Heap Reference Machine for Simulation / Value Equivalence -/

/-- Reference machine state where every cell lives on the general `.heap`. -/
structure HeapState where
  nextAddr : Nat
  store : Nat → Option Val
  env : Nat → Option Val

/-- Erase all storage classes and region metadata, keeping only observable values.
    Every live cell maps to its payload `some c.val`; dead or absent cells map to `none`
    (or we preserve full historical value map so dead cells are unreachable from `env`). -/
def eraseState (s : RegionState) : HeapState :=
  { nextAddr := s.nextAddr
    store := fun a =>
      match s.store a with
      | some c => if c.live then some c.val else none
      | none => none
    env := s.env }

/-- Small-step transition relation of the all-heap reference machine (no stack/arena
    regions, no region teardown side effects other than collecting unreachable dead cells). -/
inductive HeapStep : HeapState → HeapState → Prop where
  | stutter (h : HeapState) : HeapStep h h
  | alloc (h : HeapState) (dst : Nat) (v : Val) (killed : Nat → Bool)
      (hKillUnused : ∀ x a, h.env x = some (.ptr a) → killed a = false) :
      HeapStep h {
        nextAddr := h.nextAddr + 1
        store := fun a =>
          if a == h.nextAddr then some v
          else if killed a then none
          else h.store a
        env := envSet h.env dst (some (.ptr h.nextAddr)) }
  | readScalar (h : HeapState) (src dst a n : Nat)
      (hEnv : h.env src = some (.ptr a))
      (hCell : h.store a = some (.scalar n)) :
      HeapStep h { h with env := envSet h.env dst (some (.scalar n)) }
  | setEnv (h : HeapState) (e' : Nat → Option Val) (killed : Nat → Bool)
      (hKillUnused : ∀ x a, e' x = some (.ptr a) → killed a = false) :
      HeapStep h {
        nextAddr := h.nextAddr
        store := fun a => if killed a then none else h.store a
        env := e' }

/-- Reflexive-transitive closure of `HeapStep`. -/
inductive HeapStepStar : HeapState → HeapState → Prop where
  | refl (h : HeapState) : HeapStepStar h h
  | tail {h1 h2 h3 : HeapState} : HeapStepStar h1 h2 → HeapStep h2 h3 → HeapStepStar h1 h3

end RocArena
