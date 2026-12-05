/-
  RocArena.Theorems:
  Kernel-checked theorems about the definitions in `RocArena.Syntax`.

    1. Escape 2-bit join-semilattice laws.
    2. `alignUp` arithmetic over `Nat` (not machine integers).
    3. Safety of the promoted machine, GIVEN the release, closure and refcount
       obligations that appear as premises of `Step`.
    4. Agreement of the promoted machine with the deterministic all-heap
       reference interpreter, plus regression theorems showing that agreement
       fails without the invariant.

  None of this models the escape analysis in `src/lir/escape_arena.zig`.
-/

import RocArena.Syntax

namespace RocArena

/-! ## Part 1: Escape Semilattice Laws -/

theorem escape_join_comm (a b : EscapeState) :
    EscapeState.join a b = EscapeState.join b a := by
  cases a; cases b; simp [EscapeState.join, Bool.or_comm]

theorem escape_join_assoc (a b c : EscapeState) :
    EscapeState.join (EscapeState.join a b) c = EscapeState.join a (EscapeState.join b c) := by
  cases a; cases b; cases c; simp [EscapeState.join, Bool.or_assoc]

theorem escape_join_idem (a : EscapeState) :
    EscapeState.join a a = a := by
  cases a; simp [EscapeState.join]

theorem escape_join_none_left (a : EscapeState) :
    EscapeState.join EscapeState.none a = a := by
  cases a; simp [EscapeState.join, EscapeState.none]

theorem escape_join_none_right (a : EscapeState) :
    EscapeState.join a EscapeState.none = a := by
  cases a; simp [EscapeState.join, EscapeState.none]

theorem escape_join_top_left (a : EscapeState) :
    EscapeState.join EscapeState.top a = EscapeState.top := by
  cases a; simp [EscapeState.join, EscapeState.top]

theorem escape_leq_refl (a : EscapeState) :
    EscapeState.leq a a = true := by
  cases a with
  | mk r e => cases r <;> cases e <;> rfl

theorem escape_leq_antisymm (a b : EscapeState)
    (hab : EscapeState.leq a b = true) (hba : EscapeState.leq b a = true) :
    a = b := by
  cases a with
  | mk r1 e1 =>
    cases b with
    | mk r2 e2 =>
      cases r1 <;> cases e1 <;> cases r2 <;> cases e2 <;> simp [EscapeState.leq] at hab hba ⊢

theorem escape_leq_trans (a b c : EscapeState)
    (hab : EscapeState.leq a b = true) (hbc : EscapeState.leq b c = true) :
    EscapeState.leq a c = true := by
  cases a with
  | mk r1 e1 =>
    cases b with
    | mk r2 e2 =>
      cases c with
      | mk r3 e3 =>
        cases r1 <;> cases e1 <;> cases r2 <;> cases e2 <;> cases r3 <;> cases e3 <;>
          simp [EscapeState.leq] at hab hbc ⊢

theorem escape_join_lub (a b c : EscapeState) :
    EscapeState.leq (EscapeState.join a b) c =
      (EscapeState.leq a c && EscapeState.leq b c) := by
  cases a with
  | mk r1 e1 =>
    cases b with
    | mk r2 e2 =>
      cases c with
      | mk r3 e3 =>
        cases r1 <;> cases e1 <;> cases r2 <;> cases e2 <;> cases r3 <;> cases e3 <;> rfl

theorem escape_join_mono (a1 a2 b1 b2 : EscapeState)
    (ha : EscapeState.leq a1 a2 = true) (hb : EscapeState.leq b1 b2 = true) :
    EscapeState.leq (EscapeState.join a1 b1) (EscapeState.join a2 b2) = true := by
  cases a1 with
  | mk r1 e1 =>
    cases a2 with
    | mk r2 e2 =>
      cases b1 with
      | mk r3 e3 =>
        cases b2 with
        | mk r4 e4 =>
          cases r1 <;> cases e1 <;> cases r2 <;> cases e2 <;>
            cases r3 <;> cases e3 <;> cases r4 <;> cases e4 <;>
            simp [EscapeState.leq, EscapeState.join] at ha hb ⊢

theorem escape_leq_iff_join (a b : EscapeState) :
    EscapeState.leq a b = true ↔ EscapeState.join a b = b := by
  cases a with
  | mk r1 e1 =>
    cases b with
    | mk r2 e2 =>
      cases r1 <;> cases e1 <;> cases r2 <;> cases e2 <;> simp [EscapeState.leq, EscapeState.join]

/-! ## Part 2: `alignUp` arithmetic over `Nat`

These are facts about the div/mul `alignUp` on unbounded naturals. They are not
statements about the `usize` expressions in `src/builtins/scoped_arena.zig`
(`(cursor +| mask) & ~mask`, `(payload_start + max_pad) & ~mask`): no theorem here
relates those expressions to `alignUp`, and overflow is out of scope. The
machine-integer behaviour is checked by the bitvector proofs in
`tools/verify_arena/verify_arena.py`. -/

private theorem alignUp_eq_of_pos (addr align : Nat) (h : align > 0) :
    alignUp addr align = ((addr + align - 1) / align) * align := by
  unfold alignUp
  have hne : (align == 0) = false := by
    cases align with
    | zero => omega
    | succ _ => rfl
  simp [hne]

/-- `alignUp addr align ≥ addr` for every positive alignment. -/
theorem alignUp_ge (addr align : Nat) (h : align > 0) :
    addr ≤ alignUp addr align := by
  rw [alignUp_eq_of_pos addr align h]
  have hdiv := Nat.div_add_mod (addr + align - 1) align
  have hmod := Nat.mod_lt (addr + align - 1) h
  have hcomm : ((addr + align - 1) / align) * align = align * ((addr + align - 1) / align) :=
    Nat.mul_comm _ _
  omega

/-- `alignUp addr align` is a multiple of `align` for every positive alignment. -/
theorem alignUp_dvd (addr align : Nat) (h : align > 0) :
    align ∣ alignUp addr align := by
  rw [alignUp_eq_of_pos addr align h]
  exact ⟨(addr + align - 1) / align, Nat.mul_comm _ _⟩

/-- `alignUp addr align` is the LEAST multiple of `align` at or above `addr`. -/
theorem alignUp_minimal (addr align m : Nat) (h : align > 0)
    (hle : addr ≤ m) (hdvd : align ∣ m) :
    alignUp addr align ≤ m := by
  rw [alignUp_eq_of_pos addr align h]
  rcases hdvd with ⟨k, rfl⟩
  have hlt : addr + align - 1 < align * (k + 1) := by
    have hdist : align * (k + 1) = align * k + align := by rw [Nat.mul_add, Nat.mul_one]
    omega
  have hq_lt : (addr + align - 1) / align < k + 1 := Nat.div_lt_of_lt_mul hlt
  have hq : (addr + align - 1) / align ≤ k := by omega
  have hmul : (addr + align - 1) / align * align ≤ k * align := Nat.mul_le_mul_right align hq
  rwa [Nat.mul_comm k align] at hmul

/-- `alignUp` is monotone in `addr`. -/
theorem alignUp_mono (a b align : Nat) (h : align > 0) (hab : a ≤ b) :
    alignUp a align ≤ alignUp b align :=
  alignUp_minimal a align (alignUp b align) h (Nat.le_trans hab (alignUp_ge b align h))
    (alignUp_dvd b align h)

/-- Bump step on `Nat`: if the aligned request fits below `endPos`, every byte of the
    returned slice `[aligned, aligned + size)` lies in `[cursor, endPos)` and the slice
    start is a multiple of `align`. -/
theorem fast_path_in_bounds (cursor endPos size align : Nat)
    (hAlign : align > 0)
    (hFit : alignUp cursor align + size ≤ endPos) :
    align ∣ alignUp cursor align ∧
    ∀ b, alignUp cursor align ≤ b → b < alignUp cursor align + size →
      cursor ≤ b ∧ b < endPos := by
  have hge := alignUp_ge cursor align hAlign
  refine ⟨alignUp_dvd cursor align hAlign, ?_⟩
  intro b hlo hhi
  exact ⟨Nat.le_trans hge hlo, Nat.lt_of_lt_of_le hhi hFit⟩

/-- Padding bound on `Nat`: if `slabAlign` divides both `payloadStart` and `align`, and
    `0 < slabAlign ≤ align`, then rounding `payloadStart` up to `align` adds at most
    `align - slabAlign`. This is the arithmetic reason `allocSlow` reserves
    `alignment - slab_alignment` bytes of padding. -/
theorem slow_path_max_pad_sufficient (payloadStart slabAlign align : Nat)
    (hs : slabAlign > 0) (hsa : slabAlign ≤ align)
    (hStart : slabAlign ∣ payloadStart) (hAlign : slabAlign ∣ align) :
    alignUp payloadStart align ≤ payloadStart + (align - slabAlign) := by
  rcases hStart with ⟨k, rfl⟩
  rcases hAlign with ⟨m, rfl⟩
  have hm : m > 0 := by
    cases m with
    | zero => simp at hsa; omega
    | succ _ => omega
  have ha : slabAlign * m > 0 := Nat.mul_pos hs hm
  let q := (k + m - 1) / m
  have hdiv : m * q + (k + m - 1) % m = k + m - 1 := Nat.div_add_mod (k + m - 1) m
  have hmod : (k + m - 1) % m < m := Nat.mod_lt (k + m - 1) hm
  have hkq_lo : k ≤ m * q := by omega
  have hkq_hi : m * q ≤ k + m - 1 := by omega
  have hmul_lo : slabAlign * k ≤ slabAlign * (m * q) := Nat.mul_le_mul_left slabAlign hkq_lo
  have hmul_hi : slabAlign * (m * q) ≤ slabAlign * (k + m - 1) := Nat.mul_le_mul_left slabAlign hkq_hi
  have hdvd_target : slabAlign * m ∣ slabAlign * (m * q) := by
    refine ⟨q, ?_⟩
    exact (Nat.mul_assoc slabAlign m q).symm
  have hmin : alignUp (slabAlign * k) (slabAlign * m) ≤ slabAlign * (m * q) :=
    alignUp_minimal (slabAlign * k) (slabAlign * m) (slabAlign * (m * q)) ha hmul_lo hdvd_target
  have hrhs : slabAlign * (k + m - 1) = slabAlign * k + (slabAlign * m - slabAlign) := by
    have hsub : k + m - 1 = k + (m - 1) := by omega
    rw [hsub, Nat.mul_add, Nat.mul_sub_left_distrib, Nat.mul_one]
  omega

/-- Consequence on `Nat`: under the same hypotheses, `size + (align - slabAlign)` bytes
    after `payloadStart` are enough to hold `size` bytes starting at
    `alignUp payloadStart align`. -/
theorem slow_path_slab_capacity_sufficient (payloadStart slabAlign align size : Nat)
    (hs : slabAlign > 0) (hsa : slabAlign ≤ align)
    (hStart : slabAlign ∣ payloadStart) (hAlign : slabAlign ∣ align) :
    alignUp payloadStart align + size ≤ payloadStart + (size + (align - slabAlign)) := by
  have hpad := slow_path_max_pad_sufficient payloadStart slabAlign align hs hsa hStart hAlign
  omega


/-! ## Part 3: Safety of the promoted machine

Everything here is conditional on the premises of `Step`. The release premises
(`NoLocalInto`, `NoSurvivorInto`), the closure premise of `allocBox` and the heap
premise of `rc` are assumed, not derived: they are what an escape analysis has to
establish. -/

/-- The initial empty machine satisfies `StateInvariant`. -/
theorem initState_invariant : StateInvariant initState := by
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · intro a c h; simp [initState] at h
  · intro x a h; simp [initState] at h
  · intro a c child h; simp [initState] at h
  · intro a c child h; simp [initState] at h
  · intro a1 a2 c1 c2 h; simp [initState] at h
  · intro a c h; simp [initState] at h
  · intro a h; simp [initState] at h
  · exact True.intro

/-! ### Store, environment and region lemmas -/

private theorem storeKillWhere_some {st : Nat → Option Cell} {p : CellStorage → Bool}
    {a : Nat} {c : Cell} (h : storeKillWhere st p a = some c) :
    ∃ c0, st a = some c0 ∧ c.storage = c0.storage ∧ c.val = c0.val ∧
      (c.live = true → c0.live = true ∧ p c0.storage = false) := by
  unfold storeKillWhere at h
  cases h0 : st a with
  | none => simp [h0] at h
  | some c0 =>
    simp [h0] at h
    cases hp : p c0.storage with
    | true =>
      simp [hp] at h
      subst h
      exact ⟨c0, rfl, rfl, rfl, fun hlive => by simp at hlive⟩
    | false =>
      simp [hp] at h
      subst h
      exact ⟨c0, rfl, rfl, rfl, fun hlive => ⟨hlive, hp⟩⟩

private theorem storeKillWhere_preserve {st : Nat → Option Cell} {p : CellStorage → Bool}
    {a : Nat} {c : Cell} (h : st a = some c) (hp : p c.storage = false) :
    storeKillWhere st p a = some c := by
  simp [storeKillWhere, h, hp]

private theorem storeKillWhere_killed {st : Nat → Option Cell} {p : CellStorage → Bool}
    {a : Nat} {c : Cell} (h : storeKillWhere st p a = some c) (hp : p c.storage = true) :
    c.live = false := by
  cases hl : c.live with
  | false => rfl
  | true =>
    rcases storeKillWhere_some h with ⟨c0, _, hst, _, hlive⟩
    have := (hlive hl).2
    rw [← hst, hp] at this
    cases this

private theorem storeSet_ne {store : Nat → Option Cell} {a k : Nat} {c : Cell}
    (hne : k ≠ a) : storeSet store a c k = store k := by
  unfold storeSet
  have hb : (k == a) = false := beq_false_of_ne hne
  simp [hb]

private theorem storeSet_eq {store : Nat → Option Cell} {a : Nat} {c : Cell} :
    storeSet store a c a = some c := by
  simp [storeSet]

private theorem envSet_ne {e : Nat → Option Val} {x k : Nat} {v : Option Val}
    (hne : k ≠ x) : envSet e x v k = e k := by
  unfold envSet
  have hb : (k == x) = false := beq_false_of_ne hne
  simp [hb]

private theorem envSet_eq {e : Nat → Option Val} {x : Nat} {v : Option Val} :
    envSet e x v x = v := by
  simp [envSet]

private theorem frameLive_cons (sc : Scope) (rest : List Scope) (f : Nat) :
    frameLive (sc :: rest) f = (sc.frame? == some f || frameLive rest f) := rfl

private theorem frameLive_push {scopes : List Scope} {f : Nat} (sc : Scope)
    (h : frameLive scopes f = true) : frameLive (sc :: scopes) f = true := by
  rw [frameLive_cons, h, Bool.or_true]

private theorem currentFrame_live :
    ∀ (sc : List Scope) (f : Nat), currentFrame sc = some f → frameLive sc f = true
  | [], _, h => by cases h
  | .procOwn g _ :: rest, f, h => by
      have hg : g = f := Option.some.inj h
      subst hg
      simp [frameLive_cons, Scope.frame?]
  | .procCaller g :: rest, f, h => by
      have hg : g = f := Option.some.inj h
      subst hg
      simp [frameLive_cons, Scope.frame?]
  | .loop _ _ _ :: rest, f, h => by
      have h' : currentFrame rest = some f := h
      exact frameLive_push _ (currentFrame_live rest f h')

private theorem marksOK_mono :
    ∀ (sc : List Scope) (t t' : Nat), t ≤ t' → MarksOK sc t → MarksOK sc t'
  | [], _, _, _, _ => True.intro
  | .procOwn _ _ :: _, _, _, h, hm => ⟨Nat.le_trans hm.1 h, hm.2⟩
  | .loop _ _ _ :: _, _, _, h, hm => ⟨Nat.le_trans hm.1 h, hm.2⟩
  | .procCaller _ :: rest, t, t', h, hm => marksOK_mono rest t t' h hm

private theorem bumpTop_ge (st : CellStorage) (top : Nat) : top ≤ bumpTop st top := by
  cases st <;> simp [bumpTop]

private theorem regionLiveAt_bump {sc : List Scope} {top : Nat} {st' : CellStorage}
    (st : CellStorage) (h : RegionLiveAt sc top st') :
    RegionLiveAt sc (bumpTop st top) st' := by
  cases st' with
  | heap => exact True.intro
  | stack f site => exact h
  | arena pos =>
    have h' : pos < top := h
    exact Nat.lt_of_lt_of_le h' (bumpTop_ge st top)

private theorem placement_cases {sc : List Scope} {top site : Nat} {d : StorageDecision}
    {st : CellStorage} (h : placement sc top d site = some st) :
    st = .heap ∨ (∃ f, currentFrame sc = some f ∧ st = .stack f site) ∨ st = .arena top := by
  cases d with
  | heap => exact Or.inl (Option.some.inj h).symm
  | stackPromote =>
    cases hf : currentFrame sc with
    | none => simp [placement, hf] at h
    | some f =>
      simp [placement, hf] at h
      exact Or.inr (Or.inl ⟨f, rfl, h.symm⟩)
  | procScopedArena => exact Or.inr (Or.inr (Option.some.inj h).symm)
  | loopIterArena l => exact Or.inr (Or.inr (Option.some.inj h).symm)
  | calleeReturnArenaCandidate => exact Or.inr (Or.inr (Option.some.inj h).symm)

private theorem placement_regionLive {sc : List Scope} {top site : Nat} {d : StorageDecision}
    {st : CellStorage} (h : placement sc top d site = some st) :
    RegionLiveAt sc (bumpTop st top) st := by
  rcases placement_cases h with h | ⟨f, hf, h⟩ | h
  · subst h; exact True.intro
  · subst h; exact currentFrame_live sc f hf
  · subst h; exact Nat.lt_succ_self top

/-! ### Generic preservation lemmas -/

/-- Releasing every cell that matches `p` preserves the invariant, provided nothing
    that survives still points into the released storage. -/
private theorem teardown_preserves {s : RegionState} (inv : StateInvariant s)
    (p : CellStorage → Bool) (scopes' : List Scope) (top' : Nat)
    (hRegion : ∀ st, p st = false → RegionLive s st → RegionLiveAt scopes' top' st)
    (hMarks : MarksOK scopes' top')
    (hEnvDead : NoLocalInto s p) (hCellDead : NoSurvivorInto s p) :
    StateInvariant (teardown s p scopes' top') := by
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, hMarks⟩
  · intro a c (h : storeKillWhere s.store p a = some c)
    rcases storeKillWhere_some h with ⟨c0, h0, _⟩
    exact inv.freshBounds a c0 h0
  · intro x a (hx : s.env x = some (.ptr a))
    rcases inv.liveEnv x a hx with ⟨c, hc, hl, hr⟩
    have hp := hEnvDead x a c hx hc
    exact ⟨c, storeKillWhere_preserve hc hp, hl, hRegion _ hp hr⟩
  · intro a c child (hc : storeKillWhere s.store p a = some c) hl hv
    rcases storeKillWhere_some hc with ⟨c0, h0, _, hval, hlive⟩
    rcases hlive hl with ⟨hl0, hp0⟩
    have hv0 : c0.val = .ptr child := by rw [← hval]; exact hv
    rcases inv.liveChildren a c0 child h0 hl0 hv0 with ⟨cc, hcc, hlc, hrc⟩
    have hpc := hCellDead a c0 child cc h0 hl0 hp0 hv0 hcc
    exact ⟨cc, storeKillWhere_preserve hcc hpc, hlc, hRegion _ hpc hrc⟩
  · intro a c child (hc : storeKillWhere s.store p a = some c) hl hnh hv
    rcases storeKillWhere_some hc with ⟨c0, h0, hst, hval, hlive⟩
    rcases hlive hl with ⟨hl0, hp0⟩
    have hv0 : c0.val = .ptr child := by rw [← hval]; exact hv
    have hnh0 : c0.storage ≠ .heap := by rw [← hst]; exact hnh
    rcases inv.liveChildren a c0 child h0 hl0 hv0 with ⟨cc, hcc, _, _⟩
    rcases inv.arenaClosure a c0 child h0 hl0 hnh0 hv0 with ⟨cc', hcc', hne⟩
    rw [hcc] at hcc'; cases hcc'
    have hpc := hCellDead a c0 child cc h0 hl0 hp0 hv0 hcc
    exact ⟨cc, storeKillWhere_preserve hcc hpc, hne⟩
  · intro a1 a2 c1 c2 (h1 : storeKillWhere s.store p a1 = some c1)
      (h2 : storeKillWhere s.store p a2 = some c2) hl1 hl2 hst hnh
    rcases storeKillWhere_some h1 with ⟨d1, g1, hs1, _, hlive1⟩
    rcases storeKillWhere_some h2 with ⟨d2, g2, hs2, _, hlive2⟩
    exact inv.slotUnique a1 a2 d1 d2 g1 g2 (hlive1 hl1).1 (hlive2 hl2).1
      (by rw [← hs1, ← hs2]; exact hst) (by rw [← hs1]; exact hnh)
  · intro a c (hc : storeKillWhere s.store p a = some c) hl
    rcases storeKillWhere_some hc with ⟨c0, h0, hst, _, hlive⟩
    rcases hlive hl with ⟨hl0, hp0⟩
    have := hRegion _ hp0 (inv.liveRegion a c0 h0 hl0)
    rw [hst]; exact this
  · intro a (h : s.rcOps a ≠ 0)
    rcases inv.rcOnlyHeap a h with ⟨c, hc, hh⟩
    cases hp : p c.storage with
    | false => exact ⟨c, storeKillWhere_preserve hc hp, hh⟩
    | true =>
      refine ⟨{ c with live := false }, ?_, hh⟩
      show storeKillWhere s.store p a = _
      simp [storeKillWhere, hc, hp]

/-- Allocating a fresh cell preserves the invariant, provided its storage is active,
    not already occupied by a live cell, and its payload respects closure. -/
private theorem pureAlloc_preserves {s : RegionState} (inv : StateInvariant s)
    (dst : Nat) (st : CellStorage) (v : Val)
    (hReg : RegionLiveAt s.scopes (bumpTop st s.arenaTop) st)
    (hFreshSlot : ∀ a c, s.store a = some c → c.live = true → c.storage = st → st = .heap)
    (hVal : ∀ child, v = .ptr child → CellValid s child ∧
      (st ≠ .heap → ∀ cc, s.store child = some cc → cc.storage ≠ .heap)) :
    StateInvariant (pureAlloc s dst st v) := by
  have hOld : ∀ {a c}, s.store a = some c → a ≠ s.nextAddr := by
    intro a c h heq
    have := inv.freshBounds a c h
    omega
  have hStoreOld : ∀ {a c}, s.store a = some c →
      storeSet s.store s.nextAddr { storage := st, live := true, val := v } a = some c := by
    intro a c h
    rw [storeSet_ne (hOld h)]; exact h
  have hLift : ∀ {a}, CellValid s a → CellValid (pureAlloc s dst st v) a := by
    intro a ⟨c, hc, hl, hr⟩
    exact ⟨c, hStoreOld hc, hl, regionLiveAt_bump st hr⟩
  refine ⟨?_, ?_, ?_, ?_, ?_, ?_, ?_, ?_⟩
  · intro a c (h : storeSet s.store s.nextAddr _ a = some c)
    show a < s.nextAddr + 1
    by_cases ha : a = s.nextAddr
    · omega
    · rw [storeSet_ne ha] at h
      have := inv.freshBounds a c h
      omega
  · intro x a (hx : envSet s.env dst (some (.ptr s.nextAddr)) x = some (.ptr a))
    by_cases hxd : x = dst
    · subst hxd
      rw [envSet_eq] at hx
      cases hx
      exact ⟨_, storeSet_eq, rfl, hReg⟩
    · rw [envSet_ne hxd] at hx
      exact hLift (inv.liveEnv x a hx)
  · intro a c child (hc : storeSet s.store s.nextAddr _ a = some c) hl hv
    by_cases ha : a = s.nextAddr
    · subst ha
      rw [storeSet_eq] at hc
      cases hc
      exact hLift (hVal child hv).1
    · rw [storeSet_ne ha] at hc
      exact hLift (inv.liveChildren a c child hc hl hv)
  · intro a c child (hc : storeSet s.store s.nextAddr _ a = some c) hl hnh hv
    by_cases ha : a = s.nextAddr
    · subst ha
      rw [storeSet_eq] at hc
      cases hc
      rcases (hVal child hv).1 with ⟨cc, hcc, _, _⟩
      exact ⟨cc, hStoreOld hcc, (hVal child hv).2 hnh cc hcc⟩
    · rw [storeSet_ne ha] at hc
      rcases inv.arenaClosure a c child hc hl hnh hv with ⟨cc, hcc, hne⟩
      exact ⟨cc, hStoreOld hcc, hne⟩
  · intro a1 a2 c1 c2 (h1 : storeSet s.store s.nextAddr _ a1 = some c1)
      (h2 : storeSet s.store s.nextAddr _ a2 = some c2) hl1 hl2 hst hnh
    by_cases ha1 : a1 = s.nextAddr
    · by_cases ha2 : a2 = s.nextAddr
      · rw [ha1, ha2]
      · subst ha1
        rw [storeSet_eq] at h1
        cases h1
        rw [storeSet_ne ha2] at h2
        exact absurd (hFreshSlot a2 c2 h2 hl2 hst.symm) hnh
    · by_cases ha2 : a2 = s.nextAddr
      · subst ha2
        rw [storeSet_eq] at h2
        cases h2
        rw [storeSet_ne ha1] at h1
        have hh := hFreshSlot a1 c1 h1 hl1 hst
        exact absurd (hst.trans hh) hnh
      · rw [storeSet_ne ha1] at h1
        rw [storeSet_ne ha2] at h2
        exact inv.slotUnique a1 a2 c1 c2 h1 h2 hl1 hl2 hst hnh
  · intro a c (hc : storeSet s.store s.nextAddr _ a = some c) hl
    by_cases ha : a = s.nextAddr
    · subst ha
      rw [storeSet_eq] at hc
      cases hc
      exact hReg
    · rw [storeSet_ne ha] at hc
      exact regionLiveAt_bump st (inv.liveRegion a c hc hl)
  · intro a (h : s.rcOps a ≠ 0)
    rcases inv.rcOnlyHeap a h with ⟨c, hc, hh⟩
    exact ⟨c, hStoreOld hc, hh⟩
  · exact marksOK_mono s.scopes s.arenaTop _ (bumpTop_ge st s.arenaTop) inv.marksOK

/-- An allocation step preserves the invariant. -/
private theorem alloc_preserves {s : RegionState} (inv : StateInvariant s)
    (dst : Nat) (st : CellStorage) (v : Val) {d : StorageDecision} {site : Nat}
    (hPlace : placement s.scopes s.arenaTop d site = some st)
    (hEnvDead : NoLocalInto s (slotPred st)) (hCellDead : NoSurvivorInto s (slotPred st))
    (hVal : ∀ child, v = .ptr child → (∃ src, s.env src = some (.ptr child)) ∧
      (st ≠ .heap → ∀ cc, s.store child = some cc → cc.storage ≠ .heap)) :
    StateInvariant (allocInto s dst st v) := by
  have inv1 : StateInvariant (teardown s (slotPred st) s.scopes s.arenaTop) :=
    teardown_preserves inv _ _ _ (fun _ _ h => h) inv.marksOK hEnvDead hCellDead
  refine pureAlloc_preserves inv1 dst st v (placement_regionLive hPlace) ?_ ?_
  · intro a c (hc : storeKillWhere s.store (slotPred st) a = some c) hl hst
    rcases storeKillWhere_some hc with ⟨c0, h0, hst0, _, hlive⟩
    rcases hlive hl with ⟨hl0, hp0⟩
    rcases placement_cases hPlace with h | ⟨f, _, h⟩ | h
    · exact h
    · subst h
      rw [← hst0, hst] at hp0
      simp [slotPred, isStackSlot] at hp0
    · subst h
      have hr := inv.liveRegion a c0 h0 hl0
      rw [← hst0, hst] at hr
      exact absurd hr (Nat.lt_irrefl _)
  · intro child hv
    rcases hVal child hv with ⟨⟨src, hsrc⟩, hcl⟩
    refine ⟨inv1.liveEnv src child hsrc, ?_⟩
    intro hns cc (hcc : storeKillWhere s.store (slotPred st) child = some cc)
    rcases storeKillWhere_some hcc with ⟨c0, h0, hst0, _, _⟩
    rw [hst0]
    exact hcl hns c0 h0

/-- Changing only the scope stack preserves the invariant when active storage stays active. -/
private theorem rescope_preserves {s : RegionState} (inv : StateInvariant s)
    (scopes' : List Scope)
    (hRegion : ∀ st, RegionLive s st → RegionLiveAt scopes' s.arenaTop st)
    (hMarks : MarksOK scopes' s.arenaTop) :
    StateInvariant { s with scopes := scopes' } := by
  refine ⟨inv.freshBounds, ?_, ?_, inv.arenaClosure, inv.slotUnique, ?_, inv.rcOnlyHeap, hMarks⟩
  · intro x a hx
    rcases inv.liveEnv x a hx with ⟨c, hc, hl, hr⟩
    exact ⟨c, hc, hl, hRegion _ hr⟩
  · intro a c child hc hl hv
    rcases inv.liveChildren a c child hc hl hv with ⟨cc, hcc, hlc, hrc⟩
    exact ⟨cc, hcc, hlc, hRegion _ hrc⟩
  · intro a c hc hl
    exact hRegion _ (inv.liveRegion a c hc hl)

/-- Rebinding one local preserves the invariant when a bound pointer is valid. -/
private theorem setEnv_preserves {s : RegionState} (inv : StateInvariant s)
    (dst : Nat) (v : Option Val) (hv : ∀ a, v = some (.ptr a) → CellValid s a) :
    StateInvariant { s with env := envSet s.env dst v } := by
  refine ⟨inv.freshBounds, ?_, inv.liveChildren, inv.arenaClosure, inv.slotUnique,
    inv.liveRegion, inv.rcOnlyHeap, inv.marksOK⟩
  intro x a (hx : envSet s.env dst v x = some (.ptr a))
  by_cases hxd : x = dst
  · subst hxd
    rw [envSet_eq] at hx
    exact hv a hx
  · rw [envSet_ne hxd] at hx
    exact inv.liveEnv x a hx

/-! ### Preservation -/

/-- Every step preserves `StateInvariant`, given the premises of the step. -/
theorem step_preserves_invariant {s s' : RegionState} {act : Action}
    (inv : StateInvariant s) (hStep : Step s act s') : StateInvariant s' := by
  cases hStep with
  | allocScalar dst n site d st hPlace hEnvDead hCellDead =>
    exact alloc_preserves inv dst st (.scalar n) hPlace hEnvDead hCellDead
      (by intro child h; cases h)
  | allocBox dst src child site d st hPlace hSrc hClosure hEnvDead hCellDead =>
    refine alloc_preserves inv dst st (.ptr child) hPlace hEnvDead hCellDead ?_
    intro child' h
    cases h
    exact ⟨⟨src, hSrc⟩, hClosure⟩
  | const dst n =>
    exact setEnv_preserves inv dst _ (by intro a h; cases h)
  | copy dst src =>
    exact setEnv_preserves inv dst _ (fun a h => inv.liveEnv src a h)
  | kill x =>
    exact setEnv_preserves inv x _ (by intro a h; cases h)
  | read dst src a c hEnv hCell hLive hRegion =>
    refine setEnv_preserves inv dst _ ?_
    intro child h
    exact inv.liveChildren a c child hCell hLive (Option.some.inj h)
  | readStale dst src a garbage hEnv hStale =>
    exact absurd (inv.liveEnv src a hEnv) hStale
  | rc x a c hEnv hCell hHeap =>
    refine ⟨inv.freshBounds, inv.liveEnv, inv.liveChildren, inv.arenaClosure, inv.slotUnique,
      inv.liveRegion, ?_, inv.marksOK⟩
    intro k (hk : (if k == a then s.rcOps a + 1 else s.rcOps k) ≠ 0)
    by_cases hka : k = a
    · subst hka; exact ⟨c, hCell, hHeap⟩
    · have hb : (k == a) = false := beq_false_of_ne hka
      rw [hb] at hk
      exact inv.rcOnlyHeap k hk
  | enterProcOwn f hFresh =>
    refine rescope_preserves inv _ ?_ ⟨Nat.le_refl _, inv.marksOK⟩
    intro st hr
    cases st with
    | heap => exact True.intro
    | stack g site => exact frameLive_push _ hr
    | arena pos => exact hr
  | enterProcCaller f hFresh =>
    refine rescope_preserves inv _ ?_ inv.marksOK
    intro st hr
    cases st with
    | heap => exact True.intro
    | stack g site => exact frameLive_push _ hr
    | arena pos => exact hr
  | retOwn f m rest hTop hEnvDead hCellDead =>
    have hm : m ≤ s.arenaTop ∧ MarksOK rest m := by
      have := inv.marksOK; rw [hTop] at this; exact this
    refine teardown_preserves inv _ _ _ ?_ hm.2 hEnvDead hCellDead
    intro st hp hr
    cases st with
    | heap => exact True.intro
    | stack g site =>
      have hr' : frameLive s.scopes g = true := hr
      rw [hTop, frameLive_cons] at hr'
      have hgf : (g == f) = false := by simpa [isFrameOrArenaFrom, isFrameSlot, isArenaFrom] using hp
      have hne : g ≠ f := by intro h; subst h; simp at hgf
      have : ((Scope.procOwn f m).frame? == some g) = false := by
        simp [Scope.frame?]; intro h; exact hne h.symm
      rw [this, Bool.false_or] at hr'
      exact hr'
    | arena pos =>
      have : ¬ m ≤ pos := by simpa [isFrameOrArenaFrom, isFrameSlot, isArenaFrom] using hp
      show pos < m
      omega
  | retCaller f rest hTop hEnvDead hCellDead =>
    have hm : MarksOK rest s.arenaTop := by
      have := inv.marksOK; rw [hTop] at this; exact this
    refine teardown_preserves inv _ _ _ ?_ hm hEnvDead hCellDead
    intro st hp hr
    cases st with
    | heap => exact True.intro
    | stack g site =>
      have hr' : frameLive s.scopes g = true := hr
      rw [hTop, frameLive_cons] at hr'
      have hgf : (g == f) = false := by simpa [isFrameSlot] using hp
      have hne : g ≠ f := by intro h; subst h; simp at hgf
      have : ((Scope.procCaller f).frame? == some g) = false := by
        simp [Scope.frame?]; intro h; exact hne h.symm
      rw [this, Bool.false_or] at hr'
      exact hr'
    | arena pos => exact hr
  | enterLoop f l hFrame =>
    refine rescope_preserves inv _ ?_ ⟨Nat.le_refl _, inv.marksOK⟩
    intro st hr
    cases st with
    | heap => exact True.intro
    | stack g site => exact frameLive_push _ hr
    | arena pos => exact hr
  | loopNext f l m rest hTop hEnvDead hCellDead =>
    have hm : m ≤ s.arenaTop ∧ MarksOK rest m := by
      have := inv.marksOK; rw [hTop] at this; exact this
    have hm' : MarksOK s.scopes m := by rw [hTop]; exact ⟨Nat.le_refl _, hm.2⟩
    refine teardown_preserves inv _ _ _ ?_ hm' hEnvDead hCellDead
    intro st hp hr
    cases st with
    | heap => exact True.intro
    | stack g site => exact hr
    | arena pos =>
      have : ¬ m ≤ pos := by simpa [isArenaFrom] using hp
      show pos < m
      omega
  | exitLoop f l m rest hTop hEnvDead hCellDead =>
    have hm : m ≤ s.arenaTop ∧ MarksOK rest m := by
      have := inv.marksOK; rw [hTop] at this; exact this
    refine teardown_preserves inv _ _ _ ?_ hm.2 hEnvDead hCellDead
    intro st hp hr
    cases st with
    | heap => exact True.intro
    | stack g site =>
      have hr' : frameLive s.scopes g = true := hr
      rw [hTop, frameLive_cons] at hr'
      exact hr'
    | arena pos =>
      have : ¬ m ≤ pos := by simpa [isArenaFrom] using hp
      show pos < m
      omega

/-- Every run preserves `StateInvariant`. -/
theorem run_preserves_invariant {s s' : RegionState} {tr : List Action}
    (hRun : Run s tr s') (inv : StateInvariant s) : StateInvariant s' := by
  induction hRun with
  | nil => exact inv
  | cons hStep _ ih => exact ih (step_preserves_invariant inv hStep)

/-- Every state reachable from `initState` satisfies `StateInvariant`. -/
theorem reachable_invariant {s : RegionState} {tr : List Action}
    (hReach : Run initState tr s) : StateInvariant s :=
  run_preserves_invariant hReach initState_invariant

/-! ### Consequences for reachable states -/

/-- No use-after-free read: in a reachable state every `read` step returns the payload
    of a live cell in active storage. The `readStale` rule never fires. -/
theorem read_returns_live_payload {s s' : RegionState} {tr : List Action} {dst src : Nat}
    (hReach : Run initState tr s) (hStep : Step s (.read dst src) s') :
    ∃ a c, s.env src = some (.ptr a) ∧ s.store a = some c ∧ c.live = true ∧
      RegionLive s c.storage ∧ s' = { s with env := envSet s.env dst (some c.val) } := by
  have inv := reachable_invariant hReach
  cases hStep with
  | read _ _ a c hEnv hCell hLive hRegion => exact ⟨a, c, hEnv, hCell, hLive, hRegion, rfl⟩
  | readStale _ _ a garbage hEnv hStale => exact absurd (inv.liveEnv src a hEnv) hStale

/-- In a reachable state every live cell's interior pointer targets a live cell in
    active storage. -/
theorem no_dangling_interior_ptr {s : RegionState} {tr : List Action}
    (hReach : Run initState tr s) {a child : Nat} {c : Cell}
    (hCell : s.store a = some c) (hLive : c.live = true) (hPtr : c.val = .ptr child) :
    CellValid s child :=
  (reachable_invariant hReach).liveChildren a c child hCell hLive hPtr

/-- Closure (S4): in a reachable state a live stack or arena cell never points to a
    heap cell, so releasing it in bulk cannot drop the last reference to a counted object.
    This restates the `hClosure` premise of `allocBox` as a state property. -/
theorem promoted_cell_holds_no_heap_ptr {s : RegionState} {tr : List Action}
    (hReach : Run initState tr s) {a child : Nat} {c : Cell}
    (hCell : s.store a = some c) (hLive : c.live = true)
    (hNonHeap : c.storage ≠ .heap) (hPtr : c.val = .ptr child) :
    ∃ cc, s.store child = some cc ∧ cc.storage ≠ .heap :=
  (reachable_invariant hReach).arenaClosure a c child hCell hLive hNonHeap hPtr

/-- In a reachable state a refcount step targets a live heap cell and changes only
    that cell's refcount traffic. Liveness is derived from the invariant; heap storage
    is the `hHeap` premise of the `rc` rule. -/
theorem rc_step_targets_live_heap {s s' : RegionState} {tr : List Action} {x : Nat}
    (hReach : Run initState tr s) (hStep : Step s (.rc x) s') :
    ∃ a c, s.env x = some (.ptr a) ∧ s.store a = some c ∧ c.live = true ∧
      c.storage = .heap ∧ s'.rcOps a = s.rcOps a + 1 ∧
      ∀ k, k ≠ a → s'.rcOps k = s.rcOps k := by
  have inv := reachable_invariant hReach
  cases hStep with
  | rc _ a c hEnv hCell hHeap =>
    rcases inv.liveEnv x a hEnv with ⟨c', hc', hl', _⟩
    rw [hCell] at hc'
    cases hc'
    refine ⟨a, c, hEnv, hCell, hl', hHeap, ?_, ?_⟩
    · show (if a == a then s.rcOps a + 1 else s.rcOps a) = s.rcOps a + 1
      simp
    · intro k hk
      have hb : (k == a) = false := beq_false_of_ne hk
      show (if k == a then s.rcOps a + 1 else s.rcOps k) = s.rcOps k
      rw [hb]; rfl

/-- S3 as a state property: in a reachable state no refcount operation has ever been
    executed on a stack or arena cell. -/
theorem promoted_cells_see_no_rc_traffic {s : RegionState} {tr : List Action}
    (hReach : Run initState tr s) {a : Nat} {c : Cell}
    (hCell : s.store a = some c) (hNonHeap : c.storage ≠ .heap) :
    s.rcOps a = 0 := by
  by_cases h : s.rcOps a = 0
  · exact h
  · rcases (reachable_invariant hReach).rcOnlyHeap a h with ⟨c', hc', hh⟩
    rw [hCell] at hc'
    cases hc'
    exact absurd hh hNonHeap

/-- In a reachable state at most one live cell occupies any stack slot. -/
theorem stack_slot_unique_occupancy {s : RegionState} {tr : List Action}
    (hReach : Run initState tr s) {a1 a2 f site : Nat} {c1 c2 : Cell}
    (h1 : s.store a1 = some c1) (h2 : s.store a2 = some c2)
    (hl1 : c1.live = true) (hl2 : c2.live = true)
    (hs1 : c1.storage = .stack f site) (hs2 : c2.storage = .stack f site) :
    a1 = a2 :=
  (reachable_invariant hReach).slotUnique a1 a2 c1 c2 h1 h2 hl1 hl2
    (hs1.trans hs2.symm) (by rw [hs1]; intro h; cases h)

/-- In a reachable state live arena cells never overlap: at most one occupies any
    bump position, and every one of them is below the cursor. -/
theorem arena_cells_disjoint_below_cursor {s : RegionState} {tr : List Action}
    (hReach : Run initState tr s) {a1 a2 pos : Nat} {c1 c2 : Cell}
    (h1 : s.store a1 = some c1) (h2 : s.store a2 = some c2)
    (hl1 : c1.live = true) (hl2 : c2.live = true)
    (hs1 : c1.storage = .arena pos) (hs2 : c2.storage = .arena pos) :
    a1 = a2 ∧ pos < s.arenaTop := by
  have inv := reachable_invariant hReach
  refine ⟨inv.slotUnique a1 a2 c1 c2 h1 h2 hl1 hl2 (hs1.trans hs2.symm)
    (by rw [hs1]; intro h; cases h), ?_⟩
  have hr := inv.liveRegion a1 c1 h1 hl1
  rw [hs1] at hr
  exact hr

/-- Marks are nested: in a reachable state the scope stack's marks are ordered and at
    most the cursor, so a reset never moves the cursor up. -/
theorem marks_nested {s : RegionState} {tr : List Action}
    (hReach : Run initState tr s) : MarksOK s.scopes s.arenaTop :=
  (reachable_invariant hReach).marksOK

/-! ### What the scope-exit steps release -/

/-- Leaving an own-region activation resets the arena to the activation's mark:
    the callee scope is popped, the cursor returns to the mark (which is at most the
    old cursor), every cell in the callee's stack slots or at or above the mark is
    dead afterwards, every other cell is untouched, and every local still points to
    a valid cell. -/
theorem own_region_return_resets_to_mark {s s' : RegionState} {f m : Nat}
    {rest : List Scope} (inv : StateInvariant s)
    (hTop : s.scopes = .procOwn f m :: rest) (hStep : Step s (.ret f) s') :
    s'.scopes = rest ∧ s'.arenaTop = m ∧ m ≤ s.arenaTop ∧
    (∀ a c, s'.store a = some c → isFrameOrArenaFrom f m c.storage = true → c.live = false) ∧
    (∀ a c, s.store a = some c → isFrameOrArenaFrom f m c.storage = false →
      s'.store a = some c) ∧
    (∀ x a, s'.env x = some (.ptr a) → CellValid s' a) := by
  have inv' := step_preserves_invariant inv hStep
  have hm : m ≤ s.arenaTop ∧ MarksOK rest m := by
    have := inv.marksOK; rw [hTop] at this; exact this
  cases hStep with
  | retOwn _ m' rest' hTop' hEnvDead hCellDead =>
    rw [hTop] at hTop'
    cases hTop'
    exact ⟨rfl, rfl, hm.1,
      fun a c hc hp => storeKillWhere_killed hc hp,
      fun a c hc hp => storeKillWhere_preserve hc hp,
      inv'.liveEnv⟩
  | retCaller _ rest' hTop' hEnvDead hCellDead =>
    rw [hTop] at hTop'
    cases hTop'

/-- Leaving a caller-region activation does NOT reset the arena: the callee scope is
    popped and its stack slots die, but the cursor is unchanged and every arena cell
    (in particular whatever the callee allocated for its caller) is untouched and every
    local still points to a valid cell. Those cells are released later by the reset of
    the scope that owns the mark below them. -/
theorem caller_region_return_keeps_arena {s s' : RegionState} {f : Nat}
    {rest : List Scope} (inv : StateInvariant s)
    (hTop : s.scopes = .procCaller f :: rest) (hStep : Step s (.ret f) s') :
    s'.scopes = rest ∧ s'.arenaTop = s.arenaTop ∧
    (∀ a c, s'.store a = some c → isFrameSlot f c.storage = true → c.live = false) ∧
    (∀ a c pos, s.store a = some c → c.storage = .arena pos → s'.store a = some c) ∧
    (∀ x a, s'.env x = some (.ptr a) → CellValid s' a) := by
  have inv' := step_preserves_invariant inv hStep
  cases hStep with
  | retOwn _ m' rest' hTop' hEnvDead hCellDead =>
    rw [hTop] at hTop'
    cases hTop'
  | retCaller _ rest' hTop' hEnvDead hCellDead =>
    rw [hTop] at hTop'
    cases hTop'
    exact ⟨rfl, rfl,
      fun a c hc hp => storeKillWhere_killed hc hp,
      fun a c pos hc hst => storeKillWhere_preserve hc (by rw [hst]; rfl),
      inv'.liveEnv⟩

/-- A loop backedge resets the arena to the loop's mark and keeps the loop open:
    the cursor returns to the mark (at most the old cursor), every arena cell at or
    above the mark is dead afterwards, and every other cell is untouched. -/
theorem loop_backedge_resets_to_mark {s s' : RegionState} {f l m : Nat}
    {rest : List Scope} (inv : StateInvariant s)
    (hTop : s.scopes = .loop f l m :: rest) (hStep : Step s (.loopNext f l) s') :
    s'.scopes = s.scopes ∧ s'.arenaTop = m ∧ m ≤ s.arenaTop ∧
    (∀ a c, s'.store a = some c → isArenaFrom m c.storage = true → c.live = false) ∧
    (∀ a c, s.store a = some c → isArenaFrom m c.storage = false → s'.store a = some c) := by
  have hm : m ≤ s.arenaTop ∧ MarksOK rest m := by
    have := inv.marksOK; rw [hTop] at this; exact this
  cases hStep with
  | loopNext _ _ m' rest' hTop' hEnvDead hCellDead =>
    rw [hTop] at hTop'
    cases hTop'
    exact ⟨rfl, rfl, hm.1,
      fun a c hc hp => storeKillWhere_killed hc hp,
      fun a c hc hp => storeKillWhere_preserve hc hp⟩

/-! ## Part 4: Agreement with the all-heap reference interpreter -/

private theorem erase_kill (st : Nat → Option Cell) (p : CellStorage → Bool) :
    (fun a => (storeKillWhere st p a).map (fun c => c.val)) =
    (fun a => (st a).map (fun c => c.val)) := by
  funext a
  unfold storeKillWhere
  cases h : st a with
  | none => rfl
  | some c => cases hp : p c.storage <;> simp [hp]

private theorem erase_teardown (s : RegionState) (p : CellStorage → Bool)
    (scopes' : List Scope) (top' : Nat) :
    eraseState (teardown s p scopes' top') = eraseState s := by
  have h := erase_kill s.store p
  simp only [eraseState, teardown]
  rw [h]

private theorem erase_pureAlloc (s : RegionState) (dst : Nat) (st : CellStorage) (v : Val) :
    eraseState (pureAlloc s dst st v) = heapAlloc (eraseState s) dst v := by
  simp only [eraseState, pureAlloc, heapAlloc]
  congr 1
  funext a
  simp only [storeSet]
  by_cases h : (a == s.nextAddr) = true
  · simp [h]
  · simp [h]

private theorem erase_allocInto (s : RegionState) (dst : Nat) (st : CellStorage) (v : Val) :
    eraseState (allocInto s dst st v) = heapAlloc (eraseState s) dst v := by
  unfold allocInto
  rw [erase_pureAlloc, erase_teardown]

/-- Single-step agreement: from a state satisfying the invariant, every step of the
    promoted machine is the step the reference interpreter takes on the same action,
    up to erasure. The invariant is needed: without it `readStale` breaks agreement
    (see `unguarded_reset_breaks_agreement`). -/
theorem step_simulates_heap {s s' : RegionState} {act : Action}
    (inv : StateInvariant s) (hStep : Step s act s') :
    heapNext (eraseState s) act = some (eraseState s') := by
  cases hStep with
  | allocScalar dst n site d st hPlace hEnvDead hCellDead =>
    rw [erase_allocInto]; rfl
  | allocBox dst src child site d st hPlace hSrc hClosure hEnvDead hCellDead =>
    rw [erase_allocInto]
    have h1 : (eraseState s).env src = some (.ptr child) := hSrc
    simp only [heapNext, h1]
  | const dst n => rfl
  | copy dst src => rfl
  | kill x => rfl
  | read dst src a c hEnv hCell hLive hRegion =>
    have h1 : (eraseState s).env src = some (.ptr a) := hEnv
    have h2 : (eraseState s).store a = some c.val := by
      show (s.store a).map (fun c => c.val) = some c.val
      rw [hCell]; rfl
    simp only [heapNext, h1, h2]
    rfl
  | readStale dst src a garbage hEnv hStale =>
    exact absurd (inv.liveEnv src a hEnv) hStale
  | rc x a c hEnv hCell hHeap =>
    have h1 : (eraseState s).env x = some (.ptr a) := hEnv
    simp only [heapNext, h1]
    rfl
  | enterProcOwn f hFresh => rfl
  | enterProcCaller f hFresh => rfl
  | retOwn f m rest hTop hEnvDead hCellDead => rw [erase_teardown]; rfl
  | retCaller f rest hTop hEnvDead hCellDead => rw [erase_teardown]; rfl
  | enterLoop f l hFrame => rfl
  | loopNext f l m rest hTop hEnvDead hCellDead => rw [erase_teardown]; rfl
  | exitLoop f l m rest hTop hEnvDead hCellDead => rw [erase_teardown]; rfl

/-- Run agreement: the reference interpreter executes the whole action list of any
    promoted run without getting stuck and ends in the erased promoted state. -/
theorem run_simulates_heap {s s' : RegionState} {tr : List Action}
    (hRun : Run s tr s') (inv : StateInvariant s) :
    heapRun (eraseState s) tr = some (eraseState s') := by
  induction hRun with
  | nil => rfl
  | cons hStep _ ih =>
    simp only [heapRun, step_simulates_heap inv hStep]
    exact ih (step_preserves_invariant inv hStep)

/-- Storage class is unobservable: for every run of the promoted machine from the
    initial state, running the SAME actions with every allocation on the heap and
    nothing ever freed yields the same locals, the same payload at every address and
    the same refcount traffic. `heapRun` is a function, so that reference result is
    unique. -/
theorem promoted_observable_equiv {s : RegionState} {tr : List Action}
    (hReach : Run initState tr s) :
    heapRun heapInit tr = some (eraseState s) :=
  run_simulates_heap hReach initState_invariant

/-! ### Regression theorems: the agreement statement is not vacuous -/

/-- One reference step never lowers `nextAddr` and never frees or rewrites an
    allocated cell. -/
theorem heap_cells_persist {h h' : HeapState} {act : Action}
    (hStep : heapNext h act = some h') :
    h.nextAddr ≤ h'.nextAddr ∧ ∀ a, a < h.nextAddr → h'.store a = h.store a := by
  have hAlloc : ∀ dst v, h.nextAddr ≤ (heapAlloc h dst v).nextAddr ∧
      ∀ a, a < h.nextAddr → (heapAlloc h dst v).store a = h.store a := by
    intro dst v
    refine ⟨Nat.le_succ _, ?_⟩
    intro a ha
    show (if a == h.nextAddr then some v else h.store a) = h.store a
    have hb : (a == h.nextAddr) = false := beq_false_of_ne (by omega)
    rw [hb]; rfl
  have hSame : h.nextAddr ≤ h.nextAddr ∧ ∀ a, a < h.nextAddr → h.store a = h.store a :=
    ⟨Nat.le_refl _, fun _ _ => rfl⟩
  cases act with
  | allocScalar dst n d site =>
    cases hStep; exact hAlloc dst _
  | allocBox dst src d site =>
    simp only [heapNext] at hStep
    split at hStep
    · cases hStep; exact hAlloc dst _
    · cases hStep
  | const dst n => cases hStep; exact hSame
  | copy dst src => cases hStep; exact hSame
  | kill x => cases hStep; exact hSame
  | read dst src =>
    simp only [heapNext] at hStep
    split at hStep
    · split at hStep
      · cases hStep; exact hSame
      · cases hStep
    · cases hStep
  | rc x =>
    simp only [heapNext] at hStep
    split at hStep
    · cases hStep; exact hSame
    · cases hStep
  | enterProc f own => cases hStep; exact hSame
  | ret f => cases hStep; exact hSame
  | enterLoop f l => cases hStep; exact hSame
  | loopNext f l => cases hStep; exact hSame
  | exitLoop f l => cases hStep; exact hSame

/-- No reference run ever frees or rewrites an allocated cell, whatever the actions. -/
theorem heap_run_cells_persist :
    ∀ (tr : List Action) {h h' : HeapState}, heapRun h tr = some h' →
      h.nextAddr ≤ h'.nextAddr ∧ ∀ a, a < h.nextAddr → h'.store a = h.store a
  | [], h, h', hRun => by
      cases hRun
      exact ⟨Nat.le_refl _, fun _ _ => rfl⟩
  | act :: rest, h, h', hRun => by
      simp only [heapRun] at hRun
      split at hRun
      · rename_i h1 hStep
        have h1p := heap_cells_persist hStep
        have h2p := heap_run_cells_persist rest hRun
        refine ⟨Nat.le_trans h1p.1 h2p.1, ?_⟩
        intro a ha
        rw [h2p.2 a (Nat.lt_of_lt_of_le ha h1p.1), h1p.2 a ha]
      · cases hRun

/-- A reference read returns exactly the stored payload. -/
theorem heap_read_exact {h h' : HeapState} {dst src a : Nat} {v : Val}
    (hStep : heapNext h (.read dst src) = some h')
    (hEnv : h.env src = some (.ptr a)) (hCell : h.store a = some v) :
    h' = { h with env := envSet h.env dst (some v) } := by
  simp only [heapNext, hEnv, hCell] at hStep
  exact (Option.some.inj hStep).symm

/-- A read that binds anything other than the stored payload is not a reference step:
    the reference interpreter does not "simulate" a stale or corrupted read. -/
theorem stale_read_not_simulated {s : RegionState} {dst src a : Nat} {c : Cell} {v' : Val}
    (hEnv : s.env src = some (.ptr a)) (hCell : s.store a = some c) (hNe : v' ≠ c.val) :
    heapNext (eraseState s) (.read dst src) ≠
      some (eraseState { s with env := envSet s.env dst (some v') }) := by
  intro h
  have h2 : (eraseState s).store a = some c.val := by
    show (s.store a).map (fun c => c.val) = some c.val
    rw [hCell]; rfl
  have h3 := heap_read_exact h hEnv h2
  have h4 : (some v' : Option Val) = some c.val := by
    have := congrFun (congrArg HeapState.env h3) dst
    simpa [eraseState, envSet] using this
  exact hNe (Option.some.inj h4)

/-! ### A concrete unguarded reset -/

/-- A reachable state: activation 0 with its own region, loop 0 open, and one arena
    cell (address 0, payload 7) that local 0 points to. -/
def witnessGood : RegionState :=
  allocInto { initState with scopes := [.loop 0 0 0, .procOwn 0 0] } 0 (.arena 0) (.scalar 7)

/-- `witnessGood` after the state change of `loopNext` applied WITHOUT its release
    premises: local 0 still points at the arena cell that the reset released. -/
def witnessBad : RegionState :=
  teardown witnessGood (isArenaFrom 0) witnessGood.scopes 0

/-- `witnessGood` is reachable. -/
theorem witnessGood_reachable :
    Run initState
      [.enterProc 0 true, .enterLoop 0 0, .allocScalar 0 7 (.loopIterArena 0) 0]
      witnessGood := by
  refine Run.cons (Step.enterProcOwn initState 0 rfl) ?_
  refine Run.cons (Step.enterLoop _ 0 0 rfl) ?_
  refine Run.cons
    (Step.allocScalar _ 0 7 0 (.loopIterArena 0) (.arena 0) rfl ?_ ?_) (Run.nil _)
  · intro x a c _ _; rfl
  · intro pa cp a c _ _ _ _ _; rfl

/-- Dropping the release premises is observable. From the reachable `witnessGood`:
    the `loopNext` premise fails; applying the reset anyway (`witnessBad`) breaks the
    invariant; the promoted machine can then take a stale read that binds 8 where the
    cell held 7; and the reference interpreter does not take that step. So the
    invariant hypothesis of `step_simulates_heap` cannot be dropped, and the agreement
    theorems are false for a machine whose resets are unguarded. -/
theorem unguarded_reset_breaks_agreement :
    ¬ NoLocalInto witnessGood (isArenaFrom 0) ∧
    ¬ StateInvariant witnessBad ∧
    Step witnessBad (.read 1 0)
      { witnessBad with env := envSet witnessBad.env 1 (some (.scalar 8)) } ∧
    heapNext (eraseState witnessBad) (.read 1 0) ≠
      some (eraseState { witnessBad with env := envSet witnessBad.env 1 (some (.scalar 8)) }) := by
  have hEnv : witnessBad.env 0 = some (.ptr 0) := rfl
  have hCell : witnessBad.store 0 =
      some { storage := .arena 0, live := false, val := .scalar 7 } := rfl
  have hStale : ¬ CellValid witnessBad 0 := by
    intro ⟨c, hc, hl, _⟩
    rw [hCell] at hc
    cases hc
    cases hl
  refine ⟨?_, ?_, Step.readStale witnessBad 1 0 0 (.scalar 8) hEnv hStale, ?_⟩
  · intro h
    have h0 := h 0 0 { storage := .arena 0, live := true, val := .scalar 7 } rfl rfl
    cases h0
  · intro inv
    exact hStale (inv.liveEnv 0 0 hEnv)
  · exact stale_read_not_simulated hEnv hCell (by intro h; cases h)

end RocArena
