/-
  RocArena.Theorems:
  Mechanized Lean 4 soundness proofs for Roc's scoped stack/arena inference and
  bump allocator (`src/lir/escape_arena.zig` and `src/builtins/scoped_arena.zig`).

  Zero `sorry`, zero custom axioms. Covers:
    1. Escape 2-bit join-semilattice algebraic laws.
    2. Bump-arena alignment and `ScopedArena.allocSlow` exact padding arithmetic.
    3. Small-step operational soundness (S1-S5):
       - `initState_invariant`
       - `step_preserves_invariant`
       - `multistep_preserves_invariant`
       - `no_uaf_on_live_deref`
       - `no_dangling_interior_ptr`
       - `no_interior_heap_leak_on_teardown`
       - `no_rc_op_on_non_heap`
       - `caller_arena_return_survives_teardown`
       - `stack_slot_unique_occupancy`
    4. Value-preserving simulation against the all-heap reference machine:
       - `step_simulates_heap`
       - `multistep_simulates_heap`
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

/-! ## Part 2: Bump-Arena Alignment and Exact Slab Capacity Arithmetic -/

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

/-- Fast-path invariant of `ScopedArena.alloc`: when `aligned + size ≤ endPos`,
    the returned slice `[aligned, aligned + size)` is aligned, lies inside
    `[cursor, endPos]`, and advances the cursor monotonically. -/
theorem fast_path_in_bounds (cursor endPos size align : Nat)
    (hAlign : align > 0)
    (hFit : alignUp cursor align + size ≤ endPos) :
    cursor ≤ alignUp cursor align ∧
    align ∣ alignUp cursor align ∧
    alignUp cursor align + size ≤ endPos ∧
    cursor ≤ alignUp cursor align + size := by
  have hge := alignUp_ge cursor align hAlign
  exact ⟨hge, alignUp_dvd cursor align hAlign, hFit, by omega⟩

/-- Exact padding bound of `ScopedArena.allocSlow` (Review #1 C1 invariant):
    When a slab's payload starts at a multiple of `slabAlign` (`slabAlign ∣ payloadStart`)
    and `slabAlign ∣ align` with `0 < slabAlign ≤ align`, alignment padding never exceeds
    `align - slabAlign`. -/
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

/-- Consequence for `ScopedArena.allocSlow`: allocating a slab with payload size
    `size + (align - slabAlign)` is ALWAYS sufficient to place an aligned `size`-byte
    object at `alignUp payloadStart align`. -/
theorem slow_path_slab_capacity_sufficient (payloadStart slabAlign align size : Nat)
    (hs : slabAlign > 0) (hsa : slabAlign ≤ align)
    (hStart : slabAlign ∣ payloadStart) (hAlign : slabAlign ∣ align) :
    alignUp payloadStart align + size ≤ payloadStart + (size + (align - slabAlign)) := by
  have hpad := slow_path_max_pad_sufficient payloadStart slabAlign align hs hsa hStart hAlign
  omega

/-! ## Part 3: Small-Step Operational Soundness (Invariants S1-S5) -/

/-- The initial empty machine satisfies `StateInvariant`. -/
theorem initState_invariant : StateInvariant initState := by
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro a c h; simp [initState] at h
  · intro x a h; simp [initState] at h
  · intro a c child h; simp [initState] at h
  · intro a c child h; simp [initState] at h
  · intro a1 a2 c1 c2 f site h; simp [initState] at h

/-- Lookup lemma for `storeKillWhere`. -/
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

/-- Forward lookup lemma for `storeKillWhere` when `p` is false. -/
private theorem storeKillWhere_preserve {st : Nat → Option Cell} {p : CellStorage → Bool}
    {a : Nat} {c : Cell} (h : st a = some c) (hp : p c.storage = false) :
    storeKillWhere st p a = some c := by
  simp [storeKillWhere, h, hp]

/-- Lookup lemma for `killStackIfNeeded`. -/
private theorem killStackIfNeeded_some {st : CellStorage} {store : Nat → Option Cell}
    {a : Nat} {c : Cell} (h : killStackIfNeeded st store a = some c) :
    ∃ c0, store a = some c0 ∧ c.storage = c0.storage ∧ c.val = c0.val ∧
      (c.live = true → c0.live = true ∧ ∀ f site, st = .stack f site → c0.storage ≠ .stack f site) := by
  cases st with
  | stack f site =>
    unfold killStackIfNeeded at h
    rcases storeKillWhere_some h with ⟨c0, h0, hst, hval, hlive⟩
    refine ⟨c0, h0, hst, hval, ?_⟩
    intro hl
    rcases hlive hl with ⟨hl0, hpf⟩
    refine ⟨hl0, ?_⟩
    intro f' site' heq
    cases heq
    intro hcs
    rw [hcs] at hpf
    simp [isStackSlot] at hpf
  | heap =>
    exact ⟨c, h, rfl, rfl, fun hl => ⟨hl, fun _ _ heq => by cases heq⟩⟩
  | procArena r =>
    exact ⟨c, h, rfl, rfl, fun hl => ⟨hl, fun _ _ heq => by cases heq⟩⟩
  | loopArena f l =>
    exact ⟨c, h, rfl, rfl, fun hl => ⟨hl, fun _ _ heq => by cases heq⟩⟩

/-- Forward preservation for `killStackIfNeeded` when a cell is not in the reused stack slot. -/
private theorem killStackIfNeeded_preserve {st : CellStorage} {store : Nat → Option Cell}
    {a : Nat} {c : Cell} (h : store a = some c)
    (hne : ∀ f site, st = .stack f site → c.storage ≠ .stack f site) :
    killStackIfNeeded st store a = some c := by
  cases st with
  | stack f site =>
    unfold killStackIfNeeded
    apply storeKillWhere_preserve h
    have hns := hne f site rfl
    cases hcs : c.storage with
    | stack f' site' =>
      simp [isStackSlot]
      intro hf hsite
      subst hf; subst hsite
      exact hns hcs
    | heap => rfl
    | procArena _ => rfl
    | loopArena _ _ => rfl
  | heap => exact h
  | procArena _ => exact h
  | loopArena _ _ => exact h

/-- Helper: `storeSet` at a different address reads the underlying store. -/
private theorem storeSet_ne {store : Nat → Option Cell} {a k : Nat} {c : Cell}
    (hne : k ≠ a) : storeSet store a c k = store k := by
  unfold storeSet
  have hb : (k == a) = false := beq_false_of_ne hne
  simp [hb]

/-- Helper: `storeSet` at the updated address returns `some c`. -/
private theorem storeSet_eq {store : Nat → Option Cell} {a : Nat} {c : Cell} :
    storeSet store a c a = some c := by
  simp [storeSet]

/-- Helper: `RegionLive` after `procReturn` / `tailCallTeardown` for surviving regions. -/
private theorem regionLive_after_frame_teardown {s : RegionState} {f ownR : Nat}
    {st : CellStorage} (hLive : RegionLive s st)
    (hKeep : isFrameOrOwnArena f ownR st = false)
    {s' : RegionState}
    (hFrames : s'.liveFrames = fun f' => if f' == f then false else s.liveFrames f')
    (hProc : s'.liveProcArenas = fun r' => if r' == ownR then false else s.liveProcArenas r')
    (hLoop : s'.liveLoopArenas = fun f' l' => if f' == f then false else s.liveLoopArenas f' l') :
    RegionLive s' st := by
  cases st with
  | heap => trivial
  | stack f' site' =>
    simp [isFrameOrOwnArena] at hKeep
    simp [RegionLive, hFrames, hKeep]
    exact hLive
  | procArena r' =>
    simp [isFrameOrOwnArena] at hKeep
    simp [RegionLive, hProc, hKeep]
    exact hLive
  | loopArena f' l' =>
    simp [isFrameOrOwnArena] at hKeep
    rcases hLive with ⟨hf, hl⟩
    simp [RegionLive, hFrames, hLoop, hKeep]
    exact ⟨hf, hl⟩

/-- Helper: `isStackSlot` is false whenever storage differs from `.stack f site`. -/
private theorem isStackSlot_false_of_ne {f site : Nat} {st : CellStorage}
    (hne : st ≠ .stack f site) : isStackSlot f site st = false := by
  cases st with
  | stack f' site' =>
    simp only [isStackSlot]
    cases hf : (f' == f) with
    | false => rfl
    | true =>
      cases hs : (site' == site) with
      | false => rfl
      | true =>
        have h1 := eq_of_beq hf
        have h2 := eq_of_beq hs
        subst h1; subst h2; exact absurd rfl hne
  | heap => rfl
  | procArena _ => rfl
  | loopArena _ _ => rfl

/-- Helper: `isLoopArena` is false whenever storage differs from `.loopArena f l`. -/
private theorem isLoopArena_false_of_ne {f l : Nat} {st : CellStorage}
    (hne : st ≠ .loopArena f l) : isLoopArena f l st = false := by
  cases st with
  | loopArena f' l' =>
    simp only [isLoopArena]
    cases hf : (f' == f) with
    | false => rfl
    | true =>
      cases hl : (l' == l) with
      | false => rfl
      | true =>
        have h1 := eq_of_beq hf
        have h2 := eq_of_beq hl
        subst h1; subst h2; exact absurd rfl hne
  | heap => rfl
  | stack _ _ => rfl
  | procArena _ => rfl

/-- MAIN PRESERVATION THEOREM: every admitted step preserves all 5 safety invariants
    (S1 frame-lifetime, S2 proc-arena lifetime, S3 loop-arena & stack-slot boundary
    deadness, S4 arena closure / zero interior heap leaks, S5 caller-arena return). -/
theorem step_preserves_invariant {s s' : RegionState}
    (inv : StateInvariant s) (hStep : Step s s') : StateInvariant s' := by
  cases hStep with
  | allocScalar dst n st hReg hStackDeadEnv hStackDeadChild =>
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    -- 1. freshBounds
    · intro a c hget
      dsimp only at hget ⊢
      by_cases ha : a = s.nextAddr
      · omega
      · rw [storeSet_ne ha] at hget
        rcases killStackIfNeeded_some hget with ⟨c0, h0, _, _, _⟩
        have hlt := inv.freshBounds a c0 h0
        omega
    -- 2. liveEnv
    · intro x a henv
      dsimp only at henv ⊢
      unfold envSet at henv
      by_cases hx : x = dst
      · subst hx
        simp at henv
        subst henv
        exact ⟨{ storage := st, live := true, val := .scalar n }, storeSet_eq, rfl, hReg⟩
      · have hxb : (x == dst) = false := beq_false_of_ne hx
        simp [hxb] at henv
        rcases inv.liveEnv x a henv with ⟨c0, h0, hl0, hr0⟩
        have hlt := inv.freshBounds a c0 h0
        have hne : a ≠ s.nextAddr := by omega
        refine ⟨c0, ?_, hl0, hr0⟩
        dsimp only
        rw [storeSet_ne hne]
        exact killStackIfNeeded_preserve h0 (fun f site hst => hStackDeadEnv f site x a c0 hst henv h0)
    -- 3. liveChildren
    · intro a c child hget hlive hval
      dsimp only at hget ⊢
      by_cases ha : a = s.nextAddr
      · subst ha
        rw [storeSet_eq] at hget
        cases hget
        cases hval
      · rw [storeSet_ne ha] at hget
        rcases killStackIfNeeded_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
        rcases hlive0 hlive with ⟨hl0, hnotStack⟩
        rw [hval0] at hval
        rcases inv.liveChildren a c0 child h0 hl0 hval with ⟨cc, hcc, hcl, hcr⟩
        have hlt := inv.freshBounds child cc hcc
        have hne : child ≠ s.nextAddr := by omega
        refine ⟨cc, ?_, hcl, hcr⟩
        dsimp only
        rw [storeSet_ne hne]
        exact killStackIfNeeded_preserve hcc
          (fun f site hst => hStackDeadChild f site a c0 child cc hst h0 hl0 (hnotStack f site hst) hval hcc)
    -- 4. arenaClosure
    · intro a c child hget hlive hnonheap hval
      dsimp only at hget ⊢
      by_cases ha : a = s.nextAddr
      · subst ha
        rw [storeSet_eq] at hget
        cases hget
        cases hval
      · rw [storeSet_ne ha] at hget
        rcases killStackIfNeeded_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
        rcases hlive0 hlive with ⟨hl0, hnotStack⟩
        rw [hval0] at hval
        rw [hst0] at hnonheap
        rcases inv.arenaClosure a c0 child h0 hl0 hnonheap hval with ⟨cc, hcc, hccnh⟩
        have hlt := inv.freshBounds child cc hcc
        have hne : child ≠ s.nextAddr := by omega
        rcases inv.liveChildren a c0 child h0 hl0 hval with ⟨cc', hcc', _, _⟩
        rw [hcc] at hcc'; cases hcc'
        refine ⟨cc, ?_, hccnh⟩
        rw [storeSet_ne hne]
        exact killStackIfNeeded_preserve hcc
          (fun f site hst => hStackDeadChild f site a c0 child cc hst h0 hl0 (hnotStack f site hst) hval hcc)
    -- 5. stackSlotUnique
    · intro a1 a2 c1 c2 f site h1 h2 hl1 hl2 hs1 hs2
      dsimp only at h1 h2
      by_cases ha1 : a1 = s.nextAddr <;> by_cases ha2 : a2 = s.nextAddr
      · omega
      · subst ha1
        rw [storeSet_eq] at h1; cases h1
        rw [storeSet_ne ha2] at h2
        rcases killStackIfNeeded_some h2 with ⟨c20, _, hst2, _, hlive2⟩
        rcases hlive2 hl2 with ⟨_, hnotStack⟩
        exact absurd (hst2 ▸ hs2) (hnotStack f site hs1)
      · subst ha2
        rw [storeSet_eq] at h2; cases h2
        rw [storeSet_ne ha1] at h1
        rcases killStackIfNeeded_some h1 with ⟨c10, _, hst1, _, hlive1⟩
        rcases hlive1 hl1 with ⟨_, hnotStack⟩
        exact absurd (hst1 ▸ hs1) (hnotStack f site hs2)
      · rw [storeSet_ne ha1] at h1
        rw [storeSet_ne ha2] at h2
        rcases killStackIfNeeded_some h1 with ⟨c10, h10, hst1, _, hlive1⟩
        rcases killStackIfNeeded_some h2 with ⟨c20, h20, hst2, _, hlive2⟩
        exact inv.stackSlotUnique a1 a2 c10 c20 f site h10 h20
          (hlive1 hl1).1 (hlive2 hl2).1 (hst1 ▸ hs1) (hst2 ▸ hs2)

  | allocContainer dst child st hReg hChild hClosure hStackDeadEnv hStackDeadChild =>
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    -- 1. freshBounds
    · intro a c hget
      dsimp only at hget ⊢
      by_cases ha : a = s.nextAddr
      · omega
      · rw [storeSet_ne ha] at hget
        rcases killStackIfNeeded_some hget with ⟨c0, h0, _, _, _⟩
        have hlt := inv.freshBounds a c0 h0
        omega
    -- 2. liveEnv
    · intro x a henv
      dsimp only at henv ⊢
      unfold envSet at henv
      by_cases hx : x = dst
      · subst hx
        simp at henv
        subst henv
        exact ⟨{ storage := st, live := true, val := .ptr child }, storeSet_eq, rfl, hReg⟩
      · have hxb : (x == dst) = false := beq_false_of_ne hx
        simp [hxb] at henv
        rcases inv.liveEnv x a henv with ⟨c0, h0, hl0, hr0⟩
        have hlt := inv.freshBounds a c0 h0
        have hne : a ≠ s.nextAddr := by omega
        refine ⟨c0, ?_, hl0, hr0⟩
        dsimp only
        rw [storeSet_ne hne]
        exact killStackIfNeeded_preserve h0 (fun f site hst => hStackDeadEnv f site x a c0 hst henv h0)
    -- 3. liveChildren
    · intro a c ch hget hlive hval
      dsimp only at hget ⊢
      by_cases ha : a = s.nextAddr
      · subst ha
        rw [storeSet_eq] at hget
        cases hget
        cases hval
        rcases hChild with ⟨cc, hcc, hcl, hcr, hnotSt⟩
        have hlt := inv.freshBounds child cc hcc
        have hne : child ≠ s.nextAddr := by omega
        refine ⟨cc, ?_, hcl, hcr⟩
        dsimp only
        rw [storeSet_ne hne]
        exact killStackIfNeeded_preserve hcc hnotSt
      · rw [storeSet_ne ha] at hget
        rcases killStackIfNeeded_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
        rcases hlive0 hlive with ⟨hl0, hnotStack⟩
        rw [hval0] at hval
        rcases inv.liveChildren a c0 ch h0 hl0 hval with ⟨cc, hcc, hcl, hcr⟩
        have hlt := inv.freshBounds ch cc hcc
        have hne : ch ≠ s.nextAddr := by omega
        refine ⟨cc, ?_, hcl, hcr⟩
        dsimp only
        rw [storeSet_ne hne]
        exact killStackIfNeeded_preserve hcc
          (fun f site hst => hStackDeadChild f site a c0 ch cc hst h0 hl0 (hnotStack f site hst) hval hcc)
    -- 4. arenaClosure
    · intro a c ch hget hlive hnonheap hval
      dsimp only at hget ⊢
      by_cases ha : a = s.nextAddr
      · subst ha
        rw [storeSet_eq] at hget
        cases hget
        cases hval
        rcases hChild with ⟨cc, hcc, _, _, hnotSt⟩
        rcases hClosure hnonheap with ⟨cc2, hcc2, hcc2nh⟩
        rw [hcc] at hcc2; cases hcc2
        have hlt := inv.freshBounds child cc hcc
        have hne : child ≠ s.nextAddr := by omega
        refine ⟨cc, ?_, hcc2nh⟩
        rw [storeSet_ne hne]
        exact killStackIfNeeded_preserve hcc hnotSt
      · rw [storeSet_ne ha] at hget
        rcases killStackIfNeeded_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
        rcases hlive0 hlive with ⟨hl0, hnotStack⟩
        rw [hval0] at hval
        rw [hst0] at hnonheap
        rcases inv.arenaClosure a c0 ch h0 hl0 hnonheap hval with ⟨cc, hcc, hccnh⟩
        have hlt := inv.freshBounds ch cc hcc
        have hne : ch ≠ s.nextAddr := by omega
        refine ⟨cc, ?_, hccnh⟩
        rw [storeSet_ne hne]
        exact killStackIfNeeded_preserve hcc
          (fun f site hst => hStackDeadChild f site a c0 ch cc hst h0 hl0 (hnotStack f site hst) hval hcc)
    -- 5. stackSlotUnique
    · intro a1 a2 c1 c2 f site h1 h2 hl1 hl2 hs1 hs2
      dsimp only at h1 h2
      by_cases ha1 : a1 = s.nextAddr <;> by_cases ha2 : a2 = s.nextAddr
      · omega
      · subst ha1
        rw [storeSet_eq] at h1; cases h1
        rw [storeSet_ne ha2] at h2
        rcases killStackIfNeeded_some h2 with ⟨c20, _, hst2, _, hlive2⟩
        rcases hlive2 hl2 with ⟨_, hnotStack⟩
        exact absurd (hst2 ▸ hs2) (hnotStack f site hs1)
      · subst ha2
        rw [storeSet_eq] at h2; cases h2
        rw [storeSet_ne ha1] at h1
        rcases killStackIfNeeded_some h1 with ⟨c10, _, hst1, _, hlive1⟩
        rcases hlive1 hl1 with ⟨_, hnotStack⟩
        exact absurd (hst1 ▸ hs1) (hnotStack f site hs2)
      · rw [storeSet_ne ha1] at h1
        rw [storeSet_ne ha2] at h2
        rcases killStackIfNeeded_some h1 with ⟨c10, h10, hst1, _, hlive1⟩
        rcases killStackIfNeeded_some h2 with ⟨c20, h20, hst2, _, hlive2⟩
        exact inv.stackSlotUnique a1 a2 c10 c20 f site h10 h20
          (hlive1 hl1).1 (hlive2 hl2).1 (hst1 ▸ hs1) (hst2 ▸ hs2)

  | assignVal dst v hValid =>
    refine ⟨inv.freshBounds, ?_, inv.liveChildren, inv.arenaClosure, inv.stackSlotUnique⟩
    intro x a henv
    dsimp only at henv
    unfold envSet at henv
    by_cases hx : x = dst
    · subst hx; simp at henv; exact hValid a henv
    · have hxb : (x == dst) = false := beq_false_of_ne hx
      simp [hxb] at henv
      exact inv.liveEnv x a henv

  | killLocal x =>
    refine ⟨inv.freshBounds, ?_, inv.liveChildren, inv.arenaClosure, inv.stackSlotUnique⟩
    intro y a henv
    unfold envSet at henv
    by_cases hy : y = x
    · subst hy; simp at henv
    · have hyb : (y == x) = false := beq_false_of_ne hy
      simp [hyb] at henv
      exact inv.liveEnv y a henv

  | readScalar src dst a n c _ _ _ _ =>
    refine ⟨inv.freshBounds, ?_, inv.liveChildren, inv.arenaClosure, inv.stackSlotUnique⟩
    intro x addr henv
    unfold envSet at henv
    by_cases hx : x = dst
    · subst hx; simp at henv
    · have hxb : (x == dst) = false := beq_false_of_ne hx
      simp [hxb] at henv
      exact inv.liveEnv x addr henv

  | rcOp x a c _ _ _ _ =>
    exact inv

  | enterLoop f l hFrame hInactive hNoStale =>
    have hRegMono : ∀ st, RegionLive s st →
        RegionLive { s with liveLoopArenas := fun f' l' =>
          if f' == f && l' == l then true else s.liveLoopArenas f' l' } st := by
      intro st hr
      cases st with
      | heap => trivial
      | stack f' _ => exact hr
      | procArena r' => exact hr
      | loopArena f' l' =>
        rcases hr with ⟨hf', hl'⟩
        refine ⟨hf', ?_⟩
        by_cases hcond : (f' == f && l' == l) = true
        · simp [hcond]
        · simp [hcond, hl']
    refine ⟨inv.freshBounds, ?_, ?_, inv.arenaClosure, inv.stackSlotUnique⟩
    · intro x a henv
      rcases inv.liveEnv x a henv with ⟨c, hc, hl, hr⟩
      exact ⟨c, hc, hl, hRegMono c.storage hr⟩
    · intro a c child hget hl hval
      rcases inv.liveChildren a c child hget hl hval with ⟨cc, hcc, hcl, hcr⟩
      exact ⟨cc, hcc, hcl, hRegMono cc.storage hcr⟩

  | loopReset f l keepOpen hActive hDeadEnv hDeadChild =>
    have hRegKeep : ∀ st, RegionLive s st → st ≠ .loopArena f l →
        RegionLive { s with
          store := storeKillWhere s.store (isLoopArena f l)
          liveLoopArenas := fun f' l' =>
            if f' == f && l' == l then keepOpen else s.liveLoopArenas f' l' } st := by
      intro st hr hne
      cases st with
      | heap => trivial
      | stack f' _ => exact hr
      | procArena r' => exact hr
      | loopArena f' l' =>
        rcases hr with ⟨hf', hl'⟩
        refine ⟨hf', ?_⟩
        have hcond : (f' == f && l' == l) = false := by
          cases hfb : (f' == f) with
          | false => rfl
          | true =>
            cases hlb : (l' == l) with
            | false => rfl
            | true =>
              have hfEq : f' = f := eq_of_beq hfb
              have hlEq : l' = l := eq_of_beq hlb
              subst hfEq; subst hlEq
              exact absurd rfl hne
        simp [hcond, hl']
    have hIsLoopFalse : ∀ st, st ≠ .loopArena f l → isLoopArena f l st = false := by
      intro st hne
      cases st with
      | loopArena f' l' =>
        simp [isLoopArena]
        intro hf hl
        subst hf; subst hl
        exact hne rfl
      | heap => rfl
      | stack _ _ => rfl
      | procArena _ => rfl
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    -- 1. freshBounds
    · intro a c hget
      rcases storeKillWhere_some hget with ⟨c0, h0, _, _, _⟩
      exact inv.freshBounds a c0 h0
    -- 2. liveEnv
    · intro x a henv
      rcases inv.liveEnv x a henv with ⟨c0, h0, hl0, hr0⟩
      have hne := hDeadEnv x a c0 henv h0
      exact ⟨c0, storeKillWhere_preserve h0 (hIsLoopFalse c0.storage hne), hl0, hRegKeep c0.storage hr0 hne⟩
    -- 3. liveChildren
    · intro a c child hget hlive hval
      rcases storeKillWhere_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
      rcases hlive0 hlive with ⟨hl0, hpf⟩
      have hne0 : c0.storage ≠ .loopArena f l := by
        intro heq; rw [heq] at hpf; simp [isLoopArena] at hpf
      rw [hval0] at hval
      rcases inv.liveChildren a c0 child h0 hl0 hval with ⟨cc, hcc, hcl, hcr⟩
      have hnec := hDeadChild a c0 child cc h0 hl0 hne0 hval hcc
      exact ⟨cc, storeKillWhere_preserve hcc (hIsLoopFalse cc.storage hnec), hcl, hRegKeep cc.storage hcr hnec⟩
    -- 4. arenaClosure
    · intro a c child hget hlive hnonheap hval
      rcases storeKillWhere_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
      rcases hlive0 hlive with ⟨hl0, hpf⟩
      have hne0 : c0.storage ≠ .loopArena f l := by
        intro heq; rw [heq] at hpf; simp [isLoopArena] at hpf
      rw [hval0] at hval; rw [hst0] at hnonheap
      rcases inv.arenaClosure a c0 child h0 hl0 hnonheap hval with ⟨cc, hcc, hccnh⟩
      have hnec := hDeadChild a c0 child cc h0 hl0 hne0 hval hcc
      exact ⟨cc, storeKillWhere_preserve hcc (hIsLoopFalse cc.storage hnec), hccnh⟩
    -- 5. stackSlotUnique
    · intro a1 a2 c1 c2 f' site' h1 h2 hl1 hl2 hs1 hs2
      rcases storeKillWhere_some h1 with ⟨c10, h10, hst1, _, hlive1⟩
      rcases storeKillWhere_some h2 with ⟨c20, h20, hst2, _, hlive2⟩
      exact inv.stackSlotUnique a1 a2 c10 c20 f' site' h10 h20
        (hlive1 hl1).1 (hlive2 hl2).1 (hst1 ▸ hs1) (hst2 ▸ hs2)

  | enterProc f r hFrameFresh hArenaFresh hNoStaleFrame hNoStaleArena =>
    have hRegMono : ∀ st, RegionLive s st →
        RegionLive { s with
          liveFrames := fun f' => if f' == f then true else s.liveFrames f'
          liveProcArenas := fun r' => if r' == r then true else s.liveProcArenas r' } st := by
      intro st hr
      cases st with
      | heap => trivial
      | stack f' _ =>
        by_cases hcond : (f' == f) = true
        · simp [RegionLive, hcond]
        · simp [RegionLive, hcond]; exact hr
      | procArena r' =>
        by_cases hcond : (r' == r) = true
        · simp [RegionLive, hcond]
        · simp [RegionLive, hcond]; exact hr
      | loopArena f' l' =>
        rcases hr with ⟨hf', hl'⟩
        refine ⟨?_, hl'⟩
        by_cases hcond : (f' == f) = true
        · simp [hcond]
        · simp [hcond, hf']
    refine ⟨inv.freshBounds, ?_, ?_, inv.arenaClosure, inv.stackSlotUnique⟩
    · intro x a henv
      rcases inv.liveEnv x a henv with ⟨c, hc, hl, hr⟩
      exact ⟨c, hc, hl, hRegMono c.storage hr⟩
    · intro a c child hget hl hval
      rcases inv.liveChildren a c child hget hl hval with ⟨cc, hcc, hcl, hcr⟩
      exact ⟨cc, hcc, hcl, hRegMono cc.storage hcr⟩

  | procReturn f ownR retDst retVal callerEnv hFrameActive hCallerEnvValid hRetValid hNoEscapeChild =>
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    -- 1. freshBounds
    · intro a c hget
      rcases storeKillWhere_some hget with ⟨c0, h0, _, _, _⟩
      exact inv.freshBounds a c0 h0
    -- 2. liveEnv
    · intro x a henv
      unfold envSet at henv
      by_cases hx : x = retDst
      · subst hx; simp at henv
        rcases hRetValid a henv with ⟨c0, h0, hl0, hr0, hkeep⟩
        exact ⟨c0, storeKillWhere_preserve h0 hkeep, hl0,
          regionLive_after_frame_teardown hr0 hkeep rfl rfl rfl⟩
      · have hxb : (x == retDst) = false := beq_false_of_ne hx
        simp [hxb] at henv
        rcases hCallerEnvValid x a henv with ⟨c0, h0, hl0, hr0, hkeep⟩
        exact ⟨c0, storeKillWhere_preserve h0 hkeep, hl0,
          regionLive_after_frame_teardown hr0 hkeep rfl rfl rfl⟩
    -- 3. liveChildren
    · intro a c child hget hlive hval
      rcases storeKillWhere_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
      rcases hlive0 hlive with ⟨hl0, hkeep0⟩
      rw [hval0] at hval
      rcases inv.liveChildren a c0 child h0 hl0 hval with ⟨cc, hcc, hcl, hcr⟩
      have hkeepc := hNoEscapeChild a c0 child cc h0 hl0 hkeep0 hval hcc
      exact ⟨cc, storeKillWhere_preserve hcc hkeepc, hcl,
        regionLive_after_frame_teardown hcr hkeepc rfl rfl rfl⟩
    -- 4. arenaClosure
    · intro a c child hget hlive hnonheap hval
      rcases storeKillWhere_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
      rcases hlive0 hlive with ⟨hl0, hkeep0⟩
      rw [hval0] at hval; rw [hst0] at hnonheap
      rcases inv.arenaClosure a c0 child h0 hl0 hnonheap hval with ⟨cc, hcc, hccnh⟩
      have hkeepc := hNoEscapeChild a c0 child cc h0 hl0 hkeep0 hval hcc
      exact ⟨cc, storeKillWhere_preserve hcc hkeepc, hccnh⟩
    -- 5. stackSlotUnique
    · intro a1 a2 c1 c2 f' site' h1 h2 hl1 hl2 hs1 hs2
      rcases storeKillWhere_some h1 with ⟨c10, h10, hst1, _, hlive1⟩
      rcases storeKillWhere_some h2 with ⟨c20, h20, hst2, _, hlive2⟩
      exact inv.stackSlotUnique a1 a2 c10 c20 f' site' h10 h20
        (hlive1 hl1).1 (hlive2 hl2).1 (hst1 ▸ hs1) (hst2 ▸ hs2)

  | tailCallTeardown f ownR argDst argVal hFrameActive hArgValid hNoEscapeChild =>
    refine ⟨?_, ?_, ?_, ?_, ?_⟩
    -- 1. freshBounds
    · intro a c hget
      rcases storeKillWhere_some hget with ⟨c0, h0, _, _, _⟩
      exact inv.freshBounds a c0 h0
    -- 2. liveEnv
    · intro x a henv
      unfold envSet at henv
      by_cases hx : x = argDst
      · subst hx; simp at henv
        rcases hArgValid a henv with ⟨c0, h0, hl0, hr0, hkeep⟩
        exact ⟨c0, storeKillWhere_preserve h0 hkeep, hl0,
          regionLive_after_frame_teardown hr0 hkeep rfl rfl rfl⟩
      · have hxb : (x == argDst) = false := beq_false_of_ne hx
        simp [hxb] at henv
    -- 3. liveChildren
    · intro a c child hget hlive hval
      rcases storeKillWhere_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
      rcases hlive0 hlive with ⟨hl0, hkeep0⟩
      rw [hval0] at hval
      rcases inv.liveChildren a c0 child h0 hl0 hval with ⟨cc, hcc, hcl, hcr⟩
      have hkeepc := hNoEscapeChild a c0 child cc h0 hl0 hkeep0 hval hcc
      exact ⟨cc, storeKillWhere_preserve hcc hkeepc, hcl,
        regionLive_after_frame_teardown hcr hkeepc rfl rfl rfl⟩
    -- 4. arenaClosure
    · intro a c child hget hlive hnonheap hval
      rcases storeKillWhere_some hget with ⟨c0, h0, hst0, hval0, hlive0⟩
      rcases hlive0 hlive with ⟨hl0, hkeep0⟩
      rw [hval0] at hval; rw [hst0] at hnonheap
      rcases inv.arenaClosure a c0 child h0 hl0 hnonheap hval with ⟨cc, hcc, hccnh⟩
      have hkeepc := hNoEscapeChild a c0 child cc h0 hl0 hkeep0 hval hcc
      exact ⟨cc, storeKillWhere_preserve hcc hkeepc, hccnh⟩
    -- 5. stackSlotUnique
    · intro a1 a2 c1 c2 f' site' h1 h2 hl1 hl2 hs1 hs2
      rcases storeKillWhere_some h1 with ⟨c10, h10, hst1, _, hlive1⟩
      rcases storeKillWhere_some h2 with ⟨c20, h20, hst2, _, hlive2⟩
      exact inv.stackSlotUnique a1 a2 c10 c20 f' site' h10 h20
        (hlive1 hl1).1 (hlive2 hl2).1 (hst1 ▸ hs1) (hst2 ▸ hs2)

/-- Multi-step preservation: `StateInvariant` holds across arbitrary execution traces. -/
theorem multistep_preserves_invariant {s s' : RegionState}
    (inv : StateInvariant s) (hSteps : StepStar s s') : StateInvariant s' := by
  induction hSteps with
  | refl => exact inv
  | tail _ hStep ih => exact step_preserves_invariant ih hStep

/-- Corollary S1/S2/S3 (No Use-After-Free on Live Dereference):
    In any state reachable from `initState`, every live local holding a pointer `a`
    resolves to a live cell whose backing region is active. -/
theorem no_uaf_on_live_deref {s : RegionState}
    (hReach : StepStar initState s) {x a : Nat} (hEnv : s.env x = some (.ptr a)) :
    CellValid s a :=
  (multistep_preserves_invariant initState_invariant hReach).liveEnv x a hEnv

/-- Corollary (No Dangling Interior Pointer):
    In any reachable state, every live container cell's child pointer resolves to
    a live cell in an active region. -/
theorem no_dangling_interior_ptr {s : RegionState}
    (hReach : StepStar initState s) {a child : Nat} {c : Cell}
    (hCell : s.store a = some c) (hLive : c.live = true) (hPtr : c.val = .ptr child) :
    CellValid s child :=
  (multistep_preserves_invariant initState_invariant hReach).liveChildren a c child hCell hLive hPtr

/-- Corollary S4 (No Interior Heap Leaks on Bulk Arena Teardown):
    In any reachable state, every live stack- or arena-promoted cell holding a child
    pointer strictly points to a non-heap cell, so bulk teardown (`loopReset`,
    `procReturn`, `tailCallTeardown`) can never orphan a refcounted `.heap` object. -/
theorem no_interior_heap_leak_on_teardown {s : RegionState}
    (hReach : StepStar initState s) {a child : Nat} {c : Cell}
    (hCell : s.store a = some c) (hLive : c.live = true)
    (hNonHeap : c.storage ≠ .heap) (hPtr : c.val = .ptr child) :
    ∃ cc, s.store child = some cc ∧ cc.storage ≠ .heap :=
  (multistep_preserves_invariant initState_invariant hReach).arenaClosure
    a c child hCell hLive hNonHeap hPtr

/-- Corollary (No RC Operation on Non-Heap Storage):
    If a live cell has non-heap storage (`.stack`, `.procArena`, or `.loopArena`),
    no `Step.rcOp` can execute on it. -/
theorem no_rc_op_on_non_heap {s : RegionState} {a : Nat} {c : Cell}
    (hCell : s.store a = some c) (hNonHeap : c.storage ≠ .heap) :
    ¬ ∃ c', s.store a = some c' ∧ c'.live = true ∧ c'.storage = .heap := by
  rintro ⟨c', hCell', _, hHeap⟩
  rw [hCell] at hCell'; cases hCell'
  exact hNonHeap hHeap

/-- Corollary S5 (Caller-Arena Specialization Survives Callee Teardown):
    If a callee allocates into an active caller proc arena `callerR ≠ ownR` and returns
    `retAddr` via `procReturn`, the returned cell remains live and valid in the caller,
    and carries zero interior `.heap` pointers. -/
theorem caller_arena_return_survives_teardown {s s' : RegionState}
    (inv : StateInvariant s)
    {callerR retDst retAddr : Nat}
    (hStep : Step s s')
    (hRetEnv : s'.env retDst = some (.ptr retAddr))
    (hInCallerArena : ∃ c, s'.store retAddr = some c ∧ c.storage = .procArena callerR) :
    CellValid s' retAddr ∧
    (∀ child c, s'.store retAddr = some c → c.val = .ptr child →
      ∃ cc, s'.store child = some cc ∧ cc.storage ≠ .heap) := by
  have inv' := step_preserves_invariant inv hStep
  refine ⟨inv'.liveEnv retDst retAddr hRetEnv, ?_⟩
  intro child c hc hval
  rcases inv'.liveEnv retDst retAddr hRetEnv with ⟨c', hc', hl', _⟩
  rw [hc] at hc'; cases hc'
  rcases hInCallerArena with ⟨c2, hc2, hst2⟩
  rw [hc] at hc2; cases hc2
  have hnh : c.storage ≠ .heap := by rw [hst2]; intro h; cases h
  exact inv'.arenaClosure retAddr c child hc hl' hnh hval

/-- Corollary (Unique Stack-Slot Occupancy):
    At any reachable state, at most one live cell occupies any `(frameId, siteId)` stack slot. -/
theorem stack_slot_unique_occupancy {s : RegionState}
    (hReach : StepStar initState s) {a1 a2 f site : Nat} {c1 c2 : Cell}
    (h1 : s.store a1 = some c1) (h2 : s.store a2 = some c2)
    (hl1 : c1.live = true) (hl2 : c2.live = true)
    (hs1 : c1.storage = .stack f site) (hs2 : c2.storage = .stack f site) :
    a1 = a2 :=
  (multistep_preserves_invariant initState_invariant hReach).stackSlotUnique
    a1 a2 c1 c2 f site h1 h2 hl1 hl2 hs1 hs2

/-! ## Part 4: Value-Preserving Simulation Against All-Heap Semantics -/

/-- Helper: predicate identifying cells killed by a stack-slot allocation. -/
private def killedByAlloc (st : CellStorage) (store : Nat → Option Cell) (a : Nat) : Bool :=
  match st with
  | .stack f site => match store a with | some c => isStackSlot f site c.storage | none => false
  | _ => false

/-- Helper: predicate identifying cells killed by `storeKillWhere`. -/
private def killedByPred (p : CellStorage → Bool) (store : Nat → Option Cell) (a : Nat) : Bool :=
  match store a with
  | some c => p c.storage
  | none => false

/-- Helper: erased store after `storeKillWhere` matches killing addresses matching `p`. -/
private theorem erase_storeKillWhere (st : Nat → Option Cell) (p : CellStorage → Bool) :
    (fun a => if killedByPred p st a then none
      else match st a with | some c => if c.live then some c.val else none | none => none) =
    (fun a => match storeKillWhere st p a with
      | some c => if c.live then some c.val else none
      | none => none) := by
  funext a
  unfold storeKillWhere killedByPred
  cases h : st a with
  | none => rfl
  | some c =>
    cases hp : p c.storage with
    | true => simp [hp]
    | false => simp [hp]

/-- Helper: erased store after `storeSet (killStackIfNeeded st store) nextAddr cell`
    matches `HeapStep.alloc`. -/
private theorem erase_alloc_store (store : Nat → Option Cell) (nextAddr : Nat)
    (st : CellStorage) (v : Val) :
    (fun a =>
      if a == nextAddr then some v
      else if killedByAlloc st store a then none
      else match store a with | some c => if c.live then some c.val else none | none => none) =
    (fun a => match storeSet (killStackIfNeeded st store) nextAddr
        { storage := st, live := true, val := v } a with
      | some c => if c.live then some c.val else none
      | none => none) := by
  funext a
  by_cases ha : a = nextAddr
  · subst ha; simp [storeSet]
  · have hab : (a == nextAddr) = false := beq_false_of_ne ha
    simp only [storeSet, hab, killedByAlloc, Bool.false_eq_true, ite_false]
    cases st with
    | stack f site =>
      simp only [killStackIfNeeded]
      exact congrFun (erase_storeKillWhere store (isStackSlot f site)) a
    | heap => simp [killStackIfNeeded]
    | procArena _ => simp [killStackIfNeeded]
    | loopArena _ _ => simp [killStackIfNeeded]

/-- SIMULATION THEOREM (Single Step):
    Every promoted execution step `Step s s'` simulates an observable value-preserving
    `HeapStep (eraseState s) (eraseState s')` on the all-heap reference machine. -/
theorem step_simulates_heap {s s' : RegionState}
    (hStep : Step s s') :
    HeapStep (eraseState s) (eraseState s') := by
  cases hStep with
  | allocScalar dst n st hReg hStackDeadEnv hStackDeadChild =>
    have hKillUnused : ∀ x a, (eraseState s).env x = some (.ptr a) →
        killedByAlloc st s.store a = false := by
      intro x a henv
      unfold killedByAlloc
      cases st with
      | stack f site =>
        cases h0 : s.store a with
        | none => rfl
        | some c => exact isStackSlot_false_of_ne (hStackDeadEnv f site x a c rfl henv h0)
      | heap => rfl
      | procArena _ => rfl
      | loopArena _ _ => rfl
    have hstep := HeapStep.alloc (eraseState s) dst (.scalar n) (killedByAlloc st s.store) hKillUnused
    have hStateEq :
        ({ nextAddr := (eraseState s).nextAddr + 1
           store := fun a =>
             if a == (eraseState s).nextAddr then some (.scalar n)
             else if killedByAlloc st s.store a then none
             else (eraseState s).store a
           env := envSet (eraseState s).env dst (some (.ptr (eraseState s).nextAddr)) } : HeapState) =
        eraseState { s with
          nextAddr := s.nextAddr + 1
          store := storeSet (killStackIfNeeded st s.store) s.nextAddr
            { storage := st, live := true, val := .scalar n }
          env := envSet s.env dst (some (.ptr s.nextAddr)) } := by
      simp only [eraseState]
      congr 1
      exact erase_alloc_store s.store s.nextAddr st (.scalar n)
    exact hStateEq ▸ hstep

  | allocContainer dst child st hReg hChild hClosure hStackDeadEnv hStackDeadChild =>
    have hKillUnused : ∀ x a, (eraseState s).env x = some (.ptr a) →
        killedByAlloc st s.store a = false := by
      intro x a henv
      unfold killedByAlloc
      cases st with
      | stack f site =>
        cases h0 : s.store a with
        | none => rfl
        | some c => exact isStackSlot_false_of_ne (hStackDeadEnv f site x a c rfl henv h0)
      | heap => rfl
      | procArena _ => rfl
      | loopArena _ _ => rfl
    have hstep := HeapStep.alloc (eraseState s) dst (.ptr child) (killedByAlloc st s.store) hKillUnused
    have hStateEq :
        ({ nextAddr := (eraseState s).nextAddr + 1
           store := fun a =>
             if a == (eraseState s).nextAddr then some (.ptr child)
             else if killedByAlloc st s.store a then none
             else (eraseState s).store a
           env := envSet (eraseState s).env dst (some (.ptr (eraseState s).nextAddr)) } : HeapState) =
        eraseState { s with
          nextAddr := s.nextAddr + 1
          store := storeSet (killStackIfNeeded st s.store) s.nextAddr
            { storage := st, live := true, val := .ptr child }
          env := envSet s.env dst (some (.ptr s.nextAddr)) } := by
      simp only [eraseState]
      congr 1
      exact erase_alloc_store s.store s.nextAddr st (.ptr child)
    exact hStateEq ▸ hstep

  | assignVal dst v hValid =>
    exact HeapStep.setEnv (eraseState s) (envSet s.env dst (some v)) (fun _ => false)
      (fun _ _ _ => rfl)

  | killLocal x =>
    exact HeapStep.setEnv (eraseState s) (envSet s.env x none) (fun _ => false)
      (fun _ _ _ => rfl)

  | readScalar src dst a n c hEnv hCell hLive hVal =>
    have hStore : (eraseState s).store a = some (.scalar n) := by
      simp [eraseState, hCell, hLive, hVal]
    exact HeapStep.readScalar (eraseState s) src dst a n hEnv hStore

  | rcOp x a c _ _ _ _ =>
    exact HeapStep.stutter (eraseState s)

  | enterLoop f l _ _ _ =>
    exact HeapStep.stutter (eraseState s)

  | loopReset f l keepOpen hActive hDeadEnv hDeadChild =>
    have hKillUnused : ∀ x a, s.env x = some (.ptr a) →
        killedByPred (isLoopArena f l) s.store a = false := by
      intro x a henv
      unfold killedByPred
      cases h0 : s.store a with
      | none => rfl
      | some c => exact isLoopArena_false_of_ne (hDeadEnv x a c henv h0)
    have hstep := HeapStep.setEnv (eraseState s) s.env
      (killedByPred (isLoopArena f l) s.store) hKillUnused
    have hStateEq :
        ({ nextAddr := (eraseState s).nextAddr
           store := fun a =>
             if killedByPred (isLoopArena f l) s.store a then none
             else (eraseState s).store a
           env := s.env } : HeapState) =
        eraseState { s with
          store := storeKillWhere s.store (isLoopArena f l)
          liveLoopArenas := fun f' l' =>
            if f' == f && l' == l then keepOpen else s.liveLoopArenas f' l' } := by
      simp only [eraseState]
      congr 1
      exact erase_storeKillWhere s.store (isLoopArena f l)
    exact hStateEq ▸ hstep

  | enterProc f r _ _ _ _ =>
    exact HeapStep.stutter (eraseState s)

  | procReturn f ownR retDst retVal callerEnv hFrameActive hCallerEnvValid hRetValid hNoEscapeChild =>
    have hKillUnused : ∀ x a, envSet callerEnv retDst (some retVal) x = some (.ptr a) →
        killedByPred (isFrameOrOwnArena f ownR) s.store a = false := by
      intro x a henv
      unfold killedByPred
      unfold envSet at henv
      by_cases hx : x = retDst
      · subst hx; simp at henv
        rcases hRetValid a henv with ⟨c0, h0, _, _, hkeep⟩
        simp [h0, hkeep]
      · have hxb : (x == retDst) = false := beq_false_of_ne hx
        simp [hxb] at henv
        rcases hCallerEnvValid x a henv with ⟨c0, h0, _, _, hkeep⟩
        simp [h0, hkeep]
    have hstep := HeapStep.setEnv (eraseState s) (envSet callerEnv retDst (some retVal))
      (killedByPred (isFrameOrOwnArena f ownR) s.store) hKillUnused
    have hStateEq :
        ({ nextAddr := (eraseState s).nextAddr
           store := fun a =>
             if killedByPred (isFrameOrOwnArena f ownR) s.store a then none
             else (eraseState s).store a
           env := envSet callerEnv retDst (some retVal) } : HeapState) =
        eraseState { s with
          store := storeKillWhere s.store (isFrameOrOwnArena f ownR)
          env := envSet callerEnv retDst (some retVal)
          liveFrames := fun f' => if f' == f then false else s.liveFrames f'
          liveProcArenas := fun r' => if r' == ownR then false else s.liveProcArenas r'
          liveLoopArenas := fun f' l' => if f' == f then false else s.liveLoopArenas f' l' } := by
      simp only [eraseState]
      congr 1
      exact erase_storeKillWhere s.store (isFrameOrOwnArena f ownR)
    exact hStateEq ▸ hstep

  | tailCallTeardown f ownR argDst argVal hFrameActive hArgValid hNoEscapeChild =>
    have hKillUnused : ∀ x a, envSet (fun _ => none) argDst (some argVal) x = some (.ptr a) →
        killedByPred (isFrameOrOwnArena f ownR) s.store a = false := by
      intro x a henv
      unfold killedByPred
      unfold envSet at henv
      by_cases hx : x = argDst
      · subst hx; simp at henv
        rcases hArgValid a henv with ⟨c0, h0, _, _, hkeep⟩
        simp [h0, hkeep]
      · have hxb : (x == argDst) = false := beq_false_of_ne hx
        simp [hxb] at henv
    have hstep := HeapStep.setEnv (eraseState s) (envSet (fun _ => none) argDst (some argVal))
      (killedByPred (isFrameOrOwnArena f ownR) s.store) hKillUnused
    have hStateEq :
        ({ nextAddr := (eraseState s).nextAddr
           store := fun a =>
             if killedByPred (isFrameOrOwnArena f ownR) s.store a then none
             else (eraseState s).store a
           env := envSet (fun _ => none) argDst (some argVal) } : HeapState) =
        eraseState { s with
          store := storeKillWhere s.store (isFrameOrOwnArena f ownR)
          env := envSet (fun _ => none) argDst (some argVal)
          liveFrames := fun f' => if f' == f then false else s.liveFrames f'
          liveProcArenas := fun r' => if r' == ownR then false else s.liveProcArenas r'
          liveLoopArenas := fun f' l' => if f' == f then false else s.liveLoopArenas f' l' } := by
      simp only [eraseState]
      congr 1
      exact erase_storeKillWhere s.store (isFrameOrOwnArena f ownR)
    exact hStateEq ▸ hstep

/-- SIMULATION THEOREM (Multi-Step):
    Every promoted execution trace from `s` to `s'` simulates an all-heap
    reference trace from `eraseState s` to `eraseState s'` with identical
    live local bindings and identical live cell payloads. -/
theorem multistep_simulates_heap {s s' : RegionState}
    (hSteps : StepStar s s') :
    HeapStepStar (eraseState s) (eraseState s') := by
  induction hSteps with
  | refl => exact HeapStepStar.refl _
  | tail _ hStep ih =>
    exact HeapStepStar.tail ih (step_simulates_heap hStep)

/-- End-to-end simulation corollary from `initState`. -/
theorem promoted_observable_equiv {s : RegionState}
    (hReach : StepStar initState s) :
    HeapStepStar (eraseState initState) (eraseState s) :=
  multistep_simulates_heap hReach

end RocArena
