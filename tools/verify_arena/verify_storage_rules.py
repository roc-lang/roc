#!/usr/bin/env python3
"""
Z3 checks for the storage rules behind stack promotion and scoped arenas.

What this file is for
---------------------
Moving an allocation off the refcounted heap is sound only if a small set of
rules holds at every promoted site. This file states those rules against a
model of storage at run time, proves that together they are enough, and shows
that each one is needed by removing it and printing the execution that then
goes wrong.

`verify_arena.py` beside it checks the allocator's address arithmetic and the
analysis's graph equations. This file checks what those equations have to
establish: it models regions, refcount words and ownership, not the analysis.

Every check has real degrees of freedom:

- a `holds` check proves a goal from premises and first confirms the premises
  are satisfiable, so a contradiction among them cannot pass as a proof;
- a `breaks` check removes or weakens one rule and must find a reachable bad
  state, so a goal that could never fail cannot pass either;
- a `witness` check confirms the rules still admit the intended optimization.

The storage machine (section S)
-------------------------------
Objects have one field. An object is one of:

  HEAP   counted: freed when its count reaches zero
  FRAME  one promoted allocation in a procedure frame
  ARENA  a block of a scoped bump arena
  ROOT   a local variable slot

FRAME, ARENA and ROOT are "scoped": their storage is reclaimed when their
region exits, with no per-object work. Regions nest (procedure activations,
loop iterations) and are named by their depth; depth 0 never exits.

A holder is anything with a field: an object, or a ROOT. Every way a value can
outlive a region is a store into a holder that lives longer than the region.
The pass must assign such holders the lifetime below, and must give lifetime 0
to any use it does not recognise:

  the procedure's return value               the caller's region
  a join parameter of a loop header          the region enclosing the iteration
  a local written inside a loop and read
    after the loop or in a later iteration   the region enclosing the iteration
  an argument of a frame-replacing call      the caller's region
  a capture of a deferred or erased call     0
  a raw store (`store_struct`, `ptr_store`)  0 unless the destination is known
  an argument of an unknown, hosted or
    external callee                          0

The rules:

  S1  Holder lifetime. A holder may reference a scoped object only if the
      holder is scoped and its region is the object's region or one nested
      inside it. Heap objects never reference scoped objects.
  S2  Innermost allocation. With one bump arena, a scoped object is allocated
      in the innermost open region. (With one arena per region this rule is
      not needed: see the `arena per region` checks.)
  S3  Marker word. A scoped object's refcount word is a marker that no count
      reaches. Retain and release of it do nothing (S3a) and it is never
      unique (S3b), so a callee that owns, releases or updates it is harmless.
      Forbidding every count operation on a promoted value is a stricter way
      to meet the same obligation.
  S4  Arena closure. An arena block never owns a counted object, because a
      bulk reset releases nothing.
  S5  Death-edge release. A frame object that owns a counted object releases
      it before the frame object's region exits.

The safety properties:

  no dangling reference   no live holder references reclaimed storage
  no leak                 every live heap object's count equals its owners
  no host misuse          the host allocator never frees or reallocates
                          storage it did not allocate

What is proved, and what is not
-------------------------------
Proved: the rules preserve an inductive invariant that implies the three
properties, for every execution of the machine with `--objects` objects
(default 4) and nesting up to `--depth` (default 3). An execution step names at
most two objects, and the invariant speaks of an object and its field, so four
objects cover each step; raise `--objects` to check more.

Not proved here, and needed before any site is promoted:

- That `escape_arena.zig` enforces these rules. That is the certifier's job:
  `verifyPlan` must re-derive S1 to S5 for each promoted site by a route that
  does not share the analysis's transfer function.
- Value flow through low-level operations. `RcEffect` describes count traffic,
  not which arguments a result may alias; each operation needs a flow row
  checked by a conformance test, as `eval/rc_conformance.zig` does for counts.
- Space. Reclaiming at region exit instead of at last use can hold memory
  longer; nothing here bounds that.
- The slab chain. `reset` freeing exactly the slabs newer than a mark is
  covered by the Zig unit tests, and the machine assumes it.

Section L checks the escape lattice `escape_arena.zig` iterates to a fixpoint.
"""

from __future__ import annotations

import argparse
import sys
from dataclasses import dataclass, replace
from typing import Callable

import z3

# ---------------------------------------------------------------------------
# Harness
# ---------------------------------------------------------------------------

TIMEOUT_MS = 300_000

# Constraints to satisfy, and how to print the model that satisfies them.
Candidate = tuple[list, Callable[[z3.ModelRef], str] | None]


class Suite:
    """Runs checks, prints one line each, and remembers whether any failed."""

    def __init__(self, verbose: bool) -> None:
        self.verbose = verbose
        self.failed: list[str] = []
        self.count = 0

    def _solver(self) -> z3.Solver:
        s = z3.Solver()
        s.set("timeout", TIMEOUT_MS)
        return s

    def _report(self, ok: bool, kind: str, name: str, note: str = "") -> None:
        self.count += 1
        if not ok:
            self.failed.append(name)
        status = "ok  " if ok else "FAIL"
        suffix = f"  ({note})" if note else ""
        print(f"{status} {kind:7} {name}{suffix}", flush=True)

    def holds(self, name: str, premises: list, goal) -> None:
        """Prove `goal` from `premises`, after checking the premises can hold."""
        s = self._solver()
        s.add(*premises)
        if s.check() != z3.sat:
            self._report(False, "holds", name, "premises are not satisfiable")
            return
        s.add(z3.Not(goal))
        res = s.check()
        if res == z3.unsat:
            self._report(True, "holds", name)
            return
        self._report(False, "holds", name, f"expected unsat, got {res}")
        if res == z3.sat:
            print("       counterexample:", s.model())

    def breaks(self, name: str, *candidates: Candidate) -> None:
        """Find a bad execution: some candidate's constraints must be satisfiable."""
        self._find("breaks", name, candidates)

    def witness(self, name: str, *candidates: Candidate) -> None:
        """Find a good execution: some candidate's constraints must be satisfiable."""
        self._find("witness", name, candidates)

    def _find(self, kind: str, name: str, candidates: tuple[Candidate, ...]) -> None:
        res = z3.unsat
        for constraints, show in candidates:
            s = self._solver()
            s.add(*constraints)
            res = s.check()
            if res == z3.sat:
                self._report(True, kind, name)
                if self.verbose and show is not None:
                    print(show(s.model()), flush=True)
                return
        self._report(False, kind, name, f"expected an execution, got {res}")


# ---------------------------------------------------------------------------
# S. Storage rules
# ---------------------------------------------------------------------------

HEAP, FRAME, ARENA, ROOT = 0, 1, 2, 3
KIND_NAMES = {HEAP: "heap", FRAME: "frame", ARENA: "arena", ROOT: "local"}

# Stand-in for the marker refcount word. Counts are at least 1, so no retain or
# release of a counted object produces it.
MARKER = -1

OP_ENTER, OP_EXIT, OP_NEW, OP_ALLOC, OP_LINK, OP_UNLINK, OP_MUTATE = range(7)
OP_COUNT = 7


@dataclass(frozen=True)
class Rules:
    holder_lifetime: bool = True  # S1
    innermost_allocation: bool = True  # S2
    marker_word: bool = True  # S3a
    never_unique: bool = True  # S3b
    arena_closure: bool = True  # S4
    death_edge_release: bool = True  # S5
    # "single_bump": one arena; a region exit reclaims everything allocated
    # since the region was entered. "per_region": each region has its own
    # arena; a region exit reclaims the objects assigned to that region.
    runtime: str = "single_bump"


@dataclass(frozen=True)
class State:
    depth: z3.ArithRef  # innermost open region
    live: list  # storage is valid
    ever: list  # the object has been created
    kind: list
    region: list  # scoped objects: the region the plan assigned
    born: list  # the depth at which the object was allocated
    word: list  # refcount word
    has: list  # the field holds a reference
    fld: list  # the object the field references


def at(vec: list, index):
    """`vec[index]` for a symbolic in-range `index`."""
    expr = vec[-1]
    for i in range(len(vec) - 2, -1, -1):
        expr = z3.If(index == i, vec[i], expr)
    return expr


class Machine:
    def __init__(self, rules: Rules, objects: int, max_depth: int) -> None:
        self.rules = rules
        self.n = objects
        self.max_depth = max_depth

    # -- state ------------------------------------------------------------

    def fresh(self, tag: str) -> State:
        ids = range(self.n)
        return State(
            depth=z3.Int(f"{tag}.depth"),
            live=[z3.Bool(f"{tag}.live{i}") for i in ids],
            ever=[z3.Bool(f"{tag}.ever{i}") for i in ids],
            kind=[z3.Int(f"{tag}.kind{i}") for i in ids],
            region=[z3.Int(f"{tag}.region{i}") for i in ids],
            born=[z3.Int(f"{tag}.born{i}") for i in ids],
            word=[z3.Int(f"{tag}.word{i}") for i in ids],
            has=[z3.Bool(f"{tag}.has{i}") for i in ids],
            fld=[z3.Int(f"{tag}.fld{i}") for i in ids],
        )

    def equal(self, a: State, b: State):
        parts = [a.depth == b.depth]
        for name in ("live", "ever", "kind", "region", "born", "word", "has", "fld"):
            parts += [x == y for x, y in zip(getattr(a, name), getattr(b, name))]
        return z3.And(parts)

    def set(self, vec: list, index, value, when=True) -> list:
        return [z3.If(z3.And(when, index == i), value, vec[i]) for i in range(self.n)]

    def counted(self, kind):
        """Whether retain and release change this object's word."""
        if self.rules.marker_word:
            return kind == HEAP
        return kind != ROOT

    def owners(self, st: State, i: int):
        return z3.Sum([z3.If(z3.And(st.live[j], st.has[j], st.fld[j] == i), 1, 0) for j in range(self.n)])

    def initial(self, st: State):
        parts = [st.depth == 0]
        for i in range(self.n):
            parts += [z3.Not(st.live[i]), z3.Not(st.ever[i]), z3.Not(st.has[i]), st.fld[i] == 0, st.kind[i] == HEAP]
        return z3.And(parts)

    # -- safety properties ------------------------------------------------

    def dangling(self, st: State, i: int):
        return z3.And(st.live[i], st.has[i], z3.Not(at(st.live, st.fld[i])))

    def leaked(self, st: State, i: int):
        return z3.And(st.live[i], st.kind[i] == HEAP, st.word[i] != self.owners(st, i))

    def safe(self, st: State):
        return z3.Not(z3.Or([z3.Or(self.dangling(st, i), self.leaked(st, i)) for i in range(self.n)]))

    # -- the inductive invariant -----------------------------------------

    def invariant(self, st: State):
        single_bump = self.rules.runtime == "single_bump"
        parts = [0 <= st.depth, st.depth <= self.max_depth]
        for i in range(self.n):
            child = st.fld[i]
            scoped = st.kind[i] != HEAP
            holds_ref = z3.And(st.live[i], st.has[i])
            child_scoped = at(st.kind, child) != HEAP
            lifetime = [0 <= st.region[i], st.region[i] <= st.depth]
            if single_bump:
                lifetime.append(st.born[i] == st.region[i])
            parts += [
                0 <= child,
                child < self.n,
                HEAP <= st.kind[i],
                st.kind[i] <= ROOT,
                z3.Implies(st.live[i], st.ever[i]),
                # No dangling reference, and a field never references a local slot.
                z3.Implies(holds_ref, z3.And(at(st.live, child), at(st.kind, child) != ROOT)),
                # Counts are exact.
                z3.Implies(z3.And(st.live[i], st.kind[i] == HEAP), z3.And(st.word[i] == self.owners(st, i), st.word[i] >= 1)),
                # A live scoped object's region is open.
                z3.Implies(z3.And(st.live[i], scoped), z3.And(lifetime)),
                # S1 as a fact about states.
                z3.Implies(z3.And(holds_ref, child_scoped), z3.And(scoped, st.region[i] >= at(st.region, child))),
                # S3 as a fact about states.
                z3.Implies(z3.And(st.live[i], scoped), st.word[i] == MARKER),
                # S4 as a fact about states.
                z3.Implies(z3.And(holds_ref, st.kind[i] == ARENA), child_scoped),
            ]
        return z3.And(parts)

    # -- operations -------------------------------------------------------
    # Each returns (enabled, next_state, host_misuse).

    def op_enter(self, st: State, a, b, k, r):
        return st.depth < self.max_depth, replace(st, depth=st.depth + 1), z3.BoolVal(False)

    def op_exit(self, st: State, a, b, k, r):
        reclaimed_at = st.born if self.rules.runtime == "single_bump" else st.region
        dying = [z3.And(st.live[i], st.kind[i] != HEAP, reclaimed_at[i] == st.depth) for i in range(self.n)]
        enabled = [st.depth >= 1]
        for i in range(self.n):
            owns_counted = z3.And(st.has[i], at(st.kind, st.fld[i]) == HEAP)
            # ARC releases every local before its scope ends; S5 asks the same
            # of a promoted frame object.
            releases_first = st.kind[i] == ROOT
            if self.rules.death_edge_release:
                releases_first = z3.Or(releases_first, st.kind[i] == FRAME)
            enabled.append(z3.Not(z3.And(dying[i], releases_first, owns_counted)))
        live = [z3.And(st.live[i], z3.Not(dying[i])) for i in range(self.n)]
        return z3.And(enabled), replace(st, depth=st.depth - 1, live=live), z3.BoolVal(False)

    def op_new(self, st: State, a, b, k, r):
        """A local slot `a` in the innermost region."""
        enabled = z3.Not(at(st.ever, a))
        nxt = replace(
            st,
            live=self.set(st.live, a, True),
            ever=self.set(st.ever, a, True),
            kind=self.set(st.kind, a, ROOT),
            region=self.set(st.region, a, st.depth),
            born=self.set(st.born, a, st.depth),
            word=self.set(st.word, a, MARKER),
            has=self.set(st.has, a, False),
        )
        return enabled, nxt, z3.BoolVal(False)

    def op_alloc(self, st: State, a, b, k, r):
        """A new object `b` of kind `k`, assigned region `r`, owned by holder `a`."""
        rules = self.rules
        scoped = k != HEAP
        enabled = [
            a != b,
            at(st.live, a),
            z3.Not(at(st.has, a)),
            z3.Not(at(st.ever, b)),
            z3.Or(k == HEAP, k == FRAME, k == ARENA),
            z3.If(scoped, z3.And(0 <= r, r <= st.depth), r == 0),
        ]
        if rules.holder_lifetime:
            enabled.append(z3.Implies(scoped, z3.And(at(st.kind, a) != HEAP, at(st.region, a) >= r)))
        if rules.innermost_allocation:
            enabled.append(z3.Implies(scoped, r == st.depth))
        if rules.arena_closure:
            enabled.append(z3.Implies(at(st.kind, a) == ARENA, scoped))
        first_word = z3.If(scoped, MARKER, 1) if rules.marker_word else z3.IntVal(1)
        nxt = replace(
            st,
            live=self.set(st.live, b, True),
            ever=self.set(st.ever, b, True),
            kind=self.set(st.kind, b, k),
            region=self.set(st.region, b, r),
            born=self.set(st.born, b, st.depth),
            word=self.set(st.word, b, first_word),
            has=self.set(self.set(st.has, b, False), a, True),
            fld=self.set(st.fld, a, b),
        )
        return z3.And(enabled), nxt, z3.BoolVal(False)

    def op_link(self, st: State, a, b, k, r):
        """Holder `a` takes a new reference to the existing object `b`."""
        rules = self.rules
        kind_b = at(st.kind, b)
        scoped_b = kind_b != HEAP
        enabled = [a != b, at(st.live, a), z3.Not(at(st.has, a)), at(st.live, b), kind_b != ROOT]
        if rules.holder_lifetime:
            enabled.append(z3.Implies(scoped_b, z3.And(at(st.kind, a) != HEAP, at(st.region, a) >= at(st.region, b))))
        if rules.arena_closure:
            enabled.append(z3.Implies(at(st.kind, a) == ARENA, scoped_b))
        nxt = replace(
            st,
            has=self.set(st.has, a, True),
            fld=self.set(st.fld, a, b),
            word=self.set(st.word, b, at(st.word, b) + 1, when=self.counted(kind_b)),
        )
        return z3.And(enabled), nxt, z3.BoolVal(False)

    def op_unlink(self, st: State, a, b, k, r):
        """Holder `a` releases its reference. A count that reaches zero frees."""
        child = at(st.fld, a)
        kind_c = at(st.kind, child)
        counted = self.counted(kind_c)
        last = z3.And(counted, at(st.word, child) == 1)
        # An object releases what it owns before it is freed.
        enabled = z3.And(at(st.live, a), at(st.has, a), z3.Implies(last, z3.Not(at(st.has, child))))
        nxt = replace(
            st,
            has=self.set(st.has, a, False),
            word=self.set(st.word, child, at(st.word, child) - 1, when=counted),
            live=self.set(st.live, child, False, when=z3.And(last, kind_c == HEAP)),
        )
        host_misuse = z3.And(last, kind_c != HEAP)  # the host frees storage it did not allocate
        return enabled, nxt, host_misuse

    def op_mutate(self, st: State, a, b, k, r):
        """An update of `a`'s referent that reallocates in place when unique."""
        child = at(st.fld, a)
        kind_c = at(st.kind, child)
        unique = z3.And(self.counted(kind_c), at(st.word, child) == 1)
        if not self.rules.never_unique:
            unique = z3.Or(unique, kind_c != HEAP)
        enabled = z3.And(at(st.live, a), at(st.has, a))
        return enabled, st, z3.And(unique, kind_c != HEAP)

    def step(self, st: State, nxt: State, op, a, b, k, r):
        """Returns (transition relation, host misuse during the step)."""
        ops = (self.op_enter, self.op_exit, self.op_new, self.op_alloc, self.op_link, self.op_unlink, self.op_mutate)
        cases = []
        misuse = z3.BoolVal(False)
        for code, fn in enumerate(ops):
            enabled, result, host_misuse = fn(st, a, b, k, r)
            cases.append(z3.And(op == code, enabled, self.equal(nxt, result)))
            misuse = z3.If(op == code, host_misuse, misuse)
        in_range = z3.And(0 <= a, a < self.n, 0 <= b, b < self.n)
        return z3.And(in_range, z3.Or(cases)), misuse


@dataclass
class Trace:
    machine: Machine
    states: list
    ops: list  # (op, a, b, k, r) per step
    misuse: list  # host misuse per step
    constraints: list

    def violation(self, kind: str):
        m = self.machine
        parts = []
        for t in range(1, len(self.states)):
            st = self.states[t]
            if kind == "dangling":
                parts += [m.dangling(st, i) for i in range(m.n)]
            elif kind == "leak":
                parts += [m.leaked(st, i) for i in range(m.n)]
            elif kind == "host free":
                parts.append(z3.And(self.misuse[t - 1], self.ops[t - 1][0] == OP_UNLINK))
            elif kind == "host realloc":
                parts.append(z3.And(self.misuse[t - 1], self.ops[t - 1][0] == OP_MUTATE))
            else:
                raise ValueError(kind)
        return z3.Or(parts)

    def clean(self):
        m = self.machine
        return z3.And([m.safe(st) for st in self.states] + [z3.Not(x) for x in self.misuse])

    def describe(self, model: z3.ModelRef) -> str:
        m = self.machine

        def num(e) -> int:
            return model.eval(e, model_completion=True).as_long()

        def truth(e) -> bool:
            return z3.is_true(model.eval(e, model_completion=True))

        lines = []
        for t, (op, a, b, k, r) in enumerate(self.ops):
            st = self.states[t]
            depth = num(st.depth)
            code, holder, other, kind, region = num(op), num(a), num(b), num(k), num(r)
            if code == OP_ENTER:
                text = f"enter region {depth + 1}"
            elif code == OP_EXIT:
                text = f"exit region {depth}"
            elif code == OP_NEW:
                text = f"o{holder} = local slot in region {depth}"
            elif code == OP_ALLOC:
                where = "" if kind == HEAP else f" assigned region {region}, allocated at depth {depth}"
                text = f"o{other} = new {KIND_NAMES[kind]} object{where}, held by o{holder}"
            elif code == OP_LINK:
                text = f"o{holder} takes a reference to o{other}"
            elif code == OP_UNLINK:
                text = f"o{holder} releases o{num(st.fld[holder])}"
            else:
                text = f"o{holder} updates o{num(st.fld[holder])}, in place if it is unique"
            lines.append(f"       {t + 1}. {text}")

            after = self.states[t + 1]
            found = []
            if truth(self.misuse[t]):
                found.append("the host allocator is handed storage it did not allocate")
            for i in range(m.n):
                if truth(m.dangling(after, i)):
                    found.append(f"o{i} still references o{num(after.fld[i])}, whose storage was reclaimed")
                if truth(m.leaked(after, i)):
                    found.append(f"heap o{i} has count {num(after.word[i])} and {num(m.owners(after, i))} owners: it is never freed")
            if found:
                lines += [f"          => {f}" for f in found]
                break
        return "\n".join(lines)


def unroll(machine: Machine, steps: int) -> Trace:
    states = [machine.fresh(f"s{t}") for t in range(steps + 1)]
    constraints = [machine.initial(states[0])]
    ops, misuse = [], []
    for t in range(steps):
        op, a, b, k, r = z3.Ints(f"op{t} a{t} b{t} k{t} r{t}")
        relation, host_misuse = machine.step(states[t], states[t + 1], op, a, b, k, r)
        constraints.append(relation)
        ops.append((op, a, b, k, r))
        misuse.append(host_misuse)
    return Trace(machine, states, ops, misuse, constraints)


def check_induction(suite: Suite, label: str, rules: Rules, objects: int, max_depth: int) -> None:
    machine = Machine(rules, objects, max_depth)

    start = machine.fresh("init")
    suite.holds(f"{label}: the invariant holds initially", [machine.initial(start)], machine.invariant(start))

    st, nxt = machine.fresh("pre"), machine.fresh("post")
    op, a, b, k, r = z3.Ints("op a b k r")
    relation, misuse = machine.step(st, nxt, op, a, b, k, r)
    suite.holds(
        f"{label}: every step preserves the invariant with no host misuse",
        [machine.invariant(st), relation],
        z3.And(machine.invariant(nxt), z3.Not(misuse)),
    )
    suite.holds(
        f"{label}: the invariant implies no dangling reference and no leak",
        [machine.invariant(st)],
        machine.safe(st),
    )

    # The proof above would say nothing about an operation the rules had made
    # impossible, so each one must be enabled in some state the invariant allows.
    enabled_somewhere = []
    for code in range(OP_COUNT):
        st, nxt = machine.fresh(f"can{code}.pre"), machine.fresh(f"can{code}.post")
        op, a, b, k, r = z3.Ints(f"can{code}.op can{code}.a can{code}.b can{code}.k can{code}.r")
        relation, _ = machine.step(st, nxt, op, a, b, k, r)
        enabled_somewhere += [machine.invariant(st), relation, op == code]
    suite.witness(f"{label}: every operation is still possible", (enabled_somewhere, None))


def check_storage(suite: Suite, objects: int, max_depth: int, steps: int) -> None:
    full = Rules()
    check_induction(suite, "S one arena, rules S1-S5", full, objects, max_depth)

    def shortest(rules: Rules, goal: Callable[[Trace], list]) -> list[Candidate]:
        """Candidates in order of execution length, so the first found is a shortest."""
        candidates = []
        for length in range(1, steps + 1):
            trace = unroll(Machine(rules, objects, max_depth), length)
            candidates.append((trace.constraints + goal(trace), trace.describe))
        return candidates

    def allocates(trace: Trace, where: Callable) -> z3.BoolRef:
        """Some step allocates an object for which `where(state, holder, kind, region)` holds."""
        return z3.Or([z3.And(op == OP_ALLOC, where(trace.states[t], a, k, r)) for t, (op, a, b, k, r) in enumerate(trace.ops)])

    def returns_to_depth_zero(trace: Trace) -> z3.BoolRef:
        return trace.states[-1].depth == 0

    # Each rule is needed: without it a bad state is reachable.
    mutants = [
        ("S1 holder lifetime", replace(full, holder_lifetime=False), "dangling"),
        ("S2 innermost allocation", replace(full, innermost_allocation=False), "dangling"),
        ("S3a marker word", replace(full, marker_word=False), "host free"),
        ("S3b never unique", replace(full, never_unique=False), "host realloc"),
        ("S4 arena closure", replace(full, arena_closure=False), "leak"),
        ("S5 death-edge release", replace(full, death_edge_release=False), "leak"),
    ]
    for name, rules, kind in mutants:
        suite.breaks(f"S one arena without {name}: {kind}", *shortest(rules, lambda trace: [trace.violation(kind)]))

    # The rules still allow what they are for.
    suite.witness(
        "S one arena: a block owning another block is allocated, then reclaimed by its region's exit",
        *shortest(
            full,
            lambda trace: [
                trace.clean(),
                allocates(trace, lambda st, holder, kind, region: z3.And(kind == ARENA, region >= 1, at(st.kind, holder) == ARENA)),
                returns_to_depth_zero(trace),
            ],
        ),
    )

    def no_heap_left(trace: Trace) -> z3.BoolRef:
        last = trace.states[-1]
        return z3.And([z3.Not(z3.And(last.live[i], last.kind[i] == HEAP)) for i in range(objects)])

    suite.witness(
        "S one arena: a frame object owning a heap object is reclaimed, and the heap object freed",
        *shortest(
            full,
            lambda trace: [
                trace.clean(),
                allocates(trace, lambda st, holder, kind, region: z3.And(kind == FRAME, region >= 1)),
                allocates(trace, lambda st, holder, kind, region: z3.And(kind == HEAP, at(st.kind, holder) == FRAME)),
                returns_to_depth_zero(trace),
                no_heap_left(trace),
            ],
        ),
    )

    # Allocating into an enclosing region (a callee building its result in the
    # caller's region) needs an arena per region.
    per_region = replace(full, runtime="per_region", innermost_allocation=False)
    check_induction(suite, "S arena per region, rules S1 S3 S4 S5", per_region, objects, max_depth)
    suite.witness(
        "S arena per region: a block is allocated into an enclosing region and outlives the inner one",
        *shortest(
            per_region,
            lambda trace: [
                trace.clean(),
                allocates(trace, lambda st, holder, kind, region: z3.And(kind == ARENA, region >= 1, region < st.depth)),
                returns_to_depth_zero(trace),
            ],
        ),
    )
    suite.breaks(
        "S arena per region without S1 holder lifetime: dangling",
        *shortest(replace(per_region, holder_lifetime=False), lambda trace: [trace.violation("dangling")]),
    )


# ---------------------------------------------------------------------------
# L. Escape lattice (src/lir/escape_arena.zig `EscapeState`)
# ---------------------------------------------------------------------------

BOTTOM = z3.BitVecVal(0, 2)
MAY_RETURN = z3.BitVecVal(1, 2)
ESCAPES_EXTERN = z3.BitVecVal(2, 2)
TOP = z3.BitVecVal(3, 2)


def esc_leq(a, b):
    return (a & b) == a


def call_transfer(arg, param, target, *, overwrite: bool = False):
    """The escape of a call argument, as `solveProcLocalEscapes` computes it.

    `arg` is the argument's escape from its other uses, `param` the callee's
    summary for the position, `target` the escape of the call's result.
    """
    extern = z3.If((param & ESCAPES_EXTERN) != 0, ESCAPES_EXTERN, BOTTOM)
    returned = (param & MAY_RETURN) != 0
    if overwrite:
        return z3.If(returned, target, arg | extern)
    return arg | extern | z3.If(returned, target, BOTTOM)


def check_lattice(suite: Suite) -> None:
    a, b, c, a2, b2, c2 = z3.BitVecs("a b c a2 b2 c2", 2)

    def laws(join):
        return z3.And(
            join(join(a, b), c) == join(a, join(b, c)),
            join(a, b) == join(b, a),
            join(a, a) == a,
            join(BOTTOM, a) == a,
            join(TOP, a) == TOP,
            esc_leq(a, join(a, b)),
            z3.Implies(z3.And(esc_leq(a, c), esc_leq(b, c)), esc_leq(join(a, b), c)),
        )

    suite.holds("L1 join is the least upper bound of a bounded semilattice", [], laws(lambda x, y: x | y))
    suite.breaks("L1 with meet in place of join", ([z3.Not(laws(lambda x, y: x & y))], None))

    grows = z3.And(esc_leq(a, a2), esc_leq(b, b2), esc_leq(c, c2))
    suite.holds(
        "L2 the call transfer is monotone, so the fixpoint iteration converges",
        [grows],
        esc_leq(call_transfer(a, b, c), call_transfer(a2, b2, c2)),
    )
    suite.breaks(
        "L2 with the result's escape overwriting the argument's",
        ([grows, z3.Not(esc_leq(call_transfer(a, b, c, overwrite=True), call_transfer(a2, b2, c2, overwrite=True)))], None),
    )


# ---------------------------------------------------------------------------


def main() -> int:
    parser = argparse.ArgumentParser(description="Z3 checks for the storage rules behind stack promotion and scoped arenas.")
    parser.add_argument("-v", "--verbose", action="store_true", help="print the execution each `breaks` and `witness` check finds")
    parser.add_argument("--objects", type=int, default=4, help="objects in the storage machine (default 4)")
    parser.add_argument("--depth", type=int, default=3, help="deepest region nesting (default 3)")
    parser.add_argument("--steps", type=int, default=6, help="longest execution `breaks` and `witness` search for (default 6)")
    args = parser.parse_args()
    if args.objects < 3 or args.depth < 2 or args.steps < 6:
        parser.error("the executions the checks look for need --objects >= 3, --depth >= 2 and --steps >= 6")

    suite = Suite(args.verbose)
    check_storage(suite, args.objects, args.depth, args.steps)
    check_lattice(suite)

    if suite.failed:
        print(f"\n{len(suite.failed)} of {suite.count} checks FAILED:")
        for name in suite.failed:
            print(f"  {name}")
        return 1
    print(f"\nall {suite.count} checks passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())
