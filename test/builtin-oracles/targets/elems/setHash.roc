app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy

## `Set.is_eq` and `Set.to_hash` against a sorted-list model and an exact
## hash reference.
##
## Members are `Tok`s that own a nested `List(Str)` payload. Equality uses
## the id alone and the hash writes `id // 2`, so ids `2j` and `2j + 1` are
## distinct members with identical hashes. The documented hash writes the
## length, then the order-independent combination (XOR) of the members'
## finished hashes. In a set made of complete twin pairs every finished
## hash cancels, so its hash must equal `write_u64(write_u64(h, len), 0)`,
## which this file computes from public `Hasher` primitives.
##
## `Hasher` is opaque. Two hashers are compared through a probe key whose
## equality always holds: `Set.single(a).contains(b)` finds `b` exactly
## when the two hashes select the same bucket and fingerprint. Equal hashes
## are always found. Different hashes are found with probability about
## 1/2048, so inequality is checked as a count over 32 salted trials.
Tok := { id : U8, payload : List(Str) }.{
	is_eq : Tok, Tok -> Bool
	is_eq = |a, b| a.id == b.id

	to_hash : Tok, Hasher -> Hasher
	to_hash = |member, hasher| Hasher.write_u8(hasher, member.id // 2)
}

## Mode 0 hashes with the builtin under test. Mode 1 is the twin-pair
## reference. Modes 2 to 4 are defective hashes for the mutant witnesses:
## an order-dependent fold, one that ignores the members, and one that
## ignores the incoming hasher state.
Probe := { mode : U8, set : Set(Tok), salt : U64 }.{
	is_eq : Probe, Probe -> Bool
	is_eq = |_, _| Bool.True

	to_hash : Probe, Hasher -> Hasher
	to_hash = |probe, hasher| {
		salted = Hasher.write_u64(hasher, probe.salt)
		len = probe.set.len()
		match probe.mode {
			0 => Set.to_hash(probe.set, salted)
			1 => Hasher.write_u64(Hasher.write_u64(salted, len), 0)
			2 => probe.set.to_list().fold(Hasher.write_u64(salted, len), |acc, member| Tok.to_hash(member, acc))
			3 => Hasher.write_u64(salted, len)
			_ => Set.to_hash(probe.set, hasher)
		}
	}
}

payload : U8 -> List(Str)
payload = |id| ["payload ${id.to_str()} ".repeat(3), "second string for member ${id.to_str()}"]

tok : U8 -> Tok
tok = |id| Tok.{ id, payload: payload(id) }

salts : U64
salts = 32

## Salted trials in which the second probe hash was found in a table that
## holds the first.
agreements : U8, Set(Tok), U64, U8, Set(Tok), U64 -> U64
agreements = |mode_a, a, salt_a, mode_b, b, salt_b|
	(0.U64).until(salts).iter().fold(
		0,
		|n, s| {
			table = Set.single(Probe.{ mode: mode_a, set: a, salt: salt_a + s })
			if (table.contains(Probe.{ mode: mode_b, set: b, salt: salt_b + s })) n + 1 else n
		},
	)

## Equal hashes agree in every trial; different hashes in at most a few.
Hashes : [Equal, Different, Mixed]

hashes : U64 -> Hashes
hashes = |n| if (n == salts) Equal else if (n <= 8) Different else Mixed

model : List(U8) -> List(U8)
model = |ids| ids.fold([], |xs, id| if (xs.contains(id)) xs else xs.append(id)).sort_with(|a, b| if (a < b) Before else if (a > b) After else Same)

ids_of : Set(Tok) -> List(U8)
ids_of = |set| set.to_list().map(|t| t.id).sort_with(|a, b| if (a < b) Before else if (a > b) After else Same)

twins : List(U8) -> List(U8)
twins = |ids| ids.fold([], |xs, id| xs.append(id - id % 2).append(id - id % 2 + 1))

build : List(U8) -> Set(Tok)
build = |ids| ids.fold(Set.empty(), |set, id| set.insert(tok(id)))

## The same members in another insertion order and table shape: rotated
## and reversed into spare capacity, with an extra member inserted and
## removed so removal reorders the entries.
rebuild : List(U8), U8, U8 -> Set(Tok)
rebuild = |ids, rotation, extra| {
	n = ids.len()
	k = if (n == 0) 0 else rotation.to_u64() % n
	order = ids.drop_first(k).concat(ids.take_first(k)).rev()
	filled = order.fold(Set.with_capacity(n + 8), |set, id| set.insert(tok(id)))
	if (ids.contains(extra)) filled else filled.insert(tok(extra)).remove(tok(extra))
}

Input : { ids : List(U8), rotation : U8, extra : U8, replacement : U8 }

expect_live! : Str, U64 => {}
expect_live! = |statement, expected| {
	actual = Star.live_alloc_count!()
	if actual != expected {
		crash "${statement}: ${actual.to_str()} live allocations after the statement, expected ${expected.to_str()}"
	}
}

## `Set.is_eq` borrows both sets, allocates nothing, and agrees with the
## sorted-list model.
check_eq! : Str, Set(Tok), Set(Tok), Bool => {}
check_eq! = |label, a, b, expected| {
	sizes = a.len() + b.len()
	before = Star.live_alloc_count!()
	observed = Star.measure!(label, || Set.is_eq(a, b))
	expect_live!(label, before)
	# Both operands are read again, so neither may die at the statement.
	if a.len() + b.len() != sizes {
		crash "Set.is_eq (${label}) changed an operand"
	}
	if observed.value != expected {
		crash "Set.is_eq (${label}) returned ${Str.inspect(observed.value)}, the model says ${Str.inspect(expected)}"
	}
	if OraclePolicy.lss_violated(observed.stats.allocs + observed.stats.reallocs != 0) {
		crash "Set.is_eq (${label}) allocated"
	}
}

check! : Input => {}
check! = |{ ids, rotation, extra, replacement }| {
	members = model(ids)
	a = build(ids)
	b = rebuild(ids, rotation, extra)
	if ids_of(b) != members or ids_of(a) != members {
		crash "the inputs do not hold the modelled members"
	}

	# Equality against the model: equal sets, a set with one member
	# replaced, and a set with one more member.
	check_eq!("equal", a, b, Bool.True)
	check_eq!("reflexive", a, a, Bool.True)
	missing_extra = !members.contains(extra) and extra < 64
	larger = if (missing_extra) a.insert(tok(extra)) else a
	if missing_extra {
		check_eq!("one more", a, larger, Bool.False)
		check_eq!("one fewer", larger, a, Bool.False)
		Star.mark!("different length")
	}
	# The replacement hashes differently from the member it replaces (twins
	# hash alike), so the XOR combination must change.
	changed = match members.get(replacement.to_u64() % (members.len() + 1)) {
		Ok(gone) =>
			match all_ids.find_first(|id| !members.contains(id) and id // 2 != gone // 2) {
				Ok(absent) => a.remove(tok(gone)).insert(tok(absent))
				Err(_) => a
			}
		Err(_) => a
	}
	if changed.len() == a.len() and ids_of(changed) != members {
		check_eq!("one replaced", a, changed, Bool.False)
		check_eq!("one replaced reversed", changed, a, Bool.False)
		Star.mark!("same length, different member")
	}

	# Hashing a set inside a lookup allocates nothing and frees nothing.
	table = Set.single(Probe.{ mode: 0, set: a, salt: 7 })
	before = Star.live_alloc_count!()
	found = Star.measure!("hash lookup", || table.contains(Probe.{ mode: 0, set: b, salt: 7 }))
	expect_live!("hash lookup", before)
	if table.len() != 1 or b.len() != members.len() or !found.value or OraclePolicy.lss_violated(found.stats.allocs + found.stats.reallocs != 0) {
		crash "hashing an equal set in a lookup allocated or disagreed"
	}

	# Equal sets hash equally whatever their insertion order or capacity.
	consistent = hashes(agreements(0, a, 0, 0, b, 0))
	if consistent != Equal {
		crash "Set.to_hash differs between equal sets built in different orders: ${Str.inspect(consistent)}"
	}
	# The exact reference on the twin closure.
	paired_ids = twins(members)
	paired = rebuild(paired_ids, rotation, extra)
	exact = hashes(agreements(0, paired, 0, 1, paired, 0))
	if exact != Equal {
		crash "Set.to_hash disagrees with write_u64(write_u64(h, len), 0) on a set of twin pairs: ${Str.inspect(exact)}"
	}
	# Different members, or another incoming state, must change the hash.
	if changed.len() == a.len() and ids_of(changed) != members {
		differ = hashes(agreements(0, a, 0, 0, changed, 0))
		if differ != Different {
			crash "Set.to_hash ignored a replaced member: ${Str.inspect(differ)}"
		}
		if hashes(agreements(3, a, 0, 3, changed, 0)) == Different {
			crash "a hash that ignores the members went undetected"
		}
		Star.mark!("mutant:ignores members")
	}
	salted = hashes(agreements(0, a, 0, 0, a, 1000))
	if salted != Different {
		crash "Set.to_hash ignored the incoming hasher state: ${Str.inspect(salted)}"
	}
	if hashes(agreements(4, a, 0, 4, a, 1000)) == Different {
		crash "a hash that ignores the incoming state went undetected"
	}
	Star.mark!("mutant:ignores incoming state")

	# Witnesses: the order-dependent fold and the member-blind hash both
	# fail the exact twin-pair reference.
	if hashes(agreements(3, paired, 0, 1, paired, 0)) == Equal {
		crash "a hash without the member combination went undetected"
	}
	Star.mark!("mutant:no combination")
	if a.to_list().map(|t| t.id // 2) != b.to_list().map(|t| t.id // 2) {
		if hashes(agreements(2, a, 0, 2, b, 0)) == Equal {
			crash "an order-dependent hash went undetected"
		}
		Star.mark!("mutant:order-dependent hash")
	}
	if members.is_empty() {
		Star.mark!("empty")
	}
	if members.len() == 64 {
		Star.mark!("all ids")
	}
	# The inputs are unchanged by every read.
	if ids_of(a) != members or ids_of(b) != members or a.to_list().any(|t| t.payload != payload(t.id)) {
		crash "a read changed a set"
	}
}

ids_gen : Fuzz.Generator(List(U8))
ids_gen = Fuzz.list(Fuzz.u8_in(0, 63), 48)

all_ids : List(U8)
all_ids = List.from_iter((0.U64).until(64).iter().map(U64.to_u8_wrap))

cases : List((Str, Input))
cases = [
	("empty", { ids: [], rotation: 0, extra: 5, replacement: 0 }),
	("single", { ids: [0], rotation: 0, extra: 1, replacement: 0 }),
	("twin pair", { ids: [2, 3], rotation: 1, extra: 63, replacement: 1 }),
	("highest", { ids: [63, 62, 0], rotation: 2, extra: 31, replacement: 2 }),
	("all ids", { ids: all_ids, rotation: 17, extra: 40, replacement: 9 }),
	("duplicates", { ids: [7, 7, 9, 7, 9, 11], rotation: 1, extra: 8, replacement: 0 }),
	("present extra", { ids: [1, 2, 3, 4, 5], rotation: 3, extra: 3, replacement: 4 }),
]

property = Fuzz.target_with!({
	name: "elemsSetHash",
	examples: cases.map(|(name, input)| Fuzz.example({ name, revision: "1", make: || input })),
	generator: { ids: ids_gen, rotation: Fuzz.u8, extra: Fuzz.u8_in(0, 70), replacement: Fuzz.u8 }.Fuzz,
	test!: |input| {
		if input.ids.len() > 64 or input.ids.any(|id| id > 63) {
			return Fuzz.reject
		}
		Star.expect_no_leaks!(|| check!(input))
		Fuzz.keep
	},
	show: Str.inspect,
}).with_goals(["equal", "reflexive", "one more", "one fewer", "one replaced", "one replaced reversed", "hash lookup", "different length", "same length, different member", "empty", "all ids", "mutant:ignores members", "mutant:ignores incoming state", "mutant:no combination", "mutant:order-dependent hash"])

target = Star.suite([
	property,
	Bench.workload({
		name: "equal sets in different orders",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup: |n| {
			items = List.from_iter((0.U64).until(n).iter())
			(items.fold(Set.empty(), Set.insert), items.rev().fold(Set.empty(), Set.insert))
		},
		run: |(a, b)| Set.is_eq(a, b),
		max_growth: Linear,
	}),
])
