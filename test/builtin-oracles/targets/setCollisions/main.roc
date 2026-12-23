app [target] { model: "../../set-model/main.roc", pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import model.Model
import OraclePolicy

# Equality ignores payload; every key deliberately hashes to the same bucket.
# Payload and nested list allocations exercise copying, retention, and release.
Key := { raw : U8, payload : Str, nested : List(Str) }.{
	is_eq : Key, Key -> Bool
	is_eq = |a, b| a.raw % 32 == b.raw % 32

	to_hash : Key, Hasher -> Hasher
	to_hash = |_, hasher| Hasher.write_u64(hasher, 0)
}

make : U8 -> Key
make = |raw| {
	payload = "a heap allocated Set key representative: ${raw.to_str()}"
	Key.{ raw, payload, nested: [payload, payload] }
}

generator : Fuzz.Generator(Model.Input)
generator = {
	initial: Fuzz.list(Fuzz.u8, 64),
	capacity: Fuzz.u64_in(0, 100),
	stop: Fuzz.u64_in(0, 35),
	shared: Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1),
	ops: Fuzz.list(Fuzz.map({ kind: Fuzz.u8_in(0, 12), value: Fuzz.u8, capacity: Fuzz.u64_in(0, 100), items: Fuzz.list(Fuzz.u8, 32) }.Fuzz, |op| Model.operation(op.kind, op.value, op.capacity, op.items)), 32),
}.Fuzz

check_key : Key -> [CorruptPayload, Correct]
check_key = |item| {
	if item.payload != "a heap allocated Set key representative: ${item.raw.to_str()}" or item.nested != [item.payload, item.payload] {
		return CorruptPayload
	}
	Correct
}

token : Key -> U8
token = |item| {
	if check_key(item) != Correct {
		crash "Set corrupted a refcounted key payload"
	}
	item.raw
}

CollKey := { id : U64 }.{
	is_eq : CollKey, CollKey -> Bool
	is_eq = |a, b| a.id == b.id

	to_hash : CollKey, Hasher -> Hasher
	to_hash = |k, hasher| Hasher.write_u64(hasher, k.id % 3)
}

static_seed_set : Set(U8)
static_seed_set = Set.from_list([10, 11, 12, 13, 14, 15, 16, 17])

check_hardening! : U8 => {}
check_hardening! = |shift| {
	# `#14056`: `Set.reserve` -> `ReserveAgain` under hash collisions.
	s0 = Set.with_capacity(4).insert(make(shift)).insert(make(shift.plus_wrap(1)))
	s1 = s0.reserve(8)
	alias = s1
	s2 = s1.reserve(24)
	if s2.capacity() < s2.len() + 24 or s2 != alias or alias.to_list().any(|k| check_key(k) != Correct) or s2.to_list().any(|k| check_key(k) != Correct) {
		crash "Set.reserve ReserveAgain failed under hash collisions"
	}
	s_uniq = Set.with_capacity(4).insert(make(shift.plus_wrap(2))).reserve(8).reserve(24)
	if s_uniq.capacity() < 25 or !s_uniq.contains(make(shift.plus_wrap(2))) {
		crash "unique colliding Set.reserve ReserveAgain failed"
	}

	# `RM+D` #3: `CollKey` (`id % 3`) delete/reinsert churn + bidirectional `from_list(to_list)`.
	var $cs = Set.single(CollKey.{ id: 0 })
	for i in (1.U64).until(12) {
		$cs = $cs.insert(CollKey.{ id: i })
	}
	for i in (0.U64).until(6) {
		$cs = $cs.remove(CollKey.{ id: i * 2 })
	}
	$cs = $cs.insert(CollKey.{ id: 0 }).insert(CollKey.{ id: 4 })
	if $cs.len() != 8 or !$cs.contains(CollKey.{ id: 0 }) or $cs.contains(CollKey.{ id: 2 }) {
		crash "CollKey delete/reinsert churn lost or retained wrong member"
	}
	rebuilt = Set.from_list($cs.to_list())
	if rebuilt != $cs or $cs != rebuilt {
		crash "CollKey Set failed bidirectional from_list/to_list equality"
	}
	if rebuilt.remove(CollKey.{ id: 0 }) == $cs {
		crash "CollKey lost member went undetected"
	}

	# `RM+D` #3: >6-entry seed-0 static `Set` constant branched into runtime churn.
	k_rt = 10 + (shift % 8)
	s_churn = static_seed_set.insert(20 + (shift % 4)).remove(k_rt).insert(k_rt)
	if static_seed_set.len() != 8 or !static_seed_set.contains(k_rt) or Set.from_list(s_churn.to_list()) != s_churn {
		crash "static seed-0 Set failed under runtime churn"
	}
	Star.mark!("reserve again")
	Star.mark!("collkey churn")
	Star.mark!("static seed set")
	Star.mark!("mutant:collkey lost member")
}

check! : Model.Input => {}
check! = |input| {
	# Prepare all possible representatives before measuring Set calls.
	# Rotate by a runtime input byte, so the table and its payloads
	# must be built on the heap on this run. A constant table would
	# let the compiler lift every refcounted key into static storage.
	shift = input.initial.first() ?? input.capacity.to_u8_wrap()
	keys = Model.inputs(256, |i| make(i.plus_wrap(shift)))
	lookup = |k| keys.get(k.minus_wrap(shift).to_u64()) ?? crash "missing representative"
	# Shared table representatives drive the sequence; every replay builds
	# fresh keys, each owning its payload string and nested list.
	OraclePolicy.branch_lss!(
		|{}| Model.run!(input, lookup, make, |k| k.raw, token, |k| k, measure!, Star.live_alloc_count!, Star.mark!),
		|{}| Model.run_relaxed!(input, lookup, make, |k| k.raw, token, |k| k, measure!, Star.live_alloc_count!, Star.mark!),
	)
	check_hardening!(shift)
	match input.initial.first() {
		Ok(k) => {
			key = lookup(k)
			changed = Key.{ raw: key.raw, payload: key.payload, nested: key.nested.drop_last(1) }
			if check_key(key) != Correct or check_key(changed) != CorruptPayload {
				crash "lost nested payload went undetected"
			}
			Star.mark!("mutant:lost payload")
		}
		Err(_) => {}
	}
}

measure! : Str, (() -> Set(Key)) => Model.Cost(Key)
measure! = |label, action| {
	{ value, stats } = Star.measure!(label, || action())
	{ value, allocs: stats.allocs + stats.reallocs, bytes: stats.requested_bytes }
}

property = Fuzz.target_with!({
	examples: Model.examples.map(|(name, input)| Fuzz.example({ name, revision: "1", make: || input })),
	name: "setCollisions",
	generator,
	test!: |input| {
		if !Model.valid(input) {
			return Fuzz.reject
		}
		# Keep the original whole-property guard in addition to the
		# operation-level measurements used for regression detection.
		Star.expect_no_leaks!(
			|| OraclePolicy.branch_lss!(
				|{}| Star.expect_allocs_at_most!(100000, || check!(input)),
				|{}| check!(input),
			),
		)
		Fuzz.keep
	},
	show: Str.inspect,
}).with_goals(Model.goals.concat(["mutant:replace representative", "mutant:lost payload", "reserve again", "collkey churn", "static seed set", "mutant:collkey lost member"]))

BenchKey := { id : U64 }.{
	is_eq : BenchKey, BenchKey -> Bool
	is_eq = |a, b| a.id == b.id

	to_hash : BenchKey, Hasher -> Hasher
	to_hash = |k, hasher| Hasher.write_u64(hasher, k.id // 8)
}

target = Star.suite([
	property,
	Bench.workload({
		name: "setCollisions clustered hashes",
		cases: Model.sizes,
		setup: |n| List.from_iter((0.U64).until(n).iter().map(|id| BenchKey.{ id })),
		run: |xs| xs.fold(Set.empty(), Set.insert),
		max_growth: Linear,
	}),
])
