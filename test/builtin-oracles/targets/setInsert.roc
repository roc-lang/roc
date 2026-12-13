app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench

## A byte set has at most 256 distinct keys. Preserve first insertion order
## and check membership of absent keys as well as present ones.
generator : Fuzz.Generator(List(U8))
generator = Fuzz.map2(
	Fuzz.list(Fuzz.u8, 512),
	Fuzz.u8_in(0, 3),
	|values, mode| {
		match mode {
			0 => values.map(|v| v % 4)
			1 => values.map(|v| v % 32)
			_ => values
		}
	},
)

first_seen : List(U8) -> List(U8)
first_seen = |data| data.fold([], |xs, key| if (xs.contains(key)) xs else xs.append(key))

Failure : [Correct, WrongMembers, WrongOrder, WrongLength, WrongPresence, ExcessAllocs, ExcessBytes]

judge : List(U8), List(U8), U64, Bool, Bool, U64, U64, U64 -> Failure
judge = |expected, got, len, empty, membership_ok, n, allocations, bytes| {
	# The two backing arrays grow geometrically and stop at 256 keys.
	# Allow sixteen allocation or growth events per array.
	if allocations > 32 {
		return ExcessAllocs
	}
	if bytes > 1024 + 128 * U64.min(n, 256) {
		return ExcessBytes
	}
	if len != expected.len() or got.len() != len or empty != expected.is_empty() {
		return WrongLength
	}
	if !membership_ok {
		return WrongPresence
	}
	if got != expected {
		return if (got.all(|key| expected.contains(key)) and expected.all(|key| got.contains(key))) WrongOrder else WrongMembers
	}
	Correct
}

observe! : Set(U8), List(U8), U64, Star.Stats => {}
observe! = |set, expected, n, stats| {
	var $membership_ok = Bool.True
	for i in (0.U64).until(256) {
		key = i.to_u8_wrap()
		if set.contains(key) != expected.contains(key) or set.subscript(key) != expected.contains(key) {
			$membership_ok = Bool.False
		}
	}
	got = set.to_list()
	len = set.len()
	empty = set.is_empty()
	reason = judge(expected, got, len, empty, $membership_ok, n, stats.allocs + stats.reallocs, stats.requested_bytes)
	if reason != Correct {
		crash "byte set ${Str.inspect(reason)}: expected ${Str.inspect(expected)}, got ${Str.inspect(got)}, stats ${Str.inspect(stats)}"
	}
	if judge(expected, got, len, empty, Bool.False, n, 0, 0) != WrongPresence {
		crash "corrupted membership went undetected"
	}
	Star.mark!("mutant:incorrect membership")
	if len > 1 {
		if judge(expected, got.rev(), len, empty, Bool.True, n, 0, 0) != WrongOrder {
			crash "reversed insertion order went undetected"
		}
		Star.mark!("mutant:reverse order")
	}
	if len > 0 and len < n {
		if judge(expected, got, n, empty, Bool.True, n, 0, 0) != WrongLength {
			crash "counting duplicate keys went undetected"
		}
		Star.mark!("mutant:duplicate count")
	}
	if len == 256 {
		if judge(expected, got, len, empty, Bool.True, n, n, 0) != ExcessAllocs {
			crash "allocating on every insert went undetected"
		}
		Star.mark!("mutant:allocate every insert")
		if judge(expected, got, len, empty, Bool.True, n, 0, 16 * n * n) != ExcessBytes {
			crash "copying both backing arrays on each insert went undetected"
		}
		Star.mark!("mutant:copy every insert")
	}
}

build : List(U8) -> Set(U8)
build = |data| data.fold(Set.empty(), Set.insert)

check! : List(U8) => {}
check! = |data| {
	expected = first_seen(data)
	n = data.len()
	built = Star.measure!("insert", || build(data))
	observe!(built.value, expected, n, built.stats)
	removed = Star.measure!("remove", || data.fold(built.value, Set.remove))
	observe!(removed.value, [], n, removed.stats)
	# The retained alias must still enumerate all original members.
	observe!(built.value, expected, n, built.stats)
	if n == 0 {
		Star.mark!("empty")
	}
	if expected.len() == 256 {
		Star.mark!("all bytes")
	}
	if expected.len() == 1 {
		Star.mark!("singleton")
	}
}

all_keys : List(U8)
all_keys = List.from_iter((0.U64).until(256).iter().map(U64.to_u8_wrap))

property = Fuzz.target_with!({
	examples: [
		("empty", []),
		("zero", [0]),
		("seed", [1, 2, 1, 3, 2, 5, 8, 13, 21, 34, 55]),
		("byte limits", [255, 0, 255, 1, 128, 0]),
		("duplicate run", List.repeat(42, 512)),
		("grow to all keys", all_keys),
		("full then reverse", all_keys.concat(all_keys.rev())),
	].map(|(name, values)| Fuzz.example({ name, revision: "1", make: || values })),
	name: "setInsert",
	generator,
	test!: |data| {
		if data.len() > 512 {
			return Fuzz.reject
		}
		snapshot = data.map(|b| b)
		Star.expect_no_leaks!(|| check!(data))
		if data != snapshot {
			crash "Set insertion changed its input list"
		}
		Fuzz.keep
	},
	show: Str.inspect,
}).with_goals(["insert", "remove", "empty", "all bytes", "singleton", "mutant:incorrect membership", "mutant:reverse order", "mutant:duplicate count", "mutant:allocate every insert", "mutant:copy every insert"])

target = Star.suite([
	property,
	Bench.workload({
		name: "insert repeated bytes",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192, 16384],
		setup: |n| List.from_iter((0.U64).until(n).iter().map(U64.to_u8_wrap)),
		run: build,
		max_growth: Linear,
	}),
])
