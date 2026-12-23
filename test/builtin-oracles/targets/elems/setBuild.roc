app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy

## Construction and rendering: `Set.from_list`, `Set.single`, `Set.empty`,
## `Set.with_capacity` and `Set.to_inspect`.
##
## The reference is a first-occurrence list of keys. Members are U8, heap
## Str and nested List(Str) values built fresh from each key, so the set
## owns them. The source list of `from_list` takes five storage shapes:
## unique, retained by an alias, a unique seamless slice, a slice of a
## retained list, and a list with spare capacity. Every measured statement
## is followed by an exact live-allocation check: a consumed list and every
## duplicate it held are released at once, members move into the set, and
## the set owns at most its two backing arrays.
Input : { keys : List(U8), form : U8, removal : U8 }

Shape(item) : { fresh : U8 -> item, token : item -> U8, render : U8 -> Str }

first_seen : List(U8) -> List(U8)
first_seen = |keys| keys.fold([], |xs, k| if (xs.contains(k)) xs else xs.append(k))

## Removal moves the last member into the removed position.
model_remove : List(U8), U8 -> List(U8)
model_remove = |xs, k|
	match xs.find_first_index(|x| x == k) {
		Ok(i) => {
			last = xs.last() ?? crash "non-empty model without a last key"
			xs.take_first(xs.len() - 1).map_with_index(|x, j| if (j == i) last else x)
		}
		Err(_) => xs
	}

Verdict : [Correct, WrongMembers, WrongOrder, Leaked, OverReleased, Copied, WrongText]

judge : List(U8), List(U8), U64, U64, U64 -> Verdict
judge = |expected, actual, expected_live, actual_live, allocations| {
	if expected.len() != actual.len() or !expected.all(|k| actual.contains(k)) {
		return WrongMembers
	}
	if expected != actual {
		return WrongOrder
	}
	if allocations > 2 {
		return Copied
	}
	if actual_live > expected_live {
		return Leaked
	}
	if actual_live < expected_live {
		return OverReleased
	}
	Correct
}

render_expected : List(U8), (U8 -> Str) -> Str
render_expected = |keys, render| {
	inner = Str.join_with(keys.map(render), ", ")
	"Set.from_list([${inner}])"
}

text : U8 -> Str
text = |k| "k".repeat(24 + k.to_u64())

key_of : Str -> U8
key_of = |s| (s.count_utf8_bytes() - 24).to_u8_wrap()

cost! : Shape(item), U8 => U64
cost! = |shape, k| {
	before = Star.live_alloc_count!()
	item = (shape.fresh)(k)
	after = Star.live_alloc_count!()
	if (shape.token)(item) != k {
		crash "a fresh member did not round-trip its key"
	}
	after - before
}

## The duplicates' allocations: every occurrence after the first.
duplicate_cost! : Shape(item), List(U8) => U64
duplicate_cost! = |shape, keys| {
	var $seen = []
	var $total = 0
	for k in keys {
		if $seen.contains(k) {
			$total = $total + cost!(shape, k)
		} else {
			$seen = $seen.append(k)
		}
	}
	$total
}

## Build the source list in the requested storage shape. Returns the list,
## an optional retained owner, the allocations the list releases when
## `from_list` consumes it (none while another owner keeps it), and the keys
## of the members its allocation holds outside its view. A seamless slice
## keeps the members dropped before it until its allocation is freed, so
## consuming a unique slice releases those members too.
Source(item) : { list : List(item), keeper : List(item), owned : U64, hidden : List(U8) }

source : Shape(item), List(U8), U8 -> Source(item)
source = |shape, keys, form| {
	items = keys.map(shape.fresh)
	match form % 5 {
		0 => { list: items, keeper: [], owned: if (keys.is_empty()) 0 else 1, hidden: [] }
		1 => { list: items, keeper: items, owned: 0, hidden: [] }
		2 => {
			if keys.is_empty() {
				{ list: items, keeper: [], owned: 0, hidden: [] }
			} else {
				big = [(shape.fresh)(0), (shape.fresh)(1)].concat(items)
				{ list: big.drop_first(2), keeper: [], owned: 1, hidden: [0, 1] }
			}
		}
		3 => {
			big = [(shape.fresh)(0)].concat(items)
			{ list: big.drop_first(1), keeper: big, owned: 0, hidden: [0] }
		}
		_ => {
			spare = items.fold(List.with_capacity(keys.len() + 16), |acc, item| acc.append(item))
			{ list: spare, keeper: [], owned: 1, hidden: [] }
		}
	}
}

form_name : U8 -> Str
form_name = |form|
	match form % 5 {
		0 => "unique list"
		1 => "shared list"
		2 => "unique slice"
		3 => "shared slice"
		_ => "spare capacity"
	}

expect_live! : Str, U64 => {}
expect_live! = |statement, expected| {
	actual = Star.live_alloc_count!()
	if actual != expected {
		crash "${statement}: ${actual.to_str()} live allocations, expected ${expected.to_str()}"
	}
}

balanced! : Str, (() => {}) => {}
balanced! = |statement, scenario!| {
	base = Star.live_alloc_count!()
	scenario!()
	# The label is a literal: building a message here would itself be a
	# live allocation at the read.
	left = Star.live_alloc_count!()
	if left != base {
		crash "${statement} after dropping its result: ${left.to_str()} live allocations, expected ${base.to_str()}"
	}
}

from_list_statement! : Shape(item), List(U8), U8, U8 => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
from_list_statement! = |shape, keys, form, removal| {
	expected = first_seen(keys)
	duplicates = duplicate_cost!(shape, keys)
	{ list, keeper, owned, hidden } = source(shape, keys, form)
	var $hidden_cost = 0
	for k in hidden {
		$hidden_cost = $hidden_cost + cost!(shape, k)
	}
	form_kind = form % 5
	consumed = keeper.is_empty() and (form_kind == 0 or form_kind == 2 or form_kind == 4)
	snapshot = keeper.map(shape.token)
	before = Star.live_alloc_count!()
	built = Star.measure!("from_list", || Set.from_list(list))
	after = Star.live_alloc_count!()
	allocations = built.stats.allocs + built.stats.reallocs
	released = if (consumed) owned + $hidden_cost + duplicates else 0
	expected_live = before + allocations - released
	actual = built.value.to_list().map(shape.token)
	verdict = judge(expected, actual, expected_live, after, OraclePolicy.measured_allocations(allocations))
	if verdict != Correct or OraclePolicy.lss_violated(built.stats.reallocs != 0) {
		crash "Set.from_list from a ${form_name(form)}: ${Str.inspect(verdict)}, members ${Str.inspect(actual)}, expected ${Str.inspect(expected)}, ${after.to_str()} live against ${expected_live.to_str()}, ${Str.inspect(built.stats)}"
	}
	if built.value.len() != expected.len() or built.value.is_empty() != expected.is_empty() or built.value.capacity() < expected.len() {
		crash "Set.from_list reported the wrong length or capacity"
	}
	for k in (0.U64).until(48).iter().map(U64.to_u8_wrap) {
		if built.value.contains((shape.fresh)(k)) != expected.contains(k) {
			crash "Set.from_list membership of ${k.to_str()} disagrees with the model"
		}
	}
	if keeper.map(shape.token) != snapshot {
		crash "Set.from_list changed its retained source list"
	}
	Star.mark!(form_name(form))
	# Witnesses on the same observation.
	if expected.len() > 1 {
		if judge(expected, actual.rev(), expected_live, after, allocations) != WrongOrder {
			crash "a reversed order went undetected"
		}
		Star.mark!("mutant:reversed order")
	}
	if expected.len() < keys.len() {
		last_seen = keys.rev().fold([], |xs, k| if (xs.contains(k)) xs else xs.prepend(k))
		if last_seen != expected {
			if judge(expected, last_seen, expected_live, after, allocations) != WrongOrder {
				crash "keeping the last occurrence went undetected"
			}
			Star.mark!("mutant:last occurrence")
		}
		if duplicates > 0 and consumed {
			if judge(expected, actual, expected_live, after + duplicates, allocations) != Leaked {
				crash "retained duplicates went undetected"
			}
			Star.mark!("mutant:retained duplicate")
		}
	}
	if !expected.is_empty() {
		if judge(expected, actual.drop_last(1), expected_live, after, allocations) != WrongMembers {
			crash "a lost member went undetected"
		}
		Star.mark!("mutant:lost member")
		if judge(expected, actual, expected_live, after, 3) != Copied {
			crash "a growth copy went undetected"
		}
		Star.mark!("mutant:growth copy")
	}

	# Rendering, before and after a removal that reorders the members.
	render_check!(built.value, expected, shape)
	gone = expected.get(removal.to_u64() % (expected.len() + 1)) ?? 200
	removed = built.value.remove((shape.fresh)(gone))
	render_check!(removed, model_remove(expected, gone), shape)
}

## `Set.to_inspect` renders members in iteration order with `Str.inspect`.
## The rendered string is the only allocation that outlives the statement.
render_check! : Set(item), List(U8), Shape(item) => {}
render_check! = |set, keys, shape| {
	want = render_expected(keys, shape.render)
	before = Star.live_alloc_count!()
	shown = Star.measure!("to_inspect", || Set.to_inspect(set))
	heap = if (shown.value.count_utf8_bytes() > 23) 1 else 0
	expect_live!("Set.to_inspect", before + heap)
	if shown.value != want {
		crash "Set.to_inspect rendered ${shown.value}, expected ${want}"
	}
	if Str.inspect(set) != want {
		crash "Str.inspect of a Set disagrees with Set.to_inspect"
	}
	if keys.len() > 1 {
		if render_expected(keys.rev(), shape.render) == shown.value {
			crash "a reversed rendering went undetected"
		}
		Star.mark!("mutant:reversed rendering")
	}
	if shown.value.replace_first("Set.from_list(", "Dict.from_list(") == want {
		crash "a Dict prefix went undetected"
	}
	Star.mark!("mutant:wrong prefix")
}

## `Set.single` moves its member into a new set of at most two arrays,
## whether or not another owner keeps the member alive.
single_statement! : Shape(item), U8, Bool => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
single_statement! = |shape, k, shared| {
	member = (shape.fresh)(k)
	keeper = if (shared) [member] else []
	before = Star.live_alloc_count!()
	one = Star.measure!("single", || Set.single(member))
	allocations = one.stats.allocs + one.stats.reallocs
	after = Star.live_alloc_count!()
	verdict = judge([k], one.value.to_list().map(shape.token), before + allocations, after, OraclePolicy.measured_allocations(allocations))
	if verdict != Correct or !one.value.contains((shape.fresh)(k)) or one.value.len() != 1 {
		crash "Set.single (shared: ${Str.inspect(shared)}): ${Str.inspect(verdict)}"
	}
	if keeper.map(shape.token) != (if (shared) [k] else []) {
		crash "Set.single changed a retained member"
	}
	Star.mark!(if (shared) "single shared" else "single unique")
}

## `Set.empty` and `Set.with_capacity`: no members, the requested room, and
## no allocation for an empty request.
empty_statement! : Shape(item), U64 => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
empty_statement! = |shape, requested| {
	before = Star.live_alloc_count!()
	nothing = Star.measure!("empty", || Set.empty())
	expect_live!("Set.empty", before)
	if OraclePolicy.lss_violated(nothing.stats.allocs != 0) or nothing.value.len() != 0 or !nothing.value.is_empty() or nothing.value.capacity() != 0 or nothing.value.contains((shape.fresh)(1)) {
		crash "Set.empty was not an unallocated empty set"
	}
	if Set.to_inspect(nothing.value) != "Set.from_list([])" {
		crash "Set.to_inspect of an empty set"
	}
	start = Star.live_alloc_count!()
	room = Star.measure!("with_capacity", || Set.with_capacity(requested))
	allocations = room.stats.allocs + room.stats.reallocs
	expect_live!("Set.with_capacity", start + allocations)
	if room.value.capacity() < requested or room.value.len() != 0 or OraclePolicy.lss_violated(allocations > 2 or (requested == 0 and allocations != 0)) {
		crash "Set.with_capacity(${requested.to_str()}) gave capacity ${room.value.capacity().to_str()} with ${allocations.to_str()} allocations"
	}
	if room.value.contains((shape.fresh)(0)) {
		crash "Set.with_capacity produced a member"
	}
}

## `Set.clear`: a unique set is cleared in place and keeps its capacity; a
## shared one clears to an empty set with a capacity of 0 and leaves the
## other reference's members alone. Neither allocates.
clear_statement! : Shape(item), List(U8), Bool => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
clear_statement! = |shape, keys, shared| {
	set = keys.fold(Set.with_capacity(keys.len() + 1), |acc, k| acc.insert((shape.fresh)(k)))
	room = set.capacity()
	keeper = if (shared) set else Set.empty()
	cleared = Star.measure!("clear", || set.clear())
	stats = cleared.stats
	want = if (shared) 0 else room
	if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 0 or stats.requested_bytes > 0) or !cleared.value.is_empty() or cleared.value.capacity() != want {
		crash "Set.clear (shared: ${Str.inspect(shared)}) left capacity ${cleared.value.capacity().to_str()} from ${room.to_str()}: ${Str.inspect(stats)}"
	}
	if keeper.to_list().map(shape.token) != (if (shared) first_seen(keys) else []) {
		crash "Set.clear changed a retained alias"
	}
	if (if (shared) room else 0) == want and room > 0 {
		crash "a shared clear that kept its room went undetected"
	}
	Star.mark!(if (shared) "clear shared" else "clear unique")
}

## `#14056`: `Set.reserve` followed by a second `Set.reserve` (`ReserveAgain`), both
## uniquely owned and aliased, must keep list-header uniqueness intact and meet
## the new capacity without leaking or corrupting members.
reserve_capacity_ok : U64, U64 -> Bool
reserve_capacity_ok = |cap, needed| cap >= needed

reserve_again_statement! : Shape(item), List(U8), Bool => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
reserve_again_statement! = |shape, keys, shared| {
	s0 = keys.fold(Set.with_capacity(keys.len()), |acc, k| acc.insert((shape.fresh)(k)))
	s1 = s0.reserve(8)
	cap1 = s1.capacity()
	alias = if (shared) s1 else Set.empty()
	s2 = s1.reserve(32)
	expected = first_seen(keys)
	if !reserve_capacity_ok(s2.capacity(), expected.len() + 32) or s2.to_list().map(shape.token) != expected or Set.from_list(s2.to_list()) != s2 {
		crash "Set.reserve ReserveAgain (shared: ${Str.inspect(shared)}) failed capacity or members"
	}
	if shared and (alias.to_list().map(shape.token) != expected or alias.capacity() != cap1) {
		crash "Set.reserve ReserveAgain mutated retained alias"
	}
	if reserve_capacity_ok(s2.len() + 31, expected.len() + 32) {
		crash "insufficient ReserveAgain capacity went undetected"
	}
	Star.mark!("reserve again")
	Star.mark!("mutant:reserve again shrank")
}

## `#13748`: Zero-sized `Set({})` built dynamically from runtime state.
zst_set_statement! : U8 => {}
zst_set_statement! = |form| {
	use_single = form % 2 == 0
	s0 : Set({})
	s0 = if (use_single) Set.single({}) else Set.empty()
	s1 = s0.insert({})
	s2 = Set.from_list([{}, {}])
	s3 = s1.remove({})
	s4 = s1.clear()
	if s1.len() != 1 or s1.is_empty() or s1 != s2 or !s1.contains({}) or s1.to_list() != [{}] or s1.fold(0.U64, |acc, _| acc + 1) != 1 {
		crash "ZST Set({}) membership, equality, or fold failed"
	}
	if s3.len() != 0 or !s3.is_empty() or s3.contains({}) or !s4.is_empty() {
		crash "ZST Set({}) remove or clear failed"
	}
	if Set.to_inspect(s1) != "Set.from_list([{}])" or Set.to_inspect(s1) == "Set.from_list([])" {
		crash "ZST Set({}) to_inspect disagreed"
	}
	Star.mark!("zst set")
	Star.mark!("mutant:zst set inspect")
}

## `RM+D` #3: >6-entry seed-0 static `Set` constant branched into runtime churn.
static_seed_set : Set(U8)
static_seed_set = Set.from_list([10, 11, 12, 13, 14, 15, 16, 17])

static_seed_set_statement! : U8 => {}
static_seed_set_statement! = |seed| {
	k_rt = 10 + (seed % 8)
	s_res = static_seed_set.insert(20 + (seed % 5)).remove(k_rt).reserve(12)
	if s_res.capacity() < s_res.len() + 12 {
		crash "static seed-0 Set reserve failed"
	}
	s_churn = s_res.insert(k_rt).keep_if(|k| k != 12)
	if static_seed_set.len() != 8 or !static_seed_set.contains(k_rt) {
		crash "static seed-0 Set constant was mutated by runtime churn"
	}
	if Set.from_list(s_churn.to_list()) != s_churn or s_churn != Set.from_list(s_churn.to_list()) {
		crash "static seed-0 Set runtime churn failed bidirectional from_list/to_list"
	}
	Star.mark!("static seed set")
}

check_shape! : Shape(item), Input => {}
	where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
check_shape! = |shape, { keys, form, removal }| {
	balanced!("from_list", || from_list_statement!(shape, keys, form, removal))
	k = keys.first() ?? 3
	balanced!("single", || single_statement!(shape, k, Bool.False))
	balanced!("single shared", || single_statement!(shape, k, Bool.True))
	balanced!("empty", || empty_statement!(shape, keys.len()))
	balanced!("clear", || clear_statement!(shape, keys, Bool.False))
	balanced!("clear shared", || clear_statement!(shape, keys, Bool.True))
	balanced!("reserve again unique", || reserve_again_statement!(shape, keys, Bool.False))
	balanced!("reserve again shared", || reserve_again_statement!(shape, keys, Bool.True))
}

check! : Input => {}
check! = |input| {
	check_shape!({ fresh: |k| k, token: |k| k, render: |k| k.to_str() }, input)
	Star.mark!("shape U8")
	check_shape!({ fresh: text, token: key_of, render: |k| Str.inspect(text(k)) }, input)
	Star.mark!("shape Str")
	nested = |k| [text(k), "v".repeat(30 + k.to_u64())]
	check_shape!({ fresh: nested, token: |xs| key_of(xs.first() ?? crash "empty member"), render: |k| Str.inspect(nested(k)) }, input)
	Star.mark!("shape List(Str)")
	balanced!("zst set", || zst_set_statement!(input.form))
	balanced!("static seed set", || static_seed_set_statement!(input.removal))
	if input.keys.is_empty() {
		Star.mark!("empty")
	}
	if first_seen(input.keys).len() < input.keys.len() {
		Star.mark!("duplicates")
	}
}

cases : List((Str, Input))
cases = [
	("empty", { keys: [], form: 0, removal: 0 }),
	("single", { keys: [0], form: 1, removal: 0 }),
	("duplicates unique", { keys: [5, 3, 5, 5, 3, 9], form: 0, removal: 1 }),
	("duplicates shared", { keys: [5, 3, 5, 5, 3, 9], form: 1, removal: 2 }),
	("unique slice", { keys: [7, 8, 7, 1], form: 2, removal: 0 }),
	("shared slice", { keys: [7, 8, 7, 1], form: 3, removal: 3 }),
	("spare capacity", { keys: [40, 0, 40, 20], form: 4, removal: 1 }),
	("many", { keys: List.from_iter((0.U64).until(40).iter().map(|i| (i * 7 % 40).to_u8_wrap())), form: 0, removal: 39 }),
	("absent removal", { keys: [1, 2], form: 4, removal: 2 }),
]

property = Fuzz.target_with!({
	name: "elemsSetBuild",
	examples: cases.map(|(name, input)| Fuzz.example({ name, revision: "1", make: || input })),
	generator: { keys: Fuzz.list(Fuzz.u8_in(0, 40), 48), form: Fuzz.u8_in(0, 4), removal: Fuzz.u8 }.Fuzz,
	test!: |input| {
		if input.keys.len() > 48 or input.keys.any(|k| k > 40) or input.form > 4 {
			return Fuzz.reject
		}
		Star.expect_no_leaks!(|| check!(input))
		Fuzz.keep
	},
	show: Str.inspect,
}).with_goals(["unique list", "shared list", "unique slice", "shared slice", "spare capacity", "single unique", "single shared", "empty", "duplicates", "shape U8", "shape Str", "shape List(Str)", "to_inspect", "with_capacity", "clear unique", "clear shared", "reserve again", "zst set", "static seed set", "mutant:reversed order", "mutant:last occurrence", "mutant:retained duplicate", "mutant:lost member", "mutant:growth copy", "mutant:reversed rendering", "mutant:wrong prefix", "mutant:reserve again shrank", "mutant:zst set inspect"])

target = Star.suite([
	property,
	Bench.workload({
		name: "from_list distinct keys",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192, 16384],
		setup: |n| List.from_iter((0.U64).until(n).iter()),
		run: Set.from_list,
		max_growth: Linear,
	}),
])
