app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import OraclePolicy
import TryProbe

## Closed LSS / Boxy closure, destructuring, erased repack reuse, and
## Loop Step Slot contracts.
Case : { n : U8, flag : Bool, shared : Bool, spec : List(U8) }

flag_gen : Fuzz.Generator(Bool)
flag_gen = Fuzz.map(Fuzz.u8_in(0, 1), |x| x == 1)

case_gen : Fuzz.Generator(Case)
case_gen = {
	n: Fuzz.u8,
	flag: flag_gen,
	shared: flag_gen,
	spec: TryProbe.spec_gen,
}.Fuzz

# `generic-record-write`: updating one field of a generic pair allocates 0 blocks across modes.
open_pair : (a, b), (a -> a) -> (a, b)
open_pair = |(a, b), f| (f(a), b)

# #13740 / #13735 / #13800 / #13750: multi-binder top-level destructuring.
top_empty_list = []

top_pair : ([A], {})
top_pair = (A, {})

(top_tag, top_empty_unit) = top_pair

(top_id_fn, top_empty_fn_unit) = (|x| x, {})

{ rx, ry } = { rx: B, ry: 7.U64 }

(_eff_unit, top_eff_tag) = ({}, A)

# #13752: `{ ..rest }` on `{}`.
empty_rest : {} -> {}
empty_rest = |r| {
	{ ..rest } = r
	rest
}

empty_match_rest : {} -> {}
empty_match_rest = |r| match r {
	{ ..rest } => rest
}

# #13713: omitted closure default with internal polymorphic helper.
Opts := {
	g : (U8 -> Str) ?? (
		|n| {
			twice = |h, x| h(h(x))
			Str.concat(twice(|t| Str.concat(t, "!"), "x"), twice(|y| y.plus_wrap(1), n).to_str())
		}
	),
}

use_omitted_default : U8, Str -> Str
use_omitted_default = |n, prefix| {
	wrap = |_| {
		opts = Opts.{}
		Str.concat(prefix, (opts.g)(n))
	}
	wrap({})
}

# #13714: nested closure over generic constant.
generic_holder = { run: |x| x }

nested_generic_const = |other| {
	middle = |y| {
		inner = |x| [other, (generic_holder.run)(x), y]
		inner(y)
	}
	middle(other)
}

# #13834: 0-arg polymorphic closure.
zero_arg_poly : {} -> (() -> List(a))
zero_arg_poly = |_| || []

# #13749: generalized local alias of polymorphic constant.
poly_alias_check : U64, Str -> (List(U64), List(Str))
poly_alias_check = |n, s| {
	local_empty = top_empty_list
	local_id = |x| x
	alias_id = local_id
	(local_empty.append(alias_id(n)), local_empty.append(alias_id(s)))
}

# #13859 / #13686: non-diverging polymorphic lift across branch.
poly_lift_branch : Bool, a, (a -> a) -> a
poly_lift_branch = |cond, x, f| {
	g = if (cond) f else |y| y
	g(x)
}

# #13635: self-tail-call arg swaps in `==`.
swap_eq_rec : U64, Str, Str -> Bool
swap_eq_rec = |steps, a, b|
	if steps == 0 {
		a == b
	} else {
		swap_eq_rec(steps - 1, b, a)
	}

# #13428: match-capture tag-return.
TagRet : [Arm0(Str), Arm2(Str)]

match_capture_tag : Str -> TagRet
match_capture_tag = |s| match s {
	"/${a}a" => Arm0(a)
	y => Arm2(y)
}

# #13374: erased self-rebuilding closure + repack reuse.
One := [Step((U64 -> (One, U64))), Idle]

make_one : List(U64) -> One
make_one = |xs| Step(
	|x| {
		next = xs.append(x)
		(make_one(next), next.len())
	},
)

shared_one : List(U64) -> One
shared_one = |xs| Step(
	|x| {
		last = xs.last() ?? 0
		if (x == U64.highest) (Idle, last) else (shared_one(xs.append(x)), last)
	},
)

step_one : One, U64 -> (One, U64)
step_one = |m, x| match m {
	Step(f) => f(x)
	Idle => step_one(make_one([]), x)
}

run_one_steps : U64 -> U64
run_one_steps = |steps| {
	var $m = if (steps == 0) Box.unbox(Box.box(make_one([]))) else make_one([])
	var $len = 0.U64
	var $i = 0.U64
	while $i < steps {
		(next, len) = step_one($m, $i)
		$m = next
		$len = len
		$i = $i + 1
	}
	$len
}

make_same : Box(I64) -> Box((() -> (() -> I64)))
make_same = |state| Box.box(|| || Box.unbox(state))

make_agg : Box(I64) -> Box((() -> { next : (() -> I64), observed : I64 }))
make_agg = |state| Box.box(
	|| {
		next_state = Box.box(Box.unbox(state) + 1)
		{ next: || Box.unbox(next_state), observed: Box.unbox(state) }
	},
)

# Loop Step Slots: 0-alloc / O(1)-alloc `for` loops.
sum_utf8_loop : Str -> U64
sum_utf8_loop = |s| {
	var $acc = 0.U64
	for b in s.iter_utf8() {
		$acc = $acc.plus_wrap(b.to_u64())
	}
	$acc
}

sum_iter_map_loop : List(U64), U64 -> U64
sum_iter_map_loop = |xs, k| {
	var $acc = 0.U64
	for v in xs.iter().map(|x| x.plus_wrap(k)) {
		$acc = $acc.plus_wrap(v)
	}
	$acc
}

sum_range_loop : U64 -> U64
sum_range_loop = |limit| {
	var $acc = 0.U64
	for i in (0.U64).until(limit) {
		$acc = $acc.plus_wrap(i)
	}
	$acc
}

check_destructure_and_poly! : Case => {}
check_destructure_and_poly! = |c| {
	t1 : [A, B]
	t1 = TryProbe.fence!(top_tag)
	t2 : [A, C]
	t2 = TryProbe.fence!(top_tag)
	u_top = TryProbe.fence!(top_empty_unit)
	u_fn = TryProbe.fence!(top_empty_fn_unit)
	rx_fenced = TryProbe.fence!(rx)
	ry_fenced = TryProbe.fence!(ry)
	if t1 != A or t2 != A or u_top != {} or u_fn != {} or rx_fenced != B or ry_fenced != 7 {
		crash "top-level multi-binder destructuring disagreed"
	}
	if TryProbe.fence!(top_id_fn(c.n)) != c.n or TryProbe.fence!(empty_rest({})) != {} or TryProbe.fence!(empty_match_rest({})) != {} {
		crash "top_id_fn or empty_rest failed"
	}
	read_pure : {} -> [A, B(Str)]
	read_pure = |_| top_eff_tag
	read_eff! : {} => [A, B(Str)]
	read_eff! = |_| top_eff_tag
	if TryProbe.fence!(read_pure({})) != A or TryProbe.fence!(read_eff!({})) != A {
		crash "top-level destructured binder read in closure failed"
	}
	omitted = use_omitted_default(c.n, "p:")
	expected_omitted = "p:x!!${c.n.plus_wrap(2).to_str()}"
	if omitted != expected_omitted {
		crash "omitted closure default produced ${omitted}, expected ${expected_omitted}"
	}
	if nested_generic_const(c.n) != [c.n, c.n, c.n] or nested_generic_const("k") != ["k", "k", "k"] {
		crash "nested closure over generic constant disagreed"
	}
	z_u64 : List(U64)
	z_u64 = TryProbe.fence!(zero_arg_poly({})())
	z_str : List(Str)
	z_str = TryProbe.fence!(zero_arg_poly({})())
	if !z_u64.is_empty() or !z_str.is_empty() {
		crash "0-arg polymorphic closure returned non-empty list"
	}
	(al_nums, al_strs) = poly_alias_check(c.n.to_u64(), "ok")
	if al_nums != [c.n.to_u64()] or al_strs != ["ok"] {
		crash "generalized local alias of polymorphic constant disagreed"
	}
	lifted_num = poly_lift_branch(c.flag, c.n, |v| v.plus_wrap(1))
	lifted_str = poly_lift_branch(c.flag, "hi", |s| s.concat("!"))
	if lifted_num != (if (c.flag) c.n.plus_wrap(1) else c.n) or lifted_str != (if (c.flag) "hi!" else "hi") {
		crash "polymorphic lift across branch disagreed"
	}
	Star.mark!("destructure and poly")
}

check_swap_and_match! : Case => {}
check_swap_and_match! = |c| {
	s_a = TryProbe.fence!((TryProbe.text.make)(c.spec))
	s_b = TryProbe.fence!(if (c.flag) s_a else TryProbe.fresh_str(c.n.to_u64()))
	steps = (c.n % 5).to_u64()
	got = Star.measure!("swap eq", || swap_eq_rec(steps, s_a, s_b))
	expected = s_a == s_b
	if got.value != expected {
		crash "swap_eq_rec(${steps.to_str()}) disagreed with =="
	}
	if !c.flag {
		TryProbe.defect!("mutant:swap eq", Bool.True == expected)
	}
	pat_input = TryProbe.fence!(if (c.flag) "/${s_a}a" else s_a)
	matched = match_capture_tag(pat_input)
	should_match = c.flag and !s_a.contains("a")
	if should_match {
		if matched != Arm0(s_a) {
			crash "match_capture_tag missed pattern"
		}
		if matched == Arm2(pat_input) {
			crash "mutant:match capture went undetected"
		}
		Star.mark!("mutant:match capture")
	} else {
		if matched != Arm2(pat_input) {
			crash "match_capture_tag fell through wrongly"
		}
	}
	Star.mark!("swap and match")
}

repack_count_ok : Star.Stats, U64 -> Bool
repack_count_ok = |stats, steps| stats.allocs + stats.reallocs < steps and stats.allocs <= 4 and stats.reallocs <= 4

zero_alloc_stats_ok : Star.Stats -> Bool
zero_alloc_stats_ok = |stats| stats.allocs + stats.reallocs == 0

open_pair_ok : (a, b), Star.Stats, (a, b) -> Bool where [a.is_eq : a, a -> Bool, b.is_eq : b, b -> Bool]
open_pair_ok = |got, stats, want| got == want and zero_alloc_stats_ok(stats)

check_erased_repack! : Case => {}
check_erased_repack! = |c| {
	steps = 16 + (c.n % 8).to_u64()
	m_one = Star.start_measure!("erased repack")
	len = run_one_steps(steps)
	s_one = m_one.finish!()
	if len != steps {
		crash "run_one_steps returned ${len.to_str()}, expected ${steps.to_str()}"
	}
	# Erased repack + list growth must stay sub-linear in allocations (<< steps).
	if OraclePolicy.lss_violated(!repack_count_ok(s_one, steps)) {
		crash "erased self-rebuilding closure failed repack reuse: ${Str.inspect(s_one)}"
	}
	if repack_count_ok({ ..s_one, allocs: steps + 20 }, steps) {
		crash "mutant:repack count went undetected"
	}
	Star.mark!("mutant:repack count")

	# Shared erased closure preserves distinct captured values per sibling.
	seed_u64 = c.n.to_u64()
	siblings = TryProbe.fence!(List.repeat(shared_one([seed_u64]), 2 + (seed_u64 % 2)))
	replaced = siblings.replace(0, Idle) ?? crash "missing sibling"
	(left_next, left_v) = step_one(replaced.prev, seed_u64 + 10)
	(right_next, right_v) = step_one(replaced.list.get(1) ?? crash "missing sibling 1", seed_u64 + 20)
	(_, left_after) = step_one(left_next, U64.highest)
	(_, right_after) = step_one(right_next, U64.highest)
	if left_v != seed_u64 or right_v != seed_u64 or left_after != seed_u64 + 10 or right_after != seed_u64 + 20 {
		crash "shared erased closure corrupted captured list"
	}

	# Erased result repack for Box(() -> (() -> I64)) and aggregate record.
	seed_i64 = c.n.to_i64()
	v_same = Box.unbox(make_same(Box.box(seed_i64 + 1)))()()
	agg = Box.unbox(make_agg(Box.box(seed_i64)))()
	if v_same != seed_i64 + 1 or agg.observed != seed_i64 or (agg.next)() != seed_i64 + 1 {
		crash "erased result repack returned wrong value"
	}
	Star.mark!("erased repack")
}

check_step_slots! : Case => {}
check_step_slots! = |c| {
	text = TryProbe.fence!((TryProbe.text.make)(c.spec).concat("step-slot-heap-padding-0123456789"))
	xs = TryProbe.fence!(List.repeat(c.n.to_u64(), 12 + (c.n % 8).to_u64()))
	k = c.n.to_u64()

	m_utf8 = Star.start_measure!("step slot utf8")
	got_utf8 = sum_utf8_loop(text)
	s_utf8 = m_utf8.finish!()
	expected_utf8 = text.to_utf8().fold(0.U64, |acc, b| acc.plus_wrap(b.to_u64()))
	if got_utf8 != expected_utf8 or !zero_alloc_stats_ok(s_utf8) {
		crash "sum_utf8_loop failed: got=${got_utf8.to_str()}, expected=${expected_utf8.to_str()}, stats=${Str.inspect(s_utf8)}"
	}

	m_iter = Star.start_measure!("step slot iter map")
	got_iter = sum_iter_map_loop(xs, k)
	s_iter = m_iter.finish!()
	expected_iter = xs.fold(0.U64, |acc, x| acc.plus_wrap(x.plus_wrap(k)))
	if got_iter != expected_iter {
		crash "sum_iter_map_loop disagreed"
	}
	if OraclePolicy.lss_violated(!zero_alloc_stats_ok(s_iter)) or s_iter.allocs + s_iter.reallocs > 2 {
		crash "sum_iter_map_loop allocated too much: ${Str.inspect(s_iter)}"
	}

	limit = 16 + (c.n % 8).to_u64()
	m_range = Star.start_measure!("step slot range")
	got_range = sum_range_loop(limit)
	s_range = m_range.finish!()
	expected_range = limit * (limit - 1) // 2
	if got_range != expected_range or OraclePolicy.lss_violated(!zero_alloc_stats_ok(s_range)) or s_range.allocs + s_range.reallocs > 1 {
		crash "sum_range_loop failed: stats=${Str.inspect(s_range)}"
	}

	if zero_alloc_stats_ok({ ..s_utf8, allocs: s_utf8.allocs + 1 }) {
		crash "mutant:step slot alloc went undetected"
	}
	Star.mark!("loop step slots")
	Star.mark!("mutant:step slot alloc")
}

check_open_pair! : Case => {}
check_open_pair! = |c| {
	s_b = TryProbe.fence!((TryProbe.text.make)(c.spec).concat("-open-pair-heap-pad-012345"))
	xs_a = TryProbe.fence!(List.with_capacity(8).append(c.n.to_u64()))
	m_scalar = Star.start_measure!("open_pair scalar")
	v_scalar = open_pair((c.n, s_b), |x| x.plus_wrap(1))
	s_scalar = m_scalar.finish!()
	want_scalar = (c.n.plus_wrap(1), s_b)
	if !open_pair_ok(v_scalar, s_scalar, want_scalar) {
		crash "open_pair scalar failed or allocated: ${Str.inspect(s_scalar)}"
	}
	m_list = Star.start_measure!("open_pair list")
	v_list = open_pair((xs_a, s_b), |xs| xs.set(0, 99) ?? xs)
	s_list = m_list.finish!()
	want_list = ([99], s_b)
	if !open_pair_ok(v_list, s_list, want_list) {
		crash "open_pair list failed or allocated: ${Str.inspect(s_list)}"
	}
	if open_pair_ok((c.n, s_b), s_scalar, want_scalar) {
		crash "mutant:generic pair write went undetected"
	}
	Star.mark!("generic pair write")
	Star.mark!("mutant:generic pair write")
}

test! : Case => Fuzz.Outcome
test! = |c| {
	if c.spec.len() > 5 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(
		|| {
			check_destructure_and_poly!(c)
			check_swap_and_match!(c)
			check_erased_repack!(c)
			check_step_slots!(c)
			check_open_pair!(c)
			{}
		},
	)
	kept = TryProbe.fence!(c)
	if kept.spec.len() > 5 {
		crash "case mutated"
	}
	Fuzz.keep
}

cases : List((Str, Case))
cases = [
	("match and swap diff", { n: 3, flag: Bool.True, shared: Bool.False, spec: [24, 5] }),
	("miss and swap same", { n: 4, flag: Bool.False, shared: Bool.True, spec: [30, 0, 26] }),
	("empty spec", { n: 0, flag: Bool.True, shared: Bool.True, spec: [] }),
	("inline spec", { n: 7, flag: Bool.False, shared: Bool.False, spec: [3, 5, 23] }),
]

target = Fuzz.target_with!({
	name: "elemsClosureOps",
	examples: cases.map(|(name, value)| Fuzz.example({ name, revision: "1", make: || value })),
	generator: case_gen,
	test!,
	show: Str.inspect,
}).with_goals([
	"destructure and poly",
	"swap and match",
	"erased repack",
	"loop step slots",
	"generic pair write",
	"mutant:swap eq",
	"mutant:match capture",
	"mutant:repack count",
	"mutant:step slot alloc",
	"mutant:generic pair write",
])
