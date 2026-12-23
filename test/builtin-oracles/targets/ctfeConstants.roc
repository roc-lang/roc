app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star

## Compile-time evaluation, stored constant images, hoisted roots, sealed
## polymorphic literal roots, and static capacity preservation.
##
## Top-level constants, guarded hoisted roots in function bodies, and
## runtime expressions with tainted leaves must evaluate to identical
## values. Reading a stored constant must allocate nothing, mutating a copy
## must leave the constant intact, and static `List.with_capacity` /
## `Str.with_capacity` constants must retain their recorded capacity across
## copy-on-write updates.

Row : { code : U8, name : Str }

## Distinct same-length `List(Row)` constants combined in record and tuple
## aggregate constants (#13618).
rows_alpha : List(Row)
rows_alpha = [
	{ code: 1, name: "one" },
	{ code: 2, name: "two-long-heap-string-for-constant-image" },
]

rows_beta : List(Row)
rows_beta = [
	{ code: 0, name: "zero" },
	{ code: 1, name: "one-also-long-heap-string-for-image" },
]

vocab_record : { first : List(Row), second : List(Row) }
vocab_record = { first: rows_alpha, second: rows_beta }

vocab_tuple : (List(Row), List(Row))
vocab_tuple = (rows_alpha, rows_beta)

nums_alpha : List(U64)
nums_alpha = [11, 22, 33]

nums_beta : List(U64)
nums_beta = [44, 55, 66]

nums_record : { left : List(U64), right : List(U64) }
nums_record = { left: nums_alpha, right: nums_beta }

nums_tuple : (List(U64), List(U64))
nums_tuple = (nums_alpha, nums_beta)

## Recursive tag unions inside function-holding constants with both tag
## sort orders (#13687).
ViewA := [Text(Str), Show((Str -> Str), ViewA), Aaa(Str, Str)]

view_a_const : ViewA
view_a_const = ViewA.Show(|s| s.concat("!"), ViewA.Show(|s| s.concat("~"), ViewA.Text("x-heap-recursive-union-payload")))

show_view_a : ViewA -> Str
show_view_a = |v|
	match v {
		Text(t) => "Text(${t})"
		Show(f, c) => "Show(${f("a")}, ${show_view_a(c)})"
		Aaa(a, b) => "Aaa(${a}, ${b})"
	}

ViewB := [Text(Str), Show((Str -> Str), ViewB), Sub(Str, Str)]

view_b_const : ViewB
view_b_const = ViewB.Show(|s| s.concat("?"), ViewB.Text("y-heap-recursive-union-payload"))

show_view_b : ViewB -> Str
show_view_b = |v|
	match v {
		Text(t) => "Text(${t})"
		Show(f, c) => "Show(${f("b")}, ${show_view_b(c)})"
		Sub(a, b) => "Sub(${a}, ${b})"
	}

## Chained polymorphic constants (#13598).
poly_spec = { kind: Wide, inner: A, nested: { tag: Left, items: [] } }

poly_tiny = poly_spec.inner

poly_nested = poly_spec.nested

## Static `List.with_capacity` and `Str.with_capacity` constants (RM+D #6).
static_empty_list : List(U64)
static_empty_list = List.with_capacity(64)

static_spare_list : List(U64)
static_spare_list = List.with_capacity(32).append(10).append(20).append(30)

static_zst_list : List({})
static_zst_list = List.with_capacity(16)

static_empty_str : Str
static_empty_str = Str.with_capacity(64)

static_spare_str : Str
static_spare_str = Str.with_capacity(48).concat("seed-prefix")

## Function-local ZST struct literal (#13423).
local_zst_list : U64 -> List({ a : {} })
local_zst_list = |n| if (n == 1) [{ a: {} }, { a: {} }] else [{ a: {} }]

local_zst_const : List({ a : {} })
local_zst_const = local_zst_list(0)

## Unannotated `Try({}, _)` carrying a `Str` literal through a method (#13960).
split_try_short = |pick| {
	output = "a,b"
	if pick == 0 {
		Ok({})
	} else {
		match output.split_on(",").first() {
			Ok(first) if pick % 2 == 1 => Err(First(first))
			Ok(_) => Err(Whole(output))
			Err(_) => Err(Whole(output))
		}
	}
}

split_try_heap = |pick| {
	output = "alpha-long-heap-segment,beta-long-heap-segment"
	if pick == 0 {
		Ok({})
	} else {
		match output.split_on(",").first() {
			Ok(first) if pick % 2 == 1 => Err(First(first))
			Ok(_) => Err(Whole(output))
			Err(_) => Err(Whole(output))
		}
	}
}

## Sealed undefaulted polymorphic literal roots (RM+D #6, design.md "Literal Arguments").
SealedBox(a) := [TagStr(Str), TagNum(U64)]

SealedQuote(a) := [Quoted(Str)].{
	from_quote : Str -> Try(SealedQuote(a), [BadQuotedBytes(Str)])
	from_quote = |s| Ok(SealedQuote.Quoted(s))
}

make_sealed_tag : U64 -> SealedBox(a)
make_sealed_tag = |n| if (n % 2 == 0) TagStr("sealed-polymorphic-string-root") else TagNum(n)

make_sealed_quote : {} -> SealedQuote(a)
make_sealed_quote = |_| "sealed-quote-literal"

sealed_const : SealedBox(a)
sealed_const = make_sealed_tag(0)

sealed_quote_const : SealedQuote(a)
sealed_quote_const = "sealed-quote-constant"

## Guarded hoisted CTFE roots vs pure runtime evaluation (RM+D #6).
rt : U64, a -> a
rt = |z, v| if z == 0xFFFF_FFFF_FFFF_FFFF {
	v
} else {
	v
}

Tree := [Leaf(U64, Str), Branch(Tree, Tree)].{
	is_eq : Tree, Tree -> Bool
	is_eq = |a, b|
		match (a, b) {
			(Leaf(ka, sa), Leaf(kb, sb)) => ka == kb and sa == sb
			(Branch(la, ra), Branch(lb, rb)) => Tree.is_eq(la, lb) and Tree.is_eq(ra, rb)
			_ => Bool.False
		}
}

ctfe_tree : Tree
ctfe_tree = Branch(
	Leaf(7, "left-leaf-heap-constant-payload"),
	Branch(
		Leaf(13, "mid"),
		Leaf(29, "right-leaf-heap-constant-payload"),
	),
)

guarded_tree : U64 -> Tree
guarded_tree = |z|
	if z != 0 {
		crash "guarded CTFE root received nonzero guard"
	} else {
		Branch(
			Leaf(7, "left-leaf-heap-constant-payload"),
			Branch(
				Leaf(13, "mid"),
				Leaf(29, "right-leaf-heap-constant-payload"),
			),
		)
	}

rt_tree : U64 -> Tree
rt_tree = |z|
	Branch(
		Leaf(rt(z, 7.U64), rt(z, "left").concat("-leaf-heap-constant-payload")),
		Branch(
			Leaf(rt(z, 13.U64), rt(z, "mid")),
			Leaf(rt(z, 29.U64), rt(z, "right").concat("-leaf-heap-constant-payload")),
		),
	)

ctfe_fn : U64 -> (U64 -> U64)
ctfe_fn = |k| |x| x.plus_wrap(k.times_wrap(3))

ctfe_fn_const : U64 -> U64
ctfe_fn_const = ctfe_fn(11)

guarded_fn : U64, U64 -> (U64 -> U64)
guarded_fn = |z, x|
	if z != 0 {
		crash "guarded CTFE closure received nonzero guard"
	} else {
		f = ctfe_fn(11)
		|y| f(x).plus_wrap(y)
	}

Input : {
	salt : U64,
	pick : U8,
	extra_len : U8,
	branch : U8,
}

gen : Fuzz.Generator(Input)
gen = {
	salt: Fuzz.u64,
	pick: Fuzz.u8_in(0, 5),
	extra_len: Fuzz.u8_in(0, 20),
	branch: Fuzz.u8_in(0, 3),
}.Fuzz

rt_zero : U64 -> U64
rt_zero = |salt| if salt == 0xDEAD_BEEF_CAFE_BABE {
	1
} else {
	0
}

check_aggregate_aliasing! : Input => {}
check_aggregate_aliasing! = |input| {
	z = rt_zero(input.salt)
	w_rec = Star.start_measure!("read vocab_record")
	rec_val = rt(z, vocab_record)
	s_rec = w_rec.finish!()
	if s_rec.allocs + s_rec.reallocs != 0 {
		crash "reading stored vocab_record allocated"
	}
	want_alpha : List(Row)
	want_alpha = [
		{ code: 1, name: rt(z, "one") },
		{ code: 2, name: rt(z, "two").concat("-long-heap-string-for-constant-image") },
	]
	want_beta : List(Row)
	want_beta = [
		{ code: 0, name: rt(z, "zero") },
		{ code: 1, name: rt(z, "one").concat("-also-long-heap-string-for-image") },
	]
	agg_ok = |rec| rec.first == want_alpha and rec.second == want_beta
	if !agg_ok(rec_val) {
		crash "vocab_record corrupted same-length List(Row) constants"
	}
	tup = rt(z, vocab_tuple)
	if tup.0 != want_alpha or tup.1 != want_beta {
		crash "vocab_tuple corrupted same-length List(Row) constants"
	}
	n_rec = rt(z, nums_record)
	n_tup = rt(z, nums_tuple)
	if n_rec.left != rt(z, [11, 22, 33]) or n_rec.right != rt(z, [44, 55, 66]) {
		crash "nums_record corrupted same-length List(U64) constants"
	}
	if n_tup.0 != rt(z, [11, 22, 33]) or n_tup.1 != rt(z, [44, 55, 66]) {
		crash "nums_tuple corrupted same-length List(U64) constants"
	}
	# Mutating CoW copies must not affect the stored constants.
	mut_first = vocab_record.first.append({ code: input.pick, name: "extra" })
	mut_second = vocab_record.second.set(0, { code: 99, name: "mutated" }) ?? []
	if mut_first.len() != 3 or mut_second.first() != Ok({ code: 99, name: "mutated" }) {
		crash "CoW mutation of constant list failed"
	}
	if rt(z, vocab_record.first) != want_alpha or rt(z, vocab_record.second) != want_beta or rt(z, rows_alpha) != want_alpha or rt(z, rows_beta) != want_beta {
		crash "CoW mutation corrupted stored aggregate constant"
	}
	# Mutant: substituting second with first is rejected.
	if agg_ok({ first: rec_val.first, second: rec_val.first }) {
		crash "mutant:same-length constant aliasing went undetected"
	}
	Star.mark!("aggregate record/tuple constants")
	Star.mark!("mutant:same-length constant aliasing")
}

check_recursive_fn_const! : Input => {}
check_recursive_fn_const! = |input| {
	z = rt_zero(input.salt)
	got_a = show_view_a(rt(z, view_a_const))
	want_a = "Show(a!, Show(a~, Text(x-heap-recursive-union-payload)))"
	if got_a != want_a {
		crash "view_a_const produced ${got_a}, expected ${want_a}"
	}
	got_b = show_view_b(rt(z, view_b_const))
	want_b = "Show(b?, Text(y-heap-recursive-union-payload))"
	if got_b != want_b {
		crash "view_b_const produced ${got_b}, expected ${want_b}"
	}
	if input.branch == 0 {
		Star.mark!("recursive union in fn constant")
	}
}

check_chained_poly_and_zst! : Input => {}
check_chained_poly_and_zst! = |input| {
	z = rt_zero(input.salt)
	# Chained polymorphic constants (#13598).
	tiny_wide : [A, B, C]
	tiny_wide = rt(z, poly_tiny)
	tiny_exact : [A, B]
	tiny_exact = rt(z, poly_tiny)
	nested_read : { tag : [Left, Right], items : List(U64) }
	nested_read = rt(z, poly_nested)
	if tiny_wide != A or tiny_exact != A or nested_read.tag != Left or !nested_read.items.is_empty() {
		crash "chained polymorphic constant mismatch"
	}
	if Str.inspect(rt(z, poly_tiny)) != "A" or Str.inspect(rt(z, poly_nested)) != "{ items: [], tag: Left }" {
		crash "chained polymorphic constant inspect mismatch: ${Str.inspect(poly_nested)}"
	}
	# Function-local ZST struct literal (#13423).
	ct_zst = rt(z, local_zst_const)
	rt_zst = local_zst_list(rt(z, if (input.pick % 2 == 0) 0 else 1))
	want_len = if (input.pick % 2 == 0) 1 else 2
	if ct_zst != [{ a: {} }] or rt_zst.len() != want_len or rt_zst.any(|r| r != { a: {} }) {
		crash "function-local ZST struct literal mismatch"
	}
	# Unannotated Try({}, _) carrying a Str literal through a method (#13960).
	pick = input.pick.to_u64()
	got_short = match split_try_short(pick) {
		Ok({}) => "ok"
		Err(First(s)) => "first:${s}"
		Err(Whole(s)) => "whole:${s}"
	}
	want_short = if (pick == 0) "ok" else if (pick % 2 == 1) "first:a" else "whole:a,b"
	got_heap = match split_try_heap(pick) {
		Ok({}) => "ok"
		Err(First(s)) => "first:${s}"
		Err(Whole(s)) => "whole:${s}"
	}
	want_heap = if (pick == 0) "ok" else if (pick % 2 == 1) "first:alpha-long-heap-segment" else "whole:alpha-long-heap-segment,beta-long-heap-segment"
	if got_short != want_short or got_heap != want_heap {
		crash "unannotated Try({}, _) mismatch: ${got_short} vs ${want_short}, ${got_heap} vs ${want_heap}"
	}
	Star.mark!("chained poly & local ZST & try")
}

check_static_capacity! : Input => {}
check_static_capacity! = |input| {
	z = rt_zero(input.salt)
	# Reading static capacity constants allocates nothing.
	w_el = Star.start_measure!("read static empty list")
	el_len = rt(z, static_empty_list).len()
	s_el = w_el.finish!()
	w_sl = Star.start_measure!("read static spare list")
	sl_len = rt(z, static_spare_list).len()
	s_sl = w_sl.finish!()
	w_es = Star.start_measure!("read static empty str")
	es_len = rt(z, static_empty_str).count_utf8_bytes()
	s_es = w_es.finish!()
	w_ss = Star.start_measure!("read static spare str")
	ss_len = rt(z, static_spare_str).count_utf8_bytes()
	s_ss = w_ss.finish!()
	if s_el.allocs + s_el.reallocs != 0
		or s_sl.allocs + s_sl.reallocs != 0
		or s_es.allocs + s_es.reallocs != 0
		or s_ss.allocs + s_ss.reallocs != 0 {
		crash "reading static with_capacity constant allocated"
	}
	if el_len != 0 or sl_len != 3 or es_len != 0 or ss_len != 11 {
		crash "static with_capacity length mismatch"
	}
	# First CoW write copies once using recorded capacity; subsequent writes within capacity allocate 0.
	n = input.extra_len.to_u64()
	w_fl = Star.start_measure!("cow static empty list")
	first_list = rt(z, static_empty_list).append(input.salt)
	s_fl = w_fl.finish!()
	if s_fl.allocs + s_fl.reallocs != 1 {
		crash "first CoW append on static_empty_list did not allocate once"
	}
	cap_ok = |xs, min_cap| xs.capacity() >= min_cap
	if !cap_ok(first_list, 64) {
		crash "mutant:lost static list capacity"
	}
	w_rl = Star.start_measure!("fill cow static list")
	var $acc_l = first_list
	var $il = 0.U64
	while $il < n {
		$acc_l = $acc_l.append($il)
		$il = $il + 1
	}
	rest_list = $acc_l
	s_rl = w_rl.finish!()
	if s_rl.allocs + s_rl.reallocs != 0 {
		crash "static_empty_list CoW lost recorded capacity 64 (allocated during ${n.to_str()} appends)"
	}
	if rest_list.len() != 1 + n or !rt(z, static_empty_list).is_empty() {
		crash "static_empty_list contents corrupted"
	}
	# Pre-filled static list with spare capacity 32.
	w_fs = Star.start_measure!("cow static spare list")
	first_spare = rt(z, static_spare_list).append(40)
	s_fs = w_fs.finish!()
	if s_fs.allocs + s_fs.reallocs != 1 or first_spare.capacity() < 32 {
		crash "static_spare_list first CoW failed to preserve capacity 32"
	}
	w_rs = Star.start_measure!("fill cow static spare list")
	var $acc_s = first_spare
	var $is = 0.U64
	while $is < n {
		$acc_s = $acc_s.append($is)
		$is = $is + 1
	}
	rest_spare = $acc_s
	s_rs = w_rs.finish!()
	if s_rs.allocs + s_rs.reallocs != 0 or rest_spare.len() != 4 + n {
		crash "static_spare_list CoW lost recorded capacity 32"
	}
	# `List.clear` of a static list allocates its recorded capacity (32) with no items.
	w_cl = Star.start_measure!("clear static spare list")
	cleared_spare = rt(z, static_spare_list).clear()
	s_cl = w_cl.finish!()
	if s_cl.allocs + s_cl.reallocs != 1 or cleared_spare.capacity() < 32 or !cleared_spare.is_empty() {
		crash "List.clear on static_spare_list failed to preserve capacity 32"
	}
	w_ca = Star.start_measure!("append cleared static spare list")
	var $acc_c = cleared_spare
	var $ic = 0.U64
	while $ic < n {
		$acc_c = $acc_c.append($ic)
		$ic = $ic + 1
	}
	filled_cleared = $acc_c
	s_ca = w_ca.finish!()
	if s_ca.allocs + s_ca.reallocs != 0 or filled_cleared.len() != n {
		crash "append after List.clear on static_spare_list allocated"
	}
	if rt(z, static_spare_list) != [10, 20, 30] {
		crash "static_spare_list alias corrupted"
	}
	# Static ZST list preserves capacity without allocating.
	w_zl = Star.start_measure!("cow static zst list")
	zst_push = rt(z, static_zst_list).append({})
	s_zl = w_zl.finish!()
	if s_zl.allocs + s_zl.reallocs != 0 or zst_push.capacity() < 16 or !rt(z, static_zst_list).is_empty() {
		crash "static_zst_list capacity or zero-alloc invariant failed"
	}
	# Static strings with capacity 64 and 48 preserve capacity on first CoW write.
	w_fstr = Star.start_measure!("cow static empty str")
	first_str = rt(z, static_empty_str).concat("!")
	s_fstr = w_fstr.finish!()
	if s_fstr.allocs + s_fstr.reallocs != 1 {
		crash "static_empty_str first CoW concat did not allocate once"
	}
	w_rstr = Star.start_measure!("fill cow static empty str")
	var $s_e = first_str
	var $ie = 0.U64
	while $ie < 14 {
		$s_e = $s_e.concat("ab")
		$ie = $ie + 1
	}
	rest_str = $s_e
	s_rstr = w_rstr.finish!()
	if s_rstr.allocs + s_rstr.reallocs != 0 or rest_str.count_utf8_bytes() != 29 or rt(z, static_empty_str) != "" {
		crash "static_empty_str CoW lost recorded capacity 64"
	}
	w_fsp = Star.start_measure!("cow static spare str")
	first_spare_str = rt(z, static_spare_str).concat(":")
	s_fsp = w_fsp.finish!()
	if s_fsp.allocs + s_fsp.reallocs != 1 {
		crash "static_spare_str first CoW concat did not allocate once"
	}
	w_rsp = Star.start_measure!("fill cow static spare str")
	var $s_sp = first_spare_str
	var $isp = 0.U64
	while $isp < 12 {
		$s_sp = $s_sp.concat("xy")
		$isp = $isp + 1
	}
	rest_spare_str = $s_sp
	s_rsp = w_rsp.finish!()
	if s_rsp.allocs + s_rsp.reallocs != 0 or rest_spare_str.count_utf8_bytes() != 36 or rt(z, static_spare_str) != "seed-prefix" {
		crash "static_spare_str CoW lost recorded capacity 48"
	}
	Star.mark!("static capacity preserved")
	# Mutant witness: an unreserved static literal [] would have capacity < 64.
	unreserved_empty : List(U64)
	unreserved_empty = rt(z, [])
	if cap_ok(unreserved_empty.append(1), 64) {
		crash "mutant:lost static list capacity went undetected"
	}
	Star.mark!("mutant:lost static list capacity")
}

check_guarded_and_sealed! : Input => {}
check_guarded_and_sealed! = |input| {
	z = rt_zero(input.salt)
	g_tree = guarded_tree(z)
	r_tree = rt_tree(z)
	tree_ok = |got| got == rt(z, ctfe_tree) and Str.inspect(got) == Str.inspect(rt(z, ctfe_tree))
	if !tree_ok(g_tree) or !tree_ok(r_tree) {
		crash "guarded hoisted CTFE tree disagreed with constant or runtime tree"
	}
	g_fn = guarded_fn(z, 5)
	if rt(z, ctfe_fn_const)(5) != 38 or g_fn(2) != 40 {
		crash "guarded hoisted CTFE closure disagreed"
	}
	# Sealed undefaulted polymorphic literal roots.
	s0 = make_sealed_tag(z)
	s1 = make_sealed_tag(input.salt)
	s0_str = match s0 {
		TagStr(s) => s
		TagNum(n) => n.to_str()
	}
	s1_str = match s1 {
		TagStr(s) => s
		TagNum(n) => n.to_str()
	}
	const_str = match rt(z, sealed_const) {
		TagStr(s) => s
		TagNum(n) => n.to_str()
	}
	if s0_str != "sealed-polymorphic-string-root" or const_str != "sealed-polymorphic-string-root" {
		crash "sealed polymorphic tag literal mismatch"
	}
	want_s1 = if (input.salt % 2 == 0) "sealed-polymorphic-string-root" else input.salt.to_str()
	if s1_str != want_s1 {
		crash "sealed polymorphic runtime tag mismatch"
	}
	q0 = make_sealed_quote({})
	q_str = match rt(z, q0) {
		Quoted(s) => s
	}
	qc_str = match rt(z, sealed_quote_const) {
		Quoted(s) => s
	}
	if q_str != "sealed-quote-literal" or qc_str != "sealed-quote-constant" {
		crash "sealed quote literal mismatch"
	}
	Star.mark!("guarded ctfe & sealed roots")
	if tree_ok(Branch(Leaf(8, rt(z, "left-leaf-heap-constant-payload")), Leaf(13, "mid"))) {
		crash "mutant:guarded ctfe mismatch went undetected"
	}
	Star.mark!("mutant:guarded ctfe mismatch")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.salt == 0xDEAD_BEEF_CAFE_BABE or input.pick > 5 or input.extra_len > 20 or input.branch > 3 {
		return Fuzz.reject
	}
	before = Star.live_alloc_count!()
	check_aggregate_aliasing!(input)
	check_recursive_fn_const!(input)
	check_chained_poly_and_zst!(input)
	check_static_capacity!(input)
	check_guarded_and_sealed!(input)
	after = Star.live_alloc_count!()
	if after != before {
		crash "ctfeConstants leaked ${after.to_str()} vs ${before.to_str()} allocations"
	}
	Fuzz.keep
}

ex : Str, U64, U8, U8, U8 -> Fuzz.Example(Input)
ex = |name, salt, pick, extra_len, branch|
	Fuzz.example({ name, revision: "1", make: || { salt, pick, extra_len, branch } })

target = Fuzz.target_with!({
	name: "ctfeConstants",
	generator: gen,
	examples: [
		ex("baseline ok", 1, 0, 0, 0),
		ex("odd pick", 2, 1, 5, 1),
		ex("even pick max fill", 3, 2, 20, 2),
		ex("large salt", 0x1234_5678_9ABC_DEF0, 3, 12, 3),
	],
	test!,
	show: Str.inspect,
}).with_goals([
	"aggregate record/tuple constants",
	"recursive union in fn constant",
	"chained poly & local ZST & try",
	"static capacity preserved",
	"guarded ctfe & sealed roots",
	"mutant:same-length constant aliasing",
	"mutant:lost static list capacity",
	"mutant:guarded ctfe mismatch",
])
