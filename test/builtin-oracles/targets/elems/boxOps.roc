app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import OraclePolicy
import TryProbe exposing [Shape]

## Box.box and Box.unbox on refcounted, nested, scalar and zero-sized
## payloads.
##
## Boxing a value moves it into exactly one new heap block and releases
## nothing. Unboxing a uniquely owned box allocates nothing, releases
## exactly the box block and hands the payload over unchanged. Unboxing a
## box that is still aliased releases nothing and leaves the alias holding
## the same payload. A boxed box is unwrapped one block at a time. The
## payload description and the reference words come from TryProbe; the
## live allocation count is read immediately before and after every
## measured statement.
Case : { spec : List(U8), shared : Bool, scalar : U64 }

case_gen : Fuzz.Generator(Case)
case_gen = {
	spec: TryProbe.spec_gen,
	shared: Fuzz.map(Fuzz.u8_in(0, 1), |n| n == 1),
	scalar: Fuzz.u64,
}.Fuzz

Card : { name : Str, tags : List(Str) }

## A record holding a string and a list of strings.
card : Shape(Card)
card = {
	name: "{ name : Str, tags : List(Str) }",
	make: |spec| { name: (TryProbe.text.make)(spec), tags: (TryProbe.words.make)(spec) },
	flat: |r| [r.name].concat(r.tags),
	ref: |spec| (TryProbe.text.ref)(spec).concat((TryProbe.words.ref)(spec)),
	owned: |spec| (TryProbe.text.owned)(spec) + (TryProbe.words.owned)(spec),
	fresh: |n| { name: TryProbe.fresh_str(n), tags: [] },
	fresh_owned: 1,
}

own : Case, U64 -> U64
own = |c, n| if (c.shared) 0 else n

check_box! : Case, Shape(a) => {}
check_box! = |c, shape|
	TryProbe.balanced!(
		"box",
		|| {
			x = TryProbe.fence!((shape.make)(c.spec))
			held = if (c.shared) Ok(x) else Err({})
			before = Star.live_alloc_count!()
			b = Star.measure!("box", || Box.box(x))
			after = Star.live_alloc_count!()
			TryProbe.verify!("box ${shape.name}", (shape.flat)(Box.unbox(b.value)) == (shape.ref)(c.spec), { before, after, stats: b.stats }, 1, 0)
			match held {
				Ok(alias) => TryProbe.held!("box ${shape.name}", (shape.flat)(alias), (shape.ref)(c.spec))
				Err(_) => Star.mark!("unique")
			}
		},
	)

check_unbox! : Case, Shape(a) => {}
check_unbox! = |c, shape|
	TryProbe.balanced!(
		"unbox",
		|| {
			boxed = TryProbe.fence!(Box.box((shape.make)(c.spec)))
			held = if (c.shared) Ok(boxed) else Err({})
			before = Star.live_alloc_count!()
			u = Star.measure!("unbox", || Box.unbox(boxed))
			after = Star.live_alloc_count!()
			matches = (shape.flat)(u.value) == (shape.ref)(c.spec)
			TryProbe.verify!("unbox ${shape.name}", matches, { before, after, stats: u.stats }, 0, own(c, 1))
			match held {
				Ok(alias) => TryProbe.held!("unbox ${shape.name}", (shape.flat)(Box.unbox(alias)), (shape.ref)(c.spec))
				Err(_) => Star.mark!("unique")
			}
			fresh = (shape.flat)((shape.fresh)(c.scalar))
			if fresh != (shape.ref)(c.spec) {
				TryProbe.defect!("mutant:stale payload", fresh == (shape.ref)(c.spec))
			}
		},
	)

## A box inside a box: each unbox releases exactly its own block.
check_nested! : Case, Shape(a) => {}
check_nested! = |c, shape|
	TryProbe.balanced!(
		"nested box",
		|| {
			x = TryProbe.fence!((shape.make)(c.spec))
			before_box = Star.live_alloc_count!()
			outer = Star.measure!("box box", || Box.box(Box.box(x)))
			after_box = Star.live_alloc_count!()
			TryProbe.verify!("box box ${shape.name}", Bool.True, { before: before_box, after: after_box, stats: outer.stats }, 2, 0)
			boxed = outer.value
			held = if (c.shared) Ok(boxed) else Err({})
			before = Star.live_alloc_count!()
			inner = Star.measure!("unbox outer", || Box.unbox(boxed))
			after = Star.live_alloc_count!()
			TryProbe.verify!("unbox outer ${shape.name}", Bool.True, { before, after, stats: inner.stats }, 0, own(c, 1))
			middle = inner.value
			before_inner = Star.live_alloc_count!()
			v = Star.measure!("unbox inner", || Box.unbox(middle))
			after_inner = Star.live_alloc_count!()
			TryProbe.verify!("unbox inner ${shape.name}", (shape.flat)(v.value) == (shape.ref)(c.spec), { before: before_inner, after: after_inner, stats: v.stats }, 0, own(c, 1))
			match held {
				Ok(alias) => TryProbe.held!("nested box ${shape.name}", (shape.flat)(Box.unbox(Box.unbox(alias))), (shape.ref)(c.spec))
				Err(_) => Star.mark!("unique")
			}
		},
	)

## A scalar payload still lives in its own block.
check_scalar! : Case => {}
check_scalar! = |c|
	TryProbe.balanced!(
		"scalar box",
		|| {
			n = c.scalar
			before = Star.live_alloc_count!()
			b = Star.measure!("box U64", || Box.box(n))
			after = Star.live_alloc_count!()
			TryProbe.verify!("box U64", Bool.True, { before, after, stats: b.stats }, 1, 0)
			boxed = b.value
			before_unbox = Star.live_alloc_count!()
			u = Star.measure!("unbox U64", || Box.unbox(boxed))
			after_unbox = Star.live_alloc_count!()
			TryProbe.verify!("unbox U64", u.value == n, { before: before_unbox, after: after_unbox, stats: u.stats }, 0, 1)
			TryProbe.defect!("mutant:off-by-one payload", u.value.plus_wrap(1) == n)
		},
	)

## A zero-sized payload may be boxed without a block, but never with more
## than one, and unboxing releases whatever boxing allocated.
check_empty! : Case => {}
check_empty! = |_c|
	TryProbe.balanced!(
		"empty box",
		|| {
			before = Star.live_alloc_count!()
			b = Star.measure!("box {}", || Box.box({}))
			after = Star.live_alloc_count!()
			blocks = b.stats.allocs
			if blocks > 1 or b.stats.reallocs != 0 {
				crash "Box.box({}) allocated ${blocks.to_str()} blocks (at most one)"
			}
			TryProbe.verify!("box {}", Bool.True, { before, after, stats: b.stats }, blocks, 0)
			boxed = b.value
			before_unbox = Star.live_alloc_count!()
			u = Star.measure!("unbox {}", || Box.unbox(boxed))
			after_unbox = Star.live_alloc_count!()
			TryProbe.verify!("unbox {}", u.value == {}, { before: before_unbox, after: after_unbox, stats: u.stats }, 0, blocks)
			# Shared Box({}) keeps the alias valid and leaves its block (if any) alive.
			shared_b = TryProbe.fence!(Box.box({}))
			alias = shared_b
			u_shared = Star.measure!("unbox shared {}", || Box.unbox(shared_b))
			if u_shared.value != {} or Box.unbox(alias) != {} or u_shared.stats.allocs + u_shared.stats.reallocs != 0 {
				crash "shared Box({}) unbox failed"
			}
		},
	)

## Recursive Box ADT: build and walk without leaks or double-frees.
check_chain! : Case => {}
check_chain! = |c|
	TryProbe.balanced!(
		"recursive box",
		|| {
			depth = c.spec.len()
			chain = build_chain(depth)
			expected_sum = depth * (depth.minus_saturated(1)) // 2
			sum = walk_chain(chain)
			if sum != expected_sum {
				crash "recursive Box chain sum: expected ${expected_sum.to_str()}, got ${sum.to_str()}"
			}
		},
	)

## Widening Box(ZST) -> Box(NonZST) (#13533) via polymorphic empty tag box.
empty_poly_box = || Box.box(Empty)

widen_zst_box : Bool, Str -> Box([Empty, Text(Str)])
widen_zst_box = |pick_empty, s| if (pick_empty) empty_poly_box() else Box.box(Text(s))

widen_zst_generic : Bool, a -> Box([Empty, Val(a)])
widen_zst_generic = |pick_empty, x| if (pick_empty) empty_poly_box() else Box.box(Val(x))

widen_zst_ok : [Empty, Text(Str)], Bool, Str -> Bool
widen_zst_ok = |got, pick_empty, expected| match got {
	Empty => pick_empty
	Text(s) => !pick_empty and s == expected
}

check_widen_zst! : Case => {}
check_widen_zst! = |c|
	TryProbe.balanced!(
		"widen zst box",
		|| {
			text = TryProbe.fence!((TryProbe.text.make)(c.spec))
			expected_text = Str.join_with((TryProbe.text.ref)(c.spec), "")
			r = Star.measure!("widen zst box", || widen_zst_box(c.shared, text))
			if !widen_zst_ok(Box.unbox(r.value), c.shared, expected_text) {
				crash "widen_zst_box returned ${Str.inspect(Box.unbox(r.value))}, shared=${Str.inspect(c.shared)}, expected=${Str.inspect(expected_text)}"
			}
			# Exercise both Empty and non-ZST branches of generic Box(ZST) widening.
			other = Box.unbox(widen_zst_box(!c.shared, expected_text))
			if !widen_zst_ok(other, !c.shared, expected_text) {
				crash "widen_zst_box(!shared) returned wrong payload"
			}
			gen_box = widen_zst_generic(c.shared, c.scalar)
			match Box.unbox(gen_box) {
				Empty =>
					if !c.shared {
						crash "widen_zst_generic returned Empty when False"
					}
				Val(v) =>
					if c.shared or v != c.scalar {
						crash "widen_zst_generic returned wrong scalar"
					}
			}
			if widen_zst_ok(Empty, Bool.False, expected_text) or widen_zst_ok(Text(expected_text), Bool.True, expected_text) {
				crash "mutant:widen zst tag went undetected"
			}
			Star.mark!("widen zst box")
			Star.mark!("mutant:widen zst tag")
		},
	)

## Straight-line and join-based `Box.box(f(Box.unbox(boxed)))` reuse (#13516 + RM+D #5).
mix_u64 : U64, U64 -> U64
mix_u64 = |v0, k| {
	v1 = v0.plus_wrap(k)
	v2 = v1.times_wrap(3).plus_wrap(7)
	v3 = v2.bitwise_xor(k.plus_wrap(1))
	v4 = v3.plus_wrap(v1).plus_wrap(v0)
	v5 = v4.bitwise_xor(0x5555_5555_5555_5555)
	v6 = v5.plus_wrap(k.times_wrap(11))
	v7 = v6.bitwise_xor(v2).plus_wrap(13)
	v8 = v7.plus_wrap(v3).plus_wrap(v4)
	v9 = v8.times_wrap(5).plus_wrap(v5)
	v10 = v9.bitwise_xor(v6).plus_wrap(v7)
	v11 = v10.plus_wrap(v8).plus_wrap(v9)
	v12 = v11.times_wrap(7).plus_wrap(v10)
	v12.bitwise_xor(v11).plus_wrap(19)
}

reuse_flat_straight : Box(U64), U64 -> Box(U64)
reuse_flat_straight = |boxed, k| {
	v0 = Box.unbox(boxed)
	v1 = v0.plus_wrap(k)
	v2 = v1.times_wrap(3).plus_wrap(7)
	v3 = v2.bitwise_xor(k.plus_wrap(1))
	v4 = v3.plus_wrap(v1).plus_wrap(v0)
	v5 = v4.bitwise_xor(0x5555_5555_5555_5555)
	v6 = v5.plus_wrap(k.times_wrap(11))
	v7 = v6.bitwise_xor(v2).plus_wrap(13)
	v8 = v7.plus_wrap(v3).plus_wrap(v4)
	v9 = v8.times_wrap(5).plus_wrap(v5)
	v10 = v9.bitwise_xor(v6).plus_wrap(v7)
	v11 = v10.plus_wrap(v8).plus_wrap(v9)
	v12 = v11.times_wrap(7).plus_wrap(v10)
	Box.box(v12.bitwise_xor(v11).plus_wrap(19))
}

reuse_flat_join : Box(U64), Bool, U64 -> Box(U64)
reuse_flat_join = |boxed, flag, k|
	if flag {
		Box.box(mix_u64(Box.unbox(boxed), k))
	} else {
		Box.box(mix_u64(Box.unbox(boxed).plus_wrap(9), k))
	}

reuse_str_join : Box(Str), Bool, Str -> Box(Str)
reuse_str_join = |boxed, flag, extra|
	if flag {
		Box.box(Box.unbox(boxed).concat(extra))
	} else {
		Box.box(extra.concat(Box.unbox(boxed)))
	}

reuse_boxbox_join : Box(Box(U64)), Bool, U64 -> Box(Box(U64))
reuse_boxbox_join = |boxed, flag, k|
	if flag {
		Box.box(reuse_flat_straight(Box.unbox(boxed), k))
	} else {
		Box.box(reuse_flat_join(Box.unbox(boxed), Bool.False, k))
	}

ReuseNode := [Leaf(U64), Branch(U64, Box(ReuseNode), Str)]

reuse_node_join : Box(ReuseNode), Bool, Str -> Box(ReuseNode)
reuse_node_join = |boxed, flag, tag|
	match Box.unbox(boxed) {
		Leaf(n) => Box.box(ReuseNode.Leaf(if (flag) n.plus_wrap(1) else n.plus_wrap(2)))
		Branch(n, child, s) =>
			if flag {
				Box.box(ReuseNode.Branch(n.plus_wrap(1), child, s.concat(tag)))
			} else {
				Box.box(ReuseNode.Branch(n.plus_wrap(2), Box.box(ReuseNode.Leaf(n)), tag))
			}
	}

node_summary : ReuseNode -> (U64, Str)
node_summary = |node|
	match node {
		Leaf(n) => (n, "")
		Branch(n, child, s) => {
			(cn, cs) = node_summary(Box.unbox(child))
			(n.plus_wrap(cn), s.concat(cs))
		}
	}

box_reuse_ok : U64, U64 -> Bool
box_reuse_ok = |got, expected| got == expected

check_box_reuse! : Case => {}
check_box_reuse! = |c|
	TryProbe.balanced!(
		"box reuse",
		|| {
			k = c.scalar
			flag = c.spec.len() % 2 == 0

			# 1. Straight-line flat Box(U64): unique reuses outer block (0 allocs), shared copies (1 alloc).
			b_flat = TryProbe.fence!(Box.box(k))
			held_flat = if (c.shared) Ok(b_flat) else Err({})
			before_flat = Star.live_alloc_count!()
			m_flat = Star.start_measure!("box reuse flat")
			r_flat = reuse_flat_straight(b_flat, k)
			s_flat = m_flat.finish!()
			after_flat = Star.live_alloc_count!()
			expected_flat = mix_u64(k, k)
			OraclePolicy.branch_lss!(
				|{}| {
					expected_flat_allocs = if (c.shared) 1 else 0
					TryProbe.verify!("box reuse flat", Box.unbox(r_flat) == expected_flat, { before: before_flat, after: after_flat, stats: s_flat }, expected_flat_allocs, 0)
				},
				|{}| {
					if (c.shared and s_flat.allocs != 1) or (!c.shared and s_flat.allocs > 1) or s_flat.reallocs != 0 {
						crash "box reuse flat allocated unexpectedly: stats=${Str.inspect(s_flat)}"
					}
					expected_flat_freed = if (c.shared) 0 else s_flat.allocs
					TryProbe.verify!("box reuse flat", Box.unbox(r_flat) == expected_flat, { before: before_flat, after: after_flat, stats: s_flat }, s_flat.allocs, expected_flat_freed)
				},
			)
			match held_flat {
				Ok(alias) =>
					if Box.unbox(alias) != k {
						crash "box reuse flat mutated shared alias"
					}
				Err(_) => {}
			}

			# 2. Join-wrapped flat Box(U64) (#13516): Box.box across if/else join.
			b_join = TryProbe.fence!(Box.box(k))
			held_join = if (c.shared) Ok(b_join) else Err({})
			m_join = Star.start_measure!("box reuse flat join")
			r_join = reuse_flat_join(b_join, flag, k)
			s_join = m_join.finish!()
			expected_join = if (flag) mix_u64(k, k) else mix_u64(k.plus_wrap(9), k)
			if Box.unbox(r_join) != expected_join or OraclePolicy.lss_violated(s_join.allocs > 1 or s_join.reallocs != 0) {
				crash "box reuse flat join failed: stats=${Str.inspect(s_join)}"
			}
			match held_join {
				Ok(alias) =>
					if Box.unbox(alias) != k {
						crash "box reuse flat join mutated shared alias"
					}
				Err(_) => {}
			}

			# 3. Nested RC payload across join: Box(Str).
			base_str = TryProbe.fence!((TryProbe.text.make)(c.spec))
			extra_str = TryProbe.fence!(TryProbe.fresh_str(k))
			b_str = TryProbe.fence!(Box.box(base_str))
			held_str = if (c.shared) Ok(b_str) else Err({})
			m_str = Star.start_measure!("box reuse Str join")
			r_str = reuse_str_join(b_str, flag, extra_str)
			s_str = m_str.finish!()
			ref_base = Str.join_with((TryProbe.text.ref)(c.spec), "")
			expected_str = if (flag) ref_base.concat(extra_str) else extra_str.concat(ref_base)
			if Box.unbox(r_str) != expected_str or OraclePolicy.lss_violated(s_str.allocs > 2 or s_str.reallocs != 0) {
				crash "box reuse Str join failed: got=${Str.inspect(Box.unbox(r_str))}, expected=${Str.inspect(expected_str)}, stats=${Str.inspect(s_str)}"
			}
			match held_str {
				Ok(alias) => TryProbe.held!("box reuse Str join", [Box.unbox(alias)], [ref_base])
				Err(_) => {}
			}

			# 4. Nested Box(Box(U64)) across join.
			b_bb = TryProbe.fence!(Box.box(Box.box(k)))
			held_bb = if (c.shared) Ok(b_bb) else Err({})
			m_bb = Star.start_measure!("box reuse Box(Box(U64)) join")
			r_bb = reuse_boxbox_join(b_bb, flag, k)
			s_bb = m_bb.finish!()
			expected_bb = if (flag) mix_u64(k, k) else mix_u64(k.plus_wrap(9), k)
			if Box.unbox(Box.unbox(r_bb)) != expected_bb or OraclePolicy.lss_violated(s_bb.allocs > 2 or s_bb.reallocs != 0) {
				crash "box reuse Box(Box(U64)) join failed: stats=${Str.inspect(s_bb)}"
			}
			match held_bb {
				Ok(alias) =>
					if Box.unbox(Box.unbox(alias)) != k {
						crash "box reuse Box(Box(U64)) mutated shared alias"
					}
				Err(_) => {}
			}

			# 5. Recursive Box(ReuseNode) across join.
			node0 = ReuseNode.Branch(k, Box.box(ReuseNode.Leaf(k.plus_wrap(3))), base_str)
			b_node = TryProbe.fence!(Box.box(node0))
			held_node = if (c.shared) Ok(b_node) else Err({})
			m_node = Star.start_measure!("box reuse ReuseNode join")
			r_node = reuse_node_join(b_node, flag, extra_str)
			s_node = m_node.finish!()
			got_node_sum = node_summary(Box.unbox(r_node))
			expected_node_sum =
				if flag {
					(k.plus_wrap(1).plus_wrap(k.plus_wrap(3)), ref_base.concat(extra_str))
				} else {
					(k.plus_wrap(2).plus_wrap(k), extra_str)
				}
			if got_node_sum != expected_node_sum or OraclePolicy.lss_violated(s_node.allocs > 3 or s_node.reallocs > 1) {
				crash "box reuse ReuseNode join failed: got=${Str.inspect(got_node_sum)}, expected=${Str.inspect(expected_node_sum)}, stats=${Str.inspect(s_node)}"
			}
			match held_node {
				Ok(alias) =>
					if node_summary(Box.unbox(alias)) != (k.plus_wrap(k.plus_wrap(3)), ref_base) {
						crash "box reuse ReuseNode mutated shared alias"
					}
				Err(_) => {}
			}

			if !box_reuse_ok(Box.unbox(r_flat), expected_flat) or box_reuse_ok(expected_flat.plus_wrap(1), expected_flat) {
				crash "mutant:box reuse stale went undetected"
			}
			Star.mark!("box reuse")
			Star.mark!("mutant:box reuse stale")
		},
	)

## Mutually recursive `Tree(a)` `Box.unbox` + tuple-match tail-call canary (`#14403`).
Tree(a) := [Leaf(a), Fork(Box({ bit : U8, left : Tree(a), right : Tree(a) }))]

meet : Tree(a), Tree(a) -> Tree(a)
meet = |first, second| match (first, second) {
	(_, Leaf(_)) => first
	(Leaf(_), _) => second
	(Fork(a), Fork(b)) => {
		one = Box.unbox(a)
		two = Box.unbox(b)
		if one.bit > 100 {
			under(two, first)
		} else {
			Fork(Box.box({ bit: one.bit, left: meet(one.left, two.left), right: meet(one.right, two.right) }))
		}
	}
}

under : { bit : U8, left : Tree(a), right : Tree(a) }, Tree(a) -> Tree(a)
under = |{ bit, left, right }, node| Fork(Box.box({ bit, left: meet(left, node), right }))

tree_show : Tree(Str) -> Str
tree_show = |tree| match tree {
	Leaf(s) => s
	Fork(boxed) => {
		{ bit, left, right } = Box.unbox(boxed)
		"${bit.to_str()}(${tree_show(left)} ${tree_show(right)})"
	}
}

tuple_match_ok : Str, Str -> Bool
tuple_match_ok = |got, want| got == want

check_tuple_match_boxes! : Case => {}
check_tuple_match_boxes! = |c|
	TryProbe.balanced!(
		"tuple match boxes",
		|| {
			leaf_tag = Str.join_with((TryProbe.text.ref)(c.spec), "")
			b0 : U8
			b0 = (c.scalar % 90).to_u8_wrap().plus_wrap(1)
			b1 : U8
			b1 = (c.scalar % 50).to_u8_wrap().plus_wrap(101)
			b2 : U8
			b2 = b0.plus_wrap(2)
			# Branch 1 (`b0 <= 100`): hits tuple-match `Fork`/`Fork` recursive descent.
			t1 = Tree.Fork(Box.box({ bit: b0, left: Tree.Leaf(leaf_tag), right: Tree.Fork(Box.box({ bit: b2, left: Tree.Leaf(leaf_tag), right: Tree.Leaf("r") })) }))
			t2 = Tree.Fork(Box.box({ bit: b2, left: Tree.Fork(Box.box({ bit: b1, left: Tree.Leaf("x"), right: Tree.Leaf("y") })), right: Tree.Leaf("z") }))
			m1 = Star.measure!("tuple match boxes else", || tree_show(meet(t1, t2)))
			want1 = "${b0.to_str()}(${b1.to_str()}(x y) ${b2.to_str()}(${leaf_tag} r))"
			if !tuple_match_ok(m1.value, want1) {
				crash "meet(t1, t2) gave ${m1.value}, expected ${want1}"
			}
			# Branch 2 (`b1 > 100`): hits mutually recursive `under(two, first)` tail call.
			u1 = Tree.Fork(Box.box({ bit: b1, left: Tree.Leaf("u"), right: Tree.Leaf("v") }))
			u2 = Tree.Fork(Box.box({ bit: b0, left: Tree.Leaf("p"), right: Tree.Leaf("q") }))
			m2 = Star.measure!("tuple match boxes tail", || tree_show(meet(u1, u2)))
			want2 = "${b0.to_str()}(${b1.to_str()}(u v) q)"
			if !tuple_match_ok(m2.value, want2) {
				crash "meet(u1, u2) gave ${m2.value}, expected ${want2}"
			}
			if tuple_match_ok("${b2.to_str()}(${b1.to_str()}(x y) ${b2.to_str()}(${leaf_tag} r))", want1) {
				crash "mutant:tuple match boxes went undetected"
			}
			Star.mark!("tuple match boxes")
			Star.mark!("mutant:tuple match boxes")
		},
	)

run! : Case, Shape(a) => {}
run! = |c, shape| {
	check_box!(c, shape)
	check_unbox!(c, shape)
	check_nested!(c, shape)
}

test! : Case => Fuzz.Outcome
test! = |c| {
	if c.spec.len() > 5 {
		return Fuzz.reject
	}
	run!(c, TryProbe.text)
	run!(c, TryProbe.words)
	run!(c, TryProbe.nested)
	run!(c, card)
	check_scalar!(c)
	check_empty!(c)
	check_chain!(c)
	check_widen_zst!(c)
	check_box_reuse!(c)
	check_tuple_match_boxes!(c)
	# The case stays owned here until every check is done, so no check's
	# baseline sees its blocks released by an early last use.
	kept = TryProbe.fence!(c)
	if kept.spec.len() > 5 {
		crash "the case grew while the runs borrowed it"
	}
	if c.spec.any(|b| b % 40 > 23) {
		Star.mark!("heap payload")
	}
	if c.spec.is_empty() {
		Star.mark!("empty payload")
	}
	Fuzz.keep
}

cases : List((Str, Case))
cases = [
	("empty unique", { spec: [], shared: Bool.False, scalar: 0 }),
	("empty shared", { spec: [], shared: Bool.True, scalar: 18446744073709551615 }),
	("inline unique", { spec: [3, 5, 23], shared: Bool.False, scalar: 1 }),
	("heap unique", { spec: [24, 39, 30], shared: Bool.False, scalar: 7 }),
	("heap shared", { spec: [24, 0, 39, 2, 64], shared: Bool.True, scalar: 9223372036854775808 }),
	("single heap word shared", { spec: [63], shared: Bool.True, scalar: 42 }),
]

property = Fuzz.target_with!({
	name: "elemsBox",
	examples: cases.map(|(name, value)| Fuzz.example({ name, revision: "1", make: || value })),
	generator: case_gen,
	test!,
	show: Str.inspect,
}).with_goals([
	"box",
	"unbox",
	"box box",
	"unbox outer",
	"unbox inner",
	"box U64",
	"unbox U64",
	"box {}",
	"unbox {}",
	"shared",
	"unique",
	"heap payload",
	"empty payload",
	"widen zst box",
	"box reuse",
	"tuple match boxes",
	"mutant:extra call",
	"mutant:skipped call",
	"mutant:leaked payload",
	"mutant:double release",
	"mutant:alias write",
	"mutant:stale payload",
	"mutant:off-by-one payload",
	"mutant:widen zst tag",
	"mutant:box reuse stale",
	"mutant:tuple match boxes",
])

Chain := [Nil, Cons(U64, Box(Chain))]

build_chain : U64 -> Chain
build_chain = |n| {
	var $cur = Chain.Nil
	var $i = 0.U64
	while $i < n {
		$cur = Chain.Cons($i, Box.box($cur))
		$i = $i + 1
	}
	$cur
}

walk_chain : Chain -> U64
walk_chain = |chain| {
	var $cur = chain
	var $sum = 0.U64
	while Bool.True {
		match $cur {
			Nil => break
			Cons(v, rest) => {
				$sum = $sum.plus_wrap(v)
				$cur = Box.unbox(rest)
			}
		}
	}
	$sum
}

target = Star.suite([
	property,
	Bench.workload({
		name: "build Box chain",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup: |n| n,
		run: build_chain,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "walk Box chain",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup: build_chain,
		run: walk_chain,
		max_growth: Linear,
	}),
])
