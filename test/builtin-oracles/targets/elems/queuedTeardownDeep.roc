app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import TryProbe

## Deep recursive Box/List queued teardown stress (`--deep`, N >= 5,000).
##
## Dropping deeply nested recursive Box, List, and mutually recursive
## Box<->List chains must run in bounded native stack via DropQueue without
## stack overflow or memory leaks.
Case : { depth : U64, seed : U8 }

case_gen : Fuzz.Generator(Case)
case_gen = {
	depth: Fuzz.u64_in(5000, 12000),
	seed: Fuzz.u8,
}.Fuzz

BoxChain := [Nil, Cons(Str, Box(BoxChain))]

build_box_chain : U64, U8 -> BoxChain
build_box_chain = |n, seed| {
	heap_str = "queued-box-${seed.to_str()}-heap-payload-0123456789"
	var $cur = BoxChain.Nil
	var $i = 0.U64
	while $i < n {
		tag = if ($i % 8 == 0) heap_str else "s"
		$cur = BoxChain.Cons(tag, Box.box($cur))
		$i = $i + 1
	}
	$cur
}

ListChain := [Leaf(U64), Node(U64, List(ListChain))]

build_list_chain : U64 -> ListChain
build_list_chain = |n| {
	var $cur = ListChain.Leaf(0)
	var $i = 1.U64
	while $i <= n {
		$cur = ListChain.Node($i, [$cur])
		$i = $i + 1
	}
	$cur
}

OuterChain := [End, Step(U64, List(InnerChain))]

InnerChain := [InnerEnd, InnerBox(Box(OuterChain))]

build_mixed_chain : U64 -> OuterChain
build_mixed_chain = |n| {
	var $cur = OuterChain.End
	var $i = 0.U64
	while $i < n {
		inner = InnerChain.InnerBox(Box.box($cur))
		$cur = OuterChain.Step($i, [inner])
		$i = $i + 1
	}
	$cur
}

consume_box_head : BoxChain -> U64
consume_box_head = |chain| match chain {
	Nil => 0
	Cons(s, _) => s.count_utf8_bytes()
}

consume_list_head : ListChain -> U64
consume_list_head = |chain| match chain {
	Leaf(v) => v
	Node(v, _) => v
}

consume_mixed_head : OuterChain -> U64
consume_mixed_head = |chain| match chain {
	End => 0
	Step(v, _) => v
}

check_box_chain! : U64, U8 => {}
check_box_chain! = |depth, seed| {
	before = Star.live_alloc_count!()
	chain = TryProbe.fence!(build_box_chain(depth, seed))
	m_drop = Star.start_measure!("drop box chain")
	head = consume_box_head(chain)
	s_drop = m_drop.finish!()
	after = Star.live_alloc_count!()
	if head == 0 or s_drop.allocs + s_drop.reallocs != 0 or after != before {
		crash "deep BoxChain teardown failed: head=${head.to_str()}, before=${before.to_str()}, after=${after.to_str()}, stats=${Str.inspect(s_drop)}"
	}
	Star.mark!("box chain teardown")
}

check_list_chain! : U64 => {}
check_list_chain! = |depth| {
	before = Star.live_alloc_count!()
	chain = TryProbe.fence!(build_list_chain(depth))
	m_drop = Star.start_measure!("drop list chain")
	head = consume_list_head(chain)
	s_drop = m_drop.finish!()
	after = Star.live_alloc_count!()
	if head != depth or s_drop.allocs + s_drop.reallocs != 0 or after != before {
		crash "deep ListChain teardown failed: head=${head.to_str()}, before=${before.to_str()}, after=${after.to_str()}, stats=${Str.inspect(s_drop)}"
	}
	Star.mark!("list chain teardown")
}

no_leak_ok : U64, U64 -> Bool
no_leak_ok = |before, after| before == after

check_mixed_chain! : U64 => {}
check_mixed_chain! = |depth| {
	before = Star.live_alloc_count!()
	chain = TryProbe.fence!(build_mixed_chain(depth))
	m_drop = Star.start_measure!("drop mixed chain")
	head = consume_mixed_head(chain)
	s_drop = m_drop.finish!()
	after = Star.live_alloc_count!()
	if head != depth - 1 or s_drop.allocs + s_drop.reallocs != 0 or !no_leak_ok(before, after) {
		crash "deep mixed chain teardown failed: head=${head.to_str()}, before=${before.to_str()}, after=${after.to_str()}, stats=${Str.inspect(s_drop)}"
	}
	if no_leak_ok(before, before + 1) {
		crash "mutant:chain leak went undetected"
	}
	Star.mark!("mixed chain teardown")
	Star.mark!("mutant:chain leak")
}

test! : Case => Fuzz.Outcome
test! = |c| {
	if c.depth < 5000 or c.depth > 15000 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(
		|| {
			check_box_chain!(c.depth, c.seed)
			check_list_chain!(c.depth)
			check_mixed_chain!(c.depth)
			{}
		},
	)
	Fuzz.keep
}

cases : List((Str, Case))
cases = [
	("depth 5000", { depth: 5000, seed: 1 }),
	("depth 12000", { depth: 12000, seed: 7 }),
]

target = Fuzz.target_with!({
	name: "elemsQueuedTeardownDeep",
	examples: cases.map(|(name, value)| Fuzz.example({ name, revision: "1", make: || value })),
	generator: case_gen,
	test!,
	show: Str.inspect,
}).with_goals([
	"box chain teardown",
	"list chain teardown",
	"mixed chain teardown",
	"mutant:chain leak",
])
