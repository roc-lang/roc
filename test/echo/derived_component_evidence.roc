# Derived equality and hashing whose components' own methods need more than their types say

import LocalMethodAliasLib

# Equality that encodes its payload
Coded(a) := [L(a)].{
	is_eq = |Coded.L(x), Coded.L(y)| Json.to_str({ v: x }) == Json.to_str({ v: y })
	to_hash = |Coded.L(x), hasher| Json.to_str({ v: x }).to_hash(hasher)
}

# Equality that calls a method of its payload
Shown(a) := [S(a)].{
	is_eq = |Shown.S(x), Shown.S(y)| x.to_str() == y.to_str()
}

Pair := [P(Coded(U8), U8)].{
	is_eq : _
	to_hash : _
}

Marked(a) := [M(Shown(a), U8)].{
	is_eq : _
}

Tree(a) := [Node(a, List(Tree(a))), Leaf].{
	is_eq : _
	to_hash : _
}

Branch(a) := [Tip, Fork(Branch(a), Coded(a), Branch(a))].{
	is_eq : _
}

# Two types that recur through each other, one through its own method
Left := [F(U8, List(Right))].{
	is_eq = |Left.F(a, xs), Left.F(b, ys)| Json.to_str({ v: a }) == Json.to_str({ v: b }) and xs == ys
}

Right := [B(Left, U8), E].{
	is_eq : _
}

# A backing whose containers hold the component
Table(a) := [T(Dict(Coded(a), U8), Set(Coded(a)))].{
	is_eq : _
}

# Arguments that change once and then settle
Turn(a) := [X(Coded(a), Turn(U8)), End].{
	is_eq : _
}

Both(a, b) := [Both(a, b)].{
	is_eq : _
	to_hash : _
}

marked_same = |x, y| Marked.M(Shown.S(x), 1) == Marked.M(Shown.S(y), 1)

lists_same : a, a -> Bool where [a.is_eq : a, a -> Bool]
lists_same = |x, y| [x] == [y]

count : List(k) -> U64 where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
count = |ks| Set.from_list(ks).len()

nested_count : List(k) -> U64 where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
nested_count = |ks| count(ks.map(|k| Both.Both(k, [k])))

tree = |a, b, c| Tree.Node(Coded.L(a), [Tree.Leaf, Tree.Node(Coded.L(b), [Tree.Node(Coded.L(c), [])])])

held = { check: |x, y| lists_same(Marked.M(Shown.S(x), 1), Marked.M(Shown.S(y), 1)) and x != 9.U8 }

Steps(a) := [X(List(Steps(U8)), Coded(a)), E].{
	is_eq : _
}

# A record compared and returned, whose field each caller can make optional
kept = |k, j| {
	x = { b: Coded.L(k), c: { d: [Coded.L(j)] } }
	y = { b: Coded.L(k), c: { d: [Coded.L(k)] } }
	(x == x, x == y, Set.from_list([x, y, x]).len(), x)
}

option : a -> [Some(Coded(a)), None]
option = |a| Some(Coded.L(a))

left = { x: Coded.L(1.U8), y: "s" }

other = { x: Coded.L(2.U8), y: "s" }

known = [left == left, left == other]

# Methods that are other names for generic functions
Named := [N(U8)].{
	is_eq = same_text
	to_hash = hash_text
	to_str = |Named.N(n)| n.to_str()
}

same_text = |x, y| Json.to_str({ v: x.to_str() }) == Json.to_str({ v: y.to_str() })

hash_text = |x, hasher| Json.to_str({ v: x.to_str() }).to_hash(hasher)

named_locally = |n| {
	Local := [L(U8)].{
		is_eq = same_text
		to_hash = hash_text
		to_str = |Local.L(k)| k.to_str()
	}
	same = |a, b| { v: Local.L(a), n } == { v: Local.L(b), n }
	[same(1, 1), same(1, 2), Set.from_list([{ k: Local.L(1) }, { k: Local.L(1) }]).len() == 1]
}

line! = |label, bools| echo!("${label}: ${Str.join_with(bools.map(Str.inspect), " ")}\n")

main! = |_| {
	line!("direct", [Coded.L(1.U8) == Coded.L(1), Coded.L(1.U8) == Coded.L(2)])
	line!("structure", [{ a: Coded.L(1.U8), b: 1.U8 } == { a: Coded.L(2), b: 1 }, (Coded.L("s"), 1.U8) == (Coded.L("s"), 1)])
	line!("marker", [Pair.P(Coded.L(1), 2) == Pair.P(Coded.L(1), 2), Pair.P(Coded.L(1), 2) == Pair.P(Coded.L(3), 2)])
	line!("generic marker", [marked_same(1.U8, 1), marked_same(2.I64, 3)])
	line!("generic list", [lists_same([Coded.L(1.U8)], [Coded.L(1)]), lists_same({ a: Coded.L("s") }, { a: Coded.L("t") })])

	fork = |n| Branch.Fork(Branch.Tip, Coded.L(1.U8), Branch.Fork(Branch.Tip, Coded.L(n), Branch.Tip))
	line!("recursive", [fork(2) == fork(2), fork(2) == fork(3)])
	line!("recursive list", [tree("a", "b", "c") == tree("a", "b", "c"), tree("a", "b", "c") == tree("a", "b", "d")])

	right = |n| Right.B(Left.F(1, [Right.E, Right.B(Left.F(n, []), 2)]), 3)
	line!("mutual", [right(4) == right(4), right(4) == right(5)])

	table = |k| Table.T(Dict.empty().insert(Coded.L(k), 1), Set.empty().insert(Coded.L(k)))
	line!("containers", [table("k") == table("k"), table("k") == table("j")])

	# Containers whose entries hold the component below other containers
	sets = |k| { a: Set.empty().insert(Set.empty().insert(Coded.L(k))) }
	line!("nested sets", [sets("k") == sets("k"), sets("k") == sets("j"), Set.from_list([sets("k"), sets("k"), sets("j")]).len() == 2])
	keys = |k| { a: Dict.empty().insert({ b: [Coded.L(k)] }, 1.U8) }
	line!("nested keys", [keys(1.U8) == keys(1), keys(1) == keys(2), Set.from_list([keys(1), keys(1), keys(2)]).len() == 2])
	tries : Str -> { a : Dict(Try(Coded(Str), Coded(U8)), Try(Coded(Str), Str)) }
	tries = |k| { a: Dict.empty().insert(Ok(Coded.L(k)), Ok(Coded.L(k))).insert(Err(Coded.L(1)), Err(k)) }
	line!("nested tries", [tries("k") == tries("k"), tries("k") == tries("j"), Set.from_list([tries("k"), tries("k"), tries("j")]).len() == 2])

	(same, different, distinct, plain) = kept(1.U8, 2)
	line!("kept", [same, different, distinct == 2, plain == plain, plain == kept(1, 3).3])
	optional : (Bool, Bool, U64, { b ?: Coded(Str), c : { d : List(Coded(Str)) } })
	optional = kept("a", "a")
	line!("kept optional", [optional.0, optional.1, optional.2 == 1, optional.3 == optional.3])

	turn = |s| Turn.X(Coded.L(s), Turn.X(Coded.L(1), Turn.End))
	line!("changing", [turn("a") == turn("a"), turn("a") == turn("b")])

	check = held.check
	line!("constant", [check(1, 1), check(1, 2)])

	some = option(3.U8)
	none : [Some(Coded(U8)), None]
	none = None
	line!("no payload", [some == None, None == none, some != None, some == some, none == some])

	steps = |n| Steps.X([Steps.X([Steps.E], Coded.L(n))], Coded.L("s"))
	line!("changing list", [steps(3) == steps(3), steps(3) == steps(4)])
	line!("compile time", known)

	line!("named", [{ v: Named.N(1), n: 1.U8 } == { v: Named.N(1), n: 1 }, { v: Named.N(1), n: 1.U8 } == { v: Named.N(2), n: 1 }, Set.from_list([{ k: Named.N(1) }, { k: Named.N(1) }]).len() == 1])
	line!("named locally", named_locally(1.U8))
	imported = LocalMethodAliasLib.closed
	line!("named in a module", [(imported(1), 1.U8) == (imported(1), 1), (imported(1), 1.U8) == (imported(2), 1), Set.from_list([{ k: imported(1) }, { k: imported(1) }]).len() == 1])

	keyed = Dict.empty().insert({ k: Coded.L(1.U8) }, "one").insert({ k: Coded.L(2) }, "two").insert({ k: Coded.L(1) }, "uno")
	echo!("keys: ${keyed.len().to_str()} ${Str.inspect(keyed.get({ k: Coded.L(1) }))}\n")
	echo!("own keys: ${Set.from_list([Coded.L(1.U8), Coded.L(2), Coded.L(1)]).len().to_str()} ${Dict.single(Coded.L("s"), 1.U8).len().to_str()}\n")
	trees = Set.empty().insert(tree(1.U8, 2, 3)).insert(tree(1, 2, 4)).insert(tree(1, 2, 3))
	both = |n| Both.Both(Coded.L(n), { inner: Coded.L("t") })
	echo!("sizes: ${trees.len().to_str()} ${count([both(1.U8), both(2), both(1)]).to_str()} ${nested_count([both("a"), both("a"), both("b")]).to_str()}\n")
	Ok({})
}
