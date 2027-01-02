DerivedTraversal :: [].{}

ConsList(a) := [Nil, Cons(a, ConsList(a))].{
	fold : _
	map : _
	map_with_index : _
	iter : _
}

Maybe(a) := [Just(a), Nothing].{
	fold : _
	map : _
	map_with_index : _
	iter : _
}

Tree(a) := [Leaf, Node(Tree(a), a, Tree(a))].{
	fold : _
	map : _
	map_with_index : _
	iter : _
}

Rose(a) := [Rose(a, List(Rose(a)))].{
	fold : _
	map : _
	map_with_index : _
	iter : _
}

# The written type says which parameter each method goes over.
Pair(a, b) := { first : a, second : b }.{
	fold : Pair(a, b), state, (state, b -> state) -> state
	map : Pair(a, b), (a -> c) -> Pair(c, b)
	iter : Pair(a, b) -> Iter(a)
}

# Fields are visited in the order the type declares them, through tuples,
# records and nested tag unions.
Mixed(a) := {
	label : Str,
	pair : (a, U64, a),
	choice : [Left(a), Right({ inner : List(a), other : Maybe(a) })],
	last : a,
}.{
	fold : _
	map : _
	map_with_index : _
	iter : _
}

# A hand-written method of a field's type is called like any other.
Twice(a) := [Twice(a)].{
	fold : Twice(a), state, (state, a -> state) -> state
	fold = |Twice.Twice(item), state, step| step(step(state, item), item)
}

HoldsTwice(a) := [Holds(Twice(a), a)].{
	fold : _
}

Opaque(a) :: [Hidden(a, Opaque(a)), End].{
	fold : _
	map : _

	from_list : List(a) -> Opaque(a)
	from_list = |items| items.fold_rev(End, |item, rest| Hidden(item, rest))
}

count_down : U64, ConsList(U64) -> ConsList(U64)
count_down = |n, rest| if (n == 0) rest else count_down(n - 1, ConsList.Cons(n, rest))

cons : ConsList(U64)
cons = count_down(4, ConsList.Nil)

tree : Tree(U64)
tree = Tree.Node(Tree.Node(Tree.Leaf, 1, Tree.Leaf), 2, Tree.Node(Tree.Node(Tree.Leaf, 3, Tree.Leaf), 4, Tree.Leaf))

rose : Rose(U64)
rose = Rose.Rose(1, [Rose.Rose(2, []), Rose.Rose(3, [Rose.Rose(4, []), Rose.Rose(5, [])]), Rose.Rose(6, [])])

mixed : Mixed(U64)
mixed = Mixed.{
	label: "mixed",
	pair: (1, 100, 2),
	choice: Right({ inner: [3, 4], other: Maybe.Just(5) }),
	last: 6,
}

to_list = |container| container.fold([], |items, item| items.append(item))

# fold

expect to_list(cons) == [1, 2, 3, 4]
expect cons.fold(0, |sum, n| sum + n) == 10
expect ConsList.Nil.fold(7.U64, |sum, n| sum + n) == 7

expect Maybe.Just(3.U64).fold(1, |state, n| state + n) == 4
expect Maybe.Nothing.fold(1.U64, |state, n| state + n) == 1

expect to_list(tree) == [1, 2, 3, 4]
expect to_list(rose) == [1, 2, 3, 4, 5, 6]
expect to_list(mixed) == [1, 2, 3, 4, 5, 6]

expect to_list(Pair.{ first: "a", second: 2.U64 }) == [2]
expect to_list(HoldsTwice.Holds(Twice.Twice(1.U64), 2)) == [1, 1, 2]
expect Opaque.from_list([1.U64, 2, 3]).fold(0, |sum, n| sum * 10 + n) == 123

# A fold over a list a million cells long runs as a loop.
expect count_down(1_000_000, ConsList.Nil).fold(0, |sum, n| sum + n) == 500_000_500_000

# map

expect to_list(cons.map(|n| n * 2)) == [2, 4, 6, 8]
expect to_list(cons.map(U64.to_str)) == ["1", "2", "3", "4"]

expect Maybe.Just(41.U64).map(|n| n + 1).fold(0, |_, n| n) == 42
expect Maybe.Nothing.map(|n| n + 1.U64).fold(0, |_, n| n) == 0

expect to_list(tree.map(|n| n + 10)) == [11, 12, 13, 14]
expect to_list(rose.map(U64.to_str)) == ["1", "2", "3", "4", "5", "6"]
expect to_list(mixed.map(|n| n * 3)) == [3, 6, 9, 12, 15, 18]
expect Opaque.from_list([1.U64, 2, 3]).map(|n| n + 1).fold(0, |sum, n| sum * 10 + n) == 234

expect {
	mapped = Pair.{ first: 1.U64, second: "kept" }.map(U64.to_str)

	match mapped {
		Pair.{ first: "1", second: "kept" } => True
		_ => False
	}
}

# map_with_index

expect to_list(cons.map_with_index(|n, index| n * 10 + index)) == [10, 21, 32, 43]
expect Maybe.Just(7.U64).map_with_index(|n, index| n + index).fold(0, |_, n| n) == 7
expect to_list(tree.map_with_index(|n, index| n * 10 + index)) == [10, 21, 32, 43]
expect to_list(rose.map_with_index(|n, index| n * 10 + index)) == [10, 21, 32, 43, 54, 65]
expect to_list(mixed.map_with_index(|n, index| n * 10 + index)) == [10, 21, 32, 43, 54, 65]
expect to_list(rose.map_with_index(|_, index| index)) == [0, 1, 2, 3, 4, 5]

# iter

expect List.from_iter(cons.iter()) == [1, 2, 3, 4]
expect List.from_iter(Maybe.Just(1.U64).iter()) == [1]
expect List.from_iter(Maybe.Nothing.iter()) == List.from_iter(Iter.empty()).map(|n| n + 1.U64)
expect List.from_iter(tree.iter()) == [1, 2, 3, 4]
expect List.from_iter(rose.iter()) == [1, 2, 3, 4, 5, 6]
expect List.from_iter(mixed.iter()) == [1, 2, 3, 4, 5, 6]
expect List.from_iter(Pair.{ first: "a", second: 2.U64 }.iter()) == ["a"]
expect count_down(1_000_000, ConsList.Nil).iter().fold(0, |sum, n| sum + n) == 500_000_500_000

expect {
	var $sum = 0
	for n in rose {
		$sum = $sum + n
	}

	$sum == 21
}
