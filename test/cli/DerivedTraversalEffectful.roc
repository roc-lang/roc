app [main!] { pf: platform "../fx/platform/main.roc" }

import pf.Stdout

ConsList(a) := [Nil, Cons(a, ConsList(a))].{
	fold : _
	fold! : _
	map! : _
	map_with_index! : _
	for_each! : _
}

Maybe(a) := [Just(a), Nothing].{
	fold : _
	fold! : _
	map! : _
	map_with_index! : _
	for_each! : _
}

Tree(a) := [Leaf, Node(Tree(a), a, Tree(a))].{
	fold : _
	fold! : _
	map! : _
	map_with_index! : _
	for_each! : _
}

Rose(a) := [Rose(a, List(Rose(a)))].{
	fold : _
	fold! : _
	map : _
	map_with_index : _
	map! : _
	map_with_index! : _
	for_each! : _
}

Pair(a, b) := { first : a, second : b }.{
	for_each! : Pair(a, b), (b => {}) => {}
}

count_down : U64, ConsList(U64) -> ConsList(U64)
count_down = |n, rest| if (n == 0) rest else count_down(n - 1, ConsList.Cons(n, rest))

show = |container| Str.join_with(container.fold([], |items, item| items.append(U64.to_str(item))), " ")

main! = || {
	cons = count_down(3, ConsList.Nil)
	tree : Tree(U64)
	tree = Tree.Node(Tree.Node(Tree.Leaf, 1, Tree.Leaf), 2, Tree.Node(Tree.Leaf, 3, Tree.Leaf))
	rose : Rose(U64)
	rose = Rose.Rose(1, [Rose.Rose(2, [Rose.Rose(3, [])]), Rose.Rose(4, [])])
	just : Maybe(U64)
	just = Maybe.Just(9)
	nothing : Maybe(U64)
	nothing = Maybe.Nothing

	cons.for_each!(|n| Stdout.line!("cons for_each! ${n.to_str()}"))
	just.for_each!(|n| Stdout.line!("just for_each! ${n.to_str()}"))
	nothing.for_each!(|n| Stdout.line!("nothing for_each! ${n.to_str()}"))
	tree.for_each!(|n| Stdout.line!("tree for_each! ${n.to_str()}"))
	rose.for_each!(|n| Stdout.line!("rose for_each! ${n.to_str()}"))
	Pair.{ first: "skipped", second: 5.U64 }.for_each!(|n| Stdout.line!("pair for_each! ${n.to_str()}"))

	cons_sum = cons.fold!(
		0,
		|sum, n| {
			Stdout.line!("cons fold! ${n.to_str()}")
			sum + n
		},
	)
	Stdout.line!("cons fold! total ${cons_sum.to_str()}")
	just_sum = just.fold!(
		1,
		|sum, n| {
			Stdout.line!("just fold! ${n.to_str()}")
			sum + n
		},
	)
	Stdout.line!("just fold! total ${just_sum.to_str()}")
	tree_sum = tree.fold!(
		0,
		|sum, n| {
			Stdout.line!("tree fold! ${n.to_str()}")
			sum * 10 + n
		},
	)
	Stdout.line!("tree fold! total ${tree_sum.to_str()}")
	rose_sum = rose.fold!(
		0,
		|sum, n| {
			Stdout.line!("rose fold! ${n.to_str()}")
			sum * 10 + n
		},
	)
	Stdout.line!("rose fold! total ${rose_sum.to_str()}")

	cons_mapped = cons.map!(
		|n| {
			Stdout.line!("cons map! ${n.to_str()}")
			n * 2
		},
	)
	Stdout.line!("cons map! result ${show(cons_mapped)}")
	just_mapped = just.map!(
		|n| {
			Stdout.line!("just map! ${n.to_str()}")
			n + 1
		},
	)
	Stdout.line!("just map! result ${show(just_mapped)}")
	tree_mapped = tree.map!(
		|n| {
			Stdout.line!("tree map! ${n.to_str()}")
			n * 2
		},
	)
	Stdout.line!("tree map! result ${show(tree_mapped)}")
	rose_mapped = rose.map!(
		|n| {
			Stdout.line!("rose map! ${n.to_str()}")
			n * 2
		},
	)
	Stdout.line!("rose map! result ${show(rose_mapped)}")

	cons_indexed = cons.map_with_index!(
		|n, index| {
			Stdout.line!("cons map_with_index! ${n.to_str()} at ${index.to_str()}")
			n * 10 + index
		},
	)
	Stdout.line!("cons map_with_index! result ${show(cons_indexed)}")
	just_indexed = just.map_with_index!(
		|n, index| {
			Stdout.line!("just map_with_index! ${n.to_str()} at ${index.to_str()}")
			n * 10 + index
		},
	)
	Stdout.line!("just map_with_index! result ${show(just_indexed)}")
	tree_indexed = tree.map_with_index!(
		|n, index| {
			Stdout.line!("tree map_with_index! ${n.to_str()} at ${index.to_str()}")
			n * 10 + index
		},
	)
	Stdout.line!("tree map_with_index! result ${show(tree_indexed)}")
	rose_indexed = rose.map_with_index!(
		|n, index| {
			Stdout.line!("rose map_with_index! ${n.to_str()} at ${index.to_str()}")
			n * 10 + index
		},
	)
	Stdout.line!("rose map_with_index! result ${show(rose_indexed)}")

	long_sum = count_down(1_000_000, ConsList.Nil).fold!(0, |sum, n| sum + n)
	Stdout.line!("long fold! total ${long_sum.to_str()}")
}
