# A recursive union whose payload is a nominal record, read and rebuilt by
# functions generic in the union's item, so each payload read is of a value
# whose layout is chosen at run time. The record is stored inline in its tag's
# payload, with its recursive fields boxed, the same as when it is spelled as
# a plain record.
Tree(a) := [Leaf(a), Branch(Fork(a))]
Fork(a) := { left : Tree(a), label : Str, right : Tree(a) }

leaf : a -> Tree(a)
leaf = |item| Leaf(item)

branch : Tree(a), Str, Tree(a) -> Tree(a)
branch = |left, label, right| {
	fork : Fork(a)
	fork = { left, label, right }
	Branch(fork)
}

labels : Tree(a) -> Str
labels = |tree|
	match tree {
		Leaf(_) => "."
		Branch(fork) => "(${labels(fork.left)}${fork.label}${labels(fork.right)})"
	}

items : Tree(a) -> List(a)
items = |tree|
	match tree {
		Leaf(item) => [item]
		Branch(fork) => items(fork.left).concat(items(fork.right))
	}

mirror : Tree(a) -> Tree(a)
mirror = |tree|
	match tree {
		Leaf(item) => Leaf(item)
		Branch(fork) => branch(mirror(fork.right), fork.label, mirror(fork.left))
	}

main! = |args| {
	long = "label stored on the heap".repeat(args.len())
	tree = branch(branch(leaf("first ${long}"), "<${long}>", leaf("second")), "root", leaf("third ${long}"))
	echo!("${labels(tree)} ")
	echo!("${Str.inspect(items(tree))} ")
	mirrored = mirror(tree)
	echo!("${labels(mirrored)} ")
	echo!("${Str.inspect(items(mirrored))} ")
	echo!(Str.inspect(items(mirror(branch(leaf(1.U64), "n", leaf(2))))))
	Ok({})
}
