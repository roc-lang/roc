# One arm of `read` takes a field out of the matched payload, another passes the
# whole payload to a function that calls `read` again, and the last keeps the
# value. Reading the same tree twice must give the same answer each time.

Node := [Element({ name : Str, children : List(Node) }), Text(Str)]

Item := [Run(List(Str)), Group(List(Item)), Kept(Node)]

text_of : Node -> Str
text_of = |node|
	match node {
		Element(element) => Str.join_with(element.children.map(text_of), "+")
		Text(text) => text
	}

group : { name : Str, children : List(Node) } -> Item
group = |element| Group(read_all(element.children))

read_all : List(Node) -> List(Item)
read_all = |nodes| {
	var $out = []
	for node in nodes {
		$out = $out.append(read(node))
	}
	$out
}

run : List(Node) -> List(Str)
run = |children| {
	var $out = []
	for child in children {
		$out = $out.append(text_of(child))
	}
	$out
}

read : Node -> Item
read = |node|
	match node {
		Element(element) if element.name == "run" => Run(run(element.children))
		Element(element) if element.name == "group" => group(element)
		_ => Kept(node)
	}

show : Item -> Str
show = |item|
	match item {
		Run(texts) => "run(${Str.join_with(texts, ", ")})"
		Group(items) => "group(${Str.join_with(items.map(show), ", ")})"
		Kept(_) => "kept"
	}

run_of : Str, Str -> Node
run_of = |text, n| Element({ name: "run", children: [Text("a string long enough for the heap ${text} ${n}")] })

tree : Str -> List(Node)
tree = |n| [run_of("one", n), run_of("two", n), Element({ name: "group", children: [run_of("three", n)] }), Text(n)]

twice : Str -> Str
twice = |n| {
	nodes = tree(n)
	first = Str.join_with(read_all(nodes).map(show), "; ")
	second = Str.join_with(read_all(nodes).map(show), "; ")
	if (first == second) second else "different: ${first} / ${second}"
}

constant : Str
constant = twice("constant")

main! = |args| {
	echo!(constant)
	echo!(twice(args.len().to_str()))
	Ok({})
}

expect constant == "run(a string long enough for the heap one constant); run(a string long enough for the heap two constant); group(run(a string long enough for the heap three constant)); kept"
