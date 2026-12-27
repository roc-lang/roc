# repro for https://github.com/roc-lang/roc/issues/13687
# A top-level constant whose root is a recursive tag union holding a function
# stores its function-free child `Text("x")` as an image of its own. Reading
# that child back gives `Text("x")`, whatever the tags sort as: with `Aaa`
# sorting first, and with the function tag `Show` sorting first.
View := [Text(Str), Show((Str -> Str), View), Aaa(Str, Str)]

view : View
view = View.Show(|_| "1", View.Text("x"))

show : View -> Str
show = |v|
	match v {
		Text(t) => "Text(${t})"
		Show(f, c) => "Show(${f("a")}, ${show(c)})"
		Aaa(a, b) => "Aaa(${a}, ${b})"
	}

Node := [Text(Str), Show((Str -> Str), Node), Sub(Str, Str)]

node : Node
node = Node.Show(|_| "1", Node.Text("x"))

show_node : Node -> Str
show_node = |v|
	match v {
		Text(t) => "Text(${t})"
		Show(f, c) => "Show(${f("a")}, ${show_node(c)})"
		Sub(a, b) => "Sub(${a}, ${b})"
	}

main! = |_args| {
	echo!("${show(view)}\n")
	echo!("${show_node(node)}\n")
	Ok({})
}
