# Repro for https://github.com/roc-lang/roc/issues/13898
# `??` defaults that are functions over the nominal's parameter: one a method
# call returns, and one a lambda that calls a method on its argument.
MethodCallDefault :: [].{}

Fns := [].{
	const : Str -> (ctx -> Str)
	const = |v| |_| v
}

Props(ctx) := {
	label : (ctx -> Str) ?? Fns.const("yes"),
}

expect {
	props : Props(Str)
	props = {}
	(props.label)("x") == "yes"
}

Tally(item) := {
	total : (List(item) -> U64) ?? |items| items.len(),
}

expect {
	words : Tally(Str)
	words = {}
	(words.total)(["a", "b"]) == 2
}

expect {
	numbers : Tally(U8)
	numbers = {}
	(numbers.total)([1, 2, 3]) == 3
}
