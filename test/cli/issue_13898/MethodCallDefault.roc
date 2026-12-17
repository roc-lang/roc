# Repro for https://github.com/roc-lang/roc/issues/13898
# A `??` default whose method call returns a function over the nominal's
# parameter.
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
