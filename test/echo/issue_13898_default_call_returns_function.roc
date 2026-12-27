# Repro for https://github.com/roc-lang/roc/issues/13898
# A record field whose `??` default is a call returning a function, left out,
# runs that function and prints `yes` under every specialization strategy.
const : Str -> (ctx -> Str)
const = |v| |_| v

Props(ctx) := {
	label : (ctx -> Str) ?? const("yes"),
}

describe : Props({}) -> Str
describe = |props| (props.label)({})

main! = |_args| {
	echo!(describe({}))
	Ok({})
}
