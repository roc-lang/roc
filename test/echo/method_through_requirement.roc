# A method called through a function's requirement, where the method needs a
# literal conversion its own type does not mention

T := [T].{
	h = |_, y| f(y, 0)
}

run = |t, y| t.h(y)

run_twice = |t, y| run(t, y)

# The literal in `h` is at the type of `k`, which `h` neither takes nor returns
f = |x, k| if k == 0 {
	[x]
} else {
	run(T.T, x)
}

g = |x, k| {
	Local := [Local].{
		h = |_, y| g(y, 0)
	}
	if k == 0 {
		[x]
	} else {
		run_twice(Local.Local, x)
	}
}

main! = |_args| {
	echo!("${Str.inspect(f("a", 1.U8))} ${Str.inspect(f(2.U8, 2.U64))} ${Str.inspect(f(3.5.Dec, 0.I8))}\n")
	echo!("${Str.inspect(g("a", 1.U8))} ${Str.inspect(g(2.U8, 2.U64))} ${Str.inspect(g(3.5.Dec, 0.I8))}\n")
	Ok({})
}
