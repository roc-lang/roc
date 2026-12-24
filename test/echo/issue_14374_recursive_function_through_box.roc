# Recursive functions whose definition puts a function in a Box: at the top
# level, in a record field, and as two locals that call each other, taken out of
# their boxes or left in them.
Pred : U64 -> Bool

hold = |fn| Box.unbox(Box.box(fn))

top : Pred
top = hold(|x| if x == 0 { True } else { top(x - 1) })

held : { run : Box(Pred) }
held = { run: Box.box(|x| if x == 0 { True } else { Box.unbox(held.run)(x - 1) }) }

main! = |args| {
	count = List.len(args) + 1

	(even, odd) = (
		Box.unbox(Box.box(|x| if x == 0.U64 { "even" } else { odd(x - 1) })),
		Box.unbox(Box.box(|x| if x == 0.U64 { "odd" } else { even(x - 1) })),
	)

	(base, step) = (
		Box.box(|x| if x == 0.U64 { "base ${count.to_str()}" } else { Box.unbox(step)(x - 1) }),
		Box.box(|x| if x == 0.U64 { "step ${count.to_str()}" } else { Box.unbox(base)(x - 1) }),
	)

	echo!("${Str.inspect(top(4))}\n${Str.inspect(Box.unbox(held.run)(3))}\n")
	echo!("${even(4)} ${even(3)}\n${Box.unbox(base)(4)} ${Box.unbox(base)(3)}\n")
	Ok({})
}
