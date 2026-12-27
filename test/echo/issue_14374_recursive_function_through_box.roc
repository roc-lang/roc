# Top-level recursive functions whose definition puts a function in a Box: taken
# out of the Box by the definition, or left in it in a record field.
Pred : U64 -> Bool

hold = |fn| Box.unbox(Box.box(fn))

top : Pred
top = hold(|x| if x == 0 { True } else { top(x - 1) })

held : { run : Box(Pred) }
held = { run: Box.box(|x| if x == 0 { True } else { Box.unbox(held.run)(x - 1) }) }

main! = |_args| {
	echo!("${Str.inspect(top(4))}\n${Str.inspect(Box.unbox(held.run)(3))}\n")
	Ok({})
}
