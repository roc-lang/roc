# A top-level destructuring of a constant whose value holds a tag binds both
# names, each read back as the constant it stores.
v : (I64, [B])
v = (1, B)

(x, y) = v

show : [B] -> Str
show = |t|
	match t {
		B => "B"
	}

main! = |_args| {
	echo!("${Str.inspect(x)} ${show(y)}\n")
	Ok({})
}
