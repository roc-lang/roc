import "missing.bin" as bytes : List(U8)

tag = A

entry = (tag, bytes)

main! = |_args| {
	echo!("hi")
	Ok({})
}
