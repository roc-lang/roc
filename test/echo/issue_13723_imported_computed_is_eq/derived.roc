# repro for https://github.com/roc-lang/roc/issues/13723
#
# Computed `is_eq` and `to_hash` methods in another module, called by derived
# equality and hashing of the records, tuples, tags and lists that hold them.
# `A` and `C` are equal under the computed methods.
import Key

main! = |args| {
	a = if args.len() == 0 Key.A else Key.B
	b = if args.len() == 0 Key.B else Key.A
	c = if args.len() == 0 Key.C else Key.B

	record = { x: a, y: b } == { x: c, y: b }
	tuple = (a, 1.U8) == (b, 1.U8)
	tag = Ok(a) == if args.len() == 0 Ok(c) else Err("none")
	list = [a, b] == [c, b]

	dict = Dict.empty().insert({ key: a, n: 1.U8 }, "a").insert({ key: b, n: 1.U8 }, "b").insert({ key: c, n: 1.U8 }, "c")

	echo!("${Str.inspect((record, tuple, tag, list))} ${dict.len().to_str()} ${Str.inspect(dict.get({ key: a, n: 1.U8 }))}")
	Ok({})
}
