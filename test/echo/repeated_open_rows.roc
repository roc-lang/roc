# Two records or tag unions of one signature can have the same fields and the
# same row variable. A use gives each a whole type of its own: a nominal type
# with its own field order and `to_inspect`, or a plain record.
Pad := { x : U8, _ : U8, w : U16 }.{
	to_inspect : Pad -> Str
	to_inspect = |s| "<pad ${s.w.to_str()}>"
}

show : { w : U16, ..r }, { w : U16, ..r } -> Str
show = |a, b| "${a.w.to_str()}${Str.inspect(a)} ${b.w.to_str()}${Str.inspect(b)}"

# The nodes of a forwarded signature are the caller's own.
outer = |a, b| show(a, b)

in_list : List({ w : U16, ..r }), { w : U16, ..r } -> Str
in_list = |a, b| "${Str.inspect(a)} ${Str.inspect(b)}"

in_tag : [Wrap({ w : U16, ..r }), None], [Wrap({ w : U16, ..r }), None] -> Str
in_tag = |a, b| "${Str.inspect(a)} ${Str.inspect(b)}"

# The body makes these one type, so they are one row node.
pick : { w : U16, ..r }, { w : U16, ..r } -> { w : U16, ..r }
pick = |a, b| if (a.w == 2) b else a

captured : { w : U16, ..r }, { w : U16, ..r } -> ({} -> Str)
captured = |a, b| |{}| "${Str.inspect(a)}${Str.inspect(b)}"

main! = |args| {
	pad : Pad
	pad = { x: 1, w: if (args.len() == 0) 2 else 3 }
	plain = { x: 1.U8, w: 5.U16 }

	local : { w : U16, ..r }, { w : U16, ..r } -> Str
	local = |a, b| "${b.w.to_str()}${Str.inspect(a)} ${Str.inspect(b)}"

	echo!("${show(pad, plain)} | ${show(plain, pad)}\n")
	echo!("${outer(pad, plain)} | ${outer(plain, pad)}\n")
	echo!("${in_list([pad], plain)} | ${in_list([plain], pad)}\n")
	echo!("${in_tag(Wrap(pad), Wrap(plain))} | ${in_tag(Wrap(plain), Wrap(pad))}\n")
	echo!("${captured(pad, plain)({})} | ${captured(plain, pad)({})}\n")
	echo!("${local(pad, plain)} | ${local(plain, pad)}\n")
	echo!("${Str.inspect(pick(pad, pad))} ${Str.inspect(pick(plain, plain))}\n")
	Ok({})
}
