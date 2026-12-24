# repro for https://github.com/roc-lang/roc/issues/14319
# Growing a list or a string past a few megabytes moves its allocation with a
# copy of more bytes than fit one register-sized step.

grow : U64 -> List(U8)
grow = |n| {
	var $list = []
	var $i = 0
	while $i < n {
		$list = $list.append($i.to_u8_wrap())
		$i = $i + 1
	}
	$list
}

main! = |args| {
	n = U64.from_str(args.first() ?? "0") ?? 0
	list = grow(n)
	sum = list.fold(0.U64, |acc, byte| acc + byte.to_u64())
	str = Str.repeat("0123456789", n // 10)
	twice = "${str}${str}"
	echo!("${list.len().to_str()} ${sum.to_str()} ${twice.count_utf8_bytes().to_str()}\n")
	Ok({})
}
