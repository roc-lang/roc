# repro for https://github.com/roc-lang/roc/issues/13871
# `range_fold` (mode 1) compiles to the same per-item code as `while_loop`
# (mode 3), with no countdown of the range's length.
# Run as `<app> <items> <passes> <mode> <seed>`.

parse_arg : List(Str), U64 -> U64
parse_arg = |args, i| match args.get(i) {
	Ok(text) => match U64.from_str(text) {
		Ok(v) => v
		Err(_) => crash "expected a U64"
	}
	Err(_) => crash "expected n reps mode seed"
}

range_fold : I64, I64 -> I64
range_fold = |end, k|
	(0.I64..=end)
		.iter()
		.map(|i| i * 12 + k)
		.keep_if(|x| x % 5 != 0)
		.fold(0, |acc, x| acc + x)

while_loop : I64, I64 -> I64
while_loop = |end, k| {
	var $acc = 0.I64
	var $i = 0.I64
	while $i <= end {
		x = $i * 12 + k
		if x % 5 != 0 {
			$acc = $acc + x
		}
		$i = $i + 1
	}
	$acc
}

main! = |args| {
	end = parse_arg(args, 0).to_i64_wrap() - 1
	reps = parse_arg(args, 1)
	mode = parse_arg(args, 2)
	seed = parse_arg(args, 3)
	var $total = 0.I64
	var $r = 0.U64
	while $r < reps {
		k = seed.plus_wrap($r).bitwise_and(0xFFFFF).to_i64_wrap()
		$total = $total + (
			match mode {
				1 => range_fold(end, k)
				3 => while_loop(end, k)
				_ => crash "unknown mode"
			}
		)
		$r = $r + 1
	}
	echo!($total.to_str())
	Ok({})
}
