# repro for https://github.com/roc-lang/roc/issues/13871
# `consume(make_chain(list, k))` (mode 1) compiles to the same per-item code as
# `while_chain` (mode 3).
# Run as `<app> <items> <passes> <mode> <seed>`.

parse_arg : List(Str), U64 -> U64
parse_arg = |args, i| match args.get(i) {
	Ok(text) => match U64.from_str(text) {
		Ok(v) => v
		Err(_) => crash "expected a U64"
	}
	Err(_) => crash "expected n reps mode seed"
}

make_input : U64, U64 -> List(U64)
make_input = |n, seed| {
	var $out = List.with_capacity(n)
	var $state = seed
	var $i = 0.U64
	while $i < n {
		$state = $state.times_wrap(6364136223846793005).plus_wrap(1442695040888963407)
		$out = $out.append($state.shr_zf_wrap(44))
		$i = $i + 1
	}
	$out
}

make_chain : List(U64), U64 -> Iter(U64)
make_chain = |list, k|
	if k.bitwise_and(1) == 0 {
		list.iter().map(|x| x.bitwise_xor(k))
	} else {
		list.iter().keep_if(|x| x.bitwise_and(k) != 0)
	}

consume : Iter(U64) -> U64
consume = |items| items.keep_if(|y| y.bitwise_and(3) != 0).fold(0, |acc, y| acc + y)

while_chain : List(U64), U64 -> U64
while_chain = |list, k| {
	var $acc = 0.U64
	var $i = 0.U64
	len = list.len()
	transform = k.bitwise_and(1) == 0
	while $i < len {
		x = list.get($i) ?? 0
		if transform {
			y = x.bitwise_xor(k)
			if y.bitwise_and(3) != 0 {
				$acc = $acc + y
			}
		} else if x.bitwise_and(k) != 0 and x.bitwise_and(3) != 0 {
			$acc = $acc + x
		}
		$i = $i + 1
	}
	$acc
}

kernel : U64, List(U64), U64 -> U64
kernel = |mode, list, k| match mode {
	1 => consume(make_chain(list, k))
	3 => while_chain(list, k)
	_ => crash "unknown mode"
}

main! = |args| {
	n = parse_arg(args, 0)
	reps = parse_arg(args, 1)
	mode = parse_arg(args, 2)
	seed = parse_arg(args, 3)
	list = make_input(n, seed)
	var $total = 0.U64
	var $r = 0.U64
	while $r < reps {
		k = seed.plus_wrap($r).bitwise_and(0xFFFFF)
		$total = $total.plus_wrap(kernel(mode, list, k))
		$r = $r + 1
	}
	echo!($total.to_str())
	Ok({})
}
