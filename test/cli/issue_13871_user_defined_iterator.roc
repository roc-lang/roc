# repro for https://github.com/roc-lang/roc/issues/13871
# `adapter_fold` (mode 1) compiles to the same per-item code as `while_deltas`
# (mode 3).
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

Keyed := { items : List(U64), key : U64 }.{
	iter : Keyed -> Iter(U64)
	iter = |Keyed.{ items, key }|
		Iter.custom(
			0.U64,
			Ok(items.len()),
			|i| match items.get(i) {
				Ok(x) => Ok((x.bitwise_xor(key), i + 1))
				Err(_) => Err(NoMore)
			},
		)
}

deltas : Iter(U64) -> Iter(U64)
deltas = |items| Iter.custom((items, 0.U64), Err(Unknown), |(rest, previous)| delta_step(rest, previous))

delta_step : Iter(U64), U64 -> Try((U64, (Iter(U64), U64)), [NoMore])
delta_step = |items, previous| match Iter.next(items) {
	Done => Err(NoMore)
	Skip({ rest }) => delta_step(rest, previous)
	One({ item, rest }) => Ok((item.abs_diff(previous), (rest, item)))
}

adapter_fold : List(U64), U64 -> U64
adapter_fold = |list, k|
	deltas(Keyed.{ items: list, key: k }.iter())
		.keep_if(|d| d.bitwise_and(3) != 0)
		.fold(0, |acc, d| acc + d)

while_deltas : List(U64), U64 -> U64
while_deltas = |list, k| {
	var $acc = 0.U64
	var $previous = 0.U64
	var $i = 0.U64
	len = list.len()
	while $i < len {
		x = (list.get($i) ?? 0).bitwise_xor(k)
		d = x.abs_diff($previous)
		if d.bitwise_and(3) != 0 {
			$acc = $acc + d
		}
		$previous = x
		$i = $i + 1
	}
	$acc
}

kernel : U64, List(U64), U64 -> U64
kernel = |mode, list, k| match mode {
	1 => adapter_fold(list, k)
	3 => while_deltas(list, k)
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
