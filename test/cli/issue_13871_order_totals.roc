# repro for https://github.com/roc-lang/roc/issues/13871
# `chain_fold` (mode 1) compiles to the same per-item code as `while_loop`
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

Order : { price : U64, quantity : U64, category : U64 }

make_orders : U64, U64 -> List(Order)
make_orders = |n, seed| {
	var $out = List.with_capacity(n)
	var $state = seed
	var $i = 0.U64
	while $i < n {
		$state = $state.times_wrap(6364136223846793005).plus_wrap(1442695040888963407)
		bits = $state.shr_zf_wrap(32)
		$out = $out.append({ price: bits.bitwise_and(0xFFFF), quantity: bits.shr_zf_wrap(16).bitwise_and(0xFF), category: bits.shr_zf_wrap(24).bitwise_and(7) })
		$i = $i + 1
	}
	$out
}

chain_fold : List(Order), U64, U64 -> U64
chain_fold = |orders, category, minimum|
	orders.iter()
		.keep_if(|o| o.category == category)
		.keep_if(|o| o.quantity >= minimum)
		.map(|o| o.price * o.quantity)
		.fold(0, |acc, revenue| acc + revenue)

while_loop : List(Order), U64, U64 -> U64
while_loop = |orders, category, minimum| {
	var $acc = 0.U64
	var $i = 0.U64
	len = orders.len()
	while $i < len {
		o = orders.get($i) ?? { price: 0, quantity: 0, category: 0 }
		if o.category == category and o.quantity >= minimum {
			$acc = $acc + o.price * o.quantity
		}
		$i = $i + 1
	}
	$acc
}

kernel : U64, List(Order), U64 -> U64
kernel = |mode, orders, k| {
	category = k.bitwise_and(7)
	minimum = k.shr_zf_wrap(3).bitwise_and(0x7F)
	match mode {
		1 => chain_fold(orders, category, minimum)
		3 => while_loop(orders, category, minimum)
		_ => crash "unknown mode"
	}
}

main! = |args| {
	n = parse_arg(args, 0)
	reps = parse_arg(args, 1)
	mode = parse_arg(args, 2)
	seed = parse_arg(args, 3)
	list = make_orders(n, seed)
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
