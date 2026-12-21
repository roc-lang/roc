# Sum the numbers below a count, with a `for` loop over a range when the first
# argument is "for" and with a counting `while` loop otherwise. Every byte of
# the second argument stands for 1,000 iterations, so the count is only known
# at run time. `ci/check_dev_range_loop_cost.sh` counts the instructions each
# loop executes per iteration.
main! = |args| {
	n = args.get(1).ok_or("").count_utf8_bytes() * 1000
	var $sum = 0.U64
	if args.get(0) == Ok("for") {
		for i in 0..<n {
			$sum = $sum + i
		}
	} else {
		var $i = 0.U64
		while $i < n {
			$sum = $sum + $i
			$i = $i + 1
		}
	}
	echo!($sum.to_str())
	Ok({})
}
