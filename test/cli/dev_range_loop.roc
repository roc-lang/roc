# Sum a run of numbers whose length the second argument gives: every byte of
# it stands for 1,000 iterations, so the count is only known at run time. The
# first argument picks the loop: "for" is a `for` loop over a range, "chain" a
# `for` loop over a range under `map`, `keep_if` and `with_index`, "list" a
# `for` loop over a list, and anything else a counting `while` loop.
# `ci/check_dev_range_loop_cost.sh` counts the instructions each loop executes
# per iteration.
main! = |args| {
	n = args.get(1).ok_or("").count_utf8_bytes() * 1000
	var $sum = 0.U64
	match args.get(0) {
		Ok("for") => {
			for i in 0..<n {
				$sum = $sum + i
			}
		}
		Ok("chain") => {
			for (index, x) in (0..<n).iter().map(|i| i * 3).keep_if(|x| x % 2 == 0).with_index() {
				$sum = $sum + x + index
			}
		}
		Ok("list") => {
			for x in List.repeat(2.U64, n) {
				$sum = $sum + x
			}
		}
		_ => {
			var $i = 0.U64
			while $i < n {
				$sum = $sum + $i
				$i = $i + 1
			}
		}
	}
	echo!($sum.to_str())
	Ok({})
}
