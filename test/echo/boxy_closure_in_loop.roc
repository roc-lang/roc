# A closure over values of a type variable's type, called in a loop: the capture
# record's descriptor is read again after the call that uses the closure.

count : List(a), a, a -> U64 where [a.is_eq : a, a -> Bool]
count = |list, x, y| list.fold(0, |n, item| if item == x or item == y n + 1 else n)

main! = |_args| {
	var $i = 0.U64
	var $sum = 0
	while $i < 4 {
		$sum = $sum + count(List.repeat(3.U64, 4), $i, 3)
		$i = $i + 1
	}
	echo!($sum.to_str())
	Ok({})
}
