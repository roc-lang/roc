# A list of empty records needs no memory, so doubling one by concatenation
# quickly reaches the most elements a list holds: the largest signed
# pointer-sized integer, since its capacity word keeps one bit for tagging.
# The doubling that would pass that limit crashes instead of producing a
# length the list cannot record.
main! = |_args| {
	var $list = [{}]
	var $doublings = 0
	while $doublings < 62 {
		$list = $list.concat($list)
		$doublings = $doublings + 1
	}
	echo!($list.len().to_str())
	$list = $list.concat($list)
	echo!($list.len().to_str())
	Ok({})
}
