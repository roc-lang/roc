# repro for https://github.com/roc-lang/roc/issues/14420
# Echoes 1000 strings of 100000 bytes, each allocated on its own. `echo!`
# releases each string, so the program never holds more than a few of them.
main! = |args| {
	digits = "0123456789"
	var $count = 1000.U64
	while $count > 0 {
		echo!(digits.repeat(10000 + args.len()))
		$count = $count - 1
	}
	Ok({})
}
