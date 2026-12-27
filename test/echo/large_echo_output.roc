# repro for https://github.com/roc-lang/roc/issues/14450
# Writes enough to stdout to overwrite any file that has taken its descriptor.
main! = |args| {
	var $count = 100000.U64 + args.len()
	while $count > 0 {
		echo!("short line\n")
		$count = $count - 1
	}
	Ok({})
}
