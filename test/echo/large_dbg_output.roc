# repro for https://github.com/roc-lang/roc/issues/14450
# Writes enough to stderr to overwrite any file that has taken its descriptor.
main! = |args| {
	var $count = 20000.U64 + args.len()
	while $count > 0 {
		dbg $count
		$count = $count - 1
	}
	echo!("done\n")
	Ok({})
}
