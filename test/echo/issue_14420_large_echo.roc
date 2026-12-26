# repro for https://github.com/roc-lang/roc/issues/14420
# The first `echo!` writes more than a pipe holds, so with a slow reader the
# write has to wait for room. Every byte arrives, and a write that fails for
# good is reported and exits with code 1.
main! = |_args| {
	echo!("0123456789".repeat(20000))
	echo!("\nend\n")
	Ok({})
}
