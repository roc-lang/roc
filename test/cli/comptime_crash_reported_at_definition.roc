# repro for https://github.com/roc-lang/roc/issues/13915
# `maybe_crash` only crashes when called with `True`, so the compile-time crash
# must be reported at `crashed`, the definition whose evaluation crashed (line
# 10), not at the `crash` expression inside the shared function body.
maybe_crash = |bool| {
	if (bool) crash "Crashed!"
	else "Success!"
}

crashed = maybe_crash(True)

succeeded = maybe_crash(False)

main! = |_| {
	Ok({})
}
