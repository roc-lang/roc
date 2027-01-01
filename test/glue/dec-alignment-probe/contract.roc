app [
	main!,
	provide_spill_dec,
] { pf: platform "./main.roc" }

import pf.Probe

# An optimized build leaves out inline `expect`s, so a failed check crashes.
require! : Bool, Str => {}
require! = |ok, message| if (ok) {} else {
	crash message
}

main! = || {
	wide_dec : Dec
	wide_dec = 123456789012345.125
	spilled_dec = Probe.spill_dec!(1, 2, 3, 4, 5, wide_dec)
	require!(spilled_dec == wide_dec, "hosted spilled dec mismatch")

	{}
}

provide_spill_dec = |_, _, _, _, _, value| value
