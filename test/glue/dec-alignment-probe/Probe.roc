Probe := [].{
	# Five integers leave the 16-byte-aligned Dec at an odd integer register,
	# so AArch64 targets other than Apple round it up to the next even pair.
	spill_dec! : I64, I64, I64, I64, I64, Dec => Dec
}
