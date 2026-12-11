# Shifts of 128-bit integers by every U8 amount, which shifts modulo 128,
# folded into checksums. Every backend gives the same checksums.
main! = |args| {
	hidden = I128.from_str(args.get(0) ?? "0") ?? 0
	values = [0x0123456789abcdeffedcba9876543210.I128 + hidden, -0x0123456789abcdeffedcba9876543211.I128 + hidden, 1.I128 + hidden, -1.I128 + hidden]
	var $shl = 0.I128
	var $shr = 0.I128
	var $shr_zf = 0.I128
	var $u_shl = 0.U128
	var $u_shr = 0.U128
	for v in values {
		u = v.to_u128_wrap()
		for a in (0.U64).until(256) {
			n = a.to_u8_wrap()
			$shl = $shl.times_wrap(31).plus_wrap(v.shl_wrap(n))
			$shr = $shr.times_wrap(31).plus_wrap(v.shr_wrap(n))
			$shr_zf = $shr_zf.times_wrap(31).plus_wrap(v.shr_zf_wrap(n))
			$u_shl = $u_shl.times_wrap(31).plus_wrap(u.shl_wrap(n))
			$u_shr = $u_shr.times_wrap(31).plus_wrap(u.shr_wrap(n))
		}
	}
	echo!("i128 shl ${$shl.to_str()}\n")
	echo!("i128 shr ${$shr.to_str()}\n")
	echo!("i128 shr_zf ${$shr_zf.to_str()}\n")
	echo!("u128 shl ${$u_shl.to_str()}\n")
	echo!("u128 shr ${$u_shr.to_str()}\n")
	Ok({})
}
