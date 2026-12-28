## A plain SHA-256 (FIPS 180-4) over a byte list. It shares no code with the
## builtin: padding, the message schedule and the compression rounds are
## written out here from the standard.
Sha256Ref :: {}.{
	k : List(U32)
	k = [
		0x428a2f98,
		0x71374491,
		0xb5c0fbcf,
		0xe9b5dba5,
		0x3956c25b,
		0x59f111f1,
		0x923f82a4,
		0xab1c5ed5,
		0xd807aa98,
		0x12835b01,
		0x243185be,
		0x550c7dc3,
		0x72be5d74,
		0x80deb1fe,
		0x9bdc06a7,
		0xc19bf174,
		0xe49b69c1,
		0xefbe4786,
		0x0fc19dc6,
		0x240ca1cc,
		0x2de92c6f,
		0x4a7484aa,
		0x5cb0a9dc,
		0x76f988da,
		0x983e5152,
		0xa831c66d,
		0xb00327c8,
		0xbf597fc7,
		0xc6e00bf3,
		0xd5a79147,
		0x06ca6351,
		0x14292967,
		0x27b70a85,
		0x2e1b2138,
		0x4d2c6dfc,
		0x53380d13,
		0x650a7354,
		0x766a0abb,
		0x81c2c92e,
		0x92722c85,
		0xa2bfe8a1,
		0xa81a664b,
		0xc24b8b70,
		0xc76c51a3,
		0xd192e819,
		0xd6990624,
		0xf40e3585,
		0x106aa070,
		0x19a4c116,
		0x1e376c08,
		0x2748774c,
		0x34b0bcb5,
		0x391c0cb3,
		0x4ed8aa4a,
		0x5b9cca4f,
		0x682e6ff3,
		0x748f82ee,
		0x78a5636f,
		0x84c87814,
		0x8cc70208,
		0x90befffa,
		0xa4506ceb,
		0xbef9a3f7,
		0xc67178f2,
	]

	initial : List(U32)
	initial = [0x6a09e667, 0xbb67ae85, 0x3c6ef372, 0xa54ff53a, 0x510e527f, 0x9b05688c, 0x1f83d9ab, 0x5be0cd19]

	at : List(a), U64 -> a
	at = |list, i| list.get(i) ?? crash "Sha256Ref index"

	rotr : U32, U8 -> U32
	rotr = |x, n| x.shr_zf_wrap(n).bitwise_or(x.shl_wrap(32 - n))

	word : List(U8), U64 -> U32
	word = |bytes, i| {
		b = |j| at(bytes, i + j).to_u32()
		b(0).shl_wrap(24).bitwise_or(b(1).shl_wrap(16)).bitwise_or(b(2).shl_wrap(8)).bitwise_or(b(3))
	}

	## The message followed by 0x80, zeros up to 56 mod 64, and the bit
	## length as a big-endian U64.
	pad : List(U8) -> List(U8)
	pad = |message| {
		n = message.len()
		zeros = (119 - (n % 64)) % 64
		bits = n * 8
		var $out = List.with_capacity(n + zeros + 9).concat(message).append(0x80).concat(List.repeat(0, zeros))
		for i in (0.U64).until(8) {
			$out = $out.append(bits.shr_zf_wrap((56 - 8 * i).to_u8_wrap()).to_u8_wrap())
		}
		$out
	}

	compress : List(U32), List(U8), U64 -> List(U32)
	compress = |state, bytes, offset| {
		var $w = List.with_capacity(64)
		for t in (0.U64).until(16) {
			$w = $w.append(word(bytes, offset + 4 * t))
		}
		for t in (16.U64).until(64) {
			w15 = at($w, t - 15)
			w2 = at($w, t - 2)
			s0 = rotr(w15, 7).bitwise_xor(rotr(w15, 18)).bitwise_xor(w15.shr_zf_wrap(3))
			s1 = rotr(w2, 17).bitwise_xor(rotr(w2, 19)).bitwise_xor(w2.shr_zf_wrap(10))
			$w = $w.append(at($w, t - 16).plus_wrap(s0).plus_wrap(at($w, t - 7)).plus_wrap(s1))
		}
		var $a = at(state, 0)
		var $b = at(state, 1)
		var $c = at(state, 2)
		var $d = at(state, 3)
		var $e = at(state, 4)
		var $f = at(state, 5)
		var $g = at(state, 6)
		var $h = at(state, 7)
		for t in (0.U64).until(64) {
			big_s1 = rotr($e, 6).bitwise_xor(rotr($e, 11)).bitwise_xor(rotr($e, 25))
			choose = $e.bitwise_and($f).bitwise_xor($e.bitwise_not().bitwise_and($g))
			t1 = $h.plus_wrap(big_s1).plus_wrap(choose).plus_wrap(at(k, t)).plus_wrap(at($w, t))
			big_s0 = rotr($a, 2).bitwise_xor(rotr($a, 13)).bitwise_xor(rotr($a, 22))
			majority = $a.bitwise_and($b).bitwise_xor($a.bitwise_and($c)).bitwise_xor($b.bitwise_and($c))
			t2 = big_s0.plus_wrap(majority)
			$h = $g
			$g = $f
			$f = $e
			$e = $d.plus_wrap(t1)
			$d = $c
			$c = $b
			$b = $a
			$a = t1.plus_wrap(t2)
		}
		[$a, $b, $c, $d, $e, $f, $g, $h].map_with_index(|v, i| v.plus_wrap(at(state, i)))
	}

	digest : List(U8) -> List(U8)
	digest = |message| {
		padded = pad(message)
		var $state = initial
		var $offset = 0
		while $offset < padded.len() {
			$state = compress($state, padded, $offset)
			$offset = $offset + 64
		}
		var $out = List.with_capacity(32)
		for v in $state {
			for shift in [24.U8, 16, 8, 0] {
				$out = $out.append(v.shr_zf_wrap(shift).to_u8_wrap())
			}
		}
		$out
	}
}
