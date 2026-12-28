## A plain BLAKE3 (default unkeyed hash, 32-byte output) over a byte list,
## written from the specification: the seven-round compression function,
## 1024-byte chunks of 64-byte blocks, and a binary tree of parent nodes
## merged with a chaining-value stack. It shares no code with the builtin.
Blake3Ref :: {}.{
	iv : List(U32)
	iv = [0x6A09E667, 0xBB67AE85, 0x3C6EF372, 0xA54FF53A, 0x510E527F, 0x9B05688C, 0x1F83D9AB, 0x5BE0CD19]

	permutation : List(U64)
	permutation = [2, 6, 3, 10, 7, 0, 4, 13, 1, 11, 12, 5, 9, 14, 15, 8]

	chunk_start : U32
	chunk_start = 1

	chunk_end : U32
	chunk_end = 2

	parent : U32
	parent = 4

	root : U32
	root = 8

	at : List(a), U64 -> a
	at = |list, i| list.get(i) ?? crash "Blake3Ref index"

	rotr : U32, U8 -> U32
	rotr = |x, n| x.shr_zf_wrap(n).bitwise_or(x.shl_wrap(32 - n))

	put : List(U32), U64, U32 -> List(U32)
	put = |s, i, v| s.set(i, v) ?? crash "Blake3Ref state index"

	g : List(U32), U64, U64, U64, U64, U32, U32 -> List(U32)
	g = |s0, a, b, c, d, x, y| {
		s1 = put(s0, a, at(s0, a).plus_wrap(at(s0, b)).plus_wrap(x))
		s2 = put(s1, d, rotr(at(s1, d).bitwise_xor(at(s1, a)), 16))
		s3 = put(s2, c, at(s2, c).plus_wrap(at(s2, d)))
		s4 = put(s3, b, rotr(at(s3, b).bitwise_xor(at(s3, c)), 12))
		s5 = put(s4, a, at(s4, a).plus_wrap(at(s4, b)).plus_wrap(y))
		s6 = put(s5, d, rotr(at(s5, d).bitwise_xor(at(s5, a)), 8))
		s7 = put(s6, c, at(s6, c).plus_wrap(at(s6, d)))
		put(s7, b, rotr(at(s7, b).bitwise_xor(at(s7, c)), 7))
	}

	round : List(U32), List(U32) -> List(U32)
	round = |s, m| {
		m_at = |i| at(m, i)
		s1 = g(s, 0, 4, 8, 12, m_at(0), m_at(1))
		s2 = g(s1, 1, 5, 9, 13, m_at(2), m_at(3))
		s3 = g(s2, 2, 6, 10, 14, m_at(4), m_at(5))
		s4 = g(s3, 3, 7, 11, 15, m_at(6), m_at(7))
		s5 = g(s4, 0, 5, 10, 15, m_at(8), m_at(9))
		s6 = g(s5, 1, 6, 11, 12, m_at(10), m_at(11))
		s7 = g(s6, 2, 7, 8, 13, m_at(12), m_at(13))
		g(s7, 3, 4, 9, 14, m_at(14), m_at(15))
	}

	## The full 16-word output of one compression.
	compress : List(U32), List(U32), U64, U32, U32 -> List(U32)
	compress = |cv, block, counter, block_len, flags| {
		var $s = cv.concat(iv.take_first(4)).concat([counter.to_u32_wrap(), counter.shr_zf_wrap(32).to_u32_wrap(), block_len, flags])
		var $m = block
		for r in (0.U64).until(7) {
			$s = round($s, $m)
			if r < 6 {
				m = $m
				$m = permutation.map(|p| at(m, p))
			}
		}
		s = $s
		low = (0.U64).until(8).fold([], |acc, i| acc.append(at(s, i).bitwise_xor(at(s, i + 8))))
		high = (0.U64).until(8).fold([], |acc, i| acc.append(at(s, i + 8).bitwise_xor(at(cv, i))))
		low.concat(high)
	}

	## Sixteen little-endian words of a block, zero-padded to 64 bytes.
	words : List(U8), U64, U64 -> List(U32)
	words = |bytes, start, len| {
		byte = |i| if (i < len) at(bytes, start + i).to_u32() else 0
		(0.U64).until(16).fold(
			[],
			|acc, w| acc.append(byte(4 * w).bitwise_or(byte(4 * w + 1).shl_wrap(8)).bitwise_or(byte(4 * w + 2).shl_wrap(16)).bitwise_or(byte(4 * w + 3).shl_wrap(24))),
		)
	}

	Output : { cv : List(U32), block : List(U32), counter : U64, len : U32, flags : U32 }

	chaining : Output -> List(U32)
	chaining = |o| compress(o.cv, o.block, o.counter, o.len, o.flags).take_first(8)

	root_bytes : Output -> List(U8)
	root_bytes = |o| {
		out = compress(o.cv, o.block, 0, o.len, o.flags.bitwise_or(root)).take_first(8)
		out.fold([], |acc, v| acc.append(v.to_u8_wrap()).append(v.shr_zf_wrap(8).to_u8_wrap()).append(v.shr_zf_wrap(16).to_u8_wrap()).append(v.shr_zf_wrap(24).to_u8_wrap()))
	}

	## The output of one chunk of at most 1024 bytes starting at `start`.
	chunk_output : List(U8), U64, U64, U64 -> Output
	chunk_output = |bytes, start, len, counter| {
		blocks = if (len == 0) 1 else (len + 63) // 64
		var $cv = iv
		var $b = 0
		while $b + 1 < blocks {
			flags = if ($b == 0) chunk_start else 0
			$cv = compress($cv, words(bytes, start + 64 * $b, 64), counter, 64, flags).take_first(8)
			$b = $b + 1
		}
		last_len = len - 64 * $b
		first = if ($b == 0) chunk_start else 0
		{ cv: $cv, block: words(bytes, start + 64 * $b, last_len), counter, len: last_len.to_u32_wrap(), flags: first.bitwise_or(chunk_end) }
	}

	parent_output : List(U32), List(U32) -> Output
	parent_output = |left, right| { cv: iv, block: left.concat(right), counter: 0, len: 64, flags: parent }

	digest : List(U8) -> List(U8)
	digest = |bytes| {
		n = bytes.len()
		chunks = if (n == 0) 1 else (n + 1023) // 1024
		var $stack = []
		var $c = 0
		while $c + 1 < chunks {
			var $cv = chaining(chunk_output(bytes, 1024 * $c, 1024, $c))
			var $total = $c + 1
			while $total % 2 == 0 {
				top = $stack.last() ?? crash "Blake3Ref stack"
				$stack = $stack.drop_last(1)
				$cv = chaining(parent_output(top, $cv))
				$total = $total // 2
			}
			$stack = $stack.append($cv)
			$c = $c + 1
		}
		var $out = chunk_output(bytes, 1024 * $c, n - 1024 * $c, $c)
		while !$stack.is_empty() {
			top = $stack.last() ?? crash "Blake3Ref stack"
			$stack = $stack.drop_last(1)
			$out = parent_output(top, chaining($out))
		}
		root_bytes($out)
	}
}
