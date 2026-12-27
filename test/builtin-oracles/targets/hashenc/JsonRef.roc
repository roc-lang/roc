## An independent JSON model: a value type, a strict RFC 8259 parser over
## bytes (optionally accepting one trailing comma before `]` or `}`), and a
## printer that writes compact JSON with configurable whitespace, string
## escapes and trailing commas. It shares no code with the builtin codec.
JsonRef :: {}.{
	Value := [JNull, JBool(Bool), JNum(Str), JStr(Str), JArr(List(JsonRef.Value)), JObj(List((Str, JsonRef.Value)))].{
		is_eq : JsonRef.Value, JsonRef.Value -> Bool
		is_eq = |a, b| match (a, b) {
			(JNull, JNull) => True
			(JBool(x), JBool(y)) => x == y
			(JNum(x), JNum(y)) => x == y
			(JStr(x), JStr(y)) => x == y
			(JArr(xs), JArr(ys)) => xs.len() == ys.len() and xs.map2(ys, |x, y| JsonRef.Value.is_eq(x, y)).all(|t| t)
			(JObj(xs), JObj(ys)) => xs.len() == ys.len() and xs.map2(ys, |(k, x), (l, y)| k == l and JsonRef.Value.is_eq(x, y)).all(|t| t)
			_ => False
		}
	}

	Cursor : { bytes : List(U8), at : U64, trailing : Bool }

	byte : Cursor -> Try(U8, [End])
	byte = |c| c.bytes.get(c.at) |> Try.map_err(|_| End)

	is_ws : U8 -> Bool
	is_ws = |b| b == ' ' or b == '\t' or b == '\n' or b == '\r'

	skip_ws : Cursor -> Cursor
	skip_ws = |c| {
		var $at = c.at
		while (c.bytes.get($at) ?? 'x') |> is_ws {
			$at = $at + 1
		}
		{ ..c, at: $at }
	}

	## Parse one complete document: a value surrounded only by JSON whitespace.
	parse : List(U8), Bool -> Try(Value, [Syntax])
	parse = |bytes, trailing| {
		{ value, rest } = parse_value(skip_ws({ bytes, at: 0, trailing }))?
		end = skip_ws(rest)
		if (end.at == bytes.len()) Ok(value) else Err(Syntax)
	}

	Step : { value : Value, rest : Cursor }

	parse_value : Cursor -> Try(Step, [Syntax])
	parse_value = |c| match byte(c) {
		Ok('{') => parse_object(skip_ws({ ..c, at: c.at + 1 }), [], True)
		Ok('[') => parse_array(skip_ws({ ..c, at: c.at + 1 }), [], True)
		Ok('"') => {
			{ text, rest } = parse_string({ ..c, at: c.at + 1 })?
			Ok({ value: JStr(text), rest })
		}
		Ok('t') => literal(c, "true", JBool(True))
		Ok('f') => literal(c, "false", JBool(False))
		Ok('n') => literal(c, "null", JNull)
		Ok(_) => parse_number(c)
		Err(End) => Err(Syntax)
	}

	literal : Cursor, Str, Value -> Try(Step, [Syntax])
	literal = |c, word, value| {
		w = word.to_utf8()
		if c.bytes.sublist({ start: c.at, len: w.len() }) == w {
			Ok({ value, rest: { ..c, at: c.at + w.len() } })
		} else {
			Err(Syntax)
		}
	}

	is_digit : U8 -> Bool
	is_digit = |b| b >= '0' and b <= '9'

	digits : Cursor -> Cursor
	digits = |c| {
		var $at = c.at
		while (c.bytes.get($at) ?? 'x') |> is_digit {
			$at = $at + 1
		}
		{ ..c, at: $at }
	}

	## `-? (0 | [1-9][0-9]*) (. [0-9]+)? ([eE] [+-]? [0-9]+)?`
	parse_number : Cursor -> Try(Step, [Syntax])
	parse_number = |start| {
		signed = if (byte(start) == Ok('-')) { ..start, at: start.at + 1 } else start
		int_end = match byte(signed) {
			Ok('0') => { ..signed, at: signed.at + 1 }
			Ok(d) if d >= '1' and d <= '9' => digits({ ..signed, at: signed.at + 1 })
			_ => return Err(Syntax)
		}
		frac_end = if byte(int_end) == Ok('.') {
			after = digits({ ..int_end, at: int_end.at + 1 })
			if (after.at == int_end.at + 1) return Err(Syntax)
			after
		} else {
			int_end
		}
		exp_end = if byte(frac_end) == Ok('e') or byte(frac_end) == Ok('E') {
			sign_at = frac_end.at + 1
			first = if (frac_end.bytes.get(sign_at) == Ok('+') or frac_end.bytes.get(sign_at) == Ok('-')) sign_at + 1 else sign_at
			after = digits({ ..frac_end, at: first })
			if (after.at == first) return Err(Syntax)
			after
		} else {
			frac_end
		}
		text = Str.from_utf8_lossy(start.bytes.sublist({ start: start.at, len: exp_end.at - start.at }))
		Ok({ value: JNum(text), rest: exp_end })
	}

	hex_value : U8 -> Try(U32, [Syntax])
	hex_value = |b|
		if b >= '0' and b <= '9' {
			Ok((b - '0').to_u32())
		} else if b >= 'a' and b <= 'f' {
			Ok((b - 'a' + 10).to_u32())
		} else if b >= 'A' and b <= 'F' {
			Ok((b - 'A' + 10).to_u32())
		} else {
			Err(Syntax)
		}

	## Four hex digits after `\u` at `at`.
	unit : List(U8), U64 -> Try(U32, [Syntax])
	unit = |bytes, at| {
		var $v = 0
		for i in (0.U64).until(4) {
			$v = $v * 16 + hex_value(bytes.get(at + i) ?? 'x')?
		}
		Ok($v)
	}

	utf8 : U32 -> List(U8)
	utf8 = |cp|
		if cp < 0x80 {
			[cp.to_u8_wrap()]
		} else if cp < 0x800 {
			[(0xC0 + cp // 64).to_u8_wrap(), (0x80 + cp % 64).to_u8_wrap()]
		} else if cp < 0x10000 {
			[(0xE0 + cp // 4096).to_u8_wrap(), (0x80 + (cp // 64) % 64).to_u8_wrap(), (0x80 + cp % 64).to_u8_wrap()]
		} else {
			[(0xF0 + cp // 262144).to_u8_wrap(), (0x80 + (cp // 4096) % 64).to_u8_wrap(), (0x80 + (cp // 64) % 64).to_u8_wrap(), (0x80 + cp % 64).to_u8_wrap()]
		}

	## The body of a string after its opening quote.
	parse_string : Cursor -> Try({ text : Str, rest : Cursor }, [Syntax])
	parse_string = |c| {
		var $at = c.at
		var $out = []
		while True {
			b = c.bytes.get($at) ?? return Err(Syntax)
			if b == '"' {
				break
			} else if b < 0x20 {
				return Err(Syntax)
			} else if b != '\\' {
				$out = $out.append(b)
				$at = $at + 1
			} else {
				e = c.bytes.get($at + 1) ?? return Err(Syntax)
				simple = match e {
					'"' => Ok('"')
					'\\' => Ok('\\')
					'/' => Ok('/')
					'b' => Ok(8)
					'f' => Ok(12)
					'n' => Ok(10)
					'r' => Ok(13)
					't' => Ok(9)
					'u' => Err(Unicode)
					_ => return Err(Syntax)
				}
				match simple {
					Ok(decoded) => {
						$out = $out.append(decoded)
						$at = $at + 2
					}
					Err(Unicode) => {
						first = unit(c.bytes, $at + 2)?
						if first >= 0xDC00 and first <= 0xDFFF {
							return Err(Syntax)
						} else if first >= 0xD800 and first <= 0xDBFF {
							if c.bytes.get($at + 6) != Ok('\\') or c.bytes.get($at + 7) != Ok('u') {
								return Err(Syntax)
							}
							second = unit(c.bytes, $at + 8)?
							if second < 0xDC00 or second > 0xDFFF {
								return Err(Syntax)
							}
							cp = 0x10000 + (first - 0xD800) * 1024 + (second - 0xDC00)
							$out = $out.concat(utf8(cp))
							$at = $at + 12
						} else {
							$out = $out.concat(utf8(first))
							$at = $at + 6
						}
					}
				}
			}
		}
		match Str.from_utf8($out) {
			Ok(text) => Ok({ text, rest: { ..c, at: $at + 1 } })
			Err(_) => Err(Syntax)
		}
	}

	parse_array : Cursor, List(Value), Bool -> Try(Step, [Syntax])
	parse_array = |c, items, first| {
		if byte(c) == Ok(']') and (first or c.trailing) {
			return Ok({ value: JArr(items), rest: { ..c, at: c.at + 1 } })
		}
		{ value, rest } = parse_value(c)?
		after = skip_ws(rest)
		match byte(after) {
			Ok(']') => Ok({ value: JArr(items.append(value)), rest: { ..after, at: after.at + 1 } })
			Ok(',') => parse_array(skip_ws({ ..after, at: after.at + 1 }), items.append(value), False)
			_ => Err(Syntax)
		}
	}

	parse_object : Cursor, List((Str, Value)), Bool -> Try(Step, [Syntax])
	parse_object = |c, fields, first| {
		if byte(c) == Ok('}') and (first or c.trailing) {
			return Ok({ value: JObj(fields), rest: { ..c, at: c.at + 1 } })
		}
		if byte(c) != Ok('"') {
			return Err(Syntax)
		}
		{ text, rest } = parse_string({ ..c, at: c.at + 1 })?
		colon = skip_ws(rest)
		if byte(colon) != Ok(':') {
			return Err(Syntax)
		}
		{ value, rest: after_value } = parse_value(skip_ws({ ..colon, at: colon.at + 1 }))?
		after = skip_ws(after_value)
		match byte(after) {
			Ok('}') => Ok({ value: JObj(fields.append((text, value))), rest: { ..after, at: after.at + 1 } })
			Ok(',') => parse_object(skip_ws({ ..after, at: after.at + 1 }), fields.append((text, value)), False)
			_ => Err(Syntax)
		}
	}

	hex_digit : U32 -> U8
	hex_digit = |n| if (n < 10) '0' + n.to_u8_wrap() else 'a' + n.to_u8_wrap() - 10

	## The encoder's escaping: the two mandatory escapes, the five short
	## control escapes, `\u00XX` (lowercase) for the remaining controls, and
	## every other byte (including DEL and non-ASCII UTF-8) copied raw.
	quote : Str -> List(U8)
	quote = |text| {
		var $out = ['"']
		for b in text.to_utf8() {
			$out = match b {
				'"' => $out.concat(['\\', '"'])
				'\\' => $out.concat(['\\', '\\'])
				8 => $out.concat(['\\', 'b'])
				9 => $out.concat(['\\', 't'])
				10 => $out.concat(['\\', 'n'])
				12 => $out.concat(['\\', 'f'])
				13 => $out.concat(['\\', 'r'])
				_ if b < 0x20 => $out.concat(['\\', 'u', '0', '0', hex_digit((b // 16).to_u32()), hex_digit((b % 16).to_u32())])
				_ => $out.append(b)
			}
		}
		$out.append('"')
	}

	## The compact rendering the encoder must produce.
	compact : Value -> List(U8)
	compact = |value| match value {
		JNull => "null".to_utf8()
		JBool(b) => (if (b) "true" else "false").to_utf8()
		JNum(text) => text.to_utf8()
		JStr(text) => quote(text)
		JArr(items) => items.map(compact).intersperse([',']).join().prepend('[').append(']')
		JObj(fields) => fields.map(|(k, v)| quote(k).append(':').concat(compact(v))).intersperse([',']).join().prepend('{').append('}')
	}

	## Style choices for an alternative, equally valid rendering. Each draw
	## takes the next style byte, cycling.
	Style : { bytes : List(U8), at : U64, trailing : Bool }

	draw : Style -> { value : U8, style : Style }
	draw = |s| {
		n = s.bytes.len()
		value = if (n == 0) 0 else s.bytes.get(s.at % n) ?? 0
		{ value, style: { ..s, at: s.at + 1 } }
	}

	whitespace : U8 -> List(U8)
	whitespace = |b| match b % 8 {
		0 | 1 | 2 | 3 => []
		4 => [' ']
		5 => ['\n', ' ', ' ']
		6 => ['\t']
		_ => ['\r', '\n']
	}

	## One string, each scalar written raw or escaped as the style chooses:
	## short escapes, `\u` escapes in either hex case, surrogate pairs above
	## the BMP, and `\/`.
	styled_string : Str, Style -> { out : List(U8), style : Style }
	styled_string = |text, style| {
		var $s = style
		var $out = ['"']
		for cp in scalars(text.to_utf8()) {
			{ value: pick, style: next } = draw($s)
			$s = next
			upper = pick % 2 == 1
			escaped = |u| ['\\', 'u'].concat(hex4(u, upper))
			$out = if cp == '"' {
				$out.concat(if (pick % 3 == 0) escaped(cp) else ['\\', '"'])
			} else if cp == '\\' {
				$out.concat(if (pick % 3 == 0) escaped(cp) else ['\\', '\\'])
			} else if cp < 0x20 {
				$out.concat(if (pick % 2 == 0 and cp == 10) ['\\', 'n'] else escaped(cp))
			} else if cp == '/' and pick % 3 == 1 {
				$out.concat(['\\', '/'])
			} else if pick % 5 == 0 {
				if cp >= 0x10000 {
					v = cp - 0x10000
					$out.concat(escaped(0xD800 + v // 1024)).concat(escaped(0xDC00 + v % 1024))
				} else {
					$out.concat(escaped(cp))
				}
			} else {
				$out.concat(utf8(cp))
			}
		}
		{ out: $out.append('"'), style: $s }
	}

	hex4 : U32, Bool -> List(U8)
	hex4 = |u, upper| {
		digit = |n| {
			d = hex_digit(n)
			if (upper and d >= 'a') d - 32 else d
		}
		[digit((u // 4096) % 16), digit((u // 256) % 16), digit((u // 16) % 16), digit(u % 16)]
	}

	## The code points of valid UTF-8.
	scalars : List(U8) -> List(U32)
	scalars = |bytes| {
		var $i = 0
		var $out = []
		while $i < bytes.len() {
			b = (bytes.get($i) ?? 0).to_u32()
			width = if (b < 0x80) 1 else if (b < 0xE0) 2 else if (b < 0xF0) 3 else 4
			lead = if (width == 1) b else if (width == 2) b - 0xC0 else if (width == 3) b - 0xE0 else b - 0xF0
			start = $i
			cp = (1.U64).until(width).fold(lead, |acc, k| acc * 64 + ((bytes.get(start + k) ?? 0x80).to_u32() - 0x80))
			$out = $out.append(cp)
			$i = $i + width
		}
		$out
	}

	## An equally valid rendering of `value` under the style: whitespace
	## between tokens, escaped strings, object members rotated, and (when the
	## style allows) trailing commas.
	styled : Value, Style -> { out : List(U8), style : Style }
	styled = |value, style| {
		{ value: w, style: s1 } = draw(style)
		pad = whitespace(w)
		match value {
			JStr(text) => {
				r = styled_string(text, s1)
				{ out: pad.concat(r.out), style: r.style }
			}
			JArr(items) => {
				var $s = s1
				var $out = pad.append('[')
				var $first = True
				for item in items {
					if !$first {
						$out = $out.append(',')
					}
					r = styled(item, $s)
					$out = $out.concat(r.out)
					$s = r.style
					$first = False
				}
				{ value: t, style: s2 } = draw($s)
				comma = if ($s.trailing and !items.is_empty() and t % 2 == 0) [','] else []
				{ out: $out.concat(comma).concat(whitespace(t)).append(']'), style: s2 }
			}
			JObj(fields) => {
				{ value: rot, style: s2 } = draw(s1)
				n = fields.len()
				k = if (n == 0) 0 else rot.to_u64() % n
				rotated = fields.drop_first(k).concat(fields.take_first(k))
				var $s = s2
				var $out = pad.append('{')
				var $first = True
				for (key, item) in rotated {
					if !$first {
						$out = $out.append(',')
					}
					{ value: w1, style: s3 } = draw($s)
					r = styled_string(key, s3)
					v = styled(item, r.style)
					$out = $out.concat(whitespace(w1)).concat(r.out).concat(whitespace(w1 // 8)).append(':').concat(v.out)
					$s = v.style
					$first = False
				}
				{ value: t, style: s4 } = draw($s)
				comma = if ($s.trailing and n > 0 and t % 2 == 0) [','] else []
				{ out: $out.concat(comma).concat(whitespace(t)).append('}'), style: s4 }
			}
			_ => {
				{ value: t, style: s2 } = draw(s1)
				{ out: pad.concat(compact(value)).concat(whitespace(t)), style: s2 }
			}
		}
	}

	## The compact text when there are no style bytes, so a plain rendering
	## is the encoder's exact output.
	render : Value, List(U8), Bool -> List(U8)
	render = |value, style_bytes, trailing| if (style_bytes.is_empty()) compact(value) else styled(value, { bytes: style_bytes, at: 0, trailing }).out
}
