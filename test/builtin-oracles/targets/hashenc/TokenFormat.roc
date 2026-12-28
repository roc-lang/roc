## A minimal custom serialization format: values become prefixed text
## tokens, and decoding reads tokens from a list. It exercises the format
## protocol behind every builtin type's `encode` and `decode`, which must
## call exactly the format method named for the type and hand back the
## format's result and remaining source unchanged.
TokenFormat := [Plain].{
	encode_str : TokenFormat, Str -> Try(Str, [Refused])
	encode_str = |_, s| Ok("str:${s}")

	encode_bool : TokenFormat, Bool -> Try(Str, [Refused])
	encode_bool = |_, b| Ok(if (b) "bool:yes" else "bool:no")

	encode_u8 : TokenFormat, U8 -> Try(Str, [Refused])
	encode_u8 = |_, n| Ok("u8:${n.to_str()}")

	encode_i8 : TokenFormat, I8 -> Try(Str, [Refused])
	encode_i8 = |_, n| Ok("i8:${n.to_str()}")

	encode_u16 : TokenFormat, U16 -> Try(Str, [Refused])
	encode_u16 = |_, n| Ok("u16:${n.to_str()}")

	encode_i16 : TokenFormat, I16 -> Try(Str, [Refused])
	encode_i16 = |_, n| Ok("i16:${n.to_str()}")

	encode_u32 : TokenFormat, U32 -> Try(Str, [Refused])
	encode_u32 = |_, n| Ok("u32:${n.to_str()}")

	encode_i32 : TokenFormat, I32 -> Try(Str, [Refused])
	encode_i32 = |_, n| Ok("i32:${n.to_str()}")

	encode_u64 : TokenFormat, U64 -> Try(Str, [Refused])
	encode_u64 = |_, n| Ok("u64:${n.to_str()}")

	encode_i64 : TokenFormat, I64 -> Try(Str, [Refused])
	encode_i64 = |_, n| Ok("i64:${n.to_str()}")

	encode_u128 : TokenFormat, U128 -> Try(Str, [Refused])
	encode_u128 = |_, n| Ok("u128:${n.to_str()}")

	encode_i128 : TokenFormat, I128 -> Try(Str, [Refused])
	encode_i128 = |_, n| Ok("i128:${n.to_str()}")

	encode_dec : TokenFormat, Dec -> Try(Str, [Refused])
	encode_dec = |_, n| Ok("dec:${n.to_str()}")

	encode_f32 : TokenFormat, F32 -> Try(Str, [Refused])
	encode_f32 = |_, n| Ok("f32:${n.to_str()}")

	encode_f64 : TokenFormat, F64 -> Try(Str, [Refused])
	encode_f64 = |_, n| Ok("f64:${n.to_str()}")

	## The head token without its prefix, if it carries the prefix.
	take : List(Str), Str -> Try({ body : Str, rest : List(Str) }, [Empty])
	take = |tokens, prefix| match tokens.first() {
		Ok(head) if head.starts_with(prefix) => Ok({ body: head.drop_prefix(prefix), rest: tokens.drop_first(1) })
		_ => Err(Empty)
	}

	decode_str : TokenFormat, List(Str) -> (Try(Str, [Empty]), List(Str))
	decode_str = |_, tokens| match take(tokens, "str:") {
		Ok({ body, rest }) => (Ok(body), rest)
		Err(e) => (Err(e), tokens)
	}

	decode_bool : TokenFormat, List(Str) -> (Try(Bool, [Empty]), List(Str))
	decode_bool = |_, tokens| match take(tokens, "bool:") {
		Ok({ body: "yes", rest }) => (Ok(True), rest)
		Ok({ body: "no", rest }) => (Ok(False), rest)
		_ => (Err(Empty), tokens)
	}

	decode_u8 : TokenFormat, List(Str) -> (Try(U8, [Empty]), List(Str))
	decode_u8 = |_, tokens| match take(tokens, "u8:") {
		Ok({ body, rest }) =>
			match U8.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_i8 : TokenFormat, List(Str) -> (Try(I8, [Empty]), List(Str))
	decode_i8 = |_, tokens| match take(tokens, "i8:") {
		Ok({ body, rest }) =>
			match I8.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_u16 : TokenFormat, List(Str) -> (Try(U16, [Empty]), List(Str))
	decode_u16 = |_, tokens| match take(tokens, "u16:") {
		Ok({ body, rest }) =>
			match U16.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_i16 : TokenFormat, List(Str) -> (Try(I16, [Empty]), List(Str))
	decode_i16 = |_, tokens| match take(tokens, "i16:") {
		Ok({ body, rest }) =>
			match I16.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_u32 : TokenFormat, List(Str) -> (Try(U32, [Empty]), List(Str))
	decode_u32 = |_, tokens| match take(tokens, "u32:") {
		Ok({ body, rest }) =>
			match U32.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_i32 : TokenFormat, List(Str) -> (Try(I32, [Empty]), List(Str))
	decode_i32 = |_, tokens| match take(tokens, "i32:") {
		Ok({ body, rest }) =>
			match I32.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_u64 : TokenFormat, List(Str) -> (Try(U64, [Empty]), List(Str))
	decode_u64 = |_, tokens| match take(tokens, "u64:") {
		Ok({ body, rest }) =>
			match U64.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_i64 : TokenFormat, List(Str) -> (Try(I64, [Empty]), List(Str))
	decode_i64 = |_, tokens| match take(tokens, "i64:") {
		Ok({ body, rest }) =>
			match I64.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_u128 : TokenFormat, List(Str) -> (Try(U128, [Empty]), List(Str))
	decode_u128 = |_, tokens| match take(tokens, "u128:") {
		Ok({ body, rest }) =>
			match U128.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_i128 : TokenFormat, List(Str) -> (Try(I128, [Empty]), List(Str))
	decode_i128 = |_, tokens| match take(tokens, "i128:") {
		Ok({ body, rest }) =>
			match I128.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_dec : TokenFormat, List(Str) -> (Try(Dec, [Empty]), List(Str))
	decode_dec = |_, tokens| match take(tokens, "dec:") {
		Ok({ body, rest }) =>
			match Dec.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_f32 : TokenFormat, List(Str) -> (Try(F32, [Empty]), List(Str))
	decode_f32 = |_, tokens| match take(tokens, "f32:") {
		Ok({ body, rest }) =>
			match F32.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	decode_f64 : TokenFormat, List(Str) -> (Try(F64, [Empty]), List(Str))
	decode_f64 = |_, tokens| match take(tokens, "f64:") {
		Ok({ body, rest }) =>
			match F64.from_str(body) {
				Ok(n) => (Ok(n), rest)
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}

	## `list:<count>` followed by that many items.
	decode_list : TokenFormat, List(Str), (List(Str), TokenFormat -> (Try(item, [Empty]), List(Str))) -> (Try(List(item), [Empty]), List(Str))
	decode_list = |fmt, tokens, item| match take(tokens, "list:") {
		Ok({ body, rest }) =>
			match U64.from_str(body) {
				Ok(count) => {
					var $rest = rest
					var $out = []
					for _ in (0.U64).until(count) {
						(value, after) = item($rest, fmt)
						match value {
							Ok(v) => {
								$out = $out.append(v)
								$rest = after
							}
							Err(e) => return (Err(e), tokens)
						}
					}
					(Ok($out), $rest)
				}
				Err(_) => (Err(Empty), tokens)
			}
		Err(e) => (Err(e), tokens)
	}
}
