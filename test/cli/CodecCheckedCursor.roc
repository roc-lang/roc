CodecCheckedCursor :: [].{}

## Matrix regression tests for checked-cursor codec lowering and explicit DictKeyRoute:
## Covers A, B, e_both, e_pair_overlap, e_nested_nominal, e_forwarded_value,
## C (Tree(k)), recursive, mutual, p_keyed, and p_nested under both
## TraceFormat (verifying exact dispatch routes) and Json (round-tripping).

TraceFormat := [Default].{
	rename_field : TraceFormat, Str -> Str
	rename_field = |_, name| name

	missing_field : TraceFormat, Str -> [Bad(Str)]
	missing_field = |_, name| Bad("missing:${name}")

	invalid_value : TraceFormat, PState -> [Bad(Str)]
	invalid_value = |_, _| Bad("invalid")

	encode_u8 : U8, EState -> Try(EState, [Bad(Str)])
	encode_u8 = |value, state| Ok({
		tokens: List.append(state.tokens, "U8(${U8.to_str(value)})"),
		log: List.append(state.log, "enc_u8"),
	})

	encode_str : Str, EState -> Try(EState, [Bad(Str)])
	encode_str = |value, state| Ok({
		tokens: List.append(state.tokens, "S(${value})"),
		log: List.append(state.log, "enc_str"),
	})

	encode_key_start : TraceFormat, EState -> Try(EState, [Bad(Str)])
	encode_key_start = |_, state| Ok({
		tokens: state.tokens,
		log: List.append(state.log, "enc_key_start"),
	})

	encode_key_str : TraceFormat, Str, EState -> Try(EState, [Bad(Str)])
	encode_key_str = |_, text, state| Ok({
		tokens: List.append(state.tokens, "KS(${text})"),
		log: List.append(state.log, "enc_key_str"),
	})

	encode_key_u8 : TraceFormat, U8, EState -> Try(EState, [Bad(Str)])
	encode_key_u8 = |_, value, state| Ok({
		tokens: List.append(state.tokens, "KU8(${U8.to_str(value)})"),
		log: List.append(state.log, "enc_key_u8"),
	})

	encode_list_start : EState, U64 -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_list_start = |state, count| Ok({ container: {}, rest: { tokens: List.append(state.tokens, "L[${U64.to_str(count)}]"), log: List.append(state.log, "enc_list") } })

	encode_list_item : {}, EState -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_list_item = |_, state| Ok({ container: {}, rest: state })

	encode_list_end : {}, EState -> Try(EState, [Bad(Str)])
	encode_list_end = |_, state| Ok({ tokens: List.append(state.tokens, "]L"), log: state.log })

	encode_tuple_start : EState, U64 -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_tuple_start = |state, count| Ok({ container: {}, rest: { tokens: List.append(state.tokens, "T(${U64.to_str(count)})"), log: List.append(state.log, "enc_tuple") } })

	encode_tuple_item : {}, EState -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_tuple_item = |_, state| Ok({ container: {}, rest: state })

	encode_tuple_end : {}, EState -> Try(EState, [Bad(Str)])
	encode_tuple_end = |_, state| Ok({ tokens: List.append(state.tokens, ")T"), log: state.log })

	encode_record_start : EState, U64 -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_record_start = |state, count| Ok({ container: {}, rest: { tokens: List.append(state.tokens, "R{${U64.to_str(count)}}"), log: List.append(state.log, "enc_record") } })

	encode_record_field : {}, EState, Str -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_record_field = |_, state, name| Ok({ container: {}, rest: { tokens: List.append(state.tokens, "F:${name}"), log: state.log } })

	encode_record_end : {}, EState -> Try(EState, [Bad(Str)])
	encode_record_end = |_, state| Ok({ tokens: List.append(state.tokens, "}R"), log: state.log })

	encode_tag_start : EState, Str, U64 -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_tag_start = |state, tag, count| Ok({ container: {}, rest: { tokens: List.append(state.tokens, "G:${tag}:${U64.to_str(count)}"), log: List.append(state.log, "enc_tag:${tag}") } })

	encode_tag_payload : {}, EState -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_tag_payload = |_, state| Ok({ container: {}, rest: state })

	encode_tag_end : {}, EState -> Try(EState, [Bad(Str)])
	encode_tag_end = |_, state| Ok({ tokens: List.append(state.tokens, ":G"), log: state.log })

	encode_dict_start : EState, U64 -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_dict_start = |state, count| Ok({ container: {}, rest: { tokens: List.append(state.tokens, "D{${U64.to_str(count)}}"), log: List.append(state.log, "enc_dict") } })

	encode_dict_entry : {}, EState -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_dict_entry = |_, state| Ok({ container: {}, rest: state })

	encode_dict_after_key : {}, EState -> Try({ container : {}, rest : EState }, [Bad(Str)])
	encode_dict_after_key = |_, state| Ok({ container: {}, rest: state })

	encode_dict_end : {}, EState -> Try(EState, [Bad(Str)])
	encode_dict_end = |_, state| Ok({ tokens: List.append(state.tokens, "}D"), log: state.log })

	parse_u8 : TraceFormat, PState -> Try({ value : U8, rest : PState }, [Bad(Str)])
	parse_u8 = |_, state| {
		tok = take_token(state)?
		rest = append_parse_log(tok.rest, "par_u8")
		if Str.starts_with(tok.tok, "U8(") and Str.ends_with(tok.tok, ")") {
			inner = Str.drop_suffix(Str.drop_prefix(tok.tok, "U8("), ")")
			match U8.from_str(inner) {
				Ok(n) => Ok({ value: n, rest })
				Err(_) => Err(Bad("bad u8"))
			}
		} else {
			Err(Bad("expected u8: ${tok.tok}"))
		}
	}

	parse_str : TraceFormat, PState -> Try({ value : Str, rest : PState }, [Bad(Str)])
	parse_str = |_, state| {
		tok = take_token(state)?
		rest = append_parse_log(tok.rest, "par_str")
		if Str.starts_with(tok.tok, "S(") and Str.ends_with(tok.tok, ")") {
			Ok({ value: Str.drop_suffix(Str.drop_prefix(tok.tok, "S("), ")"), rest })
		} else {
			Err(Bad("expected str: ${tok.tok}"))
		}
	}

	parse_key_start : TraceFormat, PState -> Try(PState, [Bad(Str)])
	parse_key_start = |_, state| Ok(append_parse_log(state, "par_key_start"))

	parse_key_str : TraceFormat, PState -> Try({ value : Str, rest : PState }, [Bad(Str)])
	parse_key_str = |_, state| {
		tok = take_token(state)?
		rest = append_parse_log(tok.rest, "par_key_str")
		if Str.starts_with(tok.tok, "KS(") and Str.ends_with(tok.tok, ")") {
			Ok({ value: Str.drop_suffix(Str.drop_prefix(tok.tok, "KS("), ")"), rest })
		} else {
			Err(Bad("expected key_str: ${tok.tok}"))
		}
	}

	parse_key_u8 : TraceFormat, PState -> Try({ value : U8, rest : PState }, [Bad(Str)])
	parse_key_u8 = |_, state| {
		tok = take_token(state)?
		rest = append_parse_log(tok.rest, "par_key_u8")
		if Str.starts_with(tok.tok, "KU8(") and Str.ends_with(tok.tok, ")") {
			inner = Str.drop_suffix(Str.drop_prefix(tok.tok, "KU8("), ")")
			match U8.from_str(inner) {
				Ok(n) => Ok({ value: n, rest })
				Err(_) => Err(Bad("bad key u8"))
			}
		} else {
			Err(Bad("expected key_u8: ${tok.tok}"))
		}
	}

	parse_list_start : TraceFormat, PState -> Try([Counted({ len : U64, rest : PState }), Uncounted(PState)], [Bad(Str)])
	parse_list_start = |_, state| {
		tok = take_token(state)?
		rest = append_parse_log(tok.rest, "par_list")
		if Str.starts_with(tok.tok, "L[") and Str.ends_with(tok.tok, "]") {
			inner = Str.drop_suffix(Str.drop_prefix(tok.tok, "L["), "]")
			match U64.from_str(inner) {
				Ok(_) => Ok(Uncounted(rest))
				Err(_) => Err(Bad("bad list len"))
			}
		} else {
			Err(Bad("expected list"))
		}
	}

	parse_list_next : TraceFormat, PState -> Try([Item(PState), Done(PState)], [Bad(Str)])
	parse_list_next = |_, state| {
		match peek_token(state) {
			Ok(tok) =>
				if tok == "]L" {
					after = take_token(state)?
					Ok(Done(after.rest))
				} else {
					Ok(Item(state))
				}
			Err(e) => Err(e)
		}
	}

	parse_list_after_item : TraceFormat, PState -> Try([Continue(PState), Done(PState)], [Bad(Str)])
	parse_list_after_item = |_, state| {
		match peek_token(state) {
			Ok(tok) =>
				if tok == "]L" {
					after = take_token(state)?
					Ok(Done(after.rest))
				} else {
					Ok(Continue(state))
				}
			Err(e) => Err(e)
		}
	}

	parse_tuple_start : TraceFormat, PState, U64 -> Try(PState, [Bad(Str)])
	parse_tuple_start = |_, state, expected_len| {
		tok = take_token(state)?
		rest = append_parse_log(tok.rest, "par_tuple")
		if tok.tok == "T(${U64.to_str(expected_len)})" {
			Ok(rest)
		} else {
			Err(Bad("expected tuple"))
		}
	}

	parse_tuple_next : TraceFormat, PState, U64, U64 -> Try(PState, [Bad(Str)])
	parse_tuple_next = |_, state, _, _| Ok(state)

	parse_tuple_end : TraceFormat, PState, U64 -> Try(PState, [Bad(Str)])
	parse_tuple_end = |_, state, _| {
		tok = take_token(state)?
		if tok.tok == ")T" {
			Ok(tok.rest)
		} else {
			Err(Bad("expected tuple end"))
		}
	}

	parse_record_start : TraceFormat, PState -> Try([Counted({ len : U64, rest : PState }), Uncounted(PState)], [Bad(Str)])
	parse_record_start = |_, state| {
		tok = take_token(state)?
		rest = append_parse_log(tok.rest, "par_record")
		if Str.starts_with(tok.tok, "R{") and Str.ends_with(tok.tok, "}") {
			inner = Str.drop_suffix(Str.drop_prefix(tok.tok, "R{"), "}")
			match U64.from_str(inner) {
				Ok(_) => Ok(Uncounted(rest))
				Err(_) => Err(Bad("bad record len"))
			}
		} else {
			Err(Bad("expected record"))
		}
	}

	parse_record_field : TraceFormat,
	Encoding.FieldName.FieldNames(_shape),
	PState -> Try(
		[
			Field({ field : Encoding.FieldName(_shape), rest : PState }),
			TryField({ name : Str, rest : PState }),
			TryFieldCaseless({ name : Str, rest : PState }),
			Continue(PState),
			Done(PState),
		],
		[Bad(Str)],
	)
	parse_record_field = |_, _, state| {
		tok = take_token(state)?
		if tok.tok == "}R" {
			Ok(Done(tok.rest))
		} else if Str.starts_with(tok.tok, "F:") {
			Ok(TryField({ name: Str.drop_prefix(tok.tok, "F:"), rest: tok.rest }))
		} else {
			Err(Bad("expected record field: ${tok.tok}"))
		}
	}

	parse_record_after_field : TraceFormat, PState -> Try([Continue(PState), Done(PState)], [Bad(Str)])
	parse_record_after_field = |_, state| {
		match peek_token(state) {
			Ok(tok) =>
				if tok == "}R" {
					after = take_token(state)?
					Ok(Done(after.rest))
				} else {
					Ok(Continue(state))
				}
			Err(e) => Err(e)
		}
	}

	skip_record_field : TraceFormat, PState -> Try(PState, [Bad(Str)])
	skip_record_field = |_, _| Err(Bad("unexpected skip"))

	parse_dict_start : TraceFormat, PState -> Try([Counted({ len : U64, rest : PState }), Uncounted(PState)], [Bad(Str)])
	parse_dict_start = |_, state| {
		tok = take_token(state)?
		rest = append_parse_log(tok.rest, "par_dict")
		if Str.starts_with(tok.tok, "D{") and Str.ends_with(tok.tok, "}") {
			inner = Str.drop_suffix(Str.drop_prefix(tok.tok, "D{"), "}")
			match U64.from_str(inner) {
				Ok(_) => Ok(Uncounted(rest))
				Err(_) => Err(Bad("bad dict len"))
			}
		} else {
			Err(Bad("expected dict"))
		}
	}

	parse_dict_next : TraceFormat, PState -> Try([Entry(PState), Done(PState)], [Bad(Str)])
	parse_dict_next = |_, state| {
		match peek_token(state) {
			Ok(tok) =>
				if tok == "}D" {
					after = take_token(state)?
					Ok(Done(after.rest))
				} else {
					Ok(Entry(state))
				}
			Err(e) => Err(e)
		}
	}

	parse_dict_after_key : TraceFormat, PState -> Try(PState, [Bad(Str)])
	parse_dict_after_key = |_, state| Ok(state)

	parse_dict_after_entry : TraceFormat, PState -> Try([Continue(PState), Done(PState)], [Bad(Str)])
	parse_dict_after_entry = |_, state| {
		match peek_token(state) {
			Ok(tok) =>
				if tok == "}D" {
					after = take_token(state)?
					Ok(Done(after.rest))
				} else {
					Ok(Continue(state))
				}
			Err(e) => Err(e)
		}
	}

	parse_tag_start : TraceFormat, PState -> Try({ tag : Str, container : {}, rest : PState }, [Bad(Str)])
	parse_tag_start = |_, state| {
		tok = take_token(state)?
		if Str.starts_with(tok.tok, "G:") {
			body = Str.drop_prefix(tok.tok, "G:")
			parts = Str.split_on(body, ":")
			match parts {
				[tag, _count_str] => Ok({ tag, container: {}, rest: append_parse_log(tok.rest, "par_tag:${tag}") })
				_ => Err(Bad("bad tag header"))
			}
		} else {
			Err(Bad("expected tag"))
		}
	}

	parse_tag_payload : TraceFormat, {}, PState, U64, U64 -> Try(PState, [Bad(Str)])
	parse_tag_payload = |_, _, state, _, _| Ok(state)

	parse_tag_end : TraceFormat, {}, PState, U64 -> Try(PState, [Bad(Str)])
	parse_tag_end = |_, _, state, _| {
		end_tok = take_token(state)?
		if (end_tok.tok == ":G") Ok(end_tok.rest) else Err(Bad("expected tag end"))
	}

	unknown_tag : TraceFormat, {}, PState, Str -> [Bad(Str)]
	unknown_tag = |_, _, _, _| Bad("missing tag")
}

EState : { tokens : List(Str), log : List(Str) }

PState : { tokens : List(Str), pos : U64, log : List(Str) }

empty_estate : EState
empty_estate = { tokens: [], log: [] }

append_parse_log : PState, Str -> PState
append_parse_log = |state, entry| {
	tokens: state.tokens,
	pos: state.pos,
	log: List.append(state.log, entry),
}

peek_token : PState -> Try(Str, [Bad(Str)])
peek_token = |state|
	match List.get(state.tokens, state.pos) {
		Ok(tok) => Ok(tok)
		Err(_) => Err(Bad("unexpected eof"))
	}

take_token : PState -> Try({ tok : Str, rest : PState }, [Bad(Str)])
take_token = |state|
	match List.get(state.tokens, state.pos) {
		Ok(tok) => Ok({
			tok,
			rest: { tokens: state.tokens, pos: state.pos + 1, log: state.log },
		})
		Err(_) => Err(Bad("unexpected eof"))
	}

trace_encode : a -> Try(EState, [Bad(Str)])
	where [a.encoder_for : TraceFormat -> (a, EState -> Try(EState, [Bad(Str)]))]
trace_encode = |value| {
	Shape : a
	Shape.encoder_for(TraceFormat.Default)(value, empty_estate)
}

trace_parse : List(Str) -> Try({ value : a, log : List(Str) }, [Bad(Str)])
	where [a.parser_for : TraceFormat -> (PState -> Try({ value : a, rest : PState }, [Bad(Str)]))]
trace_parse = |tokens| {
	Shape : a
	parsed = Shape.parser_for(TraceFormat.Default)({ tokens, pos: 0, log: [] })?
	Ok({ value: parsed.value, log: parsed.rest.log })
}

Enum : [Ab, Cd]

# B & p_keyed: concrete unit-tag dict key vs forwarded dict key
concrete_unit_dict : Dict(Enum, U8) -> Try(EState, [Bad(Str)])
concrete_unit_dict = |d| trace_encode(d)

concrete_str_dict : Dict(Str, U8) -> Try(EState, [Bad(Str)])
concrete_str_dict = |d| trace_encode(d)

e_keyed : Dict(k, U8) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : TraceFormat -> (k, EState -> Try(EState, [Bad(Str)]))]
e_keyed = |d| trace_encode(d)

p_keyed : List(Str) -> Try({ value : Dict(k, U8), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : TraceFormat -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
p_keyed = |tokens| trace_parse(tokens)

p_concrete_str : List(Str) -> Try({ value : Dict(Str, U8), log : List(Str) }, [Bad(Str)])
p_concrete_str = |tokens| trace_parse(tokens)

p_concrete_enum : List(Str) -> Try({ value : Dict(Enum, U8), log : List(Str) }, [Bad(Str)])
p_concrete_enum = |tokens| trace_parse(tokens)

p_nested : List(Str) -> Try({ value : Dict(Str, Dict(k, U8)), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : TraceFormat -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
p_nested = |tokens| trace_parse(tokens)

p_keyed_twice : List(Str) -> Try({ value : Dict(k, Dict(k, U8)), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : TraceFormat -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
p_keyed_twice = |tokens| trace_parse(tokens)

# B: concrete unit-tag key uses encode_key_str; forwarded Enum key uses encode_key_start + encode_tag_start
expect {
	e1 : Enum
	e1 = Ab
	res = concrete_unit_dict(Dict.single(e1, 3))
	ok = match res {
		Ok(s) => s.log == ["enc_dict", "enc_key_str", "enc_u8"]
		Err(_) => False
	}
	ok
}

expect {
	e1 : Enum
	e1 = Ab
	res = e_keyed(Dict.single(e1, 3))
	ok = match res {
		Ok(s) => s.log == ["enc_dict", "enc_key_start", "enc_tag:Ab", "enc_u8"]
		Err(_) => False
	}
	ok
}

# p_keyed & p_nested: parsing concrete vs forwarded Dict(k, U8)
expect {
	encoded = concrete_str_dict(Dict.single("ab", 3))
	ok = match encoded {
		Ok(e) => {
			parsed : Try({ value : Dict(Str, U8), log : List(Str) }, [Bad(Str)])
			parsed = p_concrete_str(e.tokens)
			match parsed {
				Ok(res) => res.value == Dict.single("ab", 3) and res.log == ["par_dict", "par_key_str", "par_u8"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

expect {
	encoded = e_keyed(Dict.single("ab", 3))
	ok = match encoded {
		Ok(e) => {
			parsed : Try({ value : Dict(Str, U8), log : List(Str) }, [Bad(Str)])
			parsed = p_keyed(e.tokens)
			match parsed {
				Ok(res) => res.value == Dict.single("ab", 3) and res.log == ["par_dict", "par_key_start", "par_str", "par_u8"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

expect {
	ok = match e_keyed(Dict.single("ab", 3)) {
		Ok(ie) => {
			outer_tokens = List.concat(["D{1}", "KS(x)"], List.concat(ie.tokens, ["}D"]))
			parsed : Try({ value : Dict(Str, Dict(Str, U8)), log : List(Str) }, [Bad(Str)])
			parsed = p_nested(outer_tokens)
			match parsed {
				Ok(res) => res.value == Dict.single("x", Dict.single("ab", 3)) and res.log == ["par_dict", "par_key_str", "par_dict", "par_key_start", "par_str", "par_u8"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

# e_both: one record holding BOTH concrete Dict(Str, U8) and forwarded Dict(k, U8)
e_both_inline : Dict(k, U8) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : TraceFormat -> (k, EState -> Try(EState, [Bad(Str)]))]
e_both_inline = |d| {
	c : Dict(Str, U8)
	c = Dict.single("a", 1)
	trace_encode({ concrete: c, forwarded: d })
}

p_both_inline : List(Str) -> Try({ value : { concrete : Dict(Str, U8), forwarded : Dict(k, U8) }, log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : TraceFormat -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
p_both_inline = |tokens| {
	parsed = trace_parse(tokens)?
	rec = parsed.value
	concrete : Dict(Str, U8)
	concrete = rec.concrete
	forwarded : Dict(k, U8)
	forwarded = rec.forwarded
	Ok({ value: { concrete, forwarded }, log: parsed.log })
}

expect {
	d : Dict(Str, U8)
	d = Dict.single("b", 2)
	ok = match e_both_inline(d) {
		Ok(enc) => {
			enc_ok = enc.log == ["enc_record", "enc_dict", "enc_key_str", "enc_u8", "enc_dict", "enc_key_start", "enc_str", "enc_u8"]
			parsed : Try({ value : { concrete : Dict(Str, U8), forwarded : Dict(Str, U8) }, log : List(Str) }, [Bad(Str)])
			parsed = p_both_inline(enc.tokens)
			enc_ok and match parsed {
				Ok(res) => res.value == { concrete: Dict.single("a", 1), forwarded: d } and res.log == ["par_record", "par_dict", "par_key_str", "par_u8", "par_dict", "par_key_start", "par_str", "par_u8"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

# An alias declared at an outer scope defers derived codecs until instantiated at call sites
Both(k) : { concrete : Dict(Str, U8), forwarded : Dict(k, U8) }

e_both_enc : Both(k) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : TraceFormat -> (k, EState -> Try(EState, [Bad(Str)]))]
e_both_enc = |v| trace_encode(v)

expect {
	input : Both(U8)
	input = { concrete: Dict.single("a", 1), forwarded: Dict.single(7, 2) }
	actual = match e_both_enc(input) {
		Ok(enc) => Str.join_with(enc.log, ",")
		Err(_) => "ERR"
	}
	actual == "enc_record,enc_dict,enc_key_str,enc_u8,enc_dict,enc_key_u8,enc_u8"
}

expect {
	input : Both(Str)
	input = { concrete: Dict.single("a", 1), forwarded: Dict.single("b", 2) }
	actual = match e_both_enc(input) {
		Ok(enc) => Str.join_with(enc.log, ",")
		Err(_) => "ERR"
	}
	actual == "enc_record,enc_dict,enc_key_str,enc_u8,enc_dict,enc_key_str,enc_u8"
}

# e_pair_overlap: tuple (Dict(k, U8), Dict(Str, U8)) AND ((k, Str), (Str, Str)) at k = Str
e_pair_overlap_enc : (Dict(k, U8), Dict(Str, U8)) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : TraceFormat -> (k, EState -> Try(EState, [Bad(Str)]))]
e_pair_overlap_enc = |v| trace_encode(v)

p_pair_overlap_dec : List(Str) -> Try({ value : (Dict(k, U8), Dict(Str, U8)), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : TraceFormat -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
p_pair_overlap_dec = |tokens| trace_parse(tokens)

expect {
	pair : (Dict(Str, U8), Dict(Str, U8))
	pair = (Dict.single("a", 1), Dict.single("b", 2))
	ok = match e_pair_overlap_enc(pair) {
		Ok(enc) => {
			enc_ok = enc.log == ["enc_tuple", "enc_dict", "enc_key_start", "enc_str", "enc_u8", "enc_dict", "enc_key_str", "enc_u8"]
			parsed : Try({ value : (Dict(Str, U8), Dict(Str, U8)), log : List(Str) }, [Bad(Str)])
			parsed = p_pair_overlap_dec(enc.tokens)
			enc_ok and match parsed {
				Ok(res) => res.value == pair and res.log == ["par_tuple", "par_dict", "par_key_start", "par_str", "par_u8", "par_dict", "par_key_str", "par_u8"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

# e_forwarded_value: value position of Dict(Str, v) forwarded alongside concrete Dict(Str, Str)
e_forwarded_val : (Dict(Str, v), Dict(Str, Str)) -> Try(EState, [Bad(Str)])
	where [v.encoder_for : TraceFormat -> (v, EState -> Try(EState, [Bad(Str)]))]
e_forwarded_val = |pair| trace_encode(pair)

p_forwarded_val : List(Str) -> Try({ value : (Dict(Str, v), Dict(Str, Str)), log : List(Str) }, [Bad(Str)])
	where [v.parser_for : TraceFormat -> (PState -> Try({ value : v, rest : PState }, [Bad(Str)]))]
p_forwarded_val = |tokens| trace_parse(tokens)

expect {
	pair : (Dict(Str, Str), Dict(Str, Str))
	pair = (Dict.single("k1", "v1"), Dict.single("k2", "v2"))
	ok = match e_forwarded_val(pair) {
		Ok(enc) => {
			enc_ok = enc.log == ["enc_tuple", "enc_dict", "enc_key_str", "enc_str", "enc_dict", "enc_key_str", "enc_str"]
			parsed : Try({ value : (Dict(Str, Str), Dict(Str, Str)), log : List(Str) }, [Bad(Str)])
			parsed = p_forwarded_val(enc.tokens)
			enc_ok and match parsed {
				Ok(res) => res.value == pair and res.log == ["par_tuple", "par_dict", "par_key_str", "par_str", "par_dict", "par_key_str", "par_str"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

# e_nested_nominal: derived nominal containing another derived nominal with distinct dict key routes + custom nominal codec
InnerMap(k) := { tag : Str, m : Dict(k, U8) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}

OuterMap(k) := { inner : InnerMap(k), direct : Dict(Str, U8) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}

CustomTag := [Tagged(Str)].{
	encoder_for : TraceFormat -> (CustomTag, EState -> Try(EState, [Bad(Str)]))
	encoder_for = |_| |CustomTag.Tagged(s), state| Ok({
		tokens: List.append(state.tokens, "S(${s})"),
		log: List.append(state.log, "custom_enc"),
	})

	parser_for : TraceFormat -> (PState -> Try({ value : CustomTag, rest : PState }, [Bad(Str)]))
	parser_for = |encoding| |state| {
		parsed = TraceFormat.parse_str(encoding, state)?
		Ok({ value: Tagged(parsed.value), rest: append_parse_log(parsed.rest, "custom_par") })
	}
}

wrap_str : OuterMap(k) -> OuterMap(k)
wrap_str = |x| x

expect {
	v : OuterMap(Str)
	v = OuterMap.{ inner: InnerMap.{ tag: "t", m: Dict.single("k", 4) }, direct: Dict.single("d", 5) }
	ok = match trace_encode(v) {
		Ok(enc) => {
			enc_ok = enc.log == ["enc_record", "enc_dict", "enc_key_str", "enc_u8", "enc_record", "enc_dict", "enc_key_str", "enc_u8", "enc_str"]
			parsed : Try({ value : OuterMap(Str), log : List(Str) }, [Bad(Str)])
			parsed = trace_parse(enc.tokens)
			enc_ok and match parsed {
				Ok(res) => res.value == v and res.log == ["par_record", "par_dict", "par_key_str", "par_u8", "par_record", "par_dict", "par_key_str", "par_u8", "par_str"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

enc_outer : OuterMap(k) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : TraceFormat -> (k, EState -> Try(EState, [Bad(Str)]))]
enc_outer = |v| trace_encode(v)

par_outer : List(Str) -> Try({ value : OuterMap(k), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : TraceFormat -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
par_outer = |tokens| trace_parse(tokens)

expect {
	v : OuterMap(Str)
	v = OuterMap.{ inner: InnerMap.{ tag: "t", m: Dict.single("k", 4) }, direct: Dict.single("d", 5) }
	ok = match enc_outer(v) {
		Ok(enc) => {
			enc_ok = enc.log == ["enc_record", "enc_dict", "enc_key_str", "enc_u8", "enc_record", "enc_dict", "enc_key_start", "enc_str", "enc_u8", "enc_str"]
			parsed : Try({ value : OuterMap(Str), log : List(Str) }, [Bad(Str)])
			parsed = par_outer(enc.tokens)
			enc_ok and match parsed {
				Ok(res) => res.value == v and res.log == ["par_record", "par_dict", "par_key_str", "par_u8", "par_record", "par_dict", "par_key_start", "par_str", "par_u8", "par_str"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

# Custom nominal codec nested inside forwarded Dict and Tuple
expect {
	v : (Dict(k, CustomTag), Dict(Str, CustomTag)) -> Try(EState, [Bad(Str)])
		where [k.encoder_for : TraceFormat -> (k, EState -> Try(EState, [Bad(Str)]))]
	v = |p| trace_encode(p)
	ok = match v((Dict.single("a", CustomTag.Tagged("x")), Dict.single("b", CustomTag.Tagged("y")))) {
		Ok(enc) => enc.log == ["enc_tuple", "enc_dict", "enc_key_start", "enc_str", "custom_enc", "enc_dict", "enc_key_str", "custom_enc"]
		Err(_) => False
	}
	ok
}

# B & p_keyed_twice: parsing concrete unit-tag dict key vs twice-forwarded Dict(k, Dict(k, U8))
expect {
	e1 : Enum
	e1 = Ab
	ok = match concrete_unit_dict(Dict.single(e1, 9)) {
		Ok(enc) => {
			parsed : Try({ value : Dict(Enum, U8), log : List(Str) }, [Bad(Str)])
			parsed = p_concrete_enum(enc.tokens)
			match parsed {
				Ok(res) => res.value == Dict.single(e1, 9) and res.log == ["par_dict", "par_key_str", "par_u8"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

expect {
	inner = e_keyed(Dict.single("ab", 3))
	ok = match inner {
		Ok(ie) => {
			tokens = List.concat(["D{1}", "S(x)"], List.concat(ie.tokens, ["}D"]))
			parsed : Try({ value : Dict(Str, Dict(Str, U8)), log : List(Str) }, [Bad(Str)])
			parsed = p_keyed_twice(tokens)
			match parsed {
				Ok(res) => res.value == Dict.single("x", Dict.single("ab", 3)) and res.log == ["par_dict", "par_key_start", "par_str", "par_dict", "par_key_start", "par_str", "par_u8"]
				Err(_) => False
			}
		}
		Err(_) => False
	}
	ok
}

# C (Tree(k)) and recursive: self-recursive generic nominal Tree(k) + concrete SeqNode
Tree(k) := [
	Leaf(k),
	Branch(List(Tree(k)), Dict(k, Tree(k))),
].{
	encoder_for : _
	parser_for : _
	is_eq : _
}

SeqNode := [
	Done(Dict(Str, U8)),
	Step(SeqNode),
].{
	encoder_for : _
	parser_for : _
	is_eq : _
}

expect {
	s : SeqNode
	s = SeqNode.Step(SeqNode.Done(Dict.single("a", 9)))
	ok = match trace_encode(s) {
		Ok(enc) => {
			parsed : Try({ value : SeqNode, log : List(Str) }, [Bad(Str)])
			parsed = trace_parse(enc.tokens)
			enc.log == ["enc_tag:Step", "enc_tag:Done", "enc_dict", "enc_key_str", "enc_u8"] and
				match parsed {
					Ok(res) => res.value == s and res.log == ["par_tag:Step", "par_tag:Done", "par_dict", "par_key_str", "par_u8"]
					Err(_) => False
				}
		}
		Err(_) => False
	}
	ok
}

expect {
	t : Tree(Str)
	t = Tree.Branch([Tree.Leaf("l")], Dict.single("r", Tree.Leaf("v")))
	ok = match trace_encode(t) {
		Ok(enc) => {
			parsed : Try({ value : Tree(Str), log : List(Str) }, [Bad(Str)])
			parsed = trace_parse(enc.tokens)
			enc.log == ["enc_tag:Branch", "enc_list", "enc_tag:Leaf", "enc_str", "enc_dict", "enc_key_str", "enc_tag:Leaf", "enc_str"] and
				match parsed {
					Ok(res) => res.value == t and res.log == ["par_tag:Branch", "par_list", "par_tag:Leaf", "par_str", "par_dict", "par_key_str", "par_tag:Leaf", "par_str"]
					Err(_) => False
				}
		}
		Err(_) => False
	}
	ok
}

enc_tree : Tree(k) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : TraceFormat -> (k, EState -> Try(EState, [Bad(Str)]))]
enc_tree = |t| trace_encode(t)

par_tree : List(Str) -> Try({ value : Tree(k), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : TraceFormat -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
par_tree = |tokens| trace_parse(tokens)

expect {
	t : Tree(Str)
	t = Tree.Branch([Tree.Leaf("l")], Dict.single("r", Tree.Leaf("v")))
	ok = match enc_tree(t) {
		Ok(enc) => {
			parsed : Try({ value : Tree(Str), log : List(Str) }, [Bad(Str)])
			parsed = par_tree(enc.tokens)
			enc.log == ["enc_tag:Branch", "enc_list", "enc_tag:Leaf", "enc_str", "enc_dict", "enc_key_start", "enc_str", "enc_tag:Leaf", "enc_str"] and
				match parsed {
					Ok(res) => res.value == t and res.log == ["par_tag:Branch", "par_list", "par_tag:Leaf", "par_str", "par_dict", "par_key_start", "par_str", "par_tag:Leaf", "par_str"]
					Err(_) => False
				}
		}
		Err(_) => False
	}
	ok
}

expect {
	t : Tree(U8)
	t = Tree.Branch([Tree.Leaf(1)], Dict.single(2, Tree.Leaf(3)))
	ok = match trace_encode(t) {
		Ok(enc) => {
			parsed : Try({ value : Tree(U8), log : List(Str) }, [Bad(Str)])
			parsed = trace_parse(enc.tokens)
			enc.log == ["enc_tag:Branch", "enc_list", "enc_tag:Leaf", "enc_u8", "enc_dict", "enc_key_u8", "enc_tag:Leaf", "enc_u8"] and
				match parsed {
					Ok(res) => res.value == t and res.log == ["par_tag:Branch", "par_list", "par_tag:Leaf", "par_u8", "par_dict", "par_key_u8", "par_tag:Leaf", "par_u8"]
					Err(_) => False
				}
		}
		Err(_) => False
	}
	ok
}

# mutual: mutually recursive generic nominals Expr(k) and Stmt(k)
Expr(k) := [
	Lit(k),
	Call(Stmt(k)),
].{
	encoder_for : _
	parser_for : _
	is_eq : _
}

Stmt(k) := [
	End(U8),
	Scope(Dict(k, Expr(k))),
].{
	encoder_for : _
	parser_for : _
	is_eq : _
}

enc_expr : Expr(k) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : TraceFormat -> (k, EState -> Try(EState, [Bad(Str)]))]
enc_expr = |e| trace_encode(e)

par_expr : List(Str) -> Try({ value : Expr(k), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : TraceFormat -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
par_expr = |tokens| trace_parse(tokens)

expect {
	e : Expr(Str)
	e = Expr.Call(Stmt.Scope(Dict.single("x", Expr.Lit("y"))))
	ok = match trace_encode(e) {
		Ok(enc) => {
			parsed : Try({ value : Expr(Str), log : List(Str) }, [Bad(Str)])
			parsed = trace_parse(enc.tokens)
			enc.log == ["enc_tag:Call", "enc_tag:Scope", "enc_dict", "enc_key_str", "enc_tag:Lit", "enc_str"] and
				match parsed {
					Ok(res) => res.value == e and res.log == ["par_tag:Call", "par_tag:Scope", "par_dict", "par_key_str", "par_tag:Lit", "par_str"]
					Err(_) => False
				}
		}
		Err(_) => False
	}
	ok
}

expect {
	e : Expr(Str)
	e = Expr.Call(Stmt.Scope(Dict.single("x", Expr.Lit("y"))))
	ok = match enc_expr(e) {
		Ok(enc) => {
			parsed : Try({ value : Expr(Str), log : List(Str) }, [Bad(Str)])
			parsed = par_expr(enc.tokens)
			enc.log == ["enc_tag:Call", "enc_tag:Scope", "enc_dict", "enc_key_start", "enc_str", "enc_tag:Lit", "enc_str"] and
				match parsed {
					Ok(res) => res.value == e and res.log == ["par_tag:Call", "par_tag:Scope", "par_dict", "par_key_start", "par_str", "par_tag:Lit", "par_str"]
					Err(_) => False
				}
		}
		Err(_) => False
	}
	ok
}

expect {
	e : Expr(U8)
	e = Expr.Call(Stmt.Scope(Dict.single(4, Expr.Call(Stmt.End(7)))))
	ok = match trace_encode(e) {
		Ok(enc) => {
			parsed : Try({ value : Expr(U8), log : List(Str) }, [Bad(Str)])
			parsed = trace_parse(enc.tokens)
			enc.log == ["enc_tag:Call", "enc_tag:Scope", "enc_dict", "enc_key_u8", "enc_tag:Call", "enc_tag:End", "enc_u8"] and
				match parsed {
					Ok(res) => res.value == e and res.log == ["par_tag:Call", "par_tag:Scope", "par_dict", "par_key_u8", "par_tag:Call", "par_tag:End", "par_u8"]
					Err(_) => False
				}
		}
		Err(_) => False
	}
	ok
}

# An optional field's slot and the value it holds are at one checked cursor, so
# a parser still records the field names of a record held there.
OptionalPoint := { x : I64, note ?: { text : Str } }.{
	parser_for : _
}

OptionalRecords : {
	a ?: { n : I64 },
	b ?: { c ?: { d ?: I64 } },
	e ?: (I64, { s : Str }),
	f ?: OptionalPoint,
	g : List({ h ?: { i : Bool } }),
}

parse_optional_records : Str -> Try(OptionalRecords, _)
parse_optional_records = |s| Json.parse(s)

expect {
	parsed = parse_optional_records("{\"a\":{\"n\":1},\"b\":{\"c\":{\"d\":2}},\"e\":[3,{\"s\":\"x\"}],\"f\":{\"x\":4,\"note\":{\"text\":\"y\"}},\"g\":[{\"h\":{\"i\":true}},{}]}")?
	point = parsed.?f ?? { x: 0 }
	(parsed.?a ?? { n: 0 }).n == 1 and (parsed.?e ?? (0, { s: "" })) == (3, { s: "x" }) and point.x == 4 and (point.?note ?? { text: "" }).text == "y" and parsed.g.len() == 2
}

expect {
	parsed = parse_optional_records("{\"g\":[]}")?
	(parsed.?a ?? { n: 7 }).n == 7 and parsed.g.is_empty()
}
