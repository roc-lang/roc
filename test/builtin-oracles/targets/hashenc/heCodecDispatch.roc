app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import TokenFormat
import OraclePolicy

## Out-of-order custom `parser_for` / `encoder_for` uses declared BEFORE `LaterMember` (#13477).
parse_later_rec : Str -> Try({ member : LaterMember }, [InvalidJson(Str)])
parse_later_rec = |text| Json.parse(text)

parse_later_any = |text| Json.parse(text)

LaterWrap := { member : LaterMember }.{
	parser_for : _
	encoder_for : _
	is_eq : _
}

LaterMember := [LmText(Str), LmNum(U8)].{
	parser_for = |encoding| |state|
		match Json.parse_str(encoding, state) {
			Ok(parsed) => Ok({ value: LmText(parsed.value), rest: parsed.rest })
			Err(_) =>
				match Json.parse_u8(encoding, state) {
					Ok(parsed) => Ok({ value: LmNum(parsed.value), rest: parsed.rest })
					Err(err) => Err(err)
				}
		}

	encoder_for = |encoding| |member, state|
		match member {
			LmText(text) => Str.encoder_for(encoding)(text, state)
			LmNum(num) => U8.encoder_for(encoding)(num, state)
		}

	is_eq : LaterMember, LaterMember -> Bool
	is_eq = |a, b| match (a, b) {
		(LmText(x), LmText(y)) => x == y
		(LmNum(x), LmNum(y)) => x == y
		_ => False
	}
}

## A compact custom format tracing exact Dict key routes (`enc_key_str` vs
## `enc_key_start` + item) and container dispatch (#14052, #14053, #14021).
EState : { tokens : List(Str), log : List(Str) }

PState : { tokens : List(Str), pos : U64, log : List(Str) }

peek_tok : PState -> Try(Str, [Bad(Str)])
peek_tok = |state| match state.tokens.get(state.pos) {
	Ok(tok) => Ok(tok)
	Err(_) => Err(Bad("eof"))
}

take_tok : PState -> Try({ tok : Str, rest : PState }, [Bad(Str)])
take_tok = |state| match state.tokens.get(state.pos) {
	Ok(tok) => Ok({ tok, rest: { tokens: state.tokens, pos: state.pos + 1, log: state.log } })
	Err(_) => Err(Bad("eof"))
}

add_par_log : PState, Str -> PState
add_par_log = |state, entry| { tokens: state.tokens, pos: state.pos, log: state.log.append(entry) }

RoleFmt := [Default].{
	rename_field : RoleFmt, Str -> Str
	rename_field = |_, name| name

	missing_field : RoleFmt, Str -> [Bad(Str)]
	missing_field = |_, name| Bad("missing:${name}")

	invalid_value : RoleFmt, PState -> [Bad(Str)]
	invalid_value = |_, _| Bad("invalid")

	encode_u8 : U8, EState -> Try(EState, [Bad(Str)])
	encode_u8 = |v, state| Ok({ tokens: state.tokens.append("U8(${v.to_str()})"), log: state.log.append("enc_u8") })

	encode_str : Str, EState -> Try(EState, [Bad(Str)])
	encode_str = |v, state| Ok({ tokens: state.tokens.append("S(${v})"), log: state.log.append("enc_str") })

	encode_key_start : RoleFmt, EState -> Try(EState, [Bad(Str)])
	encode_key_start = |_, state| Ok({ tokens: state.tokens, log: state.log.append("enc_key_start") })

	encode_key_str : RoleFmt, Str, EState -> Try(EState, [Bad(Str)])
	encode_key_str = |_, text, state| Ok({ tokens: state.tokens.append("KS(${text})"), log: state.log.append("enc_key_str") })

	encode_key_u8 : RoleFmt, U8, EState -> Try(EState, [Bad(Str)])
	encode_key_u8 = |_, v, state| Ok({ tokens: state.tokens.append("KU8(${v.to_str()})"), log: state.log.append("enc_key_u8") })

	encode_list : EState, U64, (EState, (EState, (EState -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])
	encode_list = |state, count, write| {
		started = { tokens: state.tokens.append("L[${count.to_str()}]"), log: state.log.append("enc_list") }
		finished = write(started, |s, write_item| write_item(s))?
		Ok({ tokens: finished.tokens.append("]L"), log: finished.log })
	}

	encode_tuple : EState, U64, (EState, (EState, (EState -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])
	encode_tuple = |state, count, write| {
		started = { tokens: state.tokens.append("T(${count.to_str()})"), log: state.log.append("enc_tuple") }
		finished = write(started, |s, write_item| write_item(s))?
		Ok({ tokens: finished.tokens.append(")T"), log: finished.log })
	}

	encode_record : EState, U64, (EState, (EState, Str, (EState -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])
	encode_record = |state, count, write| {
		started = { tokens: state.tokens.append("R{${count.to_str()}}"), log: state.log.append("enc_record") }
		finished = write(started, |s, name, write_field| write_field({ tokens: s.tokens.append("F:${name}"), log: s.log }))?
		Ok({ tokens: finished.tokens.append("}R"), log: finished.log })
	}

	encode_tag : EState, Str, U64, (EState, (EState, (EState -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])
	encode_tag = |state, tag, count, write| {
		started = { tokens: state.tokens.append("G:${tag}:${count.to_str()}"), log: state.log.append("enc_tag:${tag}") }
		finished = write(started, |s, write_payload| write_payload(s))?
		Ok({ tokens: finished.tokens.append(":G"), log: finished.log })
	}

	encode_dict : EState, U64, (EState, (EState, (EState -> Try(EState, [Bad(Str)])), (EState -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])) -> Try(EState, [Bad(Str)])
	encode_dict = |state, count, write| {
		started = { tokens: state.tokens.append("D{${count.to_str()}}"), log: state.log.append("enc_dict") }
		finished = write(started, |s, write_key, write_val| write_val(write_key(s)?))?
		Ok({ tokens: finished.tokens.append("}D"), log: finished.log })
	}

	parse_u8 : RoleFmt, PState -> Try({ value : U8, rest : PState }, [Bad(Str)])
	parse_u8 = |_, state| {
		tok = take_tok(state)?
		rest = add_par_log(tok.rest, "par_u8")
		if Str.starts_with(tok.tok, "U8(") and Str.ends_with(tok.tok, ")") {
			match U8.from_str(Str.drop_suffix(Str.drop_prefix(tok.tok, "U8("), ")")) {
				Ok(n) => Ok({ value: n, rest })
				Err(_) => Err(Bad("bad u8"))
			}
		} else {
			Err(Bad("expected u8"))
		}
	}

	parse_str : RoleFmt, PState -> Try({ value : Str, rest : PState }, [Bad(Str)])
	parse_str = |_, state| {
		tok = take_tok(state)?
		rest = add_par_log(tok.rest, "par_str")
		if Str.starts_with(tok.tok, "S(") and Str.ends_with(tok.tok, ")") {
			Ok({ value: Str.drop_suffix(Str.drop_prefix(tok.tok, "S("), ")"), rest })
		} else {
			Err(Bad("expected str"))
		}
	}

	parse_key_start : RoleFmt, PState -> Try(PState, [Bad(Str)])
	parse_key_start = |_, state| Ok(add_par_log(state, "par_key_start"))

	parse_key_str : RoleFmt, PState -> Try({ value : Str, rest : PState }, [Bad(Str)])
	parse_key_str = |_, state| {
		tok = take_tok(state)?
		rest = add_par_log(tok.rest, "par_key_str")
		if Str.starts_with(tok.tok, "KS(") and Str.ends_with(tok.tok, ")") {
			Ok({ value: Str.drop_suffix(Str.drop_prefix(tok.tok, "KS("), ")"), rest })
		} else {
			Err(Bad("expected key_str"))
		}
	}

	parse_key_u8 : RoleFmt, PState -> Try({ value : U8, rest : PState }, [Bad(Str)])
	parse_key_u8 = |_, state| {
		tok = take_tok(state)?
		rest = add_par_log(tok.rest, "par_key_u8")
		if Str.starts_with(tok.tok, "KU8(") and Str.ends_with(tok.tok, ")") {
			match U8.from_str(Str.drop_suffix(Str.drop_prefix(tok.tok, "KU8("), ")")) {
				Ok(n) => Ok({ value: n, rest })
				Err(_) => Err(Bad("bad key u8"))
			}
		} else {
			Err(Bad("expected key_u8"))
		}
	}

	parse_list_start : RoleFmt, PState -> Try([Counted({ len : U64, rest : PState }), Uncounted(PState)], [Bad(Str)])
	parse_list_start = |_, state| {
		tok = take_tok(state)?
		rest = add_par_log(tok.rest, "par_list")
		if (Str.starts_with(tok.tok, "L[") and Str.ends_with(tok.tok, "]")) Ok(Uncounted(rest)) else Err(Bad("expected list"))
	}

	parse_list_next : RoleFmt, PState -> Try([Item(PState), Done(PState)], [Bad(Str)])
	parse_list_next = |_, state|
		if (peek_tok(state)? == "]L") Ok(Done(take_tok(state)?.rest)) else Ok(Item(state))

	parse_list_after_item : RoleFmt, PState -> Try([Continue(PState), Done(PState)], [Bad(Str)])
	parse_list_after_item = |_, state|
		if (peek_tok(state)? == "]L") Ok(Done(take_tok(state)?.rest)) else Ok(Continue(state))

	parse_tuple_start : RoleFmt, PState, U64 -> Try(PState, [Bad(Str)])
	parse_tuple_start = |_, state, expected_len| {
		tok = take_tok(state)?
		if (tok.tok == "T(${expected_len.to_str()})") Ok(add_par_log(tok.rest, "par_tuple")) else Err(Bad("expected tuple"))
	}

	parse_tuple_next : RoleFmt, PState, U64, U64 -> Try(PState, [Bad(Str)])
	parse_tuple_next = |_, state, _, _| Ok(state)

	parse_tuple_end : RoleFmt, PState, U64 -> Try(PState, [Bad(Str)])
	parse_tuple_end = |_, state, _| {
		tok = take_tok(state)?
		if (tok.tok == ")T") Ok(tok.rest) else Err(Bad("expected tuple end"))
	}

	parse_record_start : RoleFmt, PState -> Try([Counted({ len : U64, rest : PState }), Uncounted(PState)], [Bad(Str)])
	parse_record_start = |_, state| {
		tok = take_tok(state)?
		if (Str.starts_with(tok.tok, "R{") and Str.ends_with(tok.tok, "}")) Ok(Uncounted(add_par_log(tok.rest, "par_record"))) else Err(Bad("expected record"))
	}

	parse_record_field : RoleFmt,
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
		tok = take_tok(state)?
		if tok.tok == "}R" {
			Ok(Done(tok.rest))
		} else if Str.starts_with(tok.tok, "F:") {
			Ok(TryField({ name: Str.drop_prefix(tok.tok, "F:"), rest: tok.rest }))
		} else {
			Err(Bad("expected field"))
		}
	}

	parse_record_after_field : RoleFmt, PState -> Try([Continue(PState), Done(PState)], [Bad(Str)])
	parse_record_after_field = |_, state|
		if (peek_tok(state)? == "}R") Ok(Done(take_tok(state)?.rest)) else Ok(Continue(state))

	skip_record_field : RoleFmt, PState -> Try(PState, [Bad(Str)])
	skip_record_field = |_, _| Err(Bad("skip"))

	parse_dict_start : RoleFmt, PState -> Try([Counted({ len : U64, rest : PState }), Uncounted(PState)], [Bad(Str)])
	parse_dict_start = |_, state| {
		tok = take_tok(state)?
		if (Str.starts_with(tok.tok, "D{") and Str.ends_with(tok.tok, "}")) Ok(Uncounted(add_par_log(tok.rest, "par_dict"))) else Err(Bad("expected dict"))
	}

	parse_dict_next : RoleFmt, PState -> Try([Entry(PState), Done(PState)], [Bad(Str)])
	parse_dict_next = |_, state|
		if (peek_tok(state)? == "}D") Ok(Done(take_tok(state)?.rest)) else Ok(Entry(state))

	parse_dict_after_key : RoleFmt, PState -> Try(PState, [Bad(Str)])
	parse_dict_after_key = |_, state| Ok(state)

	parse_dict_after_entry : RoleFmt, PState -> Try([Continue(PState), Done(PState)], [Bad(Str)])
	parse_dict_after_entry = |_, state|
		if (peek_tok(state)? == "}D") Ok(Done(take_tok(state)?.rest)) else Ok(Continue(state))

	parse_tag_union : RoleFmt, Encoding.ParseTagUnionSpec(a, RoleFmt, PState, [Bad(Str)]), PState -> Try({ value : a, rest : PState }, [Bad(Str)])
	parse_tag_union = |encoding, spec, state| {
		tok = take_tok(state)?
		if Str.starts_with(tok.tok, "G:") {
			match Str.split_on(Str.drop_prefix(tok.tok, "G:"), ":") {
				[tag_name, _] => {
					logged = add_par_log(tok.rest, "par_tag:${tag_name}")
					parsed = Encoding.ParseTagUnionSpec.parse(
						spec,
						{
							tag: tag_name,
							encoding,
							state: logged,
							start_payloads: |s, _| Ok(s),
							next_payload: |s, _, _| Ok(s),
							finish_payloads: |s, _| Ok(s),
							missing: Bad("missing tag"),
						},
					)?
					end_tok = take_tok(parsed.rest)?
					if (end_tok.tok == ":G") Ok({ value: parsed.value, rest: end_tok.rest }) else Err(Bad("expected :G"))
				}
				_ => Err(Bad("bad tag"))
			}
		} else {
			Err(Bad("expected tag"))
		}
	}
}

role_encode : a -> Try(EState, [Bad(Str)])
	where [a.encoder_for : RoleFmt -> (a, EState -> Try(EState, [Bad(Str)]))]
role_encode = |value| {
	Shape : a
	Shape.encoder_for(RoleFmt.Default)(value, { tokens: [], log: [] })
}

role_parse : List(Str) -> Try({ value : a, log : List(Str) }, [Bad(Str)])
	where [a.parser_for : RoleFmt -> (PState -> Try({ value : a, rest : PState }, [Bad(Str)]))]
role_parse = |tokens| {
	Shape : a
	parsed = Shape.parser_for(RoleFmt.Default)({ tokens, pos: 0, log: [] })?
	Ok({ value: parsed.value, log: parsed.rest.log })
}

## Exact procedure alias (`callable_binding`) forwarding constraint dictionaries (#14053).
wrap_role_parse_impl : RoleFmt -> (PState -> Try({ value : WrapRole(a), rest : PState }, [Bad(Str)]))
	where [a.parser_for : RoleFmt -> (PState -> Try({ value : a, rest : PState }, [Bad(Str)]))]
wrap_role_parse_impl = |fmt| |state| {
	Shape : a
	parsed = Shape.parser_for(fmt)(state)?
	Ok({ value: WrapRole.WrapRole(parsed.value), rest: parsed.rest })
}

wrap_role_parse_fwd : RoleFmt -> (PState -> Try({ value : WrapRole(a), rest : PState }, [Bad(Str)]))
	where [a.parser_for : RoleFmt -> (PState -> Try({ value : a, rest : PState }, [Bad(Str)]))]
wrap_role_parse_fwd = wrap_role_parse_impl

wrap_role_enc_impl : RoleFmt -> (WrapRole(a), EState -> Try(EState, [Bad(Str)]))
	where [a.encoder_for : RoleFmt -> (a, EState -> Try(EState, [Bad(Str)]))]
wrap_role_enc_impl = |fmt| |WrapRole.WrapRole(inner), state| {
	Shape : a
	Shape.encoder_for(fmt)(inner, state)
}

wrap_role_enc_fwd : RoleFmt -> (WrapRole(a), EState -> Try(EState, [Bad(Str)]))
	where [a.encoder_for : RoleFmt -> (a, EState -> Try(EState, [Bad(Str)]))]
wrap_role_enc_fwd = wrap_role_enc_impl

WrapRole(a) := [WrapRole(a)].{
	parser_for = wrap_role_parse_fwd
	encoder_for = wrap_role_enc_fwd
	is_eq : _
}

AliasKey(k) : k

EnumKey := [EkA, EkB].{
	is_eq : _
	to_hash : _
	encoder_for : _
	parser_for : _
}

BothDicts(k) : { concrete : Dict(Str, U8), forwarded : Dict(k, U8) }

PhantomDict(p, k) := { label : Str, d : Dict(k, U8) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}

RoleTree(k) := [RtLeaf(k), RtBranch(List(RoleTree(k)), Dict(k, RoleTree(k)))].{
	encoder_for : _
	parser_for : _
	is_eq : _
}

enc_both_inline : Dict(k, U8) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : RoleFmt -> (k, EState -> Try(EState, [Bad(Str)]))]
enc_both_inline = |d| role_encode({ concrete: Dict.single("c", 1.U8), forwarded: d })

par_both_inline : List(Str) -> Try({ value : { concrete : Dict(Str, U8), forwarded : Dict(k, U8) }, log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : RoleFmt -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
par_both_inline = |tokens| {
	parsed = role_parse(tokens)?
	rec = parsed.value
	concrete : Dict(Str, U8)
	concrete = rec.concrete
	forwarded : Dict(k, U8)
	forwarded = rec.forwarded
	Ok({ value: { concrete, forwarded }, log: parsed.log })
}

enc_both : BothDicts(k) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : RoleFmt -> (k, EState -> Try(EState, [Bad(Str)]))]
enc_both = |v| role_encode(v)

par_both : List(Str) -> Try({ value : BothDicts(k), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : RoleFmt -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
par_both = |tokens| role_parse(tokens)

enc_wrapped_dict : WrapRole(Dict(AliasKey(k), U8)) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : RoleFmt -> (k, EState -> Try(EState, [Bad(Str)]))]
enc_wrapped_dict = |v| role_encode(v)

par_wrapped_dict : List(Str) -> Try({ value : WrapRole(Dict(AliasKey(k), U8)), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : RoleFmt -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
par_wrapped_dict = |tokens| role_parse(tokens)

enc_phantom : PhantomDict(p, k) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : RoleFmt -> (k, EState -> Try(EState, [Bad(Str)]))]
enc_phantom = |v| role_encode(v)

par_phantom : List(Str) -> Try({ value : PhantomDict(p, k), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : RoleFmt -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
par_phantom = |tokens| role_parse(tokens)

enc_tree : RoleTree(k) -> Try(EState, [Bad(Str)])
	where [k.encoder_for : RoleFmt -> (k, EState -> Try(EState, [Bad(Str)]))]
enc_tree = |t| role_encode(t)

par_tree : List(Str) -> Try({ value : RoleTree(k), log : List(Str) }, [Bad(Str)])
	where [
		k.parser_for : RoleFmt -> (PState -> Try({ value : k, rest : PState }, [Bad(Str)])),
		k.is_eq : k, k -> Bool,
		k.to_hash : k, Hasher -> Hasher,
	]
par_tree = |tokens| role_parse(tokens)

## 264-tag nominal union exercising >256-tag `is_eq`, `encoder_for`, and `parser_for` (RM+D #4).
Tag264 := [
	T000,
	T001,
	T002,
	T003,
	T004,
	T005,
	T006,
	T007,
	T008,
	T009,
	T010,
	T011,
	T012,
	T013,
	T014,
	T015,
	T016,
	T017,
	T018,
	T019,
	T020,
	T021,
	T022,
	T023,
	T024,
	T025,
	T026,
	T027,
	T028,
	T029,
	T030,
	T031,
	T032,
	T033,
	T034,
	T035,
	T036,
	T037,
	T038,
	T039,
	T040,
	T041,
	T042,
	T043,
	T044,
	T045,
	T046,
	T047,
	T048,
	T049,
	T050,
	T051,
	T052,
	T053,
	T054,
	T055,
	T056,
	T057,
	T058,
	T059,
	T060,
	T061,
	T062,
	T063,
	T064,
	T065,
	T066,
	T067,
	T068,
	T069,
	T070,
	T071,
	T072,
	T073,
	T074,
	T075,
	T076,
	T077,
	T078,
	T079,
	T080,
	T081,
	T082,
	T083,
	T084,
	T085,
	T086,
	T087,
	T088,
	T089,
	T090,
	T091,
	T092,
	T093,
	T094,
	T095,
	T096,
	T097,
	T098,
	T099,
	T100,
	T101,
	T102,
	T103,
	T104,
	T105,
	T106,
	T107,
	T108,
	T109,
	T110,
	T111,
	T112,
	T113,
	T114,
	T115,
	T116,
	T117,
	T118,
	T119,
	T120,
	T121,
	T122,
	T123,
	T124,
	T125,
	T126,
	T127,
	T128,
	T129,
	T130,
	T131,
	T132,
	T133,
	T134,
	T135,
	T136,
	T137,
	T138,
	T139,
	T140,
	T141,
	T142,
	T143,
	T144,
	T145,
	T146,
	T147,
	T148,
	T149,
	T150,
	T151,
	T152,
	T153,
	T154,
	T155,
	T156,
	T157,
	T158,
	T159,
	T160,
	T161,
	T162,
	T163,
	T164,
	T165,
	T166,
	T167,
	T168,
	T169,
	T170,
	T171,
	T172,
	T173,
	T174,
	T175,
	T176,
	T177,
	T178,
	T179,
	T180,
	T181,
	T182,
	T183,
	T184,
	T185,
	T186,
	T187,
	T188,
	T189,
	T190,
	T191,
	T192,
	T193,
	T194,
	T195,
	T196,
	T197,
	T198,
	T199,
	T200,
	T201,
	T202,
	T203,
	T204,
	T205,
	T206,
	T207,
	T208,
	T209,
	T210,
	T211,
	T212,
	T213,
	T214,
	T215,
	T216,
	T217,
	T218,
	T219,
	T220,
	T221,
	T222,
	T223,
	T224,
	T225,
	T226,
	T227,
	T228,
	T229,
	T230,
	T231,
	T232,
	T233,
	T234,
	T235,
	T236,
	T237,
	T238,
	T239,
	T240,
	T241,
	T242,
	T243,
	T244,
	T245,
	T246,
	T247,
	T248,
	T249,
	T250,
	T251,
	T252,
	T253,
	T254,
	T255,
	T256,
	T257,
	T258,
	T259,
	T260,
	T261,
	T262,
	T263,
].{
	is_eq : _
	encoder_for : _
	parser_for : _
}

pick_264 : U64 -> Tag264
pick_264 = |n| match n % 8 {
	0 => T000
	1 => T001
	2 => T127
	3 => T128
	4 => T255
	5 => T256
	6 => T260
	_ => T263
}

## Mixed-payload nested tag unions with unwritten tail/inter-field padding (RM+D #4).
PaddedRec : { hi : U64, lo : U8 }

PaddedInner : [InnerSmall(U8), InnerWide(U64, U16, U8)]

PaddedOuter : [Tiny(U8), Pair(PaddedRec, PaddedInner), Big(U64, U64, U8)]

mk_padded_clean : U64, U8, U64 -> PaddedOuter
mk_padded_clean = |hi, lo, kind| match kind % 3 {
	0 => Tiny(lo)
	1 => Pair({ hi, lo }, InnerSmall(lo))
	_ => Big(hi, hi.bitwise_xor(0xA5A5A5A5A5A5A5A5), lo)
}

mk_padded_dirty : U64, U64, U8, U64 -> PaddedOuter
mk_padded_dirty = |a, b, lo, kind| {
	# Seed stack/union payload space with runtime `a` and `b` bytes before building the smaller variant.
	first : PaddedOuter
	first = if (a % 2 == 0) Big(a, b, a.to_u8_wrap()) else Pair({ hi: a, lo: b.to_u8_wrap() }, InnerWide(a, b.to_u16_wrap(), 0xFF))
	kept = match first {
		Big(x, y, _) => x.bitwise_xor(y)
		Pair(r, _) => r.hi
		Tiny(z) => z.to_u64()
	}
	match kind % 3 {
		0 => Tiny(lo)
		1 => Pair({ hi: a, lo }, InnerSmall(lo))
		_ => Big(a, a.bitwise_xor(0xA5A5A5A5A5A5A5A5), if (kept == 0 and lo == 0) 0 else lo)
	}
}

check_dispatch_hardening! : U64, U64, Str => {}
check_dispatch_hardening! = |a, b, s| {
	# 1. Local procedure (.local_proc) & callable binding (.callable_binding) forwarding (#14053).
	local_enc : (Dict(Str, U8), Dict(U8, U8)) -> Try(EState, [Bad(Str)])
	local_enc = |v| role_encode(v)
	local_par : List(Str) -> Try({ value : (Dict(Str, U8), Dict(U8, U8)), log : List(Str) }, [Bad(Str)])
	local_par = |toks| role_parse(toks)
	local_both : Dict(k, U8) -> Try(EState, [Bad(Str)])
		where [k.encoder_for : RoleFmt -> (k, EState -> Try(EState, [Bad(Str)]))]
	local_both = |d| role_encode({ concrete: Dict.single("c", 1.U8), forwarded: d })
	proc_alias = role_encode
	match local_both(Dict.single(s, 2.U8)) {
		Ok(enc) => if enc.log != ["enc_record", "enc_dict", "enc_key_str", "enc_u8", "enc_dict", "enc_key_start", "enc_str", "enc_u8"] {
			crash "local_both encode log wrong: ${Str.inspect(enc.log)}"
		} else {}
		Err(e) => crash "local_both failed: ${Str.inspect(e)}"
	}

	# 2. Multi-Dict role-cursor checks (#14052).
	fwd_str = Dict.single(s, 2.U8)
	both_str : BothDicts(Str)
	both_str = { concrete: Dict.single("c", 1), forwarded: fwd_str }
	match (enc_both_inline(fwd_str), enc_both(both_str)) {
		(Ok(enc), Ok(enc_alias)) => {
			if enc.log != ["enc_record", "enc_dict", "enc_key_str", "enc_u8", "enc_dict", "enc_key_start", "enc_str", "enc_u8"] {
				crash "multi-Dict inline encode log wrong for BothDicts(Str): ${Str.inspect(enc.log)}"
			}
			if enc_alias.log != ["enc_record", "enc_dict", "enc_key_str", "enc_u8", "enc_dict", "enc_key_str", "enc_u8"] {
				crash "multi-Dict alias encode log wrong for BothDicts(Str): ${Str.inspect(enc_alias.log)}"
			}
			collapsed_log = ["enc_record", "enc_dict", "enc_key_str", "enc_u8", "enc_dict", "enc_key_str", "enc_u8"]
			if collapsed_log == enc.log {
				crash "collapsed key route went undetected"
			}
			Star.mark!("mutant:collapsed key route")
			parsed : Try({ value : { concrete : Dict(Str, U8), forwarded : Dict(Str, U8) }, log : List(Str) }, [Bad(Str)])
			parsed = par_both_inline(enc.tokens)
			parsed_alias : Try({ value : BothDicts(Str), log : List(Str) }, [Bad(Str)])
			parsed_alias = par_both(enc_alias.tokens)
			match (parsed, parsed_alias) {
				(Ok(res), Ok(res_a)) if res.value == both_str and res.log == ["par_record", "par_dict", "par_key_str", "par_u8", "par_dict", "par_key_start", "par_str", "par_u8"] and res_a.value == both_str => {}
				other => crash "multi-Dict parse failed for BothDicts(Str): ${Str.inspect(other)}"
			}
		}
		other => crash "enc_both(Str) failed: ${Str.inspect(other)}"
	}

	both_u8 : BothDicts(U8)
	both_u8 = { concrete: Dict.single("c", 1), forwarded: Dict.single(a.to_u8_wrap(), 2) }
	match enc_both(both_u8) {
		Ok(enc) => {
			if enc.log != ["enc_record", "enc_dict", "enc_key_str", "enc_u8", "enc_dict", "enc_key_u8", "enc_u8"] {
				crash "multi-Dict encode log wrong for BothDicts(U8): ${Str.inspect(enc.log)}"
			}
			parsed : Try({ value : BothDicts(U8), log : List(Str) }, [Bad(Str)])
			parsed = par_both(enc.tokens)
			match parsed {
				Ok(res) if res.value == both_u8 => {}
				other => crash "multi-Dict parse failed for BothDicts(U8): ${Str.inspect(other)}"
			}
		}
		Err(e) => crash "enc_both(U8) failed: ${Str.inspect(e)}"
	}

	# Forwarded Dict(k, U8) inside WrapRole via callable_binding + local_proc at EnumKey and Str.
	ek = if (a % 2 == 0) EnumKey.EkA else EnumKey.EkB
	ek_name = if (a % 2 == 0) "EkA" else "EkB"
	wrapped_enum : WrapRole(Dict(EnumKey, U8))
	wrapped_enum = WrapRole(Dict.single(ek, b.to_u8_wrap()))
	match (enc_wrapped_dict(wrapped_enum), proc_alias(wrapped_enum)) {
		(Ok(enc), Ok(enc2)) if enc.tokens == enc2.tokens and enc.log == ["enc_dict", "enc_key_start", "enc_tag:${ek_name}", "enc_u8"] => {
			parsed : Try({ value : WrapRole(Dict(EnumKey, U8)), log : List(Str) }, [Bad(Str)])
			parsed = par_wrapped_dict(enc.tokens)
			match parsed {
				Ok(res) if res.value == wrapped_enum and res.log == ["par_dict", "par_key_start", "par_tag:${ek_name}", "par_u8"] => {}
				other => crash "wrapped EnumKey dict parse failed: ${Str.inspect(other)}"
			}
		}
		other => crash "wrapped EnumKey dict encode failed: ${Str.inspect(other)}"
	}

	# Local generic procedure forwarding constraints on Tuple (Dict(k, U8), Dict(Str, U8)).
	local_pair : (Dict(Str, U8), Dict(U8, U8))
	local_pair = (Dict.single(s, 3), Dict.single(b.to_u8_wrap(), 4))
	match local_enc(local_pair) {
		Ok(enc) => {
			parsed : Try({ value : (Dict(Str, U8), Dict(U8, U8)), log : List(Str) }, [Bad(Str)])
			parsed = local_par(enc.tokens)
			match parsed {
				Ok(res) if res.value == local_pair => {}
				other => crash "local_proc roundtrip failed: ${Str.inspect(other)}"
			}
		}
		Err(e) => crash "local_enc failed: ${Str.inspect(e)}"
	}

	# Recursive generic nominal RoleTree(k) forwarded vs concrete.
	tree_val : RoleTree(Str)
	tree_val = RtBranch([RtLeaf("leaf")], Dict.single("k", RtLeaf(s)))
	match enc_tree(tree_val) {
		Ok(enc) => {
			if enc.log != ["enc_tag:RtBranch", "enc_list", "enc_tag:RtLeaf", "enc_str", "enc_dict", "enc_key_start", "enc_str", "enc_tag:RtLeaf", "enc_str"] {
				crash "RoleTree forwarded log wrong: ${Str.inspect(enc.log)}"
			}
			parsed : Try({ value : RoleTree(Str), log : List(Str) }, [Bad(Str)])
			parsed = par_tree(enc.tokens)
			match parsed {
				Ok(res) if res.value == tree_val => {}
				other => crash "RoleTree forwarded parse failed: ${Str.inspect(other)}"
			}
		}
		Err(e) => crash "enc_tree failed: ${Str.inspect(e)}"
	}

	# 3. Phantom-nominal role-cursor checks (#14021).
	ph1 : PhantomDict(Str, Str)
	ph1 = PhantomDict.{ label: s, d: Dict.single("p", 9) }
	ph2 : PhantomDict([PhA, PhB], U8)
	ph2 = PhantomDict.{ label: "b", d: Dict.single(a.to_u8_wrap(), 5) }
	match (enc_phantom(ph1), enc_phantom(ph2)) {
		(Ok(e1), Ok(e2)) => {
			p1 : Try({ value : PhantomDict(Str, Str), log : List(Str) }, [Bad(Str)])
			p1 = par_phantom(e1.tokens)
			p2 : Try({ value : PhantomDict([PhA, PhB], U8), log : List(Str) }, [Bad(Str)])
			p2 = par_phantom(e2.tokens)
			match (p1, p2) {
				(Ok(r1), Ok(r2)) if r1.value == ph1 and r2.value == ph2 => {}
				other => crash "PhantomDict RoleFmt parse failed: ${Str.inspect(other)}"
			}
		}
		other => crash "PhantomDict RoleFmt encode failed: ${Str.inspect(other)}"
	}
	ph_json : Try(PhantomDict({ unused : U64 }, U8), _)
	ph_json = Json.parse(Json.to_str(PhantomDict.{ label: s, d: Dict.single(a.to_u8_wrap(), 11) }))
	if ph_json != Ok(PhantomDict.{ label: s, d: Dict.single(a.to_u8_wrap(), 11) }) {
		crash "PhantomDict Json roundtrip failed: ${Str.inspect(ph_json)}"
	}
	Star.mark!("role cursor forwarding")

	# 4. Out-of-order parser_for (#13477).
	lm1 = LaterMember.LmText(s)
	lm2 = LaterMember.LmNum(a.to_u8_wrap())
	if parse_later_rec(Json.to_str({ member: lm1 })) != Ok({ member: lm1 }) or parse_later_rec(Json.to_str({ member: lm2 })) != Ok({ member: lm2 }) {
		crash "out-of-order parse_later_rec failed"
	}
	later_any_res : Try(List(LaterMember), _)
	later_any_res = parse_later_any(Json.to_str([lm1, lm2]))
	later_wrap_res : Try(LaterWrap, _)
	later_wrap_res = Json.parse(Json.to_str(LaterWrap.{ member: lm1 }))
	if later_any_res != Ok([lm1, lm2]) or later_wrap_res != Ok(LaterWrap.{ member: lm1 }) {
		crash "out-of-order generic/wrapper parser_for failed"
	}
	Star.mark!("out-of-order parser_for")

	# 5. 264+ tag `is_eq` and JSON roundtrip (RM+D #4).
	t1 = pick_264(a)
	t2 = pick_264(b)
	if (t1 == t2) != (a % 8 == b % 8) or t1 != pick_264(a) {
		crash "Tag264 is_eq disagreed with tag index"
	}
	t264_back : Try(Tag264, _)
	t264_back = Json.parse(Json.to_str(t1))
	if t264_back != Ok(t1) {
		crash "Tag264 JSON roundtrip failed: ${Str.inspect(t264_back)}"
	}
	Star.mark!("264+ tag is_eq")

	# 6. Tail-padding structural `==` on mixed-payload nested tag unions (RM+D #4).
	lo = b.to_u8_wrap()
	for kind in [0.U64, 1, 2] {
		clean = mk_padded_clean(a, lo, kind)
		dirty = mk_padded_dirty(a, b, lo, kind)
		diff = mk_padded_clean(a, lo.plus_wrap(1), kind)
		if clean != dirty or dirty != clean or clean == diff {
			crash "tail-padding structural == failed at kind=${kind.to_str()}: clean=${Str.inspect(clean)}, dirty=${Str.inspect(dirty)}"
		}
	}
	Star.mark!("tail-padding structural eq")
}

## The format protocol behind `encode` and `decode` on Str, Bool, every
## numeric type, and `List.decode`, driven through a custom format
## (TokenFormat). Each `encode` must return exactly the result of the format
## method named for its type, so the token carries that method's prefix and
## the value's own text. Each `decode` must return the format method's value
## and remaining source unchanged; `List.decode` must decode every item with
## the item type's own `decode`. The dispatch adds no allocation of its own,
## and decoding leaves a shared source list unchanged.
Input : { a : U64, b : U64, text : List(U8), items : List(U8), sliced : Bool }

wide : U64, U64 -> U128
wide = |high, low| high.to_u128().shl_wrap(64).bitwise_or(low.to_u128())

## Finite floats only: their text must decode back to the same value.
finite32 : U64 -> F32
finite32 = |a| {
	f = F32.from_bits(a.to_u32_wrap())
	if (f.is_nan() or f.is_infinite()) F32.from_bits(a.to_u32_wrap().bitwise_and(0x807FFFFF)) else f
}

finite64 : U64 -> F64
finite64 = |a| {
	f = F64.from_bits(a)
	if (f.is_nan() or f.is_infinite()) F64.from_bits(a.bitwise_and(0x800FFFFFFFFFFFFF)) else f
}

judge_encoded : Str, Try(Str, [Refused]) -> Bool
judge_encoded = |expected, actual| actual == Ok(expected)

judge_decoded : Try(a, [Empty]), List(Str), (Try(a, [Empty]), List(Str)) -> Bool where [a.is_eq : a, a -> Bool]
judge_decoded = |value, rest, (got, got_rest)| got == value and got_rest == rest

## The source a decode starts from: the token, then a tail that must remain.
source : Bool, List(Str) -> List(Str)
source = |sliced, tokens| {
	full = tokens.append("tail")
	if (sliced) ["junk"].concat(full).drop_first(1) else full
}

budget_ok : Star.Stats, U64 -> Bool
budget_ok = |stats, calls|
	stats.exit_live_allocs <= stats.entry_live_allocs + calls
		and OraclePolicy.lss_ok((stats.allocs + stats.reallocs <= calls and stats.requested_bytes <= calls * 256 + 128))

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.text.len() > 64 or input.items.len() > 32 {
		return Fuzz.reject
	}
	a = input.a
	b = input.b
	fmt = TokenFormat.Plain
	tail = ["tail"]

	# U8
	v_u8 = a.to_u8_wrap()
	token_u8 = "u8:${v_u8.to_str()}"
	enc_u8 = Star.measure!("encode U8", || v_u8.encode(fmt))
	if !judge_encoded(token_u8, enc_u8.value) or !budget_ok(enc_u8.stats, 3) {
		crash "U8.encode returned ${Str.inspect(enc_u8.value)} with ${Str.inspect(enc_u8.stats)}, expected ${token_u8}"
	}
	src_u8 = source(input.sliced, [token_u8])
	snap_u8 = src_u8.map(|s| s.to_utf8())
	dec_u8 = Star.measure!("decode U8", || U8.decode(src_u8, fmt))
	if !judge_decoded(Ok(v_u8), tail, dec_u8.value) or !budget_ok(dec_u8.stats, 0) {
		crash "U8.decode returned ${Str.inspect(dec_u8.value)} with ${Str.inspect(dec_u8.stats)}"
	}
	if src_u8.map(|s| s.to_utf8()) != snap_u8 {
		crash "U8.decode changed its shared source"
	}
	if judge_encoded(token_u8, TokenFormat.encode_i8(fmt, a.to_i8_wrap())) {
		crash "U8: dispatch to encode_i8 went undetected"
	}
	if TokenFormat.decode_i8(fmt, src_u8).0.is_ok() {
		crash "U8: dispatch to decode_i8 went undetected"
	}
	if judge_decoded(Ok(v_u8), tail, (Ok(v_u8), src_u8)) {
		crash "U8: an unadvanced source went undetected"
	}

	# I8
	v_i8 = a.to_i8_wrap()
	token_i8 = "i8:${v_i8.to_str()}"
	enc_i8 = Star.measure!("encode I8", || v_i8.encode(fmt))
	if !judge_encoded(token_i8, enc_i8.value) or !budget_ok(enc_i8.stats, 3) {
		crash "I8.encode returned ${Str.inspect(enc_i8.value)} with ${Str.inspect(enc_i8.stats)}, expected ${token_i8}"
	}
	src_i8 = source(input.sliced, [token_i8])
	snap_i8 = src_i8.map(|s| s.to_utf8())
	dec_i8 = Star.measure!("decode I8", || I8.decode(src_i8, fmt))
	if !judge_decoded(Ok(v_i8), tail, dec_i8.value) or !budget_ok(dec_i8.stats, 0) {
		crash "I8.decode returned ${Str.inspect(dec_i8.value)} with ${Str.inspect(dec_i8.stats)}"
	}
	if src_i8.map(|s| s.to_utf8()) != snap_i8 {
		crash "I8.decode changed its shared source"
	}
	if judge_encoded(token_i8, TokenFormat.encode_u16(fmt, a.to_u16_wrap())) {
		crash "I8: dispatch to encode_u16 went undetected"
	}
	if TokenFormat.decode_u16(fmt, src_i8).0.is_ok() {
		crash "I8: dispatch to decode_u16 went undetected"
	}
	if judge_decoded(Ok(v_i8), tail, (Ok(v_i8), src_i8)) {
		crash "I8: an unadvanced source went undetected"
	}

	# U16
	v_u16 = a.to_u16_wrap()
	token_u16 = "u16:${v_u16.to_str()}"
	enc_u16 = Star.measure!("encode U16", || v_u16.encode(fmt))
	if !judge_encoded(token_u16, enc_u16.value) or !budget_ok(enc_u16.stats, 3) {
		crash "U16.encode returned ${Str.inspect(enc_u16.value)} with ${Str.inspect(enc_u16.stats)}, expected ${token_u16}"
	}
	src_u16 = source(input.sliced, [token_u16])
	snap_u16 = src_u16.map(|s| s.to_utf8())
	dec_u16 = Star.measure!("decode U16", || U16.decode(src_u16, fmt))
	if !judge_decoded(Ok(v_u16), tail, dec_u16.value) or !budget_ok(dec_u16.stats, 0) {
		crash "U16.decode returned ${Str.inspect(dec_u16.value)} with ${Str.inspect(dec_u16.stats)}"
	}
	if src_u16.map(|s| s.to_utf8()) != snap_u16 {
		crash "U16.decode changed its shared source"
	}
	if judge_encoded(token_u16, TokenFormat.encode_i16(fmt, a.to_i16_wrap())) {
		crash "U16: dispatch to encode_i16 went undetected"
	}
	if TokenFormat.decode_i16(fmt, src_u16).0.is_ok() {
		crash "U16: dispatch to decode_i16 went undetected"
	}
	if judge_decoded(Ok(v_u16), tail, (Ok(v_u16), src_u16)) {
		crash "U16: an unadvanced source went undetected"
	}

	# I16
	v_i16 = a.to_i16_wrap()
	token_i16 = "i16:${v_i16.to_str()}"
	enc_i16 = Star.measure!("encode I16", || v_i16.encode(fmt))
	if !judge_encoded(token_i16, enc_i16.value) or !budget_ok(enc_i16.stats, 3) {
		crash "I16.encode returned ${Str.inspect(enc_i16.value)} with ${Str.inspect(enc_i16.stats)}, expected ${token_i16}"
	}
	src_i16 = source(input.sliced, [token_i16])
	snap_i16 = src_i16.map(|s| s.to_utf8())
	dec_i16 = Star.measure!("decode I16", || I16.decode(src_i16, fmt))
	if !judge_decoded(Ok(v_i16), tail, dec_i16.value) or !budget_ok(dec_i16.stats, 0) {
		crash "I16.decode returned ${Str.inspect(dec_i16.value)} with ${Str.inspect(dec_i16.stats)}"
	}
	if src_i16.map(|s| s.to_utf8()) != snap_i16 {
		crash "I16.decode changed its shared source"
	}
	if judge_encoded(token_i16, TokenFormat.encode_u32(fmt, a.to_u32_wrap())) {
		crash "I16: dispatch to encode_u32 went undetected"
	}
	if TokenFormat.decode_u32(fmt, src_i16).0.is_ok() {
		crash "I16: dispatch to decode_u32 went undetected"
	}
	if judge_decoded(Ok(v_i16), tail, (Ok(v_i16), src_i16)) {
		crash "I16: an unadvanced source went undetected"
	}

	# U32
	v_u32 = a.to_u32_wrap()
	token_u32 = "u32:${v_u32.to_str()}"
	enc_u32 = Star.measure!("encode U32", || v_u32.encode(fmt))
	if !judge_encoded(token_u32, enc_u32.value) or !budget_ok(enc_u32.stats, 3) {
		crash "U32.encode returned ${Str.inspect(enc_u32.value)} with ${Str.inspect(enc_u32.stats)}, expected ${token_u32}"
	}
	src_u32 = source(input.sliced, [token_u32])
	snap_u32 = src_u32.map(|s| s.to_utf8())
	dec_u32 = Star.measure!("decode U32", || U32.decode(src_u32, fmt))
	if !judge_decoded(Ok(v_u32), tail, dec_u32.value) or !budget_ok(dec_u32.stats, 0) {
		crash "U32.decode returned ${Str.inspect(dec_u32.value)} with ${Str.inspect(dec_u32.stats)}"
	}
	if src_u32.map(|s| s.to_utf8()) != snap_u32 {
		crash "U32.decode changed its shared source"
	}
	if judge_encoded(token_u32, TokenFormat.encode_i32(fmt, a.to_i32_wrap())) {
		crash "U32: dispatch to encode_i32 went undetected"
	}
	if TokenFormat.decode_i32(fmt, src_u32).0.is_ok() {
		crash "U32: dispatch to decode_i32 went undetected"
	}
	if judge_decoded(Ok(v_u32), tail, (Ok(v_u32), src_u32)) {
		crash "U32: an unadvanced source went undetected"
	}

	# I32
	v_i32 = a.to_i32_wrap()
	token_i32 = "i32:${v_i32.to_str()}"
	enc_i32 = Star.measure!("encode I32", || v_i32.encode(fmt))
	if !judge_encoded(token_i32, enc_i32.value) or !budget_ok(enc_i32.stats, 3) {
		crash "I32.encode returned ${Str.inspect(enc_i32.value)} with ${Str.inspect(enc_i32.stats)}, expected ${token_i32}"
	}
	src_i32 = source(input.sliced, [token_i32])
	snap_i32 = src_i32.map(|s| s.to_utf8())
	dec_i32 = Star.measure!("decode I32", || I32.decode(src_i32, fmt))
	if !judge_decoded(Ok(v_i32), tail, dec_i32.value) or !budget_ok(dec_i32.stats, 0) {
		crash "I32.decode returned ${Str.inspect(dec_i32.value)} with ${Str.inspect(dec_i32.stats)}"
	}
	if src_i32.map(|s| s.to_utf8()) != snap_i32 {
		crash "I32.decode changed its shared source"
	}
	if judge_encoded(token_i32, TokenFormat.encode_u64(fmt, a)) {
		crash "I32: dispatch to encode_u64 went undetected"
	}
	if TokenFormat.decode_u64(fmt, src_i32).0.is_ok() {
		crash "I32: dispatch to decode_u64 went undetected"
	}
	if judge_decoded(Ok(v_i32), tail, (Ok(v_i32), src_i32)) {
		crash "I32: an unadvanced source went undetected"
	}

	# U64
	v_u64 = a
	token_u64 = "u64:${v_u64.to_str()}"
	enc_u64 = Star.measure!("encode U64", || v_u64.encode(fmt))
	if !judge_encoded(token_u64, enc_u64.value) or !budget_ok(enc_u64.stats, 3) {
		crash "U64.encode returned ${Str.inspect(enc_u64.value)} with ${Str.inspect(enc_u64.stats)}, expected ${token_u64}"
	}
	src_u64 = source(input.sliced, [token_u64])
	snap_u64 = src_u64.map(|s| s.to_utf8())
	dec_u64 = Star.measure!("decode U64", || U64.decode(src_u64, fmt))
	if !judge_decoded(Ok(v_u64), tail, dec_u64.value) or !budget_ok(dec_u64.stats, 0) {
		crash "U64.decode returned ${Str.inspect(dec_u64.value)} with ${Str.inspect(dec_u64.stats)}"
	}
	if src_u64.map(|s| s.to_utf8()) != snap_u64 {
		crash "U64.decode changed its shared source"
	}
	if judge_encoded(token_u64, TokenFormat.encode_i64(fmt, a.to_i64_wrap())) {
		crash "U64: dispatch to encode_i64 went undetected"
	}
	if TokenFormat.decode_i64(fmt, src_u64).0.is_ok() {
		crash "U64: dispatch to decode_i64 went undetected"
	}
	if judge_decoded(Ok(v_u64), tail, (Ok(v_u64), src_u64)) {
		crash "U64: an unadvanced source went undetected"
	}

	# I64
	v_i64 = a.to_i64_wrap()
	token_i64 = "i64:${v_i64.to_str()}"
	enc_i64 = Star.measure!("encode I64", || v_i64.encode(fmt))
	if !judge_encoded(token_i64, enc_i64.value) or !budget_ok(enc_i64.stats, 3) {
		crash "I64.encode returned ${Str.inspect(enc_i64.value)} with ${Str.inspect(enc_i64.stats)}, expected ${token_i64}"
	}
	src_i64 = source(input.sliced, [token_i64])
	snap_i64 = src_i64.map(|s| s.to_utf8())
	dec_i64 = Star.measure!("decode I64", || I64.decode(src_i64, fmt))
	if !judge_decoded(Ok(v_i64), tail, dec_i64.value) or !budget_ok(dec_i64.stats, 0) {
		crash "I64.decode returned ${Str.inspect(dec_i64.value)} with ${Str.inspect(dec_i64.stats)}"
	}
	if src_i64.map(|s| s.to_utf8()) != snap_i64 {
		crash "I64.decode changed its shared source"
	}
	if judge_encoded(token_i64, TokenFormat.encode_u128(fmt, wide(a, b))) {
		crash "I64: dispatch to encode_u128 went undetected"
	}
	if TokenFormat.decode_u128(fmt, src_i64).0.is_ok() {
		crash "I64: dispatch to decode_u128 went undetected"
	}
	if judge_decoded(Ok(v_i64), tail, (Ok(v_i64), src_i64)) {
		crash "I64: an unadvanced source went undetected"
	}

	# U128
	v_u128 = wide(a, b)
	token_u128 = "u128:${v_u128.to_str()}"
	enc_u128 = Star.measure!("encode U128", || v_u128.encode(fmt))
	if !judge_encoded(token_u128, enc_u128.value) or !budget_ok(enc_u128.stats, 3) {
		crash "U128.encode returned ${Str.inspect(enc_u128.value)} with ${Str.inspect(enc_u128.stats)}, expected ${token_u128}"
	}
	src_u128 = source(input.sliced, [token_u128])
	snap_u128 = src_u128.map(|s| s.to_utf8())
	dec_u128 = Star.measure!("decode U128", || U128.decode(src_u128, fmt))
	if !judge_decoded(Ok(v_u128), tail, dec_u128.value) or !budget_ok(dec_u128.stats, 0) {
		crash "U128.decode returned ${Str.inspect(dec_u128.value)} with ${Str.inspect(dec_u128.stats)}"
	}
	if src_u128.map(|s| s.to_utf8()) != snap_u128 {
		crash "U128.decode changed its shared source"
	}
	if judge_encoded(token_u128, TokenFormat.encode_i128(fmt, wide(a, b).to_i128_wrap())) {
		crash "U128: dispatch to encode_i128 went undetected"
	}
	if TokenFormat.decode_i128(fmt, src_u128).0.is_ok() {
		crash "U128: dispatch to decode_i128 went undetected"
	}
	if judge_decoded(Ok(v_u128), tail, (Ok(v_u128), src_u128)) {
		crash "U128: an unadvanced source went undetected"
	}

	# I128
	v_i128 = wide(a, b).to_i128_wrap()
	token_i128 = "i128:${v_i128.to_str()}"
	enc_i128 = Star.measure!("encode I128", || v_i128.encode(fmt))
	if !judge_encoded(token_i128, enc_i128.value) or !budget_ok(enc_i128.stats, 3) {
		crash "I128.encode returned ${Str.inspect(enc_i128.value)} with ${Str.inspect(enc_i128.stats)}, expected ${token_i128}"
	}
	src_i128 = source(input.sliced, [token_i128])
	snap_i128 = src_i128.map(|s| s.to_utf8())
	dec_i128 = Star.measure!("decode I128", || I128.decode(src_i128, fmt))
	if !judge_decoded(Ok(v_i128), tail, dec_i128.value) or !budget_ok(dec_i128.stats, 0) {
		crash "I128.decode returned ${Str.inspect(dec_i128.value)} with ${Str.inspect(dec_i128.stats)}"
	}
	if src_i128.map(|s| s.to_utf8()) != snap_i128 {
		crash "I128.decode changed its shared source"
	}
	if judge_encoded(token_i128, TokenFormat.encode_dec(fmt, Dec.from_attos(wide(a, b).to_i128_wrap()))) {
		crash "I128: dispatch to encode_dec went undetected"
	}
	if TokenFormat.decode_dec(fmt, src_i128).0.is_ok() {
		crash "I128: dispatch to decode_dec went undetected"
	}
	if judge_decoded(Ok(v_i128), tail, (Ok(v_i128), src_i128)) {
		crash "I128: an unadvanced source went undetected"
	}

	# Dec
	v_dec = Dec.from_attos(wide(a, b).to_i128_wrap())
	token_dec = "dec:${v_dec.to_str()}"
	enc_dec = Star.measure!("encode Dec", || v_dec.encode(fmt))
	if !judge_encoded(token_dec, enc_dec.value) or !budget_ok(enc_dec.stats, 3) {
		crash "Dec.encode returned ${Str.inspect(enc_dec.value)} with ${Str.inspect(enc_dec.stats)}, expected ${token_dec}"
	}
	src_dec = source(input.sliced, [token_dec])
	snap_dec = src_dec.map(|s| s.to_utf8())
	dec_dec = Star.measure!("decode Dec", || Dec.decode(src_dec, fmt))
	if !judge_decoded(Ok(v_dec), tail, dec_dec.value) or !budget_ok(dec_dec.stats, 0) {
		crash "Dec.decode returned ${Str.inspect(dec_dec.value)} with ${Str.inspect(dec_dec.stats)}"
	}
	if src_dec.map(|s| s.to_utf8()) != snap_dec {
		crash "Dec.decode changed its shared source"
	}
	if judge_encoded(token_dec, TokenFormat.encode_f32(fmt, finite32(a))) {
		crash "Dec: dispatch to encode_f32 went undetected"
	}
	if TokenFormat.decode_f32(fmt, src_dec).0.is_ok() {
		crash "Dec: dispatch to decode_f32 went undetected"
	}
	if judge_decoded(Ok(v_dec), tail, (Ok(v_dec), src_dec)) {
		crash "Dec: an unadvanced source went undetected"
	}

	# F32
	v_f32 = finite32(a)
	token_f32 = "f32:${v_f32.to_str()}"
	enc_f32 = Star.measure!("encode F32", || v_f32.encode(fmt))
	if !judge_encoded(token_f32, enc_f32.value) or !budget_ok(enc_f32.stats, 3) {
		crash "F32.encode returned ${Str.inspect(enc_f32.value)} with ${Str.inspect(enc_f32.stats)}, expected ${token_f32}"
	}
	src_f32 = source(input.sliced, [token_f32])
	snap_f32 = src_f32.map(|s| s.to_utf8())
	dec_f32 = Star.measure!("decode F32", || F32.decode(src_f32, fmt))
	if !judge_decoded(Ok(v_f32), tail, dec_f32.value) or !budget_ok(dec_f32.stats, 0) {
		crash "F32.decode returned ${Str.inspect(dec_f32.value)} with ${Str.inspect(dec_f32.stats)}"
	}
	if src_f32.map(|s| s.to_utf8()) != snap_f32 {
		crash "F32.decode changed its shared source"
	}
	if judge_encoded(token_f32, TokenFormat.encode_f64(fmt, finite64(a))) {
		crash "F32: dispatch to encode_f64 went undetected"
	}
	if TokenFormat.decode_f64(fmt, src_f32).0.is_ok() {
		crash "F32: dispatch to decode_f64 went undetected"
	}
	if judge_decoded(Ok(v_f32), tail, (Ok(v_f32), src_f32)) {
		crash "F32: an unadvanced source went undetected"
	}

	# F64
	v_f64 = finite64(a)
	token_f64 = "f64:${v_f64.to_str()}"
	enc_f64 = Star.measure!("encode F64", || v_f64.encode(fmt))
	if !judge_encoded(token_f64, enc_f64.value) or !budget_ok(enc_f64.stats, 3) {
		crash "F64.encode returned ${Str.inspect(enc_f64.value)} with ${Str.inspect(enc_f64.stats)}, expected ${token_f64}"
	}
	src_f64 = source(input.sliced, [token_f64])
	snap_f64 = src_f64.map(|s| s.to_utf8())
	dec_f64 = Star.measure!("decode F64", || F64.decode(src_f64, fmt))
	if !judge_decoded(Ok(v_f64), tail, dec_f64.value) or !budget_ok(dec_f64.stats, 0) {
		crash "F64.decode returned ${Str.inspect(dec_f64.value)} with ${Str.inspect(dec_f64.stats)}"
	}
	if src_f64.map(|s| s.to_utf8()) != snap_f64 {
		crash "F64.decode changed its shared source"
	}
	if judge_encoded(token_f64, TokenFormat.encode_u8(fmt, a.to_u8_wrap())) {
		crash "F64: dispatch to encode_u8 went undetected"
	}
	if TokenFormat.decode_u8(fmt, src_f64).0.is_ok() {
		crash "F64: dispatch to decode_u8 went undetected"
	}
	if judge_decoded(Ok(v_f64), tail, (Ok(v_f64), src_f64)) {
		crash "F64: an unadvanced source went undetected"
	}

	# Str and Bool
	s = Str.from_utf8_lossy(input.text)
	enc_str = Star.measure!("encode Str", || s.encode(fmt))
	if !judge_encoded("str:${s}", enc_str.value) or !budget_ok(enc_str.stats, 1) {
		crash "Str.encode returned ${Str.inspect(enc_str.value)} with ${Str.inspect(enc_str.stats)}"
	}
	src_str = source(input.sliced, ["str:${s}"])
	dec_str = Star.measure!("decode Str", || Str.decode(src_str, fmt))
	if !judge_decoded(Ok(s), tail, dec_str.value) or !budget_ok(dec_str.stats, 0) {
		crash "Str.decode returned ${Str.inspect(dec_str.value)}"
	}
	flag = a % 2 == 1
	enc_bool = Star.measure!("encode Bool", || flag.encode(fmt))
	if !judge_encoded(if (flag) "bool:yes" else "bool:no", enc_bool.value) or !budget_ok(enc_bool.stats, 1) {
		crash "Bool.encode returned ${Str.inspect(enc_bool.value)} with ${Str.inspect(enc_bool.stats)}"
	}
	if judge_encoded(if (flag) "bool:yes" else "bool:no", (!flag).encode(fmt)) {
		crash "an inverted Bool went undetected"
	}
	Star.mark!("mutant:inverted bool")
	src_bool = source(input.sliced, [if (flag) "bool:yes" else "bool:no"])
	dec_bool = Star.measure!("decode Bool", || Bool.decode(src_bool, fmt))
	if !judge_decoded(Ok(flag), tail, dec_bool.value) or !budget_ok(dec_bool.stats, 0) {
		crash "Bool.decode returned ${Str.inspect(dec_bool.value)} with ${Str.inspect(dec_bool.stats)}"
	}
	Star.mark!(if (flag) "bool true" else "bool false")

	# List.decode reads every item with the item type's decode.
	list_tokens = ["list:${input.items.len().to_str()}"].concat(input.items.map(|x| "u8:${x.to_str()}"))
	src_list = source(input.sliced, list_tokens)
	dec_list_m = Star.measure!(
		"decode List",
		|| {
			r : (Try(List(U8), [Empty]), List(Str))
			r = List.decode(src_list, fmt)
			r
		},
	)
	dec_list = dec_list_m.value
	if !judge_decoded(Ok(input.items), tail, dec_list) or OraclePolicy.lss_violated(dec_list_m.stats.allocs + dec_list_m.stats.reallocs > input.items.len() + 4 or dec_list_m.stats.requested_bytes > 64 * input.items.len() + 256) {
		crash "List.decode returned ${Str.inspect(dec_list)} with ${Str.inspect(dec_list_m.stats)}"
	}
	if !input.items.is_empty() {
		if judge_decoded(Ok(input.items), tail, (Ok(input.items.drop_last(1)), tail)) {
			crash "a dropped list item went undetected"
		}
		Star.mark!("mutant:dropped list item")
		wrong : (Try(List(I8), [Empty]), List(Str))
		wrong = List.decode(src_list, fmt)
		if wrong.0.is_ok() {
			crash "decoding U8 tokens as I8 items succeeded"
		}
		Star.mark!("mutant:wrong item decoder")
		Star.mark!("nonempty list")
	} else {
		Star.mark!("empty list")
	}
	# Malformed and truncated List(Str) decode error paths must release already-decoded heap strings without leaking.
	Star.expect_no_leaks!(
		|| {
			pad_tag = input.text.len().to_str()
			trunc_strs : (Try(List(Str), [Empty]), List(Str))
			trunc_strs = List.decode(["list:3", "str:first-heap-string-exceeding-24B-${pad_tag}", "str:second-heap-string-exceeding-24B"], fmt)
			bad_mid_strs : (Try(List(Str), [Empty]), List(Str))
			bad_mid_strs = List.decode(["list:3", "str:first-heap-string-exceeding-24B-${pad_tag}", "u8:7", "str:tail-unused"], fmt)
			if trunc_strs.0.is_ok() or bad_mid_strs.0.is_ok() {
				crash "truncated or malformed List(Str) decode succeeded"
			}
			{}
		},
	)
	check_dispatch_hardening!(a, b, s)
	Star.mark!("mutant:wrong encode width")
	Star.mark!("mutant:wrong decode width")
	Star.mark!("mutant:source not advanced")
	Star.mark!(if (input.sliced) "sliced source" else "unique source")
	Fuzz.keep
}

example : Str, Input -> Fuzz.Example(Input)
example = |name, input| Fuzz.example({ name, revision: "1", make: || input })

property = Fuzz.target_with!({
	name: "heCodecDispatch",
	generator: { a: Fuzz.u64, b: Fuzz.u64, text: Fuzz.list(Fuzz.u8, 16), items: Fuzz.list(Fuzz.u8, 8), sliced: Fuzz.map(Fuzz.u8, |x| x % 2 == 1) }.Fuzz,
	examples: [
		example("zeros", { a: 0, b: 0, text: [], items: [], sliced: False }),
		example("maximums", { a: 0xFFFFFFFFFFFFFFFF, b: 0xFFFFFFFFFFFFFFFF, text: "é世🦆".to_utf8(), items: [255, 0, 128], sliced: True }),
		example("signed minimums", { a: 0x8000000000000000, b: 0, text: "str:nested".to_utf8(), items: [1], sliced: False }),
		example("non-finite float bits", { a: 0x7FF8000000000000, b: 0x7FC00000, text: [0x22, 0x5C], items: List.repeat(7, 20), sliced: True }),
		example("small fraction", { a: 0, b: 1, text: "tail".to_utf8(), items: [0], sliced: False }),
		example("heap-allocated string", { a: 1, b: 2, text: List.repeat('q', 40), items: [3], sliced: False }),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	["encode U8", "encode I8", "encode U16", "encode I16", "encode U32", "encode I32", "encode U64", "encode I64", "encode U128", "encode I128", "encode Dec", "encode F32", "encode F64", "encode Str"]
		.concat(["decode U8", "decode I8", "decode U16", "decode I16", "decode U32", "decode I32", "decode U64", "decode I64", "decode U128", "decode I128", "decode Dec", "decode F32", "decode F64", "decode Str"])
		.concat(["bool true", "bool false", "empty list", "nonempty list", "sliced source", "unique source", "role cursor forwarding", "out-of-order parser_for", "264+ tag is_eq", "tail-padding structural eq"])
		.concat(["mutant:inverted bool", "mutant:dropped list item", "mutant:wrong item decoder", "mutant:wrong encode width", "mutant:wrong decode width", "mutant:source not advanced", "mutant:collapsed key route"]),
)

## List.decode hands each token to the item decoder once.
listing = Bench.workload({
	name: "decode a token list",
	cases: [128, 256, 512, 1024, 2048, 4096],
	setup: |n| ["list:${n.to_str()}"].concat(List.repeat("u8:7", n)),
	run: |tokens| {
		decoded : (Try(List(U8), [Empty]), List(Str))
		decoded = List.decode(tokens, TokenFormat.Plain)
		decoded.0.map_ok(List.len) ?? 0
	},
	max_growth: Linear,
})

target = Star.suite([property, listing])
