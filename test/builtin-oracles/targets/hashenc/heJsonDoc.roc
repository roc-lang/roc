app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import JsonDoc
import JsonRef
import OraclePolicy

## The derived JSON codecs end to end: `Json.to_str`, `Json.parse`,
## `Json.parse_trailing_commas` and `Json.parser_camel` on a document that
## reaches every container shape (see JsonDoc), which drives every
## `Json.*`/`JsonEncoding.*` record, list, tuple, tag, dict, string, bool,
## integer, null and optional-field method.
##
## * `Json.to_str` writes exactly the compact text of the independent model:
##   record members in field-name order, dict entries in dict order, minimal
##   string escapes.
## * A rendering of the model with random JSON whitespace, escapes, member
##   order, unknown members of arbitrary JSON (skipped), and trailing commas
##   in TrailingCommas mode decodes to the document.
## * After a random edit (a byte dropped, a piece inserted or written over a
##   byte, the text truncated, or a piece appended after the document), where
##   pieces include JSON whitespace and whitespace JSON does not allow (vertical
##   tab, form feed, U+00A0, U+0085, U+2028), the strict RFC 8259 reference decides: valid
##   documents decode to the reference's typed value, malformed text is
##   rejected (its message is unspecified), type errors are
##   `InvalidJson("Invalid JSON")` or an `"Expected ..."` message from
##   `Json.wrong_kind` / `wrong_number` / `wrong_item_count`, and a missing
##   required field is `InvalidJson("Missing field: <name>")` (the renamed
##   name in CamelCase).
Input : {
	strs : List(List(U8)),
	nums : List(U64),
	shape : List(U8),
	junk : List(U8),
	style : List(U8),
	mode : U8,
	edit : U8,
	at : U16,
	byte : U8,
}

Doc : JsonDoc.Doc

## One generated text piece per byte: the characters JSON must escape,
## controls, DEL, slash, two- three- and four-byte UTF-8, or printable ASCII.
piece : U8 -> List(U8)
piece = |b| match b % 24 {
	0 => ['"']
	1 => ['\\']
	2 => ['/']
	3 => [b % 32]
	4 => [0x7F]
	5 => "é".to_utf8()
	6 => "世".to_utf8()
	7 => "🦆".to_utf8()
	8 => [0x0A]
	9 => [0x09]
	_ => [32 + b % 95]
}

text_of : List(U8) -> Str
text_of = |bytes| Str.from_utf8_lossy(bytes.join_map(piece))

wide : U64, U64 -> U128
wide = |a, b| a.to_u128().shl_wrap(64).bitwise_or(b.to_u128())

## Build a document from the input's typed pieces, cycling through them.
doc_of : Input -> Doc
doc_of = |input| {
	s = |i| text_of(input.strs.get(i % U64.max(1, input.strs.len())) ?? [])
	n = |i| input.nums.get(i % U64.max(1, input.nums.len())) ?? i.times_wrap(0x9E3779B97F4A7C15)
	k = |i| (input.shape.get(i % U64.max(1, input.shape.len())) ?? 0).to_u64()
	{
		first_name: s(0),
		flag: n(0) % 2 == 1,
		small: n(1).to_u8_wrap(),
		count: n(2).to_i64_wrap(),
		big: wide(n(3), n(4)),
		neg: n(5).to_i16_wrap(),
		wide: wide(n(6), n(7)).to_i128_wrap(),
		tags: List.from_iter((0.U64).until(k(0) % 5)).map(|i| s(i + 1)),
		grid: List.from_iter((0.U64).until(k(1) % 4)).map(|r| List.from_iter((0.U64).until(k(r + 2) % 4)).map(|c| n(r * 4 + c).to_i32_wrap())),
		pair: (n(8).to_u16_wrap(), s(2)),
		choice: match k(5) % 3 {
			0 => Nothing
			1 => Single(s(3))
			_ => Couple(n(9).to_u8_wrap(), n(9) % 3 == 0)
		},
		outcome: if (k(6) % 2 == 0) Ok(s(4)) else Err(n(10).to_u32_wrap()),
		index: List.from_iter((0.U64).until(k(7) % 4)).fold(Dict.empty(), |d, e| d.insert(s(5 + e), List.from_iter((0.U64).until(k(8 + e) % 3)).map(|i| s(e + i)))),
		ids: List.from_iter((0.U64).until(k(9) % 4)).fold(Dict.empty(), |d, e| d.insert(n(11 + e), n(e) % 2 == 0)),
		inner: { label_text: s(9), values: List.from_iter((0.U64).until(k(10) % 5)).map(|i| n(i).to_i8_wrap()) },
		marker: match k(14) % 3 {
			0 => ZBlank
			1 => ZUnit({})
			_ => ZDuo({}, {})
		},
		maybe: if (k(11) % 2 == 0) Ok(n(14).to_u32_wrap()) else Err(Null),
		members: Set.from_list(List.from_iter((0.U64).until(k(13) % 5)).map(|i| n(i + 3).to_u16_wrap())),
		meta: { code: n(15).to_u32_wrap(), title: s(11) },
		note: if (k(12) % 2 == 0) Ok(s(10)) else Err(Missing),
		span: if (k(15) % 2 == 0) Ok((n(12).to_u16_wrap(), n(13).to_u16_wrap())) else Err(Unbounded),
	}
}

numbers : List(Str)
numbers = ["0", "-1.5e3", "123456789012345678901234567890", "1E+2", "-0", "0.000001", "7"]

## Arbitrary JSON for unknown members, consuming the junk bytes.
junk_value : List(U8), U64, U64 -> { value : JsonRef.Value, at : U64 }
junk_value = |bytes, at, depth| {
	b = bytes.get(at) ?? 0
	next = at + 1
	match if (depth > 3) b % 4 else b % 6 {
		0 => { value: JNull, at: next }
		1 => { value: JBool(b > 127), at: next }
		2 => { value: JNum(numbers.get(b.to_u64() % numbers.len()) ?? "0"), at: next }
		3 => { value: JStr(text_of(bytes.sublist({ start: next, len: 3 }))), at: next + 3 }
		4 => {
			count = (b // 6) % 3
			var $at = next
			var $items = []
			for _ in (0.U8).until(count) {
				r = junk_value(bytes, $at, depth + 1)
				$items = $items.append(r.value)
				$at = r.at
			}
			{ value: JArr($items), at: $at }
		}
		_ => {
			count = (b // 6) % 3
			var $at = next
			var $fields = []
			for i in (0.U8).until(count) {
				r = junk_value(bytes, $at, depth + 1)
				$fields = $fields.append(("k${i.to_str()}", r.value))
				$at = r.at
			}
			{ value: JObj($fields), at: $at }
		}
	}
}

## Unknown members never collide with a document field name.
extras : List(U8) -> List((Str, JsonRef.Value))
extras = |bytes| {
	var $at = 0
	var $out = []
	var $i = 0
	while $at < bytes.len() and $i < 4 {
		r = junk_value(bytes, $at, 0)
		$out = $out.append(("zz_unknown_${$i.to_str()}", r.value))
		$at = r.at
		$i = $i + 1
	}
	$out
}

with_extras : JsonRef.Value, List((Str, JsonRef.Value)) -> JsonRef.Value
with_extras = |value, more| match value {
	JObj(fields) =>
		JObj(
			fields.map(
				|(k, v)| if k == "inner" {
					match v {
						JObj(inner) => (k, JObj(inner.concat(more.take_first(1))))
						_ => (k, v)
					}
				} else {
					(k, v)
				},
			).concat(more.drop_first(1)),
		)
	_ => value
}

mode_of : U8 -> JsonDoc.Mode
mode_of = |m| match m % 3 {
	0 => Default
	1 => Trailing
	_ => Camel
}

mode_name : JsonDoc.Mode -> Str
mode_name = |mode| match mode {
	Default => "default"
	Trailing => "trailing commas"
	Camel => "camel case"
}

## The text an edit inserts, appends or writes over one byte: structural
## and literal characters, controls, JSON whitespace (space, tab, LF, CR)
## and whitespace that JSON does not allow between tokens (vertical tab,
## form feed, no-break space, U+0085, U+2028).
edit_pieces : List(List(U8))
edit_pieces = [[','], [']'], ['}'], ['['], ['{'], ['"'], ['\\'], [' '], [0x0B], [0x0C], ['x'], ['0'], ['-'], ['.'], ['e'], [0x00], [0x1F], [':'], ['n'], [0x7F], "\u(A0)".to_utf8(), "\u(85)".to_utf8(), "\u(2028)".to_utf8(), ['\t'], ['\n'], ['\r']]

edit_piece_index : Input -> U64
edit_piece_index = |input| input.byte.to_u64() % edit_pieces.len()

## Whether the edit's piece is whitespace outside RFC 8259's `ws`.
is_non_json_space : U64 -> Bool
is_non_json_space = |index| index == 8 or index == 9 or index == 20 or index == 21 or index == 22

## Whether the edit's piece is one of RFC 8259's `ws` bytes.
is_json_space : U64 -> Bool
is_json_space = |index| index == 7 or index == 23 or index == 24 or index == 25

edited : Input, List(U8) -> List(U8)
edited = |input, text| {
	if text.is_empty() {
		return text
	}
	at = input.at.to_u64() % text.len()
	inserted = edit_pieces.get(edit_piece_index(input)) ?? [' ']
	changed = match input.edit % 8 {
		3 => text.concat(inserted)
		4 => text.drop_at(at)
		5 => text.take_first(at).concat(inserted).concat(text.drop_first(at))
		6 => text.take_first(at).concat(inserted).concat(text.drop_first(at + 1))
		7 => text.take_first(at)
		_ => text
	}
	match Str.from_utf8(changed) {
		Ok(_) => changed
		Err(_) => text
	}
}

## A tag without payload written as an object holding an empty object,
## which the decoder also accepts.
object_tags : JsonRef.Value -> JsonRef.Value
object_tags = |value| match value {
	JObj(fields) => JObj(fields.map(|(k, v)| if (k == "choice" and v == JStr("Nothing")) (k, JObj([("Nothing", JObj([]))])) else (k, v)))
	_ => value
}

## The text before any edit: the model with unknown members, rendered in
## the input's style.
rendered_of : Input -> List(U8)
rendered_of = |input| {
	mode = mode_of(input.mode)
	plain = with_extras(JsonDoc.to_json(mode, doc_of(input)), extras(input.junk))
	model = if ((input.edit // 8) % 2 == 1) object_tags(plain) else plain
	JsonRef.render(model, input.style, mode == Trailing)
}

Expected : [Syntax, Typed(JsonDoc.Conv(Doc))]

Verdict : [Correct, SpuriousRejection, AcceptedInvalid, WrongValue, WrongError]

missing_message : Str -> Str
missing_message = |name| "Missing field: ${name}"

expected_kind_prefixes : List(Str)
expected_kind_prefixes = [
	"Expected a string, but found ",
	"Expected a boolean, but found ",
	"Expected null, but found ",
	"Expected a list, but found ",
	"Expected an object, but found ",
	"Expected a string or an object, but found ",
	"Expected a number, but found ",
]

kind_descriptions : List(Str)
kind_descriptions = ["a string", "a number", "a boolean", "null", "a list", "an object"]

number_type_names : List(Str)
number_type_names = ["a U8", "an I8", "a U16", "an I16", "a U32", "an I32", "a U64", "an I64", "a U128", "an I128", "a Dec", "an F32", "an F64"]

is_type_error_message : Str -> Bool
is_type_error_message = |m| {
	if expected_kind_prefixes.any(|p| kind_descriptions.any(|d| m == "${p}${d}")) {
		return True
	}
	if number_type_names.any(|t| Str.starts_with(m, "Expected ${t}, but found the number ") and m.count_utf8_bytes() > ("Expected ${t}, but found the number ").count_utf8_bytes()) {
		return True
	}
	if Str.starts_with(m, "Expected a list of ") and (m.contains(" item, but found a list of ") or m.contains(" items, but found a list of ")) and (m.ends_with(" item") or m.ends_with(" items")) {
		return True
	}
	False
}

judge : JsonDoc.Mode, Expected, Try(Doc, [InvalidJson(Str)]) -> Verdict
judge = |_, expected, actual| match (expected, actual) {
	(Syntax, Ok(_)) => AcceptedInvalid
	# The message for malformed text is not specified: the string scanner
	# names the problem, and a record may report a missing field before the
	# text after it is read.
	(Syntax, Err(_)) => Correct
	(Typed(conv), _) if conv.errs.unspecified => Correct
	(Typed(conv), Ok(value)) =>
		match conv.value {
			Ok(doc) if conv.errs.missing.is_empty() and !conv.errs.invalid => if (value == doc) Correct else WrongValue
			_ => AcceptedInvalid
		}
	(Typed(conv), Err(InvalidJson(m))) =>
		if !conv.errs.invalid and conv.errs.missing.is_empty() {
			SpuriousRejection
		} else {
			named_missing = conv.errs.missing.any(|f| m == missing_message(f))
			allow_generic = conv.errs.generic_invalid and m == "Invalid JSON"
			if conv.errs.invalid and conv.errs.missing.is_empty() {
				if (is_type_error_message(m) or allow_generic) Correct else WrongError
			} else if !conv.errs.invalid {
				if (named_missing) Correct else WrongError
			} else if is_type_error_message(m) or allow_generic or named_missing {
				Correct
			} else {
				WrongError
			}
		}
}

Tag260 := [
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
].{
	encoder_for : _
	parser_for : _
	is_eq : _
}

pick_tag260 : U8 -> (Tag260, Str)
pick_tag260 = |n| match n % 5 {
	0 => (T000, "\"T000\"")
	1 => (T128, "\"T128\"")
	2 => (T255, "\"T255\"")
	3 => (T256, "\"T256\"")
	_ => (T259, "\"T259\"")
}

encode_dict_generic = |v| Json.to_str(v)

check_json_hardening! : Doc => {}
check_json_hardening! = |doc| {
	# 1. Canonical Dict JSON encoding without internal bucket exposure (#14058).
	d_small = Dict.from_list([(doc.small, doc.flag), (doc.small.plus_wrap(1), !doc.flag)])
	d_json = Json.to_str(d_small)
	d_gen = encode_dict_generic(d_small)
	if d_json != d_gen or d_json.contains("HashMap") or d_json.contains("buckets") or d_json.contains("entries") or d_json.contains("shifts") {
		crash "Dict JSON exposed internal structure: ${d_json}"
	}
	d_back : Try(Dict(U8, Bool), [InvalidJson(Str)])
	d_back = Json.parse(d_json)
	if d_back != Ok(d_small) {
		crash "Dict JSON roundtrip failed: ${Str.inspect(d_back)}"
	}

	# 2. 2-field scalar+Str record (#13720) with runtime discriminant check.
	meta_src = if (doc.flag) Ok(doc.meta) else Err(Empty)
	meta_json = Json.to_str(meta_src)
	meta_back : Try(Try(JsonDoc.Meta, [Empty]), [InvalidJson(Str)])
	meta_back = Json.parse(meta_json)
	if meta_back != Ok(meta_src) {
		crash "2-field scalar+Str record roundtrip failed: ${Str.inspect(meta_back)}"
	}

	pad = if (doc.flag) " " else ""

	# 3. Try(tuple) (#13431): tuple in Err payload and wrong arity diagnostic.
	err_tuple : Try(U8, [Pair((U8, U8))])
	err_tuple = if (doc.flag) Ok(doc.small) else Err(Pair((doc.small, doc.small.plus_wrap(1))))
	err_tuple_back : Try(Try(U8, [Pair((U8, U8))]), [InvalidJson(Str)])
	err_tuple_back = Json.parse(Json.to_str(err_tuple))
	if err_tuple_back != Ok(err_tuple) {
		crash "Try(U8, [Pair((U8, U8))]) roundtrip failed: ${Str.inspect(err_tuple_back)}"
	}
	bad_tuple_try : Try(Try((U16, U16), [Unbounded]), [InvalidJson(Str)])
	bad_tuple_try = Json.parse("{\"Ok\":[1,2,3]}${pad}")
	if bad_tuple_try != Err(InvalidJson("Expected a list of 2 items, but found a list of 3 items")) {
		crash "Try(tuple) wrong arity diagnostic unexpected: ${Str.inspect(bad_tuple_try)}"
	}
	Star.mark!("try tuple")

	# 4. Multi-ZST tag (#13430).
	zst_list : List(JsonDoc.Marker)
	zst_list = [ZBlank, ZUnit({}), ZDuo({}, {})]
	for mk in zst_list {
		mk_back : Try(JsonDoc.Marker, [InvalidJson(Str)])
		mk_back = Json.parse(Json.to_str(mk))
		if mk_back != Ok(mk) {
			crash "multi-ZST tag roundtrip failed: ${Str.inspect(mk)} -> ${Str.inspect(mk_back)}"
		}
	}
	Star.mark!("multi-zst tag")

	# 5. 256+ tag union (#13653).
	(t260, t260_json) = pick_tag260(doc.small)
	if Json.to_str(t260) != t260_json {
		crash "Tag260 encoded as ${Json.to_str(t260)}, expected ${t260_json}"
	}
	t260_back : Try(Tag260, [InvalidJson(Str)])
	t260_back = Json.parse(t260_json)
	t260_bad : Try(Tag260, [InvalidJson(Str)])
	t260_bad = Json.parse("\"T999\"${pad}")
	if t260_back != Ok(t260) or t260_bad != Err(InvalidJson("Invalid JSON")) {
		crash "Tag260 parse failed: back=${Str.inspect(t260_back)}, bad=${Str.inspect(t260_bad)}"
	}
	Star.mark!("256+ tag union")

	# 6. Skipped deep JSON arrays past the 64-level inline bitmask (#13918).
	deep_ok = "{\"zz_deep\":${"[".repeat(160)}0${"]".repeat(160)},\"y\":${doc.small.to_str()}}"
	deep_res : Try({ y : U8 }, [InvalidJson(Str)])
	deep_res = Json.parse(deep_ok)
	if deep_res != Ok({ y: doc.small }) {
		crash "skipped deep JSON array failed: ${Str.inspect(deep_res)}"
	}
	deep_bad = "{\"zz_deep\":${"[".repeat(160)}${doc.small.to_str()}${"]".repeat(159)},\"y\":1}"
	Star.expect_no_leaks!(
		|| {
			bad_deep_res : Try({ y : U8 }, [InvalidJson(Str)])
			bad_deep_res = Json.parse(deep_bad)
			if bad_deep_res.is_ok() {
				crash "unclosed deep skipped JSON array accepted"
			}
			{}
		},
	)
	Star.mark!("skipped deep json array")

	# 7. `null` for `Try(_, [Missing])` must reject with Expected a string, but found null (#13616).
	null_missing : Try({ note : Try(Str, [Missing]) }, [InvalidJson(Str)])
	null_missing = Json.parse("{\"note\":null}${pad}")
	if null_missing != Err(InvalidJson("Expected a string, but found null")) {
		crash "null for Try(Str, [Missing]) returned ${Str.inspect(null_missing)}"
	}
	absent_missing : Try({ note : Try(Str, [Missing]) }, [InvalidJson(Str)])
	absent_missing = Json.parse("{${pad}}")
	nested_null : Try({ v : Try(Try(U8, [Null]), [Missing]) }, [InvalidJson(Str)])
	nested_null = Json.parse("{\"v\":null}${pad}")
	nested_absent : Try({ v : Try(Try(U8, [Null]), [Missing]) }, [InvalidJson(Str)])
	nested_absent = Json.parse("{${pad}}")
	if absent_missing != Ok({ note: Err(Missing) }) or nested_null != Ok({ v: Ok(Err(Null)) }) or nested_absent != Ok({ v: Err(Missing) }) {
		crash "Try(_, [Missing]) / Try(Try(_, [Null]), [Missing]) failed"
	}
	if !JsonDoc.from_json(Default, JObj([("first_name", JStr(doc.first_name)), ("note", JNull)])).errs.invalid {
		crash "mutant: null accepted for Missing field went undetected"
	}
	Star.mark!("null for missing field rejected")
	Star.mark!("mutant:accept null for missing field")

	# 8. Record-list JSON encoding/round-trip (`record-list-codec` / #13667 guard).
	rec_list : List({ name : Str, note : Str })
	rec_list = [
		{ name: "alpha-${doc.small.to_str()}", note: "note-zero" },
		{ name: "beta", note: if (doc.flag) "quoted-\"x\"" else "plain-y" },
	]
	rec_expected = JsonRef.compact(
		JArr(
			rec_list.map(
				|r| JObj([("name", JStr(r.name)), ("note", JStr(r.note))]),
			),
		),
	)
	rec_encoded = Star.measure!("encode record list", || Json.to_str(rec_list))
	if rec_encoded.value.to_utf8() != rec_expected or OraclePolicy.lss_violated(over(encode_budget(rec_expected.len()), rec_encoded.stats)) {
		crash "record list Json.to_str failed: ${Str.inspect(rec_encoded.value)}, stats=${Str.inspect(rec_encoded.stats)}"
	}
	rec_back : Try(List({ name : Str, note : Str }), [InvalidJson(Str)])
	rec_back = Json.parse(rec_encoded.value)
	if !record_list_roundtrip_ok(rec_back, rec_list) {
		crash "record list JSON roundtrip failed: ${Str.inspect(rec_back)}"
	}
	if record_list_roundtrip_ok(Ok(rec_list.drop_last(1)), rec_list) {
		crash "mutant:record list codec went undetected"
	}
	Star.mark!("record list codec")
	Star.mark!("mutant:record list codec")
}

record_list_roundtrip_ok : Try(List({ name : Str, note : Str }), [InvalidJson(Str)]), List({ name : Str, note : Str }) -> Bool
record_list_roundtrip_ok = |decoded, expected| decoded == Ok(expected)

parse_with : JsonDoc.Mode, Str -> Try(Doc, [InvalidJson(Str)])
parse_with = |mode, text| match mode {
	Default => Json.parse(text)
	Trailing => Json.parse_trailing_commas(text)
	Camel => {
		parser = Json.parser_camel()
		parser(text)
	}
}

## Encoding grows one buffer geometrically, so requests stay logarithmic in
## the output length, plus a heap string for each 128-bit number.
encode_budget : U64 -> { calls : U64, bytes : U64 }
encode_budget = |n| {
	steps = 64 - n.count_leading_zero_bits().to_u64()
	{ calls: 2 * steps + 8, bytes: 6 * n + 1024 }
}

## Decoding needs storage for the result's strings, lists and dicts, each
## bounded by the input, plus fixed costs.
decode_budget : U64 -> { calls : U64, bytes : U64 }
decode_budget = |n| { calls: n + 64, bytes: 12 * n + 4096 }

over : { calls : U64, bytes : U64 }, Star.Stats -> Bool
over = |limit, stats| stats.allocs + stats.reallocs > limit.calls or stats.requested_bytes > limit.bytes

has_control : Doc -> Bool
has_control = |doc| doc.first_name.to_utf8().any(|b| b < 0x20)

## Growing copies of a prefix, one per byte: the storage of an encoder
## that copies its whole output for every member it appends.
prefix_copies : List(U8) -> U64
prefix_copies = |bytes| {
	var $total = 0
	for i in (1.U64).until(bytes.len() + 1) {
		$total = $total + List.with_capacity(i).concat(bytes.take_first(i)).len()
	}
	$total
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.strs.len() > 12 or input.strs.any(|s| s.len() > 24) or input.nums.len() > 16 or input.shape.len() > 16 or input.junk.len() > 4096 or input.style.len() > 64 {
		return Fuzz.reject
	}
	doc = doc_of(input)
	mode = mode_of(input.mode)

	# Exact encoding.
	expected_text = JsonRef.compact(JsonDoc.to_json(Default, doc))
	encoded = Star.measure!("encode", || Json.to_str(doc))
	if encoded.value.to_utf8() != expected_text {
		crash "Json.to_str wrote ${Str.inspect(encoded.value)}, expected ${Str.inspect(Str.from_utf8_lossy(expected_text))}"
	}
	if OraclePolicy.lss_violated(over(encode_budget(expected_text.len()), encoded.stats)) {
		crash "Json.to_str exceeded its budget: ${Str.inspect(encoded.stats)} for ${expected_text.len().to_str()} bytes"
	}
	match Json.parse(encoded.value) {
		Ok(back) => if back != doc {
			crash "Json.to_str output decoded to a different document"
		} else {}
		Err(err) => crash "Json.to_str output did not decode: ${Str.inspect(err)}"
	}
	Star.mark!("round trip")

	# A styled rendering, perhaps edited, against the strict reference.
	more = extras(input.junk)
	trailing = mode == Trailing
	rendered = rendered_of(input)
	text_bytes = edited(input, rendered)
	text = Str.from_utf8_lossy(text_bytes)
	expected = match JsonRef.parse(text_bytes, trailing) {
		Ok(value) => Typed(JsonDoc.from_json(mode, value))
		Err(Syntax) => Syntax
	}
	snapshot = List.from_iter(text.iter_utf8())
	decoded = Star.measure!("decode", || parse_with(mode, text))
	if text.to_utf8() != snapshot {
		crash "decoding changed its input"
	}
	if OraclePolicy.lss_violated(over(decode_budget(text_bytes.len()), decoded.stats)) {
		crash "decoding exceeded its budget: ${Str.inspect(decoded.stats)} for ${text_bytes.len().to_str()} bytes"
	}
	Star.expect_no_leaks!(|| parse_with(mode, text))
	verdict = judge(mode, expected, decoded.value)
	if verdict != Correct {
		crash "${mode_name(mode)}: ${Str.inspect(verdict)} for ${Str.inspect(text)}: expected ${Str.inspect(expected)}, got ${Str.inspect(decoded.value)}"
	}
	# Sliced and spare-capacity input storage must decode identically.
	slice_owner = "pad:${text}!"
	slice_snap = slice_owner.to_utf8()
	sliced_text = (slice_owner.drop_first_bytes(4) ?? crash "slice front").drop_last_bytes(1) ?? crash "slice back"
	sliced_dec = Star.measure!("decode slice", || parse_with(mode, sliced_text))
	if judge(mode, expected, sliced_dec.value) != Correct or slice_owner.to_utf8() != slice_snap {
		crash "${mode_name(mode)} sliced decode failed or mutated owner"
	}
	spare_text = Str.with_capacity(text_bytes.len() + 32).concat(text)
	spare_dec = Star.measure!("decode spare", || parse_with(mode, spare_text))
	if judge(mode, expected, spare_dec.value) != Correct {
		crash "${mode_name(mode)} spare decode failed"
	}
	Star.mark!("mode: ${mode_name(mode)}")
	if !more.is_empty() {
		Star.mark!("unknown members")
	}
	if text_bytes != rendered {
		Star.mark!("edited text")
	}
	if rendered.contains('\\') and rendered.len() > 0 and text_bytes == rendered {
		Star.mark!("escaped strings")
	}

	match expected {
		Syntax => {
			Star.mark!("syntax error")
			if judge(mode, expected, Ok(doc)) != AcceptedInvalid {
				crash "accepting invalid JSON went undetected"
			}
			Star.mark!("mutant:accept invalid syntax")
			if (input.edit % 8 == 3 or input.edit % 8 == 5 or input.edit % 8 == 6) and is_non_json_space(edit_piece_index(input)) {
				Star.mark!("non-JSON whitespace")
			}
			if mode != Trailing and input.edit % 8 == 5 and edit_piece_index(input) == 0 {
				Star.mark!("stray comma")
			}
			if input.edit % 8 == 3 {
				Star.mark!("text after the document")
			}
		}
		Typed(conv) => {
			if conv.errs.unspecified {
				Star.mark!("duplicate member")
			} else if !conv.errs.missing.is_empty() and !conv.errs.invalid {
				Star.mark!("missing field")
				if judge(mode, expected, Err(InvalidJson("Missing field: zz_not_a_field"))) != WrongError {
					crash "a wrong missing-field name went undetected"
				}
				Star.mark!("mutant:wrong missing field")
			} else if conv.errs.invalid {
				Star.mark!("type error")
				if judge(mode, expected, Err(InvalidJson("Missing field: zz_not_a_field"))) != WrongError {
					crash "a wrong type-error message went undetected"
				}
				Star.mark!("mutant:wrong type error")
				if !conv.errs.generic_invalid and conv.errs.missing.is_empty() {
					if judge(mode, expected, Err(InvalidJson("Invalid JSON"))) != WrongError {
						crash "generic Invalid JSON on a typed mismatch went undetected"
					}
					Star.mark!("mutant:generic invalid json on typed mismatch")
				}
			} else {
				Star.mark!("valid document")
				if text_bytes != rendered and input.edit % 8 == 5 and is_json_space(edit_piece_index(input)) {
					Star.mark!("inserted JSON whitespace")
				}
				if trailing and rendered.contains(',') {
					Star.mark!("trailing commas")
				}
				if !more.is_empty() {
					if judge(mode, expected, Err(InvalidJson("Invalid JSON"))) != SpuriousRejection {
						crash "rejecting unknown members went undetected"
					}
					Star.mark!("mutant:reject unknown members")
				}
				match conv.value {
					Ok(value) => {
						if !value.index.is_empty() {
							first = value.index.keys().first() ?? crash "dict key"
							if judge(mode, expected, Ok({ ..value, index: value.index.remove(first) })) != WrongValue {
								crash "a dropped dict entry went undetected"
							}
							Star.mark!("mutant:dropped dict entry")
						}
						match value.choice {
							Nothing => Star.mark!("tag without payload")
							Single(_) => Star.mark!("tag with one payload")
							Couple(_, _) => Star.mark!("tag with two payloads")
						}
						match value.maybe {
							Err(Null) => Star.mark!("null")
							Ok(_) => {}
						}
						match value.note {
							Err(Missing) => Star.mark!("absent optional field")
							Ok(_) => {}
						}
					}
					Err(_) => {}
				}
			}
		}
	}

	# An encoder that writes control bytes raw differs from the required text.
	if has_control(doc) {
		if Str.from_utf8_lossy(JsonRef.compact(JsonDoc.to_json(Default, { ..doc, first_name: Str.from_utf8_lossy(doc.first_name.to_utf8().map(|b| if (b < 0x20) ' ' else b)) }))) == encoded.value {
			crash "a dropped control byte went undetected"
		}
		Star.mark!("mutant:dropped control byte")
	}
	if expected_text.len() >= 256 {
		# Copying the whole output once per member is quadratic.
		waste = Star.measure!("quadratic control", || prefix_copies(expected_text))
		n = expected_text.len()
		if !over(encode_budget(n), waste.stats) or waste.value != n * (n + 1) // 2 {
			crash "quadratic encoding went undetected"
		}
		Star.mark!("mutant:quadratic encoder")
	}
	check_json_hardening!(doc)
	Fuzz.keep
}

base : Input
base = { strs: [], nums: [], shape: [], junk: [], style: [], mode: 0, edit: 0, at: 0, byte: 0 }

## Point the edit at a fixed offset from the first occurrence of `needle`
## in the rendered text.
locate : Input, Str, U64 -> Input
locate = |input, needle, offset| {
	text = rendered_of(input)
	pattern = needle.to_utf8()
	var $i = 0
	while $i + pattern.len() <= text.len() {
		if text.sublist({ start: $i, len: pattern.len() }) == pattern {
			return { ..input, at: ($i + offset).to_u16_wrap() }
		}
		$i = $i + 1
	}
	crash "example needle ${needle} not found in ${Str.from_utf8_lossy(text)}"
}

## Point the edit `back` bytes before the end of the rendered text.
from_end : Input, U64 -> Input
from_end = |input, back| { ..input, at: (rendered_of(input).len() - back).to_u16_wrap() }

example : Str, Input -> Fuzz.Example(Input)
example = |name, input| Fuzz.example({ name, revision: "1", make: || input })

property = Fuzz.target_with!({
	name: "heJsonDoc",
	generator: {
		strs: Fuzz.list(Fuzz.list(Fuzz.u8, 12), 12),
		nums: Fuzz.list(Fuzz.u64, 16),
		shape: Fuzz.list(Fuzz.u8, 16),
		junk: Fuzz.list(Fuzz.u8, 24),
		style: Fuzz.list(Fuzz.u8, 32),
		mode: Fuzz.u8,
		edit: Fuzz.u8,
		at: Fuzz.u16,
		byte: Fuzz.u8,
	}.Fuzz,
	examples: [
		example("empty pieces", base),
		example("every escaped piece", { ..base, strs: [List.from_iter((0.U8).until(24)), [3, 35, 67, 99], [4, 5, 6, 7]], shape: [4, 3, 3, 3, 3, 1, 1, 2, 2, 3, 4, 0, 0] }),
		example("trailing commas", { ..base, mode: 1, style: [8, 16, 24] }),
		example("camel case names", { ..base, mode: 2, shape: [1, 1, 1, 1, 1, 2, 1, 1, 1, 1, 1, 1, 1] }),
		example("unknown members of every kind", { ..base, junk: [4, 1, 2, 5, 3, 120, 65, 66, 160, 22, 0, 128, 3, 4, 5] }),
		example("styled whitespace and escapes", { ..base, style: [4, 5, 6, 7, 13, 21, 2, 255, 99], strs: [[5, 6, 7, 30], [0, 1, 2]] }),
		example("two-payload tag and errors", { ..base, shape: [2, 2, 1, 0, 2, 2, 1, 2, 2, 2, 2, 1, 1], nums: [1, 2, 3, 2147483648, 18446744073709551615, 9, 0x8000000000000000, 1, 7, 255, 99, 1, 2, 3, 4, 5] }),
		example("one-payload tag", { ..base, shape: [1, 1, 1, 0, 0, 1, 0] }),
		example("missing field", locate({ ..base, edit: 4 }, "\"big\"", 1)),
		example("missing camel field", locate({ ..base, mode: 2, edit: 4, shape: [0, 0, 0] }, "\"firstName\"", 2)),
		example("negative unsigned", locate({ ..base, edit: 5, byte: 12 }, "\"small\":", 8)),
		example("stray comma", locate({ ..base, edit: 5, byte: 0 }, "}", 0)),
		example("trailing comma in default mode", from_end({ ..base, edit: 5, byte: 0 }, 1)),
		example("NUL after the document", { ..base, edit: 3, byte: 15 }),
		example("comma after the document", { ..base, edit: 3, byte: 0 }),
		example("vertical tab before the document", { ..base, edit: 5, byte: 8, at: 0 }),
		example("form feed before the document", { ..base, edit: 5, byte: 9, at: 0 }),
		example("truncated", { ..base, edit: 7, at: 40 }),
		example("raw control byte", locate({ ..base, edit: 6, byte: 15, strs: [[65, 66, 67]] }, "abc", 1)),
		example("vertical tab after an empty tag payload", locate({ ..base, edit: 13, byte: 8, shape: [0, 0, 0, 0, 0, 0] }, "\"Nothing\":{}", 12)),
		example("form feed after an empty tag payload", locate({ ..base, edit: 13, byte: 9, shape: [0, 0, 0, 0, 0, 0] }, "\"Nothing\":{}", 12)),
		example("no-break space after an empty tag payload", locate({ ..base, edit: 13, byte: 20, shape: [0, 0, 0, 0, 0, 0] }, "\"Nothing\":{}", 12)),
		example("next line after an empty tag payload", locate({ ..base, edit: 13, byte: 21, shape: [0, 0, 0, 0, 0, 0] }, "\"Nothing\":{}", 12)),
		example("line separator after an empty tag payload", locate({ ..base, edit: 13, byte: 22, shape: [0, 0, 0, 0, 0, 0] }, "\"Nothing\":{}", 12)),
		example("tab after an empty tag payload", locate({ ..base, edit: 13, byte: 23, shape: [0, 0, 0, 0, 0, 0] }, "\"Nothing\":{}", 12)),
		example("line feed after an empty tag payload", locate({ ..base, edit: 13, byte: 24, shape: [0, 0, 0, 0, 0, 0] }, "\"Nothing\":{}", 12)),
		example("carriage return after an empty tag payload", locate({ ..base, edit: 13, byte: 25, shape: [0, 0, 0, 0, 0, 0] }, "\"Nothing\":{}", 12)),
		example("no-break space inside an empty tag payload", locate({ ..base, edit: 13, byte: 20, shape: [0, 0, 0, 0, 0, 0] }, "\"Nothing\":{}", 11)),
		example("no-break space before the document", { ..base, edit: 5, byte: 20, at: 0 }),
		example("line separator after the document", { ..base, edit: 3, byte: 22 }),
		example("form feed in place of a space", locate({ ..base, edit: 6, byte: 9, style: [4, 4, 4, 4] }, " ", 0)),
		example("long document", { ..base, strs: List.repeat(List.repeat(65, 12), 12), shape: List.repeat(3, 16), nums: List.from_iter((1.U64).until(17)) }),
		example("23 and 24 byte strings", { ..base, strs: [List.repeat(0, 23), List.repeat(0, 24)] }),
	],
	test!,
	show: Str.inspect,
}).with_goals([
	"encode",
	"decode",
	"round trip",
	"mode: default",
	"mode: trailing commas",
	"mode: camel case",
	"unknown members",
	"edited text",
	"escaped strings",
	"syntax error",
	"non-JSON whitespace",
	"inserted JSON whitespace",
	"stray comma",
	"text after the document",
	"missing field",
	"type error",
	"valid document",
	"trailing commas",
	"tag without payload",
	"tag with one payload",
	"tag with two payloads",
	"null",
	"absent optional field",
	"try tuple",
	"multi-zst tag",
	"256+ tag union",
	"skipped deep json array",
	"null for missing field rejected",
	"record list codec",
	"quadratic control",
	"mutant:accept invalid syntax",
	"mutant:wrong missing field",
	"mutant:wrong type error",
	"mutant:generic invalid json on typed mismatch",
	"mutant:accept null for missing field",
	"mutant:record list codec",
	"mutant:reject unknown members",
	"mutant:dropped dict entry",
	"mutant:dropped control byte",
	"mutant:quadratic encoder",
])

## Encoding appends to one growing buffer, so its time is linear.
encoding = Bench.workload({
	name: "encode strings with escapes",
	cases: [128, 256, 512, 1024, 2048, 4096],
	setup: |n| List.repeat("text \"quoted\"\n", n),
	run: |items| Json.to_str(items).count_utf8_bytes(),
	max_growth: Linear,
})

## Decoding consumes the text once, so its time is linear.
decoding = Bench.workload({
	name: "decode a document list",
	cases: [16, 32, 64, 128, 256, 512],
	setup: |n| Json.to_str(List.repeat(doc_of({ ..base, strs: [[65, 66, 0]], shape: [3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3] }), n)),
	run: |text| {
		parsed : Try(List(Doc), _)
		parsed = Json.parse(text)
		parsed.map_ok(List.len) ?? 0
	},
	max_growth: Linear,
})

record_list_encoding = Bench.workload({
	name: "encode record list",
	cases: [128, 256, 512, 1024, 2048, 4096],
	setup: |n| List.from_iter((0.U64).until(n).iter()).map(|i| { name: "item-${i.to_str()}", note: "note-\"quoted\"-${i.to_str()}" }),
	run: |items| Json.to_str(items).count_utf8_bytes(),
	max_growth: Linear,
})

target = Star.suite([property, encoding, decoding, record_list_encoding])
