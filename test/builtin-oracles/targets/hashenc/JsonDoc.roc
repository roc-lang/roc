import JsonRef

## A typed document that reaches every derived JSON codec shape: a string,
## a boolean, integers of several widths, lists, nested lists, a tuple, a tag
## union with zero, one and two payloads, `Try`, dicts keyed by strings and
## by numbers, a nested record, a nullable field and an optional field. Field
## names with underscores exercise the CamelCase renaming.
##
## `to_json` is the JSON value the encoder must write, and `from_json` is
## the typed value (or the error classes) the decoder must produce for any
## JSON value, both written independently of the builtin codec.
JsonDoc :: {}.{
	Choice : [Nothing, Single(Str), Couple(U8, Bool)]

	Marker : [ZBlank, ZUnit({}), ZDuo({}, {})]

	Meta : { code : U32, title : Str }

	Inner : { label_text : Str, values : List(I8) }

	Doc : {
		first_name : Str,
		flag : Bool,
		small : U8,
		count : I64,
		big : U128,
		neg : I16,
		wide : I128,
		tags : List(Str),
		grid : List(List(I32)),
		pair : (U16, Str),
		choice : Choice,
		outcome : Try(Str, U32),
		index : Dict(Str, List(Str)),
		ids : Dict(U64, Bool),
		inner : Inner,
		marker : Marker,
		maybe : Try(U32, [Null]),
		members : Set(U16),
		meta : Meta,
		note : Try(Str, [Missing]),
		span : Try((U16, U16), [Unbounded]),
	}

	Mode : [Default, Trailing, Camel]

	## Decimal digits written by repeated division.
	u128_text : U128 -> Str
	u128_text = |n| {
		var $n = n
		var $out = []
		while True {
			$out = $out.prepend('0' + ($n % 10).to_u8_wrap())
			$n = $n // 10
			if $n == 0 {
				break
			}
		}
		Str.from_utf8_lossy($out)
	}

	i128_text : I128 -> Str
	i128_text = |n|
		if n >= 0 {
			u128_text(n.to_u128_wrap())
		} else {
			"-".concat(u128_text(n.to_u128_wrap().bitwise_not() + 1))
		}

	num : I128 -> JsonRef.Value
	num = |n| JNum(i128_text(n))

	field_name : Mode, Str -> Str
	field_name = |mode, name| match mode {
		Camel => camel(name)
		_ => name
	}

	## snake_case to camelCase, written over bytes.
	camel : Str -> Str
	camel = |name| {
		var $out = []
		var $upper = False
		for b in name.to_utf8() {
			if b == '_' {
				$upper = True
			} else {
				$out = $out.append(if ($upper and b >= 'a' and b <= 'z') b - 32 else b)
				$upper = False
			}
		}
		Str.from_utf8_lossy($out)
	}

	inner_json : Mode, Inner -> JsonRef.Value
	inner_json = |mode, record| JObj([(field_name(mode, "label_text"), JStr(record.label_text)), ("values", JArr(record.values.map(|v| num(v.to_i128()))))])

	meta_json : Meta -> JsonRef.Value
	meta_json = |record| JObj([("code", num(record.code.to_i128())), ("title", JStr(record.title))])

	## Record members in field-name order, as the encoder writes them.
	to_json : Mode, Doc -> JsonRef.Value
	to_json = |mode, doc| {
		f = |name| field_name(mode, name)
		note = match doc.note {
			Ok(text) => [(f("note"), JStr(text))]
			Err(Missing) => []
		}
		JObj(
			[
				("big", JNum(u128_text(doc.big))),
				(
					"choice",
					match doc.choice {
						Nothing => JStr("Nothing")
						Single(text) => JObj([("Single", JStr(text))])
						Couple(a, b) => JObj([("Couple", JArr([num(a.to_i128()), JBool(b)]))])
					},
				),
				("count", num(doc.count.to_i128())),
				(f("first_name"), JStr(doc.first_name)),
				("flag", JBool(doc.flag)),
				("grid", JArr(doc.grid.map(|row| JArr(row.map(|v| num(v.to_i128())))))),
				("ids", JObj(doc.ids.to_list().map(|(k, v)| (u128_text(k.to_u128()), JBool(v))))),
				("index", JObj(doc.index.to_list().map(|(k, v)| (k, JArr(v.map(|s| JStr(s))))))),
				("inner", inner_json(mode, doc.inner)),
				(
					"marker",
					match doc.marker {
						ZBlank => JStr("ZBlank")
						ZUnit({}) => JObj([("ZUnit", JObj([]))])
						ZDuo({}, {}) => JObj([("ZDuo", JArr([JObj([]), JObj([])]))])
					},
				),
				(
					"maybe",
					match doc.maybe {
						Ok(n) => num(n.to_i128())
						Err(Null) => JNull
					},
				),
				("members", JArr(doc.members.to_list().map(|m| num(m.to_i128())))),
				("meta", meta_json(doc.meta)),
				("neg", num(doc.neg.to_i128())),
			].concat(note).concat([
				(
					"outcome",
					match doc.outcome {
						Ok(text) => JObj([("Ok", JStr(text))])
						Err(n) => JObj([("Err", num(n.to_i128()))])
					},
				),
				("pair", JArr([num(doc.pair.0.to_i128()), JStr(doc.pair.1)])),
				("small", num(doc.small.to_i128())),
				(
					"span",
					match doc.span {
						Ok((a, b)) => JObj([("Ok", JArr([num(a.to_i128()), num(b.to_i128())]))])
						Err(Unbounded) => JObj([("Err", JStr("Unbounded"))])
					},
				),
				("tags", JArr(doc.tags.map(|s| JStr(s)))),
				("wide", num(doc.wide)),
			]),
		)
	}

	## Errors the decoder may report. `missing` lists required fields that
	## are absent, `invalid` records any value of the wrong JSON type or out of
	## range, `generic_invalid` marks positions where `Json.parse` may report
	## `"Invalid JSON"` (unknown/malformed tag names or invalid Dict key syntax)
	## rather than a typed `"Expected ..."` message, and `unspecified` records
	## a duplicate member, whose meaning the codec does not document.
	Errs : { missing : List(Str), invalid : Bool, generic_invalid : Bool, unspecified : Bool }

	Conv(a) : { value : Try(a, {}), errs : Errs }

	clean : Errs
	clean = { missing: [], invalid: False, generic_invalid: False, unspecified: False }

	merge : Errs, Errs -> Errs
	merge = |a, b| { missing: a.missing.concat(b.missing), invalid: a.invalid or b.invalid, generic_invalid: a.generic_invalid or b.generic_invalid, unspecified: a.unspecified or b.unspecified }

	ok : a -> Conv(a)
	ok = |value| { value: Ok(value), errs: clean }

	invalid : Conv(a)
	invalid = { value: Err({}), errs: { ..clean, invalid: True } }

	invalid_generic : Conv(a)
	invalid_generic = { value: Err({}), errs: { ..clean, invalid: True, generic_invalid: True } }

	both : Conv(a), Conv(b), (a, b -> c) -> Conv(c)
	both = |x, y, f| {
		errs = merge(x.errs, y.errs)
		match (x.value, y.value) {
			(Ok(a), Ok(b)) => { value: Ok(f(a, b)), errs }
			_ => { value: Err({}), errs }
		}
	}

	map : Conv(a), (a -> b) -> Conv(b)
	map = |x, f| { value: x.value.map_ok(f), errs: x.errs }

	all : List(Conv(a)) -> Conv(List(a))
	all = |items| items.fold(ok([]), |acc, item| both(acc, item, |items_so_far, v| items_so_far.append(v)))

	## `[0-9]+` without a redundant leading zero, accumulated with overflow checks.
	magnitude : List(U8) -> Try(U128, {})
	magnitude = |body| {
		if body.is_empty() or !body.all(|b| b >= '0' and b <= '9') or (body.len() > 1 and body.first() == Ok('0')) {
			return Err({})
		}
		var $m = 0.U128
		for b in body {
			$m = match $m.times_try(10) {
				Ok(t) =>
					match t.plus_try((b - '0').to_u128()) {
						Ok(next) => next
						Err(_) => return Err({})
					}
				Err(_) => return Err({})
			}
		}
		Ok($m)
	}

	## `-?(0|[1-9][0-9]*)` within [lo, hi]; no sign at all when lo is 0.
	integer : JsonRef.Value, I128, U128 -> Try(I128, {})
	integer = |value, lo, hi| match value {
		JNum(text) => {
			bytes = text.to_utf8()
			negative = bytes.first() == Ok('-')
			if negative {
				if lo >= 0 {
					return Err({})
				}
				m = magnitude(bytes.drop_first(1))?
				limit = lo.to_u128_wrap().bitwise_not() + 1
				if (m > limit) Err({}) else Ok(m.bitwise_not().plus_wrap(1).to_i128_wrap())
			} else {
				m = magnitude(bytes)?
				if (m > hi) Err({}) else Ok(m.to_i128_wrap())
			}
		}
		_ => Err({})
	}

	int : JsonRef.Value, I128, U128, (I128 -> a) -> Conv(a)
	int = |value, lo, hi, f| match integer(value, lo, hi) {
		Ok(n) => ok(f(n))
		Err(_) => invalid
	}

	u128_value : JsonRef.Value -> Conv(U128)
	u128_value = |value| match value {
		JNum(text) =>
			match magnitude(text.to_utf8()) {
				Ok(m) => ok(m)
				Err(_) => invalid
			}
		_ => invalid
	}

	str : JsonRef.Value -> Conv(Str)
	str = |value| match value {
		JStr(text) => ok(text)
		_ => invalid
	}

	bool : JsonRef.Value -> Conv(Bool)
	bool = |value| match value {
		JBool(b) => ok(b)
		_ => invalid
	}

	list : JsonRef.Value, (JsonRef.Value -> Conv(a)) -> Conv(List(a))
	list = |value, each| match value {
		JArr(items) => all(items.map(each))
		_ => invalid
	}

	## The members named `name`. Exactly one converts; none is missing (or
	## absent for an optional field); several are unspecified.
	member : List((Str, JsonRef.Value)), Str, (JsonRef.Value -> Conv(a)) -> Conv(a)
	member = |fields, name, each| {
		found = fields.keep_if(|(k, _)| k == name)
		match found {
			[] => { value: Err({}), errs: { ..clean, missing: [name] } }
			[(_, v)] => each(v)
			_ => { value: Err({}), errs: { ..clean, unspecified: True } }
		}
	}

	optional : List((Str, JsonRef.Value)), Str, (JsonRef.Value -> Conv(a)) -> Conv(Try(a, [Missing]))
	optional = |fields, name, each| {
		found = fields.keep_if(|(k, _)| k == name)
		match found {
			[] => ok(Err(Missing))
			[(_, v)] => map(each(v), |x| Ok(x))
			_ => { value: Err({}), errs: { ..clean, unspecified: True } }
		}
	}

	## A tag is a bare string when it has no payload, or an object with one
	## member: an empty object, the single payload, or an array of payloads.
	tag : JsonRef.Value -> Try((Str, [Bare, Payload(JsonRef.Value)]), [WrongKind, Generic])
	tag = |value| match value {
		JStr(name) => Ok((name, Bare))
		JObj([(name, payload)]) => Ok((name, Payload(payload)))
		JObj(_) => Err(Generic)
		_ => Err(WrongKind)
	}

	no_payload : [Bare, Payload(JsonRef.Value)] -> Bool
	no_payload = |p| match p {
		Bare => True
		Payload(JObj([])) => True
		_ => False
	}

	zst_obj : JsonRef.Value -> Conv({})
	zst_obj = |value| match value {
		JObj(_) => ok({})
		_ => invalid
	}

	choice : JsonRef.Value -> Conv(Choice)
	choice = |value| match tag(value) {
		Ok(("Nothing", p)) => if (no_payload(p)) ok(Nothing) else invalid_generic
		Ok(("Single", Payload(v))) => map(str(v), |s| Single(s))
		Ok(("Couple", Payload(JArr([a, b])))) => both(int(a, 0, 255, |n| n.to_u8_wrap()), bool(b), |x, y| Couple(x, y))
		Ok(("Couple", Payload(_))) => invalid
		Err(WrongKind) => invalid
		_ => invalid_generic
	}

	marker : JsonRef.Value -> Conv(Marker)
	marker = |value| match tag(value) {
		Ok(("ZBlank", p)) => if (no_payload(p)) ok(ZBlank) else invalid_generic
		Ok(("ZUnit", Payload(v))) => map(zst_obj(v), |{}| ZUnit({}))
		Ok(("ZDuo", Payload(JArr([a, b])))) => both(zst_obj(a), zst_obj(b), |{}, {}| ZDuo({}, {}))
		Ok(("ZDuo", Payload(_))) => invalid
		Err(WrongKind) => invalid
		_ => invalid_generic
	}

	outcome : JsonRef.Value -> Conv(Try(Str, U32))
	outcome = |value| match tag(value) {
		Ok(("Ok", Payload(v))) => map(str(v), |s| Ok(s))
		Ok(("Err", Payload(v))) => int(v, 0, 4294967295, |n| Err(n.to_u32_wrap()))
		Err(WrongKind) => invalid
		_ => invalid_generic
	}

	u16_pair : JsonRef.Value -> Conv((U16, U16))
	u16_pair = |value| match value {
		JArr([a, b]) => both(int(a, 0, 65535, |n| n.to_u16_wrap()), int(b, 0, 65535, |n| n.to_u16_wrap()), |x, y| (x, y))
		_ => invalid
	}

	unbounded : JsonRef.Value -> Conv([Unbounded])
	unbounded = |value| match tag(value) {
		Ok(("Unbounded", p)) => if (no_payload(p)) ok(Unbounded) else invalid_generic
		Err(WrongKind) => invalid
		_ => invalid_generic
	}

	span : JsonRef.Value -> Conv(Try((U16, U16), [Unbounded]))
	span = |value| match tag(value) {
		Ok(("Ok", Payload(v))) => map(u16_pair(v), |p| Ok(p))
		Ok(("Err", Payload(v))) => map(unbounded(v), |u| Err(u))
		Err(WrongKind) => invalid
		_ => invalid_generic
	}

	pair : JsonRef.Value -> Conv((U16, Str))
	pair = |value| match value {
		JArr([a, b]) => both(int(a, 0, 65535, |n| n.to_u16_wrap()), str(b), |x, y| (x, y))
		_ => invalid
	}

	## Object members as dict entries. A repeated key is unspecified.
	entries : JsonRef.Value, (Str -> Try(k, {})), (JsonRef.Value -> Conv(v)) -> Conv(Dict(k, v))
		where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
	entries = |value, key, each| match value {
		JObj(fields) => {
			keys = fields.map(|(k, _)| k)
			if Set.from_list(keys).len() != keys.len() {
				return { value: Err({}), errs: { ..clean, unspecified: True } }
			}
			fields.fold(
				ok(Dict.empty()),
				|acc, (k, v)| match key(k) {
					Ok(typed) => both(acc, each(v), |d, x| d.insert(typed, x))
					Err(_) => both(acc, invalid_generic, |d, _| d)
				},
			)
		}
		_ => invalid
	}

	u64_key : Str -> Try(U64, {})
	u64_key = |text| integer(JNum(text), 0, 18446744073709551615).map_ok(|n| n.to_u64_wrap())

	inner : Mode, JsonRef.Value -> Conv(Inner)
	inner = |mode, value| match value {
		JObj(fields) =>
			both(
				member(fields, field_name(mode, "label_text"), str),
				member(fields, "values", |v| list(v, |x| int(x, -128, 127, |n| n.to_i8_wrap()))),
				|label_text, values| { label_text, values },
			)
		_ => invalid
	}

	meta : JsonRef.Value -> Conv(Meta)
	meta = |value| match value {
		JObj(fields) =>
			both(
				member(fields, "code", |v| int(v, 0, 4294967295, |n| n.to_u32_wrap())),
				member(fields, "title", str),
				|code, title| { code, title },
			)
		_ => invalid
	}

	nullable : JsonRef.Value -> Conv(Try(U32, [Null]))
	nullable = |value| match value {
		JNull => ok(Err(Null))
		_ => int(value, 0, 4294967295, |n| Ok(n.to_u32_wrap()))
	}

	from_json : Mode, JsonRef.Value -> Conv(Doc)
	from_json = |mode, value| match value {
		JObj(fields) => {
			f = |name| field_name(mode, name)
			m = |name, each| member(fields, name, each)
			a = both(m("big", u128_value), m("choice", choice), |big, c| (big, c))
			b = both(m("count", |v| int(v, -9223372036854775808, 9223372036854775807, |n| n.to_i64_wrap())), m(f("first_name"), str), |count, first_name| (count, first_name))
			c = both(m("flag", bool), m("grid", |v| list(v, |row| list(row, |x| int(x, -2147483648, 2147483647, |n| n.to_i32_wrap())))), |flag, grid| (flag, grid))
			d = both(m("ids", |v| entries(v, u64_key, bool)), m("index", |v| entries(v, |k| Ok(k), |x| list(x, str))), |ids, index| (ids, index))
			e = both(both(m("inner", |v| inner(mode, v)), m("marker", marker), |inn, mk| (inn, mk)), m("maybe", nullable), |(inn, mk), maybe| (inn, mk, maybe))
			g0 = both(m("neg", |v| int(v, -32768, 32767, |n| n.to_i16_wrap())), optional(fields, f("note"), str), |neg, note| (neg, note))
			g1 = both(m("members", |v| map(list(v, |x| int(x, 0, 65535, |n| n.to_u16_wrap())), Set.from_list)), m("meta", meta), |members, mt| (members, mt))
			g = both(g0, g1, |pair_so_far, mem_meta| (pair_so_far, mem_meta))
			h = both(m("outcome", outcome), m("pair", pair), |o, p| (o, p))
			i0 = both(m("small", |v| int(v, 0, 255, |n| n.to_u8_wrap())), m("span", span), |small, sp| (small, sp))
			i = both(i0, m("tags", |v| list(v, str)), |(small, sp), tags| (small, sp, tags))
			j = m("wide", |v| int(v, -170141183460469231731687303715884105728, 170141183460469231731687303715884105727, |n| n))
			ab = both(a, b, |x, y| (x, y))
			cd = both(c, d, |x, y| (x, y))
			eg = both(e, g, |x, y| (x, y))
			hi = both(h, i, |x, y| (x, y))
			abcd = both(ab, cd, |x, y| (x, y))
			eghi = both(eg, hi, |x, y| (x, y))
			both(
				both(abcd, eghi, |x, y| (x, y)),
				j,
				|((((big, ch), (count, first_name)), ((flag, grid), (ids, index))), (((inn, mk, maybe), ((neg, note), (members, mt))), ((out, pr), (small, sp, tags)))), wide| {
					first_name,
					flag,
					small,
					count,
					big,
					neg,
					wide,
					tags,
					grid,
					pair: pr,
					choice: ch,
					outcome: out,
					index,
					ids,
					inner: inn,
					marker: mk,
					maybe,
					members,
					meta: mt,
					note,
					span: sp,
				},
			)
		}
		_ => invalid
	}
}
