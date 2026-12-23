import pf.Star
import OraclePolicy

## Reference model and storage shapes shared by the `elemsDict*` targets.
##
## The model is a `List((U8, U8))` of raw keys and values in `Dict`'s
## documented iteration order: an insertion appends, an overwrite keeps its
## position, and a removal moves the last entry into the removed position.
## It never consults `Dict` or `Set` to decide membership or order.
##
## A `Shape` turns raw bytes into logically equal keys and values with
## different storage: plain bytes, heap keys with heap list values, and heap
## keys whose values are dictionaries of heap lists. Every string is longer
## than the 23-byte small-string limit and encodes its raw byte in its
## length, so decoding never parses and every payload is refcounted.
DictModel :: {}.{

	Model : List((U8, U8))

	## `show_key` and `show_value` render a raw byte the way `Str.inspect`
	## renders the shaped key or value, without rendering a `Dict`.
	Shape(k, v) : { name : Str, key : U8 -> k, value : U8 -> v, key_raw : k -> U8, value_raw : v -> U8, show_key : U8 -> Str, show_value : U8 -> Str }

	text : Str, U8 -> Str
	text = |letter, raw| letter.repeat(24 + raw.to_u64())

	valid_text : Str, Str -> Bool
	valid_text = |letter, s| {
		n = s.count_utf8_bytes()
		n >= 24 and n < 24 + 256 and s == text(letter, (n - 24).to_u8_wrap())
	}

	untext : Str -> U8
	untext = |s| {
		n = s.count_utf8_bytes()
		if n < 24 {
			crash "DictModel.untext: string shorter than 24 bytes: ${s}"
		}
		(n - 24).to_u8_wrap()
	}

	bytes : Shape(U8, U8)
	bytes = { name: "bytes", key: |r| r, value: |r| r, key_raw: |r| r, value_raw: |r| r, show_key: |r| r.to_str(), show_value: |r| r.to_str() }

	quoted : Str, U8 -> Str
	quoted = |letter, raw| "\"${text(letter, raw)}\""

	heap : Shape(Str, List(Str))
	heap = {
		name: "heap",
		key: |r| text("k", r),
		value: |r| [text("v", r), text("w", r)],
		key_raw: |k| if (valid_text("k", k)) untext(k) else crash "a heap key lost its shape",
		value_raw: |v| match v {
			[a, b] if valid_text("v", a) and valid_text("w", b) and untext(a) == untext(b) => untext(a)
			_ => crash "a heap value lost its shape"
		},
		show_key: |r| quoted("k", r),
		show_value: |r| "[${quoted("v", r)}, ${quoted("w", r)}]",
	}

	nested : Shape(Str, Dict(Str, List(Str)))
	nested = {
		name: "nested",
		key: |r| text("k", r),
		value: |r| Dict.single(text("n", r), [text("i", r)]),
		key_raw: |k| if (valid_text("k", k)) untext(k) else crash "a nested key lost its shape",
		value_raw: |d| match d.to_list() {
			[(k, [i])] if valid_text("n", k) and valid_text("i", i) and untext(k) == untext(i) => untext(k)
			_ => crash "a nested value lost its shape"
		},
		show_key: |r| quoted("k", r),
		show_value: |r| render([(r, r)], |x| quoted("n", x), |x| "[${quoted("i", x)}]"),
	}

	## Reference operations.
	find : Model, U8 -> Try(U8, [KeyNotFound])
	find = |model, key|
		match model.find_first(|(k, _)| k == key) {
			Ok((_, v)) => Ok(v)
			Err(_) => Err(KeyNotFound)
		}

	present : Model, U8 -> Bool
	present = |model, key| model.any(|(k, _)| k == key)

	insert : Model, U8, U8 -> Model
	insert = |model, key, value|
		if present(model, key) {
			model.map(|(k, v)| if (k == key) (k, value) else (k, v))
		} else {
			model.append((key, value))
		}

	remove : Model, U8 -> Model
	remove = |model, key| {
		if !present(model, key) {
			return model
		}
		last = model.last() ?? crash "DictModel.remove: non-empty model has no last entry"
		model.take_first(model.len() - 1).map(|(k, v)| if (k == key) last else (k, v))
	}

	from_pairs : List((U8, U8)) -> Model
	from_pairs = |pairs| pairs.fold([], |m, (k, v)| insert(m, k, v))

	## Distinct keys in first-occurrence order, as a dictionary built from
	## them iterates.
	distinct : List(U8) -> List(U8)
	distinct = |keys| keys.fold([], |acc, k| if (acc.contains(k)) acc else acc.append(k))

	rev : List(a) -> List(a)
	rev = |xs| xs.fold([], |acc, x| acc.prepend(x))

	## Build a uniquely owned dictionary holding exactly the model, with
	## room for `extra` more entries in both the bucket table and the
	## entry list.
	build : Shape(k, v), Model, U64 -> Dict(k, v)
		where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
	build = |shape, model, extra| model.fold(Dict.with_capacity(model.len() + extra), |d, (k, v)| d.insert((shape.key)(k), (shape.value)(v)))

	## Decode a dictionary's entries in iteration order.
	observe : Shape(k, v), Dict(k, v) -> Model
	observe = |shape, dict| dict.to_list().map(|(k, v)| ((shape.key_raw)(k), (shape.value_raw)(v)))

	Failure : [Correct, WrongCount, WrongMembers, WrongOrder, WrongValue, Misaligned]

	## Judge an observed entry list, and the separately observed keys and
	## values, against the model.
	judge : Model, Model, List(U8), List(U8) -> Failure
	judge = |expected, actual, keys, values| {
		if actual.len() != expected.len() or keys.len() != expected.len() or values.len() != expected.len() {
			return WrongCount
		}
		if actual != expected {
			same_keys = sort(actual.map(|(k, _)| k)) == sort(expected.map(|(k, _)| k))
			if !same_keys {
				return WrongMembers
			}
			in_order = actual.map(|(k, _)| k) == expected.map(|(k, _)| k)
			return if (in_order) WrongValue else WrongOrder
		}
		if keys != expected.map(|(k, _)| k) or values != expected.map(|(_, v)| v) {
			return Misaligned
		}
		Correct
	}

	sort : List(U8) -> List(U8)
	sort = |xs| xs.sort_with(|a, b| if (a < b) Before else if (a > b) After else Same)

	## Render a dictionary the way `Dict.to_inspect` documents, from the
	## model and `Str.inspect` of each key and value alone.
	render : Model, (U8 -> Str), (U8 -> Str) -> Str
	render = |model, show_key, show_value| {
		body = Str.join_with(model.map(|(k, v)| "(${show_key(k)}, ${show_value(v)})"), ", ")
		"Dict.from_list([${body}])"
	}

	## The live allocations a freshly built value owns, measured from a
	## runtime byte so that nothing is folded into static storage.
	owned! : Str, (() => a) => U64
	owned! = |label, make| {
		built = Star.measure!(label, make)
		actual = built.stats.exit_live_allocs + OraclePolicy.when_boxy(1, 0)
		if (actual >= built.stats.entry_live_allocs) actual - built.stats.entry_live_allocs else 0
	}

	unbox_stats : Star.Stats -> Star.Stats
	unbox_stats = |stats| {
		adjusted =
			if stats.entry_live_allocs > 0 and stats.deallocs > 0 {
				{ ..stats, entry_live_allocs: stats.entry_live_allocs - 1, deallocs: stats.deallocs - 1 }
			} else {
				stats
			}
		OraclePolicy.when_boxy(adjusted, stats)
	}

	## Refcounted `List(U64)` keys with plain `U8` values for dead-binding
	## and shared-table mutation checks (`#13722`).
	list_keys : Shape(List(U64), U8)
	list_keys = {
		name: "list_keys",
		key: |r| [r.to_u64(), r.to_u64() + 100],
		value: |r| r,
		key_raw: |xs| match xs {
			[a, b] if a < 256 and b == a + 100 => a.to_u8_wrap()
			_ => crash "a List(U64) key lost its shape"
		},
		value_raw: |r| r,
		show_key: |r| "[${r.to_str()}, ${(r.to_u64() + 100).to_str()}]",
		show_value: |r| r.to_str(),
	}

	## >6-entry seed-0 static `Dict` constant compiled into static storage
	## (`STATIC-SEED`), used to verify runtime reseeding and CoW isolation.
	static_seed_pairs : List((U8, U8))
	static_seed_pairs = [(10, 100), (11, 101), (12, 102), (13, 103), (14, 104), (15, 105), (16, 106), (17, 107)]

	static_seed_dict : Dict(U8, U8)
	static_seed_dict = Dict.from_list([(10, 100), (11, 101), (12, 102), (13, 103), (14, 104), (15, 105), (16, 106), (17, 107)])
}
