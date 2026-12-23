## A custom record format over key/value tokens whose `parse_record_field`
## resolves keys itself through the FieldNames intrinsics: it renames the
## fields (`Upper` mode), lists candidates of the key's byte length with
## `for_size`, compares them with `FieldName.name`, and returns `Field`.
##
## On its first call it also records what `iter`, `for_size`,
## `shortest_name` and `longest_name` report, as text in the state, so the
## caller can compare them with the record's declared fields.
RecordFormat := [Exact, Upper, AnyCandidate].{
	State :: { tokens : List(Str), seen : List(Str) }

	## Top-level polymorphic constants holding FieldNames operations read across
	## storage/freeze boundaries inside `parse_record_field` (#14047).
	poly_field_ops = {
		count: |fs| List.from_iter(Encoding.FieldName.FieldNames.iter(fs)).len(),
		bounds: |fs| (Encoding.FieldName.FieldNames.shortest_name(fs), Encoding.FieldName.FieldNames.longest_name(fs)),
		boxed: Box.box(Encoding.FieldName.FieldNames.shortest_name),
		first_name: |fs| List.from_iter(Encoding.FieldName.FieldNames.iter(fs)).first().map_ok(Encoding.FieldName.name),
		unused: [IterFn(Encoding.FieldName.FieldNames.iter), SizeFn(Encoding.FieldName.FieldNames.for_size)],
	}

	poly_field_list = [Encoding.FieldName.FieldNames.shortest_name, Encoding.FieldName.FieldNames.longest_name]

	start : List(Str) -> State
	start = |tokens| State.{ tokens, seen: [] }

	tokens_of : State -> List(Str)
	tokens_of = |state| state.tokens

	seen_of : State -> List(Str)
	seen_of = |state| state.seen

	upper : Str -> Str
	upper = |name| Str.from_utf8_lossy(name.to_utf8().map(|b| if (b >= 'a' and b <= 'z') b - 32 else b))

	before : Str, Str -> Bool
	before = |a, b| {
		x = a.to_utf8()
		y = b.to_utf8()
		var $i = 0
		while $i < x.len() and $i < y.len() {
			p = x.get($i) ?? 0
			q = y.get($i) ?? 0
			if p != q {
				return p < q
			}
			$i = $i + 1
		}
		x.len() < y.len()
	}

	## Names joined in sorted order, so the record shows a set.
	listed : List(Str) -> Str
	listed = |names| names.fold(
		[],
		|acc, n| {
			at = acc.find_first_index(|m| before(n, m)) ?? acc.len()
			acc.insert(at, n) ?? acc.append(n)
		},
	)
		|> Str.join_with(",")

	missing_field : RecordFormat, Str -> [Missing(Str), Bad]
	missing_field = |_, name| Missing(name)

	rename_field : RecordFormat, Str -> Str
	rename_field = |format, name| match format {
		Upper => upper(name)
		_ => name
	}

	parse_str : RecordFormat, State -> Try({ value : Str, rest : State }, [Missing(Str), Bad])
	parse_str = |_, state| match state.tokens {
		[value, ..] => Ok({ value, rest: State.{ tokens: state.tokens.drop_first(1), seen: state.seen } })
		[] => Err(Bad)
	}

	parse_u64 : RecordFormat, State -> Try({ value : U64, rest : State }, [Missing(Str), Bad])
	parse_u64 = |_, state| match state.tokens {
		[text, ..] =>
			match U64.from_str(text) {
				Ok(value) => Ok({ value, rest: State.{ tokens: state.tokens.drop_first(1), seen: state.seen } })
				Err(_) => Err(Bad)
			}
		[] => Err(Bad)
	}

	parse_record_start : RecordFormat, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Missing(Str), Bad])
	parse_record_start = |_, state| Ok(Uncounted(state))

	parse_record_field : RecordFormat,
	Encoding.FieldName.FieldNames(_shape),
	State -> Try(
		[
			Field({ field : Encoding.FieldName(_shape), rest : State }),
			TryField({ name : Str, rest : State }),
			TryFieldCaseless({ name : Str, rest : State }),
			Continue(State),
			Done(State),
		],
		[Missing(Str), Bad],
	)
	parse_record_field = |format, fields, state| {
		names = match format {
			Upper => Encoding.FieldName.FieldNames.rename_fields(fields, upper)
			_ => fields
		}
		rebound_count = poly_field_ops.count
		rebound_bounds = poly_field_ops.bounds
		rebound_boxed = Box.unbox(poly_field_ops.boxed)
		rebound_first = poly_field_ops.first_name
		if rebound_count(names) != 3 or rebound_bounds(names) != (1, 10) or rebound_boxed(names) != 1 or rebound_first(names).is_err() {
			crash "polymorphic FieldNames constant failed inside parse_record_field"
		}
		if (poly_field_list.first() ?? Encoding.FieldName.FieldNames.shortest_name)(names) != 1 or poly_field_ops.unused.is_empty() {
			crash "FieldNames wrapper list failed"
		}
		seen =
			if state.seen.is_empty() {
				all = List.from_iter(Encoding.FieldName.FieldNames.iter(names)).map(Encoding.FieldName.name)
				sizes = List.from_iter((0.U64).until(13)).map(|n| "size ${n.to_str()}: ${listed(List.from_iter(Encoding.FieldName.FieldNames.for_size(names, n)).map(Encoding.FieldName.name))}")
				[
					"iter: ${listed(all)}",
					"shortest: ${Encoding.FieldName.FieldNames.shortest_name(names).to_str()}",
					"longest: ${Encoding.FieldName.FieldNames.longest_name(names).to_str()}",
				].concat(sizes)
			} else {
				state.seen
			}
		match state.tokens {
			[] => Ok(Done(State.{ tokens: [], seen }))
			[key, ..] => {
				rest = state.tokens.drop_first(1)
				candidates = List.from_iter(Encoding.FieldName.FieldNames.for_size(names, key.count_utf8_bytes()))
				chosen = match format {
					AnyCandidate => candidates.first()
					_ => candidates.find_first(|f| Encoding.FieldName.name(f) == key)
				}
				match chosen {
					Ok(field) => Ok(Field({ field, rest: State.{ tokens: rest, seen } }))
					Err(_) => Ok(Continue(State.{ tokens: rest.drop_first(1), seen }))
				}
			}
		}
	}

	parse_record_after_field : RecordFormat, State -> Try([Continue(State), Done(State)], [Missing(Str), Bad])
	parse_record_after_field = |_, state| Ok(Continue(state))

	skip_record_field : RecordFormat, State -> Try(State, [Missing(Str), Bad])
	skip_record_field = |_, state| Ok(State.{ tokens: state.tokens.drop_first(1), seen: state.seen })
}
