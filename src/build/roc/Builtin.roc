Builtin :: [].{
	# A format implements the container protocol below to be usable with derived
	# parsers and encoders. Every method is resolved per encoding type, so a
	# format only needs the methods the shapes its users parse actually reach:
	# a format with no tuple syntax simply omits parse_tuple_*, and using a
	# tuple with it is a compile-time error rather than a runtime one.
	#
	# Containers come in two kinds.
	#
	# Fixed-arity sequences (tuples, and the payloads of a tag) have an arity
	# the shape already fixes, so the format never decides when they end. It
	# receives the count and returns plain states:
	#
	#     parse_tuple_start : encoding, state, U64 -> Try(state, err)
	#     parse_tuple_next  : encoding, state, U64, U64 -> Try(state, err)
	#     parse_tuple_end   : encoding, state, U64 -> Try(state, err)
	#
	# parse_tuple_next runs before every item after the first and receives
	# that item's zero-based index along with the total. Because the format
	# knows the expected arity, it is the one that reports an arity mismatch,
	# at the position where it can say what it actually found.
	#
	# Variable-length containers (lists, sets, records, dicts) begin with a
	# start method that reports whether the format knows the entry count up
	# front:
	#
	#     parse_list_start : encoding, state
	#         -> Try([Counted({ len : U64, rest : state }), Uncounted(state)], err)
	#
	# Counted means the driver reads exactly len entries and preallocates,
	# calling nothing between one entry and the next. It still calls whatever
	# reads an entry itself: parse_record_field for a record's name, and
	# parse_dict_after_key for whatever sits between a key and its value. A
	# length-prefixed binary format returns Counted and needs no state of its
	# own to track where it is. A format that is both length-prefixed and
	# separated must return Uncounted and count in its own state, which keeps
	# the counted path free of between-entry calls.
	#
	# Uncounted drives an event loop instead. For lists:
	#
	#     parse_list_next       : encoding, state -> Try([Item(state), Done(state)], err)
	#     parse_list_after_item : encoding, state -> Try([Continue(state), Done(state)], err)
	#
	# Records use parse_record_start, then parse_record_field to read a field
	# name, then parse_record_after_field. A field event may also be Continue,
	# which means the format consumed an entry itself and the cursor is already
	# at the next boundary; that is how a format skips entries it can rule out
	# without tokenizing them. Dicts use parse_dict_start, parse_dict_next,
	# parse_dict_after_key between a key and its value, and
	# parse_dict_after_entry.
	#
	# Every fallible operation, including custom nested parsers and tag
	# payload callbacks, uses the same format-owned err type. A required
	# field that was not read calls missing_field : encoding, Str -> err.
	# Optional and defaulted fields retain their absent-field values.
	#
	# A dict key that the format renders as a key string—a Str, a Bool, a
	# number, or a tag union whose tags all lack payloads—is read and written
	# by the parse_key_* and encode_key_* methods. Any other key is read and
	# written by the key type's own codec, after parse_key_start or
	# encode_key_start opens the key position. A format whose key position only
	# holds strings, as JSON's does, implements the key-string methods and not
	# those two, so a dict keyed by a record is rejected against that format
	# rather than by a rule every format shares.
	Encoding :: {}.{
		# Compiler-generated structural record field-name metadata used by derived
		# parsers. The phantom _shape ties a FieldName handle to the exact
		# FieldNames value that produced it, so generated parsers can dispatch
		# without user-visible slots. Users can only observe a FieldName through
		# FieldName.name. Compiler-generated code supplies a hidden backing value
		# with the record-slot index and metadata.
		FieldName(_shape) :: { index : U64, name : Str, name_len : U64 }.{
			FieldNames(_shape) :: {}.{
				rename_fields : FieldNames(_shape), (Str -> Str) -> FieldNames(_shape)
				shortest_name : FieldNames(_shape) -> U64
				longest_name : FieldNames(_shape) -> U64
				iter : FieldNames(_shape) -> Iter(FieldName(_shape))
				for_size : FieldNames(_shape), U64 -> Iter(FieldName(_shape))
			}

			name : FieldName(_shape) -> Str
		}

		ParseTagUnionSpec(_shape, _encoding, _state, _err) :: {}.{

			## After a format reads the tag name, the generated parser calls
			## start_payloads once, next_payload before each payload after the
			## first (with its zero-based index and the total count), and
			## finish_payloads once after the final payload.
			parse : ParseTagUnionSpec(_shape, _encoding, _state, _err),
			{
				tag : Str,
				encoding : _encoding,
				state : _state,
				start_payloads : _state, U64 -> Try(_state, _err),
				next_payload : _state, U64, U64 -> Try(_state, _err),
				finish_payloads : _state, U64 -> Try(_state, _err),
				missing : _err,
			} -> Try({ value : _shape, rest : _state }, _err)
		}

		JsonState :: [Input(Str)]
		JsonEncodeState :: { output : List(U8) }
		JsonContainerEncodeState :: { output : List(U8), needs_comma : Bool }

		Json :: {}.{
			parse_str : JsonEncoding, JsonState -> Try({ value : Str, rest : JsonState }, [InvalidJson(Str)])
			parse_str = |encoding, state| JsonEncoding.parse_str(encoding, state)

			parse_bool : JsonEncoding, JsonState -> Try({ value : Bool, rest : JsonState }, [InvalidJson(Str)])
			parse_bool = |encoding, state| JsonEncoding.parse_bool(encoding, state)

			parse_u8 : JsonEncoding, JsonState -> Try({ value : U8, rest : JsonState }, [InvalidJson(Str)])
			parse_u8 = |encoding, state| JsonEncoding.parse_u8(encoding, state)

			parse_i8 : JsonEncoding, JsonState -> Try({ value : I8, rest : JsonState }, [InvalidJson(Str)])
			parse_i8 = |encoding, state| JsonEncoding.parse_i8(encoding, state)

			parse_u16 : JsonEncoding, JsonState -> Try({ value : U16, rest : JsonState }, [InvalidJson(Str)])
			parse_u16 = |encoding, state| JsonEncoding.parse_u16(encoding, state)

			parse_i16 : JsonEncoding, JsonState -> Try({ value : I16, rest : JsonState }, [InvalidJson(Str)])
			parse_i16 = |encoding, state| JsonEncoding.parse_i16(encoding, state)

			parse_u32 : JsonEncoding, JsonState -> Try({ value : U32, rest : JsonState }, [InvalidJson(Str)])
			parse_u32 = |encoding, state| JsonEncoding.parse_u32(encoding, state)

			parse_i32 : JsonEncoding, JsonState -> Try({ value : I32, rest : JsonState }, [InvalidJson(Str)])
			parse_i32 = |encoding, state| JsonEncoding.parse_i32(encoding, state)

			parse_u64 : JsonEncoding, JsonState -> Try({ value : U64, rest : JsonState }, [InvalidJson(Str)])
			parse_u64 = |encoding, state| JsonEncoding.parse_u64(encoding, state)

			parse_i64 : JsonEncoding, JsonState -> Try({ value : I64, rest : JsonState }, [InvalidJson(Str)])
			parse_i64 = |encoding, state| JsonEncoding.parse_i64(encoding, state)

			parse_u128 : JsonEncoding, JsonState -> Try({ value : U128, rest : JsonState }, [InvalidJson(Str)])
			parse_u128 = |encoding, state| JsonEncoding.parse_u128(encoding, state)

			parse_i128 : JsonEncoding, JsonState -> Try({ value : I128, rest : JsonState }, [InvalidJson(Str)])
			parse_i128 = |encoding, state| JsonEncoding.parse_i128(encoding, state)

			parse_dec : JsonEncoding, JsonState -> Try({ value : Dec, rest : JsonState }, [InvalidJson(Str)])
			parse_dec = |encoding, state| JsonEncoding.parse_dec(encoding, state)

			parse_f32 : JsonEncoding, JsonState -> Try({ value : F32, rest : JsonState }, [InvalidJson(Str)])
			parse_f32 = |encoding, state| JsonEncoding.parse_f32(encoding, state)

			parse_f64 : JsonEncoding, JsonState -> Try({ value : F64, rest : JsonState }, [InvalidJson(Str)])
			parse_f64 = |encoding, state| JsonEncoding.parse_f64(encoding, state)

			parse_null : JsonEncoding, JsonState -> Try(JsonState, [InvalidJson(Str)])
			parse_null = |encoding, state| JsonEncoding.parse_null(encoding, state)

			parse_list_start : JsonEncoding, JsonState -> Try([Counted({ len : U64, rest : JsonState }), Uncounted(JsonState)], [InvalidJson(Str)])
			parse_list_start = |encoding, state| JsonEncoding.parse_list_start(encoding, state)

			parse_list_next : JsonEncoding, JsonState -> Try([Item(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_list_next = |encoding, state| JsonEncoding.parse_list_next(encoding, state)

			parse_list_after_item : JsonEncoding, JsonState -> Try([Continue(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_list_after_item = |encoding, state| JsonEncoding.parse_list_after_item(encoding, state)

			parse_tuple_start : JsonEncoding, JsonState, U64 -> Try(JsonState, [InvalidJson(Str)])
			parse_tuple_start = |encoding, state, len| JsonEncoding.parse_tuple_start(encoding, state, len)

			parse_tuple_next : JsonEncoding, JsonState, U64, U64 -> Try(JsonState, [InvalidJson(Str)])
			parse_tuple_next = |encoding, state, index, len| JsonEncoding.parse_tuple_next(encoding, state, index, len)

			parse_tuple_end : JsonEncoding, JsonState, U64 -> Try(JsonState, [InvalidJson(Str)])
			parse_tuple_end = |encoding, state, len| JsonEncoding.parse_tuple_end(encoding, state, len)

			encode_str : JsonEncoding, Str, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_str = |_, value, state| JsonEncoding.encode_str(value, state)

			encode_bool : JsonEncoding, Bool, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_bool = |_, value, state| JsonEncoding.encode_bool(value, state)

			encode_u8 : JsonEncoding, U8, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u8 = |_, value, state| JsonEncoding.encode_u8(value, state)

			encode_i8 : JsonEncoding, I8, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i8 = |_, value, state| JsonEncoding.encode_i8(value, state)

			encode_u16 : JsonEncoding, U16, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u16 = |_, value, state| JsonEncoding.encode_u16(value, state)

			encode_i16 : JsonEncoding, I16, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i16 = |_, value, state| JsonEncoding.encode_i16(value, state)

			encode_u32 : JsonEncoding, U32, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u32 = |_, value, state| JsonEncoding.encode_u32(value, state)

			encode_i32 : JsonEncoding, I32, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i32 = |_, value, state| JsonEncoding.encode_i32(value, state)

			encode_u64 : JsonEncoding, U64, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u64 = |_, value, state| JsonEncoding.encode_u64(value, state)

			encode_i64 : JsonEncoding, I64, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i64 = |_, value, state| JsonEncoding.encode_i64(value, state)

			encode_u128 : JsonEncoding, U128, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u128 = |_, value, state| JsonEncoding.encode_u128(value, state)

			encode_i128 : JsonEncoding, I128, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i128 = |_, value, state| JsonEncoding.encode_i128(value, state)

			encode_dec : JsonEncoding, Dec, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_dec = |_, value, state| JsonEncoding.encode_dec(value, state)

			encode_f32 : JsonEncoding, F32, JsonEncodeState -> Try(JsonEncodeState, [Infinity, NaN, NegativeInfinity])
			encode_f32 = |_, value, state| JsonEncoding.encode_f32(value, state)

			encode_f64 : JsonEncoding, F64, JsonEncodeState -> Try(JsonEncodeState, [Infinity, NaN, NegativeInfinity])
			encode_f64 = |_, value, state| JsonEncoding.encode_f64(value, state)

			encode_null : JsonEncoding, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_null = |_, state| JsonEncoding.encode_null(state)

			## write_payloads supplies each tag payload in source order.
			encode_tag : JsonEncoding, JsonEncodeState, Str, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_tag = |_, state, tag, count, write_payloads| JsonEncoding.encode_tag(state, tag, count, write_payloads)

			encode_record : JsonEncoding, JsonEncodeState, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, Str, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_record = |_, state, count, write_fields| JsonEncoding.encode_record(state, count, write_fields)

			encode_tuple : JsonEncoding, JsonEncodeState, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_tuple = |_, state, count, write_items| JsonEncoding.encode_tuple(state, count, write_items)

			encode_list : JsonEncoding, JsonEncodeState, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_list = |_, state, count, write_items| JsonEncoding.encode_list(state, count, write_items)

			encode_dict : JsonEncoding, JsonEncodeState, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)), (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_dict = |_, state, count, write_entries| JsonEncoding.encode_dict(state, count, write_entries)

			## Names the requirement that a value can be written as JSON, so a
			## signature can say "JSON-encodable" without naming the encoder's
			## internal format and output-state types.
			a.Encodable(err) :
				where [
					a.encoder_for : JsonEncoding -> (a, JsonEncodeState -> Try(JsonEncodeState, err)),
				]

			## Names the requirement that a value can be read from JSON, so a
			## signature can say "JSON-parseable" without naming the parser's
			## internal format and cursor types.
			a.Parseable(errs) :
				where [
					a.parser_for : JsonEncoding -> (JsonState -> Try({ value : a, rest : JsonState }, errs)),
				]

			to_str : a -> Str where [a.Encodable([])]
			to_str = |value| {
				Shape : a
				encode_shape = Shape.encoder_for(JsonEncoding.Default)
				Ok(encoded) = encode_shape(value, JsonEncodeState.{ output: u8_list_with_capacity(64) })

				Str.from_utf8_lossy(encoded.output)
			}

			## Encode a value as JSON text, returning `Err` when the value cannot
			## be represented in JSON. For example, `F32` and `F64` values can be
			## finite numbers, `NaN`, positive infinity, or negative infinity, but
			## JSON can only represent the finite number case.
			to_str_try : a -> Try(Str, err) where [a.Encodable(err)]
			to_str_try = |value| {
				Shape : a
				encode_shape = Shape.encoder_for(JsonEncoding.Default)
				encoded = encode_shape(value, JsonEncodeState.{ output: u8_list_with_capacity(64) })?

				Ok(Str.from_utf8_lossy(encoded.output))
			}

			parse : Str -> Try(a, [InvalidJson(Str)])
				where [a.Parseable([InvalidJson(Str)])]
			parse = |json| {
				Shape : a
				parse_shape = Shape.parser_for(JsonEncoding.Default)
				parsed = parse_shape(JsonState.Input(json))?

				match parsed.rest {
					Input(rest) =>
						if Str.is_empty(json_trim_start(rest)) {
							Ok(parsed.value)
						} else {
							Err(Json.invalid_json({}))
						}
				}
			}

			parse_trailing_commas : Str -> Try(a, [InvalidJson(Str)])
				where [a.Parseable([InvalidJson(Str)])]
			parse_trailing_commas = |json| {
				Shape : a
				parse_shape = Shape.parser_for(JsonEncoding.TrailingCommas)
				parsed = parse_shape(JsonState.Input(json))?

				match parsed.rest {
					Input(rest) =>
						if Str.is_empty(json_trim_start(rest)) {
							Ok(parsed.value)
						} else {
							Err(Json.invalid_json({}))
						}
				}
			}

			parser_camel : () -> (Str -> Try(a, [InvalidJson(Str)]))
				where [a.Parseable([InvalidJson(Str)])]
			parser_camel = || {
				Shape : a
				parse_shape = Shape.parser_for(JsonEncoding.CamelCase)

				|json| {
					parsed = parse_shape(JsonState.Input(json))?

					match parsed.rest {
						Input(rest) =>
							if Str.is_empty(json_trim_start(rest)) {
								Ok(parsed.value)
							} else {
								Err(Json.invalid_json({}))
							}
					}
				}
			}

			invalid_json : {} -> [InvalidJson(Str)]
			invalid_json = |{}| InvalidJson("Invalid JSON")

			## The error for a value of the wrong kind at the start of raw, such as
			## an object where a list was expected. Only the error path calls this.
			## A malformed value at raw gets its syntax error instead, so a message
			## never names the kind of a value that is not well-formed JSON.
			wrong_kind : JsonEncoding, Str, Str -> [InvalidJson(Str)]
			wrong_kind = |encoding, expected, raw|
				match Json.json_value_kind(encoding, raw) {
					Ok(found) => InvalidJson("Expected ${expected}, but found ${Json.json_kind_description(found)}")
					Err(err) => err
				}

			## Like wrong_kind, for a numeric type. A well-formed number that the
			## type cannot hold (out of range, or fractional for an integer type)
			## is named along with the type.
			wrong_number : JsonEncoding, Str, Str -> [InvalidJson(Str)]
			wrong_number = |encoding, type_name, raw|
				match Json.json_value_kind(encoding, raw) {
					Ok(Number(token)) => InvalidJson("Expected ${type_name}, but found the number ${token}")
					Ok(found) => InvalidJson("Expected a number, but found ${Json.json_kind_description(found)}")
					Err(err) => err
				}

			## The kind of the well-formed JSON value at the start of raw, or the
			## syntax error that makes it malformed.
			json_value_kind : JsonEncoding, Str -> Try([String, Number(Str), Boolean, Null, List, Object], [InvalidJson(Str)])
			json_value_kind = |encoding, raw| {
				trimmed = json_trim_start(raw)
				_ = Json.skip_json_value(encoding, JsonState.Input(trimmed))?

				if Str.starts_with(trimmed, "\"") {
					Ok(String)
				} else if Str.starts_with(trimmed, "{") {
					Ok(Object)
				} else if Str.starts_with(trimmed, "[") {
					Ok(List)
				} else {
					# skip_json_value accepted a scalar, so splitting it succeeds
					scalar_parts = Json.split_json_scalar_tail(trimmed)?
					scalar = scalar_parts.value

					if Str.is_eq(scalar, "null") {
						Ok(Null)
					} else if Str.is_eq(scalar, "true") or Str.is_eq(scalar, "false") {
						Ok(Boolean)
					} else {
						Ok(Number(scalar))
					}
				}
			}

			json_kind_description : [String, Number(Str), Boolean, Null, List, Object] -> Str
			json_kind_description = |kind|
				match kind {
					String => "a string"
					Number(_) => "a number"
					Boolean => "a boolean"
					Null => "null"
					List => "a list"
					Object => "an object"
				}

			## The error for a JSON array whose item count differs from a
			## fixed arity. raw starts at the first item not read yet (or at the
			## closing bracket), and read items have been read before it. Only the
			## error path calls this; it counts the remaining items, so a
			## malformed array gets its syntax error instead.
			wrong_item_count : JsonEncoding, U64, U64, Str -> [InvalidJson(Str)]
			wrong_item_count = |encoding, expected, read, raw| {
				var $remaining = json_trim_start(raw)
				var $count = read

				if !Str.starts_with($remaining, "]") {
					while True {
						match Json.skip_json_value(encoding, JsonState.Input($remaining)) {
							Ok(Input(after_item)) => {
								$count = $count + 1
								after_item_trimmed = json_trim_start(after_item)

								if Str.starts_with(after_item_trimmed, "]") {
									break
								}

								if !Str.starts_with(after_item_trimmed, ",") {
									return Json.invalid_json({})
								}

								after_comma = json_trim_start(Str.drop_prefix(after_item_trimmed, ","))

								if Str.starts_with(after_comma, "]") {
									if JsonEncoding.allows_trailing_commas(encoding) {
										break
									} else {
										return Json.invalid_json({})
									}
								}

								$remaining = after_comma
							}
							Err(err) => return err
						}
					}
				}

				InvalidJson("Expected a list of ${Json.json_item_count(expected)}, but found a list of ${Json.json_item_count($count)}")
			}

			json_item_count : U64 -> Str
			json_item_count = |count|
				if count == 1 {
					"1 item"
				} else {
					"${count.to_str()} items"
				}

			parse_json_bool : JsonEncoding, Str -> Try({ value : Bool, rest : JsonState }, [InvalidJson(Str)])
			parse_json_bool = |encoding, raw| {
				trimmed = json_trim_start(raw)
				parts = Json.split_json_scalar_tail(trimmed)?

				if Str.is_eq(parts.value, "true") {
					Ok({ value: True, rest: JsonState.Input(json_trim_start(parts.after)) })
				} else if Str.is_eq(parts.value, "false") {
					Ok({ value: False, rest: JsonState.Input(json_trim_start(parts.after)) })
				} else {
					Err(Json.wrong_kind(encoding, "a boolean", trimmed))
				}
			}

			parse_json_null : JsonEncoding, Str -> Try(JsonState, [InvalidJson(Str)])
			parse_json_null = |encoding, raw| {
				trimmed = json_trim_start(raw)
				parts = Json.split_json_scalar_tail(trimmed)?

				if Str.is_eq(parts.value, "null") {
					Ok(JsonState.Input(json_trim_start(parts.after)))
				} else {
					Err(Json.wrong_kind(encoding, "null", trimmed))
				}
			}

			## A JSON array never declares its item count up front, so list
			## parsing always runs in Uncounted mode.
			parse_list_start_from_json : JsonEncoding, Str -> Try([Counted({ len : U64, rest : JsonState }), Uncounted(JsonState)], [InvalidJson(Str)])
			parse_list_start_from_json = |encoding, raw| {
				trimmed = json_trim_start(raw)

				if Str.starts_with(trimmed, "[") {
					Ok(Uncounted(JsonState.Input(json_trim_start(Str.drop_prefix(trimmed, "[")))))
				} else {
					Err(Json.wrong_kind(encoding, "a list", trimmed))
				}
			}

			parse_list_next_from_json : Str -> Try([Item(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_list_next_from_json = |raw| {
				trimmed = json_trim_start(raw)

				if Str.starts_with(trimmed, "]") {
					Ok(Done(JsonState.Input(json_trim_start(Str.drop_prefix(trimmed, "]")))))
				} else {
					Ok(Item(JsonState.Input(trimmed)))
				}
			}

			parse_list_after_item_from_json : JsonEncoding, Str -> Try([Continue(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_list_after_item_from_json = |encoding, raw| {
				trimmed = json_trim_start(raw)

				if Str.starts_with(trimmed, "]") {
					Ok(Done(JsonState.Input(json_trim_start(Str.drop_prefix(trimmed, "]")))))
				} else if Str.starts_with(trimmed, ",") {
					after_comma = json_trim_start(Str.drop_prefix(trimmed, ","))

					if Str.starts_with(after_comma, "]") {
						if JsonEncoding.allows_trailing_commas(encoding) {
							Ok(Done(JsonState.Input(json_trim_start(Str.drop_prefix(after_comma, "]")))))
						} else {
							Err(Json.invalid_json({}))
						}
					} else {
						Ok(Continue(JsonState.Input(after_comma)))
					}
				} else {
					Err(Json.invalid_json({}))
				}
			}

			## JSON writes tuples as arrays. Because the arity is known, a
			## mismatch is detected here rather than by the driver, so the error
			## can point at the item position that actually disagreed.
			parse_tuple_start_from_json : JsonEncoding, Str, U64 -> Try(JsonState, [InvalidJson(Str)])
			parse_tuple_start_from_json = |encoding, raw, len| {
				trimmed = json_trim_start(raw)

				if !Str.starts_with(trimmed, "[") {
					return Err(Json.wrong_kind(encoding, "a list", trimmed))
				}

				after_open = json_trim_start(Str.drop_prefix(trimmed, "["))

				if len == 0 {
					if Str.starts_with(after_open, "]") {
						Ok(JsonState.Input(json_trim_start(Str.drop_prefix(after_open, "]"))))
					} else {
						Err(Json.wrong_item_count(encoding, 0, 0, after_open))
					}
				} else if Str.starts_with(after_open, "]") {
					Err(Json.wrong_item_count(encoding, len, 0, after_open))
				} else {
					Ok(JsonState.Input(after_open))
				}
			}

			## index is the zero-based index of the item about to be read, so
			## index items have been read before raw.
			parse_tuple_next_from_json : JsonEncoding, Str, U64, U64 -> Try(JsonState, [InvalidJson(Str)])
			parse_tuple_next_from_json = |encoding, raw, index, len| {
				trimmed = json_trim_start(raw)

				if !Str.starts_with(trimmed, ",") {
					if Str.starts_with(trimmed, "]") {
						return Err(Json.wrong_item_count(encoding, len, index, trimmed))
					}

					return Err(Json.invalid_json({}))
				}

				Ok(JsonState.Input(json_trim_start(Str.drop_prefix(trimmed, ","))))
			}

			parse_tuple_end_from_json : JsonEncoding, Str, U64 -> Try(JsonState, [InvalidJson(Str)])
			parse_tuple_end_from_json = |encoding, raw, len| {
				trimmed = json_trim_start(raw)

				if len == 0 {
					return Ok(JsonState.Input(trimmed))
				}

				if Str.starts_with(trimmed, "]") {
					return Ok(JsonState.Input(json_trim_start(Str.drop_prefix(trimmed, "]"))))
				}

				if Str.starts_with(trimmed, ",") {
					after_comma = json_trim_start(Str.drop_prefix(trimmed, ","))

					if Str.starts_with(after_comma, "]") {
						if JsonEncoding.allows_trailing_commas(encoding) {
							return Ok(JsonState.Input(json_trim_start(Str.drop_prefix(after_comma, "]"))))
						}

						return Err(Json.invalid_json({}))
					}

					return Err(Json.wrong_item_count(encoding, len, len, after_comma))
				}

				Err(Json.invalid_json({}))
			}

			## Parse a JSON integer or float scalar with a numeric prefix parser. The prefix
			## parser consumes the longest Roc numeric token; that token must also be a valid
			## JSON literal and must end at a JSON scalar delimiter or at the end of input.
			## Every Roc-only continuation (`_`, radix prefixes, `+`, `inf`, int exponents)
			## is therefore consumed into the token and rejected by `is_json_literal`.
			parse_json_number_prefix : JsonEncoding, Str, Str, (Str -> { err : U8, rest : Str, value : a }), (Str -> Bool) -> Try({ value : a, rest : JsonState }, [InvalidJson(Str)])
			parse_json_number_prefix = |encoding, type_name, raw, parse_prefix, is_json_literal| {
				trimmed = json_trim_start(raw)
				parsed = parse_prefix(trimmed)

				if parsed.err != 0 {
					return Err(Json.wrong_number(encoding, type_name, trimmed))
				}

				rest_len = Str.count_utf8_bytes(parsed.rest)
				ends_scalar = rest_len == 0 or is_json_scalar_delimiter(str_get_utf8_byte_unsafe(parsed.rest, 0))

				if !ends_scalar {
					return Err(Json.wrong_number(encoding, type_name, trimmed))
				}

				token = match Str.drop_last_bytes(trimmed, rest_len) {
					Ok(t) => t
					Err(BadUtf8) => {
						crash "Json number prefix invariant violated: numeric token did not end on a UTF-8 boundary"
					}
				}

				if is_json_literal(token) {
					Ok({ value: parsed.value, rest: JsonState.Input(json_trim_start(parsed.rest)) })
				} else {
					Err(Json.wrong_number(encoding, type_name, trimmed))
				}
			}

			parse_json_number : JsonEncoding, Str, Str, (Str -> Try(a, [BadNumStr])) -> Try({ value : a, rest : JsonState }, [InvalidJson(Str)])
			parse_json_number = |encoding, type_name, raw, parse_num| {
				trimmed = json_trim_start(raw)
				parts = Json.split_json_scalar_tail(trimmed)?

				if Json.is_json_number(parts.value) {
					match parse_num(parts.value) {
						Ok(value) => Ok({ value, rest: JsonState.Input(json_trim_start(parts.after)) })
						Err(_) => Err(Json.wrong_number(encoding, type_name, trimmed))
					}
				} else {
					Err(Json.wrong_number(encoding, type_name, trimmed))
				}
			}

			dec_from_json_number : Str -> Try(Dec, [BadNumStr])
			dec_from_json_number = |value|
				match Json.split_json_number_exponent(value) {
					Ok(split) => Json.dec_from_json_exponent_parts(split.mantissa, split.exponent)
					Err(NotFound) => dec_from_str(value)
				}

			split_json_number_exponent : Str -> Try({ mantissa : Str, exponent : Str }, [NotFound])
			split_json_number_exponent = |value|
				match Str.split_first(value, "e") {
					Ok(split) => Ok({ mantissa: split.before, exponent: split.after })
					Err(NotFound) =>
						match Str.split_first(value, "E") {
							Ok(split) => Ok({ mantissa: split.before, exponent: split.after })
							Err(NotFound) => Err(NotFound)
						}
				}

			dec_from_json_exponent_parts : Str, Str -> Try(Dec, [BadNumStr])
			dec_from_json_exponent_parts = |mantissa, exponent_text| {
				exponent_digits = if Str.starts_with(exponent_text, "+") {
					Str.drop_prefix(exponent_text, "+")
				} else {
					exponent_text
				}

				exponent = match i64_from_str(exponent_digits) {
					Ok(parsed) => parsed
					Err(_) => return Err(BadNumStr)
				}

				negative = Str.starts_with(mantissa, "-")
				unsigned_mantissa = if negative {
					Str.drop_prefix(mantissa, "-")
				} else {
					mantissa
				}

				parts = match Str.split_first(unsigned_mantissa, ".") {
					Ok(split) => { int_part: split.before, frac_part: split.after }
					Err(NotFound) => { int_part: unsigned_mantissa, frac_part: "" }
				}

				digits = Str.concat(parts.int_part, parts.frac_part)

				if Json.json_dec_digits_are_zero(digits) {
					dec_from_str("0")
				} else {
					int_len = Str.count_utf8_bytes(parts.int_part).to_i64_wrap()
					# The exponent is any I64, so saturate rather than overflow. int_len and
					# the trimmed zero count are non-negative, so a saturated point stays
					# outside the representable range and is rejected below.
					raw_point = int_len.plus_saturated(exponent)
					trimmed = Json.trim_json_dec_leading_zeros(digits, raw_point)

					if trimmed.point > 21 or trimmed.point < -18 {
						Err(BadNumStr)
					} else {
						normalized = Json.normalize_json_dec_digits(negative, trimmed.digits, trimmed.point)?
						dec_from_str(normalized)
					}
				}
			}

			json_dec_digits_are_zero : Str -> Bool
			json_dec_digits_are_zero = |digits| {
				for byte in Str.iter_utf8(digits) {
					if byte != 48 {
						return False
					}
				}

				True
			}

			trim_json_dec_leading_zeros : Str, I64 -> { digits : Str, point : I64 }
			trim_json_dec_leading_zeros = |digits, point| {
				len = Str.count_utf8_bytes(digits)
				var $index = 0

				while $index < len and str_get_utf8_byte_unsafe(digits, $index) == 48 {
					$index = $index + 1
				}

				{
					# the dropped prefix is ASCII zeros, so the cut is a UTF-8 boundary
					digits: str_drop_first_bytes_unsafe(digits, $index),
					point: point.minus_saturated($index.to_i64_wrap()),
				}
			}

			normalize_json_dec_digits : Bool, Str, I64 -> Try(Str, [BadNumStr])
			normalize_json_dec_digits = |negative, digits, point| {
				sign = if (negative) "-" else ""

				if point <= 0 {
					zero_count = point.negate().to_u64_wrap()

					Ok(
						Str.concat(
							sign,
							Str.concat("0.", Str.concat(Str.repeat("0", zero_count), digits)),
						),
					)
				} else {
					point_u64 = point.to_u64_wrap()
					digits_len = Str.count_utf8_bytes(digits)

					if point_u64 >= digits_len {
						zero_count = point_u64 - digits_len
						Ok(Str.concat(sign, Str.concat(digits, Str.repeat("0", zero_count))))
					} else {
						# digits holds only ASCII digits, so any cut is a UTF-8 boundary
						before = str_substring_unsafe(digits, 0, point_u64)
						after = str_drop_first_bytes_unsafe(digits, point_u64)

						Ok(Str.concat(sign, Str.concat(before, Str.concat(".", after))))
					}
				}
			}

			## Read one quoted object key at the cursor, leaving the cursor
			## just past the closing quote.
			take_json_key : Str -> Try({ value : Str, rest : JsonState }, [InvalidJson(Str)])
			take_json_key = |raw| {
				trimmed = json_trim_start(raw)

				if !Str.starts_with(trimmed, "\"") {
					return Err(Json.invalid_json({}))
				}

				parts = Json.split_json_string_tail(Str.drop_prefix(trimmed, "\""))?

				Ok({ value: parts.value, rest: JsonState.Input(json_trim_start(parts.after)) })
			}

			parse_json_key_unsigned_int : Str, (Str -> Try(a, [BadNumStr])) -> Try({ value : a, rest : JsonState }, [InvalidJson(Str)])
			parse_json_key_unsigned_int = |raw, parse_num| {
				parts = Json.take_json_key(raw)?

				if Json.is_json_unsigned_int_literal(parts.value) {
					match parse_num(parts.value) {
						Ok(value) => Ok({ value, rest: parts.rest })
						Err(_) => Err(Json.invalid_json({}))
					}
				} else {
					Err(Json.invalid_json({}))
				}
			}

			parse_json_key_signed_int : Str, (Str -> Try(a, [BadNumStr])) -> Try({ value : a, rest : JsonState }, [InvalidJson(Str)])
			parse_json_key_signed_int = |raw, parse_num| {
				parts = Json.take_json_key(raw)?

				if Json.is_json_signed_int_literal(parts.value) {
					match parse_num(parts.value) {
						Ok(value) => Ok({ value, rest: parts.rest })
						Err(_) => Err(Json.invalid_json({}))
					}
				} else {
					Err(Json.invalid_json({}))
				}
			}

			parse_json_key_number : Str, (Str -> Try(a, [BadNumStr])) -> Try({ value : a, rest : JsonState }, [InvalidJson(Str)])
			parse_json_key_number = |raw, parse_num| {
				parts = Json.take_json_key(raw)?

				if Json.is_json_number(parts.value) {
					match parse_num(parts.value) {
						Ok(value) => Ok({ value, rest: parts.rest })
						Err(_) => Err(Json.invalid_json({}))
					}
				} else {
					Err(Json.invalid_json({}))
				}
			}

			encode_json_number : Str, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_json_number = |value, state|
				Ok(
					JsonEncodeState.{
						output: Json.append_json_string_bytes(state.output, value),
					},
				)

			## This and the other functions that write into a container match on
			## each result rather than use `?`. Optimized builds inline them at
			## every field and item, which resolves the encoder each is passed,
			## and a function with an early return is never inlined that way.
			write_record_field : JsonContainerEncodeState, Str, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)
			write_record_field = |state, field, write_value| {
				output = Json.append_json_string(state.output, state.needs_comma, field, True)
				match write_value(JsonEncodeState.{ output }) {
					Ok(encoded) => Ok(JsonContainerEncodeState.{ output: encoded.output, needs_comma: True })
					Err(err) => Err(err)
				}
			}

			write_dict_entry : JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)), (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)
			write_dict_entry = |state, write_key, write_value| {
				with_comma = if state.needs_comma {
					u8_append(state.output, 44)
				} else {
					state.output
				}

				match write_key(JsonEncodeState.{ output: with_comma }) {
					Ok(keyed) =>
						match write_value(JsonEncodeState.{ output: u8_append(keyed.output, 58) }) {
							Ok(encoded) => Ok(JsonContainerEncodeState.{ output: encoded.output, needs_comma: True })
							Err(err) => Err(err)
						}
					Err(err) => Err(err)
				}
			}

			write_sequence_item : JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)
			write_sequence_item = |state, write_value| {
				output = if state.needs_comma {
					u8_append(state.output, 44)
				} else {
					state.output
				}

				match write_value(JsonEncodeState.{ output }) {
					Ok(encoded) => Ok(JsonContainerEncodeState.{ output: encoded.output, needs_comma: True })
					Err(err) => Err(err)
				}
			}

			append_json_string_bytes : List(U8), Str -> List(U8)
			append_json_string_bytes = |out, value| {
				len = Str.count_utf8_bytes(value)
				var $out = u8_list_reserve_for_append(out, len)
				var $index = 0

				while $index < len {
					$out = u8_list_append_unsafe($out, str_get_utf8_byte_unsafe(value, $index))
					$index = $index + 1
				}

				$out
			}

			## Append `value` as a quoted JSON string, after a comma when
			## `after_comma` and with a colon behind it when `before_colon`.
			##
			## `$out` always has room for the rest of `value` with nothing
			## escaped, the closing quote and the colon, so only an escape checks
			## the capacity again.
			append_json_string : List(U8), Bool, Str, Bool -> List(U8)
			append_json_string = |out, after_comma, value, before_colon| {
				len = Str.count_utf8_bytes(value)
				var $out = u8_list_reserve_for_append(out, len + 4)
				var $index = 0

				if after_comma {
					$out = u8_list_append_unsafe($out, 44)
				}

				$out = u8_list_append_unsafe($out, 34)

				while $index < len {
					byte = str_get_utf8_byte_unsafe(value, $index)

					$out = if byte >= 32 and byte != 34 and byte != 92 {
						u8_list_append_unsafe($out, byte)
					} else {
						# The longest escape is six bytes, in place of the one
						# byte `len - $index` counts for it.
						Json.append_json_escape(u8_list_reserve_for_append($out, len - $index + 7), byte)
					}

					$index = $index + 1
				}

				$out = u8_list_append_unsafe($out, 34)

				if before_colon {
					u8_list_append_unsafe($out, 58)
				} else {
					$out
				}
			}

			## Append the escape for a byte JSON strings cannot hold as it is: a
			## quote, a backslash or a control character. `out` must have room
			## for six more bytes.
			append_json_escape : List(U8), U8 -> List(U8)
			append_json_escape = |out, byte| {
				escaped = u8_list_append_unsafe(out, 92)

				if byte == 34 or byte == 92 {
					u8_list_append_unsafe(escaped, byte)
				} else if byte == 8 {
					u8_list_append_unsafe(escaped, 98)
				} else if byte == 9 {
					u8_list_append_unsafe(escaped, 116)
				} else if byte == 10 {
					u8_list_append_unsafe(escaped, 110)
				} else if byte == 12 {
					u8_list_append_unsafe(escaped, 102)
				} else if byte == 13 {
					u8_list_append_unsafe(escaped, 114)
				} else {
					unicode = u8_list_append_unsafe(u8_list_append_unsafe(u8_list_append_unsafe(escaped, 117), 48), 48)
					high = u8_list_append_unsafe(unicode, Json.hex_digit_byte(byte / 16))
					u8_list_append_unsafe(high, Json.hex_digit_byte(byte % 16))
				}
			}

			hex_digit_byte : U8 -> U8
			hex_digit_byte = |value|
				if value < 10 {
					value + 48
				} else {
					value + 87
				}

			parse_record_start_from_json : JsonEncoding, Str -> Try([Counted({ len : U64, rest : JsonState }), Uncounted(JsonState)], [InvalidJson(Str)])
			parse_record_start_from_json = |encoding, raw| {
				trimmed = json_trim_start(raw)

				if Str.starts_with(trimmed, "{") {
					Ok(Uncounted(JsonState.Input(json_trim_start(Str.drop_prefix(trimmed, "{")))))
				} else {
					Err(Json.wrong_kind(encoding, "an object", trimmed))
				}
			}

			## Called with the input at an entry boundary: either at a field name
			## or at the closing brace.
			parse_record_field_from_json : Str -> Try(
				[
					Field({ field : FieldName(_shape), rest : JsonState }),
					TryField({ name : Str, rest : JsonState }),
					TryFieldCaseless({ name : Str, rest : JsonState }),
					Continue(JsonState),
					Done(JsonState),
				],
				[InvalidJson(Str)],
			)
			parse_record_field_from_json = |raw| {
				remaining = json_trim_start(raw)

				if Str.starts_with(remaining, "}") {
					after_record = json_trim_start(Str.drop_prefix(remaining, "}"))
					return Ok(Done(JsonState.Input(after_record)))
				}

				key_parts = Json.parse_json_object_key(remaining)?
				Ok(TryField({ name: key_parts.name, rest: key_parts.rest }))
			}

			parse_record_after_field_from_json : JsonEncoding, Str -> Try([Continue(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_record_after_field_from_json = |encoding, raw| {
				trimmed = json_trim_start(raw)

				if Str.starts_with(trimmed, "}") {
					after_record = json_trim_start(Str.drop_prefix(trimmed, "}"))
					return Ok(Done(JsonState.Input(after_record)))
				}

				if !Str.starts_with(trimmed, ",") {
					return Err(Json.invalid_json({}))
				}

				after_comma = json_trim_start(Str.drop_prefix(trimmed, ","))

				if Str.starts_with(after_comma, "}") {
					if JsonEncoding.allows_trailing_commas(encoding) {
						after_record = json_trim_start(Str.drop_prefix(after_comma, "}"))
						return Ok(Done(JsonState.Input(after_record)))
					} else {
						return Err(Json.invalid_json({}))
					}
				}

				Ok(Continue(JsonState.Input(after_comma)))
			}

			parse_json_object_key : Str -> Try({ name : Str, rest : JsonState }, [InvalidJson(Str)])
			parse_json_object_key = |remaining| {
				if !Str.starts_with(remaining, "\"") {
					return Err(Json.invalid_json({}))
				}

				key_parts = Json.split_json_string_tail(Str.drop_prefix(remaining, "\""))?
				key = key_parts.value
				after_key = json_trim_start(key_parts.after)

				if !Str.starts_with(after_key, ":") {
					return Err(Json.invalid_json({}))
				}

				after_colon = json_trim_start(Str.drop_prefix(after_key, ":"))

				Ok({ name: key, rest: JsonState.Input(after_colon) })
			}

			snake_to_camel : Str -> Str
			snake_to_camel = |text|
				match Str.split_first(text, "_") {
					Ok({ before, after }) =>
						before.concat(Json.upper_first_ascii(Json.snake_to_camel(after)))

					Err(NotFound) => text
				}

			upper_first_ascii : Str -> Str
			upper_first_ascii = |text| {
				bytes = Str.to_utf8(text)

				match List.first(bytes) {
					Ok(first) => {
						upper = if first >= 97 {
							if first <= 122 {
								first - 32
							} else {
								first
							}
						} else {
							first
						}

						match Str.from_utf8([upper].concat(List.drop_first(bytes, 1))) {
							Ok(value) => value
							Err(_) => text
						}
					}

					Err(_) => text
				}
			}

			## Skip one JSON value, checking its syntax without decoding it. Input decides
			## how deeply a skipped value nests, so this is a loop rather than a recursion:
			## each open container costs one bit, and only values nested more than 63
			## levels deep allocate.
			skip_json_value : JsonEncoding, JsonState -> Try(JsonState, [InvalidJson(Str)])
			skip_json_value = |encoding, state|
				match state {
					Input(raw) => {
						var $index = json_whitespace_end(raw, 0)

						# The open containers, innermost in the lowest bit: 1 for an object, 0
						# for an array. The highest set bit is a marker rather than a container,
						# so 1 means that nothing is open. A full word moves to $outer_open.
						var $open = 1.U64
						var $outer_open = []

						while True {
							# $index is at the start of a value.
							byte = json_byte_at(raw, $index)
							var $value_ended = True

							if byte == '{' or byte == '[' {
								is_object = byte == '{'
								after_open = json_whitespace_end(raw, $index + 1)

								if json_byte_at(raw, after_open) == json_closing_byte(is_object) {
									$index = after_open + 1
								} else {
									if $open >= 0x8000_0000_0000_0000 {
										$outer_open = List.append($outer_open, $open)
										$open = 1
									}

									$open = $open.shl_wrap(1).bitwise_or(if (is_object) 1 else 0)
									$index = if (is_object) Json.skip_json_object_key(raw, after_open)? else after_open
									$value_ended = False
								}
							} else if byte == '"' {
								$index = skip_json_string(raw, $index + 1)?
							} else {
								scalar_end = json_scalar_end(raw, $index)

								# both cut points are at ASCII bytes or the ends of raw
								if !Json.is_json_scalar(str_substring_unsafe(raw, $index, scalar_end - $index)) {
									return Err(Json.invalid_json({}))
								}

								$index = scalar_end
							}

							# $index is just past a value. Close every container that ends here,
							# then move to the next value of the innermost one still open.
							while $value_ended {
								$index = json_whitespace_end(raw, $index)

								if $open == 1 {
									# a value ends at an ASCII byte or the end of raw
									return Ok(JsonState.Input(str_drop_first_bytes_unsafe(raw, $index)))
								}

								in_object = $open.bitwise_and(1) == 1
								closing_byte = json_closing_byte(in_object)
								after_value = json_byte_at(raw, $index)

								if after_value == ',' {
									$index = json_whitespace_end(raw, $index + 1)

									if json_byte_at(raw, $index) != closing_byte {
										if in_object {
											$index = Json.skip_json_object_key(raw, $index)?
										}

										break
									}

									if !JsonEncoding.allows_trailing_commas(encoding) {
										return Err(Json.invalid_json({}))
									}
								} else if after_value != closing_byte {
									return Err(Json.invalid_json({}))
								}

								$index = $index + 1
								$open = $open.shr_zf_wrap(1)

								if $open == 1 {
									match List.last($outer_open) {
										Ok(outer) => {
											$open = outer
											$outer_open = List.drop_last($outer_open, 1)
										}
										Err(_) => {}
									}
								}
							}
						}
					}
				}

			## Skip the object key at byte `index` and the colon after it. Returns the index
			## of the first byte of the field's value.
			skip_json_object_key : Str, U64 -> Try(U64, [InvalidJson(Str)])
			skip_json_object_key = |s, index| {
				if json_byte_at(s, index) != '"' {
					return Err(Json.invalid_json({}))
				}

				colon = json_whitespace_end(s, skip_json_string(s, index + 1)?)

				if json_byte_at(s, colon) != ':' {
					return Err(Json.invalid_json({}))
				}

				Ok(json_whitespace_end(s, colon + 1))
			}

			parse_tag_union_from_json : Str, JsonEncoding, ParseTagUnionSpec(a, JsonEncoding, JsonState, [InvalidJson(Str)]) -> Try({ value : a, rest : JsonState }, [InvalidJson(Str)])
			parse_tag_union_from_json = |raw, encoding, spec| {
				remaining = json_trim_start(raw)

				if Str.starts_with(remaining, "\"") {
					key_split = Json.split_json_string_tail(Str.drop_prefix(remaining, "\""))?

					return ParseTagUnionSpec.parse(
						spec,
						{
							tag: key_split.value,
							encoding,
							state: JsonState.Input(key_split.after),
							start_payloads: Json.start_string_tag_payloads,
							next_payload: Json.next_string_tag_payload,
							finish_payloads: Json.finish_string_tag_payloads,
							missing: Json.invalid_json({}),
						},
					)
				}

				if !Str.starts_with(remaining, "{") {
					return Err(Json.wrong_kind(encoding, "a string or an object", remaining))
				}

				after_open = json_trim_start(Str.drop_prefix(remaining, "{"))

				if !Str.starts_with(after_open, "\"") {
					return Err(Json.invalid_json({}))
				}

				key_split = Json.split_json_string_tail(Str.drop_prefix(after_open, "\""))

				match key_split {
					Ok(key_parts) => {
						tag_name = key_parts.value
						after_key = json_trim_start(key_parts.after)

						if !Str.starts_with(after_key, ":") {
							return Err(Json.invalid_json({}))
						}

						payload = json_trim_start(Str.drop_prefix(after_key, ":"))

						if Str.starts_with(payload, "}") {
							return Err(Json.invalid_json({}))
						}

						if Str.starts_with(payload, ",") {
							return Err(Json.invalid_json({}))
						}

						parsed = ParseTagUnionSpec.parse(
							spec,
							{
								tag: tag_name,
								encoding,
								state: JsonState.Input(payload),
								start_payloads: |state, count| Json.start_object_tag_payloads(encoding, state, count),
								next_payload: |state, index, count| Json.next_object_tag_payload(encoding, state, index, count),
								finish_payloads: |state, count| Json.finish_object_tag_payloads(encoding, state, count),
								missing: Json.invalid_json({}),
							},
						)?

						match parsed.rest {
							Input(after_payload) => Json.finish_tag_payload(encoding, parsed.value, after_payload)
						}
					}
					Err(_) => Err(Json.invalid_json({}))
				}
			}

			start_string_tag_payloads : JsonState, U64 -> Try(JsonState, [InvalidJson(Str)])
			start_string_tag_payloads = |state, count|
				if (count == 0) Ok(state) else Err(Json.invalid_json({}))

			next_string_tag_payload : JsonState, U64, U64 -> Try(JsonState, [InvalidJson(Str)])
			next_string_tag_payload = |_, _, _| Err(Json.invalid_json({}))

			finish_string_tag_payloads : JsonState, U64 -> Try(JsonState, [InvalidJson(Str)])
			finish_string_tag_payloads = |state, count|
				if (count == 0) Ok(state) else Err(Json.invalid_json({}))

			## A multi-payload tag writes its payloads as a JSON array, which is
			## a fixed-arity sequence, so it reads back through the tuple
			## methods. A single payload is written bare, and a payload-free tag
			## is written as an empty object.
			start_object_tag_payloads : JsonEncoding, JsonState, U64 -> Try(JsonState, [InvalidJson(Str)])
			start_object_tag_payloads = |encoding, state, count|
				if count == 0 {
					match state {
						Input(raw) => {
							empty = Json.consume_empty_json_object(raw)?
							Ok(JsonState.Input(json_trim_start(empty.after)))
						}
					}
				} else if count == 1 {
					Ok(state)
				} else {
					JsonEncoding.parse_tuple_start(encoding, state, count)
				}

			next_object_tag_payload : JsonEncoding, JsonState, U64, U64 -> Try(JsonState, [InvalidJson(Str)])
			next_object_tag_payload = |encoding, state, index, count|
				if count <= 1 {
					Err(Json.invalid_json({}))
				} else {
					JsonEncoding.parse_tuple_next(encoding, state, index, count)
				}

			finish_object_tag_payloads : JsonEncoding, JsonState, U64 -> Try(JsonState, [InvalidJson(Str)])
			finish_object_tag_payloads = |encoding, state, count|
				if count <= 1 {
					Ok(state)
				} else {
					JsonEncoding.parse_tuple_end(encoding, state, count)
				}

			finish_tag_payload : JsonEncoding, a, Str -> Try({ value : a, rest : JsonState }, [InvalidJson(Str)])
			finish_tag_payload = |encoding, value, raw| {
				remaining = json_trim_start(raw)

				if Str.starts_with(remaining, "}") {
					after_close = json_trim_start(Str.drop_prefix(remaining, "}"))
					return Ok({ value, rest: JsonState.Input(after_close) })
				}

				if Str.starts_with(remaining, ",") {
					after_comma = json_trim_start(Str.drop_prefix(remaining, ","))

					if JsonEncoding.allows_trailing_commas(encoding) {
						if Str.starts_with(after_comma, "}") {
							after_close = json_trim_start(Str.drop_prefix(after_comma, "}"))
							return Ok({ value, rest: JsonState.Input(after_close) })
						}
					}

					return Err(Json.invalid_json({}))
				}

				Err(Json.invalid_json({}))
			}

			consume_empty_json_object : Str -> Try({ after : Str }, [InvalidJson(Str)])
			consume_empty_json_object = |raw| {
				remaining = json_trim_start(raw)

				if !Str.starts_with(remaining, "{") {
					return Err(Json.invalid_json({}))
				}

				after_open = json_trim_start(Str.drop_prefix(remaining, "{"))

				if Str.starts_with(after_open, "}") {
					Ok({ after: Str.drop_prefix(after_open, "}") })
				} else {
					Err(Json.invalid_json({}))
				}
			}

			is_json_scalar : Str -> Bool
			is_json_scalar = |value|
				if Str.is_eq(value, "null") {
					True
				} else if Str.is_eq(value, "true") {
					True
				} else if Str.is_eq(value, "false") {
					True
				} else {
					Json.is_json_number(value)
				}

			is_json_number : Str -> Bool
			is_json_number = |value| {
				len = Str.count_utf8_bytes(value)

				if len == 0 {
					return False
				}

				var $index = 0

				first = str_get_utf8_byte_unsafe(value, $index)

				if first == 45 {
					$index = $index + 1

					if $index == len {
						return False
					}
				}

				int_first = str_get_utf8_byte_unsafe(value, $index)

				if int_first == 48 {
					$index = $index + 1
				} else if Json.is_json_digit_one_to_nine(int_first) {
					$index = $index + 1

					while $index < len {
						byte = str_get_utf8_byte_unsafe(value, $index)

						if Json.is_json_digit(byte) {
							$index = $index + 1
						} else {
							break
						}
					}
				} else {
					return False
				}

				if $index < len {
					byte = str_get_utf8_byte_unsafe(value, $index)

					if byte == 46 {
						$index = $index + 1

						if $index == len {
							return False
						}

						first_fraction_byte = str_get_utf8_byte_unsafe(value, $index)

						if !Json.is_json_digit(first_fraction_byte) {
							return False
						}

						while $index < len {
							fraction_byte = str_get_utf8_byte_unsafe(value, $index)

							if Json.is_json_digit(fraction_byte) {
								$index = $index + 1
							} else {
								break
							}
						}
					}
				}

				if $index < len {
					byte = str_get_utf8_byte_unsafe(value, $index)

					if Json.is_json_exponent_marker(byte) {
						$index = $index + 1

						if $index == len {
							return False
						}

						exponent_first_byte = str_get_utf8_byte_unsafe(value, $index)

						if Json.is_json_sign(exponent_first_byte) {
							$index = $index + 1

							if $index == len {
								return False
							}
						}

						first_exponent_digit = str_get_utf8_byte_unsafe(value, $index)

						if !Json.is_json_digit(first_exponent_digit) {
							return False
						}

						while $index < len {
							exponent_byte = str_get_utf8_byte_unsafe(value, $index)

							if Json.is_json_digit(exponent_byte) {
								$index = $index + 1
							} else {
								break
							}
						}
					}
				}

				$index == len
			}

			is_json_u64_literal : Str -> Bool
			is_json_u64_literal = |value| Json.is_json_unsigned_int_literal(value)

			is_json_unsigned_int_literal : Str -> Bool
			is_json_unsigned_int_literal = |value| {
				len = Str.count_utf8_bytes(value)

				if len == 0 {
					return False
				}

				first = str_get_utf8_byte_unsafe(value, 0)

				if first == 48 {
					return len == 1
				}

				if !Json.is_json_digit_one_to_nine(first) {
					return False
				}

				var $index = 1

				while $index < len {
					byte = str_get_utf8_byte_unsafe(value, $index)

					if Json.is_json_digit(byte) {
						$index = $index + 1
					} else {
						return False
					}
				}

				True
			}

			is_json_signed_int_literal : Str -> Bool
			is_json_signed_int_literal = |value| {
				if Str.starts_with(value, "-") {
					Json.is_json_unsigned_int_literal(Str.drop_prefix(value, "-"))
				} else {
					Json.is_json_unsigned_int_literal(value)
				}
			}

			is_json_digit : U8 -> Bool
			is_json_digit = |byte|
				if byte >= 48 {
					byte <= 57
				} else {
					False
				}

			is_json_digit_one_to_nine : U8 -> Bool
			is_json_digit_one_to_nine = |byte|
				if byte >= 49 {
					byte <= 57
				} else {
					False
				}

			is_json_exponent_marker : U8 -> Bool
			is_json_exponent_marker = |byte|
				if byte == 69 {
					True
				} else {
					byte == 101
				}

			is_json_sign : U8 -> Bool
			is_json_sign = |byte|
				if byte == 43 {
					True
				} else {
					byte == 45
				}

			## Split a JSON string body into its decoded value and the text after the closing quote.
			## Decodes the escape sequences JSON allows inside strings: \" \\ \/ \b \f \n \r \t and
			## \uXXXX (with surrogate pairs combined into one code point). Unknown escapes, incomplete
			## escapes, and unpaired surrogates are invalid JSON. Strings without escapes return
			## zero-copy slices.
			split_json_string_tail : Str -> Try({ value : Str, after : Str }, [InvalidJson(Str)])
			split_json_string_tail = |tail| {
				{ body, after } = scan_json_string_tail(tail)?
				value = match body {
					NoEscapes(raw) => raw
					HasEscapes(raw) => decode_json_string_body(raw)?
				}
				Ok({ value, after })
			}

			## Split a JSON scalar (number, boolean, or null) from the text after it.
			## The scalar ends at the first `,`, `}`, `]`, or JSON whitespace; `after`
			## keeps that delimiter. Both results are zero-copy slices.
			split_json_scalar_tail : Str -> Try({ value : Str, after : Str }, [InvalidJson(Str)])
			split_json_scalar_tail = |raw| {
				end = json_scalar_end(raw, 0)

				if end == 0 {
					Err(Json.invalid_json({}))
				} else {
					# the cut is at an ASCII delimiter or the end of raw, so it is a
					# UTF-8 boundary
					Ok({ value: str_substring_unsafe(raw, 0, end), after: str_drop_first_bytes_unsafe(raw, end) })
				}
			}
		}

		JsonEncoding :: [Default, CamelCase, TrailingCommas].{
			rename_field : JsonEncoding, Str -> Str
			rename_field = |encoding, name|
				match encoding {
					Default => name
					TrailingCommas => name
					CamelCase => Json.snake_to_camel(name)
				}

			allows_trailing_commas : JsonEncoding -> Bool
			allows_trailing_commas = |encoding|
				match encoding {
					Default => False
					CamelCase => False
					TrailingCommas => True
				}

			parse_str : JsonEncoding, JsonState -> Try({ value : Str, rest : JsonState }, [InvalidJson(Str)])
			parse_str = |encoding, state|
				match state {
					Input(raw) => {
						trimmed = json_trim_start(raw)
						if Str.starts_with(trimmed, "\"") {
							string_parts = Json.split_json_string_tail(Str.drop_prefix(trimmed, "\""))?
							rest = json_trim_start(string_parts.after)
							Ok({ value: string_parts.value, rest: JsonState.Input(rest) })
						} else {
							Err(Json.wrong_kind(encoding, "a string", trimmed))
						}
					}
				}

			parse_bool : JsonEncoding, JsonState -> Try({ value : Bool, rest : JsonState }, [InvalidJson(Str)])
			parse_bool = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_bool(encoding, raw)
				}

			parse_u8 : JsonEncoding, JsonState -> Try({ value : U8, rest : JsonState }, [InvalidJson(Str)])
			parse_u8 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "a U8", raw, u8_from_str_prefix_raw, Json.is_json_unsigned_int_literal)
				}

			parse_i8 : JsonEncoding, JsonState -> Try({ value : I8, rest : JsonState }, [InvalidJson(Str)])
			parse_i8 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "an I8", raw, i8_from_str_prefix_raw, Json.is_json_signed_int_literal)
				}

			parse_u16 : JsonEncoding, JsonState -> Try({ value : U16, rest : JsonState }, [InvalidJson(Str)])
			parse_u16 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "a U16", raw, u16_from_str_prefix_raw, Json.is_json_unsigned_int_literal)
				}

			parse_i16 : JsonEncoding, JsonState -> Try({ value : I16, rest : JsonState }, [InvalidJson(Str)])
			parse_i16 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "an I16", raw, i16_from_str_prefix_raw, Json.is_json_signed_int_literal)
				}

			parse_u32 : JsonEncoding, JsonState -> Try({ value : U32, rest : JsonState }, [InvalidJson(Str)])
			parse_u32 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "a U32", raw, u32_from_str_prefix_raw, Json.is_json_unsigned_int_literal)
				}

			parse_i32 : JsonEncoding, JsonState -> Try({ value : I32, rest : JsonState }, [InvalidJson(Str)])
			parse_i32 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "an I32", raw, i32_from_str_prefix_raw, Json.is_json_signed_int_literal)
				}

			parse_u64 : JsonEncoding, JsonState -> Try({ value : U64, rest : JsonState }, [InvalidJson(Str)])
			parse_u64 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "a U64", raw, u64_from_str_prefix_raw, Json.is_json_unsigned_int_literal)
				}

			parse_i64 : JsonEncoding, JsonState -> Try({ value : I64, rest : JsonState }, [InvalidJson(Str)])
			parse_i64 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "an I64", raw, i64_from_str_prefix_raw, Json.is_json_signed_int_literal)
				}

			parse_u128 : JsonEncoding, JsonState -> Try({ value : U128, rest : JsonState }, [InvalidJson(Str)])
			parse_u128 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "a U128", raw, u128_from_str_prefix_raw, Json.is_json_unsigned_int_literal)
				}

			parse_i128 : JsonEncoding, JsonState -> Try({ value : I128, rest : JsonState }, [InvalidJson(Str)])
			parse_i128 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "an I128", raw, i128_from_str_prefix_raw, Json.is_json_signed_int_literal)
				}

			parse_dec : JsonEncoding, JsonState -> Try({ value : Dec, rest : JsonState }, [InvalidJson(Str)])
			parse_dec = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number(encoding, "a Dec", raw, Json.dec_from_json_number)
				}

			parse_f32 : JsonEncoding, JsonState -> Try({ value : F32, rest : JsonState }, [InvalidJson(Str)])
			parse_f32 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "an F32", raw, f32_from_str_prefix_raw, Json.is_json_number)
				}

			parse_f64 : JsonEncoding, JsonState -> Try({ value : F64, rest : JsonState }, [InvalidJson(Str)])
			parse_f64 = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_number_prefix(encoding, "an F64", raw, f64_from_str_prefix_raw, Json.is_json_number)
				}

			parse_null : JsonEncoding, JsonState -> Try(JsonState, [InvalidJson(Str)])
			parse_null = |encoding, state|
				match state {
					Input(raw) => Json.parse_json_null(encoding, raw)
				}

			parse_list_start : JsonEncoding, JsonState -> Try([Counted({ len : U64, rest : JsonState }), Uncounted(JsonState)], [InvalidJson(Str)])
			parse_list_start = |encoding, state|
				match state {
					Input(raw) => Json.parse_list_start_from_json(encoding, raw)
				}

			parse_list_next : JsonEncoding, JsonState -> Try([Item(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_list_next = |_, state|
				match state {
					Input(raw) => Json.parse_list_next_from_json(raw)
				}

			parse_list_after_item : JsonEncoding, JsonState -> Try([Continue(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_list_after_item = |encoding, state|
				match state {
					Input(raw) => Json.parse_list_after_item_from_json(encoding, raw)
				}

			parse_tuple_start : JsonEncoding, JsonState, U64 -> Try(JsonState, [InvalidJson(Str)])
			parse_tuple_start = |encoding, state, len|
				match state {
					Input(raw) => Json.parse_tuple_start_from_json(encoding, raw, len)
				}

			parse_tuple_next : JsonEncoding, JsonState, U64, U64 -> Try(JsonState, [InvalidJson(Str)])
			parse_tuple_next = |encoding, state, index, len|
				match state {
					Input(raw) => Json.parse_tuple_next_from_json(encoding, raw, index, len)
				}

			parse_tuple_end : JsonEncoding, JsonState, U64 -> Try(JsonState, [InvalidJson(Str)])
			parse_tuple_end = |encoding, state, len|
				match state {
					Input(raw) => Json.parse_tuple_end_from_json(encoding, raw, len)
				}

			## A JSON object never declares its entry count up front, so record
			## parsing always runs in Uncounted mode: the driver learns the end
			## of the record from parse_record_field or parse_record_after_field.
			parse_record_start : JsonEncoding, JsonState -> Try([Counted({ len : U64, rest : JsonState }), Uncounted(JsonState)], [InvalidJson(Str)])
			parse_record_start = |encoding, state|
				match state {
					Input(raw) => Json.parse_record_start_from_json(encoding, raw)
				}

			parse_record_field : JsonEncoding,
			FieldName.FieldNames(_shape),
			JsonState -> Try(
				[
					Field({ field : FieldName(_shape), rest : JsonState }),
					TryField({ name : Str, rest : JsonState }),
					TryFieldCaseless({ name : Str, rest : JsonState }),
					Continue(JsonState),
					Done(JsonState),
				],
				[InvalidJson(Str)],
			)
			parse_record_field = |_, _, state|
				match state {
					Input(raw) => Json.parse_record_field_from_json(raw)
				}

			parse_record_after_field : JsonEncoding, JsonState -> Try([Continue(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_record_after_field = |encoding, state|
				match state {
					Input(raw) => Json.parse_record_after_field_from_json(encoding, raw)
				}

			## A JSON object never declares its entry count up front, so dict
			## parsing always runs in Uncounted mode.
			parse_dict_start : JsonEncoding, JsonState -> Try([Counted({ len : U64, rest : JsonState }), Uncounted(JsonState)], [InvalidJson(Str)])
			parse_dict_start = |encoding, state|
				match state {
					Input(raw) => Json.parse_record_start_from_json(encoding, raw)
				}

			parse_dict_next : JsonEncoding, JsonState -> Try([Entry(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_dict_next = |_, state|
				match state {
					Input(raw) => {
						trimmed = json_trim_start(raw)

						if Str.starts_with(trimmed, "}") {
							Ok(Done(JsonState.Input(json_trim_start(Str.drop_prefix(trimmed, "}")))))
						} else {
							Ok(Entry(JsonState.Input(trimmed)))
						}
					}
				}

			parse_dict_after_key : JsonEncoding, JsonState -> Try(JsonState, [InvalidJson(Str)])
			parse_dict_after_key = |_, state|
				match state {
					Input(raw) => {
						trimmed = json_trim_start(raw)

						if !Str.starts_with(trimmed, ":") {
							return Err(Json.invalid_json({}))
						}

						Ok(JsonState.Input(json_trim_start(Str.drop_prefix(trimmed, ":"))))
					}
				}

			parse_dict_after_entry : JsonEncoding, JsonState -> Try([Continue(JsonState), Done(JsonState)], [InvalidJson(Str)])
			parse_dict_after_entry = |encoding, state|
				match state {
					Input(raw) => Json.parse_record_after_field_from_json(encoding, raw)
				}

			skip_record_field : JsonEncoding, JsonState -> Try(JsonState, [InvalidJson(Str)])
			skip_record_field = |encoding, state| Json.skip_json_value(encoding, state)

			invalid_value : JsonEncoding, JsonState -> [InvalidJson(Str)]
			invalid_value = |_, _| Json.invalid_json({})

			missing_field : JsonEncoding, Str -> [InvalidJson(Str)]
			missing_field = |_, name| InvalidJson("Missing field: ${name}")

			parse_tag_union : JsonEncoding, ParseTagUnionSpec(a, JsonEncoding, JsonState, [InvalidJson(Str)]), JsonState -> Try({ value : a, rest : JsonState }, [InvalidJson(Str)])
			parse_tag_union = |encoding, spec, state|
				match state {
					Input(value) => Json.parse_tag_union_from_json(value, encoding, spec)
				}

			encode_tag : JsonEncodeState, Str, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_tag = |state, tag, count, write_payloads|
				if count == 0 {
					JsonEncoding.encode_str(tag, state)
				} else {
					JsonEncoding.encode_record(
						state,
						1,
						|record_state, write_field|
							write_field(
								record_state,
								tag,
								|payload_state|
									if count == 1 {
										match write_payloads(
											JsonContainerEncodeState.{ output: payload_state.output, needs_comma: False },
											|item_state, write_value|
												match write_value(JsonEncodeState.{ output: item_state.output }) {
													Ok(encoded) => Ok(JsonContainerEncodeState.{ output: encoded.output, needs_comma: True })
													Err(err) => Err(err)
												},
										) {
											Ok(finished) => Ok(JsonEncodeState.{ output: finished.output })
											Err(err) => Err(err)
										}
									} else {
										JsonEncoding.encode_tuple(payload_state, count, write_payloads)
									},
							),
					)
				}

			encode_record : JsonEncodeState, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, Str, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_record = |state, _, write_fields| {
				started = JsonContainerEncodeState.{ output: u8_append(state.output, 123), needs_comma: False }

				match write_fields(started, Json.write_record_field) {
					Ok(finished) => Ok(JsonEncodeState.{ output: u8_append(finished.output, 125) })
					Err(err) => Err(err)
				}
			}

			encode_tuple : JsonEncodeState, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_tuple = |state, _, write_items| {
				started = JsonContainerEncodeState.{ output: u8_append(state.output, 91), needs_comma: False }

				match write_items(started, Json.write_sequence_item) {
					Ok(finished) => Ok(JsonEncodeState.{ output: u8_append(finished.output, 93) })
					Err(err) => Err(err)
				}
			}

			encode_list : JsonEncodeState, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_list = |state, count, write_items| JsonEncoding.encode_tuple(state, count, write_items)

			## A dict writes as a JSON object. The key is written by its own
			## thunk, which the key encoders always render as a quoted string.
			encode_dict : JsonEncodeState, U64, (JsonContainerEncodeState, (JsonContainerEncodeState, (JsonEncodeState -> Try(JsonEncodeState, err)), (JsonEncodeState -> Try(JsonEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonContainerEncodeState, err)) -> Try(JsonEncodeState, err)
			encode_dict = |state, _, write_entries| {
				started = JsonContainerEncodeState.{ output: u8_append(state.output, 123), needs_comma: False }

				match write_entries(started, Json.write_dict_entry) {
					Ok(finished) => Ok(JsonEncodeState.{ output: u8_append(finished.output, 125) })
					Err(err) => Err(err)
				}
			}

			encode_str : Str, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_str = |value, state|
				Ok(
					JsonEncodeState.{
						output: Json.append_json_string(state.output, False, value, False),
					},
				)

			encode_bool : Bool, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_bool = |value, state|
				Ok(
					JsonEncodeState.{
						output: Json.append_json_string_bytes(state.output, if (value) "true" else "false"),
					},
				)

			encode_u8 : U8, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u8 = |value, state| Json.encode_json_number(json_u8_to_str(value), state)

			encode_i8 : I8, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i8 = |value, state| Json.encode_json_number(json_i8_to_str(value), state)

			encode_u16 : U16, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u16 = |value, state| Json.encode_json_number(json_u16_to_str(value), state)

			encode_i16 : I16, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i16 = |value, state| Json.encode_json_number(json_i16_to_str(value), state)

			encode_u32 : U32, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u32 = |value, state| Json.encode_json_number(json_u32_to_str(value), state)

			encode_i32 : I32, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i32 = |value, state| Json.encode_json_number(json_i32_to_str(value), state)

			encode_u64 : U64, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u64 = |value, state|
				Ok(
					JsonEncodeState.{
						output: Json.append_json_string_bytes(state.output, json_u64_to_str(value)),
					},
				)

			encode_i64 : I64, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i64 = |value, state| Json.encode_json_number(json_i64_to_str(value), state)

			encode_u128 : U128, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_u128 = |value, state| Json.encode_json_number(json_u128_to_str(value), state)

			encode_i128 : I128, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_i128 = |value, state| Json.encode_json_number(json_i128_to_str(value), state)

			encode_dec : Dec, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_dec = |value, state| Json.encode_json_number(json_dec_to_str(value), state)

			encode_f32 : F32, JsonEncodeState -> Try(JsonEncodeState, [Infinity, NaN, NegativeInfinity])
			encode_f32 = |value, state| {
				if json_f32_is_nan(value) {
					Err(NaN)
				} else if json_f32_is_infinite(value) {
					if json_f32_is_negative(value) {
						Err(NegativeInfinity)
					} else {
						Err(Infinity)
					}
				} else {
					Json.encode_json_number(json_f32_to_str(value), state)
				}
			}

			encode_f64 : F64, JsonEncodeState -> Try(JsonEncodeState, [Infinity, NaN, NegativeInfinity])
			encode_f64 = |value, state| {
				if json_f64_is_nan(value) {
					Err(NaN)
				} else if json_f64_is_infinite(value) {
					if json_f64_is_negative(value) {
						Err(NegativeInfinity)
					} else {
						Err(Infinity)
					}
				} else {
					Json.encode_json_number(json_f64_to_str(value), state)
				}
			}

			encode_null : JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_null = |state|
				Ok(
					JsonEncodeState.{
						output: Json.append_json_string_bytes(state.output, "null"),
					},
				)

			## Dict keys arrive as JSON strings, so each key parser reads the
			## quoted text at the cursor and converts it to the key type.
			parse_key_str : JsonEncoding, JsonState -> Try({ value : Str, rest : JsonState }, [InvalidJson(Str)])
			parse_key_str = |_, state|
				match state {
					Input(raw) => Json.take_json_key(raw)
				}

			parse_key_bool : JsonEncoding, JsonState -> Try({ value : Bool, rest : JsonState }, [InvalidJson(Str)])
			parse_key_bool = |_, state|
				match state {
					Input(raw) => {
						parts = Json.take_json_key(raw)?

						if Str.is_eq(parts.value, "true") {
							Ok({ value: True, rest: parts.rest })
						} else if Str.is_eq(parts.value, "false") {
							Ok({ value: False, rest: parts.rest })
						} else {
							Err(Json.invalid_json({}))
						}
					}
				}

			parse_key_u8 : JsonEncoding, JsonState -> Try({ value : U8, rest : JsonState }, [InvalidJson(Str)])
			parse_key_u8 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_unsigned_int(raw, u8_from_str)
				}

			parse_key_i8 : JsonEncoding, JsonState -> Try({ value : I8, rest : JsonState }, [InvalidJson(Str)])
			parse_key_i8 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_signed_int(raw, i8_from_str)
				}

			parse_key_u16 : JsonEncoding, JsonState -> Try({ value : U16, rest : JsonState }, [InvalidJson(Str)])
			parse_key_u16 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_unsigned_int(raw, u16_from_str)
				}

			parse_key_i16 : JsonEncoding, JsonState -> Try({ value : I16, rest : JsonState }, [InvalidJson(Str)])
			parse_key_i16 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_signed_int(raw, i16_from_str)
				}

			parse_key_u32 : JsonEncoding, JsonState -> Try({ value : U32, rest : JsonState }, [InvalidJson(Str)])
			parse_key_u32 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_unsigned_int(raw, u32_from_str)
				}

			parse_key_i32 : JsonEncoding, JsonState -> Try({ value : I32, rest : JsonState }, [InvalidJson(Str)])
			parse_key_i32 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_signed_int(raw, i32_from_str)
				}

			parse_key_u64 : JsonEncoding, JsonState -> Try({ value : U64, rest : JsonState }, [InvalidJson(Str)])
			parse_key_u64 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_unsigned_int(raw, u64_from_str)
				}

			parse_key_i64 : JsonEncoding, JsonState -> Try({ value : I64, rest : JsonState }, [InvalidJson(Str)])
			parse_key_i64 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_signed_int(raw, i64_from_str)
				}

			parse_key_u128 : JsonEncoding, JsonState -> Try({ value : U128, rest : JsonState }, [InvalidJson(Str)])
			parse_key_u128 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_unsigned_int(raw, u128_from_str)
				}

			parse_key_i128 : JsonEncoding, JsonState -> Try({ value : I128, rest : JsonState }, [InvalidJson(Str)])
			parse_key_i128 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_signed_int(raw, i128_from_str)
				}

			parse_key_dec : JsonEncoding, JsonState -> Try({ value : Dec, rest : JsonState }, [InvalidJson(Str)])
			parse_key_dec = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_number(raw, Json.dec_from_json_number)
				}

			parse_key_f32 : JsonEncoding, JsonState -> Try({ value : F32, rest : JsonState }, [InvalidJson(Str)])
			parse_key_f32 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_number(raw, f32_from_str)
				}

			parse_key_f64 : JsonEncoding, JsonState -> Try({ value : F64, rest : JsonState }, [InvalidJson(Str)])
			parse_key_f64 = |_, state|
				match state {
					Input(raw) => Json.parse_json_key_number(raw, f64_from_str)
				}

			## A JSON object key is always quoted text, so each key encoder
			## renders its value and writes it as a JSON string.
			encode_key_str : JsonEncoding, Str, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_str = |_, key, state| JsonEncoding.encode_str(key, state)

			encode_key_bool : JsonEncoding, Bool, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_bool = |_, key, state| JsonEncoding.encode_str(if (key) "true" else "false", state)

			encode_key_u8 : JsonEncoding, U8, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_u8 = |_, key, state| JsonEncoding.encode_str(json_u8_to_str(key), state)

			encode_key_i8 : JsonEncoding, I8, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_i8 = |_, key, state| JsonEncoding.encode_str(json_i8_to_str(key), state)

			encode_key_u16 : JsonEncoding, U16, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_u16 = |_, key, state| JsonEncoding.encode_str(json_u16_to_str(key), state)

			encode_key_i16 : JsonEncoding, I16, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_i16 = |_, key, state| JsonEncoding.encode_str(json_i16_to_str(key), state)

			encode_key_u32 : JsonEncoding, U32, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_u32 = |_, key, state| JsonEncoding.encode_str(json_u32_to_str(key), state)

			encode_key_i32 : JsonEncoding, I32, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_i32 = |_, key, state| JsonEncoding.encode_str(json_i32_to_str(key), state)

			encode_key_u64 : JsonEncoding, U64, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_u64 = |_, key, state| JsonEncoding.encode_str(json_u64_to_str(key), state)

			encode_key_i64 : JsonEncoding, I64, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_i64 = |_, key, state| JsonEncoding.encode_str(json_i64_to_str(key), state)

			encode_key_u128 : JsonEncoding, U128, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_u128 = |_, key, state| JsonEncoding.encode_str(json_u128_to_str(key), state)

			encode_key_i128 : JsonEncoding, I128, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_i128 = |_, key, state| JsonEncoding.encode_str(json_i128_to_str(key), state)

			encode_key_dec : JsonEncoding, Dec, JsonEncodeState -> Try(JsonEncodeState, _never_fails)
			encode_key_dec = |_, key, state| JsonEncoding.encode_str(json_dec_to_str(key), state)

			encode_key_f32 : JsonEncoding, F32, JsonEncodeState -> Try(JsonEncodeState, [Infinity, NaN, NegativeInfinity])
			encode_key_f32 = |_, key, state| {
				if json_f32_is_nan(key) {
					Err(NaN)
				} else if json_f32_is_infinite(key) {
					if json_f32_is_negative(key) {
						Err(NegativeInfinity)
					} else {
						Err(Infinity)
					}
				} else {
					JsonEncoding.encode_str(json_f32_to_str(key), state)
				}
			}

			encode_key_f64 : JsonEncoding, F64, JsonEncodeState -> Try(JsonEncodeState, [Infinity, NaN, NegativeInfinity])
			encode_key_f64 = |_, key, state| {
				if json_f64_is_nan(key) {
					Err(NaN)
				} else if json_f64_is_infinite(key) {
					if json_f64_is_negative(key) {
						Err(NegativeInfinity)
					} else {
						Err(Infinity)
					}
				} else {
					JsonEncoding.encode_str(json_f64_to_str(key), state)
				}
			}

		}

		HttpHeaderState :: { raw : Str }

		HttpHeaderEncoding :: [Caseless].{
			rename_field : HttpHeaderEncoding, Str -> Str
			rename_field = |_, name| HttpHeader.underscores_to_dashes(name)

			missing_field : HttpHeaderEncoding, Str -> [BadHeader, MissingHeader(Str)]
			missing_field = |_, name| MissingHeader(name)

			parse_str : HttpHeaderEncoding, HttpHeaderState -> Try({ value : Str, rest : HttpHeaderState }, [BadHeader, MissingHeader(Str)])
			parse_str = |_, state| {
				value_parts = HttpHeader.take_header_value(state.raw)?
				Ok({ value: value_parts.value, rest: HttpHeaderState.{ raw: value_parts.after } })
			}

			parse_u64 : HttpHeaderEncoding, HttpHeaderState -> Try({ value : U64, rest : HttpHeaderState }, [BadHeader, MissingHeader(Str)])
			parse_u64 = |_, state| {
				value_parts = HttpHeader.take_header_value(state.raw)?

				if http_header_is_digits(value_parts.value) {
					match u64_from_str(value_parts.value) {
						Ok(value) => Ok({ value, rest: HttpHeaderState.{ raw: value_parts.after } })
						Err(_) => Err(BadHeader)
					}
				} else {
					Err(BadHeader)
				}
			}

			## Header sequences have no opening delimiter and no way to declare a
			## header count up front, so parsing always starts in Uncounted mode
			## on the unchanged input.
			parse_record_start : HttpHeaderEncoding, HttpHeaderState -> Try([Counted({ len : U64, rest : HttpHeaderState }), Uncounted(HttpHeaderState)], [BadHeader, MissingHeader(Str)])
			parse_record_start = |_, state| Ok(Uncounted(state))

			parse_record_field : HttpHeaderEncoding,
			FieldName.FieldNames(_shape),
			HttpHeaderState -> Try(
				[
					Field({ field : FieldName(_shape), rest : HttpHeaderState }),
					TryField({ name : Str, rest : HttpHeaderState }),
					TryFieldCaseless({ name : Str, rest : HttpHeaderState }),
					Continue(HttpHeaderState),
					Done(HttpHeaderState),
				],
				[BadHeader, MissingHeader(Str)],
			)
			parse_record_field = |_, fields, state|
				HttpHeader.parse_record_field_from_headers(fields, state.raw)

			## Each header value consumes its own CRLF terminator, so the cursor
			## is already at the next entry boundary after every field.
			parse_record_after_field : HttpHeaderEncoding, HttpHeaderState -> Try([Continue(HttpHeaderState), Done(HttpHeaderState)], [BadHeader, MissingHeader(Str)])
			parse_record_after_field = |_, state| Ok(Continue(state))

			skip_record_field : HttpHeaderEncoding, HttpHeaderState -> Try(HttpHeaderState, [BadHeader, MissingHeader(Str)])
			skip_record_field = |_, state| {
				parts = HttpHeader.take_header_value(state.raw)?
				Ok(HttpHeaderState.{ raw: parts.after })
			}

		}

		HttpHeader :: {}.{

			## Names the requirement that a value can be read from HTTP headers, so
			## a signature can say "header-parseable" without naming the parser's
			## internal format and cursor types.
			output.Parseable(errs) :
				where [
					output.parser_for : HttpHeaderEncoding -> (HttpHeaderState -> Try({ value : output, rest : HttpHeaderState }, errs)),
				]

			parser_for : () -> (Str -> Try(output, [BadHeader, MissingHeader(Str)]))
				where [output.Parseable([BadHeader, MissingHeader(Str)])]
			parser_for = || {
				Output : output
				parse_output = Output.parser_for(HttpHeaderEncoding.Caseless)

				|raw| {
					parsed = parse_output(HttpHeaderState.{ raw })?
					Ok(parsed.value)
				}
			}

			parse : Str -> Try(output, [BadHeader, MissingHeader(Str)])
				where [output.Parseable([BadHeader, MissingHeader(Str)])]
			parse = |raw| {
				Output : output

				parse_output = Output.parser_for(HttpHeaderEncoding.Caseless)
				parsed = parse_output(HttpHeaderState.{ raw })?

				Ok(parsed.value)
			}

			parse_str : HttpHeaderEncoding, HttpHeaderState -> Try({ value : Str, rest : HttpHeaderState }, [BadHeader, MissingHeader(Str)])
			parse_str = |encoding, state| HttpHeaderEncoding.parse_str(encoding, state)

			parse_u64 : HttpHeaderEncoding, HttpHeaderState -> Try({ value : U64, rest : HttpHeaderState }, [BadHeader, MissingHeader(Str)])
			parse_u64 = |encoding, state| HttpHeaderEncoding.parse_u64(encoding, state)

			parse_record_field_from_headers : FieldName.FieldNames(_shape),
			Str -> Try(
				[
					Field({ field : FieldName(_shape), rest : HttpHeaderState }),
					TryField({ name : Str, rest : HttpHeaderState }),
					TryFieldCaseless({ name : Str, rest : HttpHeaderState }),
					Continue(HttpHeaderState),
					Done(HttpHeaderState),
				],
				[BadHeader],
			)
			parse_record_field_from_headers = |fields, headers|
				if Str.is_empty(headers) {
					Ok(Done(HttpHeaderState.{ raw: "" }))
				} else {
					line_parts = match Str.split_first(headers, "\r\n") {
						Ok(parts) => parts
						Err(NotFound) => { before: headers, after: "" }
					}

					if Str.is_empty(line_parts.before) {
						Ok(Done(HttpHeaderState.{ raw: line_parts.after }))
					} else {
						match Str.split_first(headers, ":") {
							Ok({ before: name, after: value_start }) => {
								name_len = Str.count_utf8_bytes(name)
								line_len = Str.count_utf8_bytes(line_parts.before)

								if name_len >= line_len {
									Err(BadHeader)
								} else {
									if name_len < FieldName.FieldNames.shortest_name(fields) {
										Ok(Continue(HttpHeaderState.{ raw: line_parts.after }))
									} else {
										if name_len > FieldName.FieldNames.longest_name(fields) {
											Ok(Continue(HttpHeaderState.{ raw: line_parts.after }))
										} else {
											Ok(
												TryFieldCaseless({
													name,
													rest: HttpHeaderState.{ raw: value_start },
												}),
											)
										}
									}
								}
							}

							Err(NotFound) => Err(BadHeader)
						}
					}
				}

			take_header_value : Str -> Try({ value : Str, after : Str }, [BadHeader])
			take_header_value = |raw|
				match Str.split_first(raw, "\r\n") {
					Ok({ before, after }) => Ok({ value: http_header_trim_ows(before), after })
					Err(NotFound) => Ok({ value: http_header_trim_ows(raw), after: "" })
				}

			underscores_to_dashes : Str -> Str
			underscores_to_dashes = |text|
				match Str.split_first(text, "_") {
					Ok({ before, after }) =>
						Str.concat(Str.concat(before, "-"), HttpHeader.underscores_to_dashes(after))

					Err(NotFound) => text
				}
		}
	}

	Str :: [ProvidedByCompiler].{
		parser_for : _
		encoder_for : _

		Utf8Problem : StrUtf8Problem
		Utf16Problem : StrUtf16Problem
		Utf32Problem : StrUtf32Problem

		## Returns guidance about string length instead of a number.
		##
		## A string can have different lengths depending on what you count: UTF-8
		## bytes, Unicode code points, or grapheme clusters (an approximation of
		## user-perceived characters). For example, `é` can be represented as one
		## code point or as `e` followed by a combining accent. These representations
		## use different numbers of bytes and code points, but each is one grapheme
		## cluster. A grapheme cluster's display width also depends on how it is rendered.
		##
		## Use `Str.count_utf8_bytes` when you need the byte count, or `Str.is_empty`
		## to check whether a string is empty. For other measurements, choose a
		## Unicode library that supports the unit you need. For text known to be
		## ASCII, each code point occupies one byte; this does not hold for arbitrary
		## Unicode text.
		len : Str -> [LearnAboutStringsInRoc(Str)]
		len = |_str| LearnAboutStringsInRoc("String length depends on what you count: UTF-8 bytes, Unicode code points, or grapheme clusters (an approximation of user-perceived characters). A single grapheme cluster can contain multiple code points, and a code point can occupy multiple UTF-8 bytes. Display width also depends on how the text is rendered. Use Str.count_utf8_bytes for the byte count, or Str.is_empty to check whether a string is empty. For other measurements, choose a Unicode library that supports the unit you need. For text known to be ASCII, each code point occupies one byte; this does not hold for arbitrary Unicode text.")

		is_empty : Str -> Bool
		is_empty = |str| Str.count_utf8_bytes(str) == 0

		## Concatenates two strings together.
		## ```roc
		## expect "ab".concat("cd") == "abcd"
		## expect "hello".concat("") == "hello"
		## expect "".concat("") == ""
		## ```
		concat : Str, Str -> Str

		## Determines whether or not the first Str contains the second.
		## ```roc
		## expect "foobarbaz".contains("bar")
		## expect !"apple".contains("orange")
		## expect "anything".contains("")
		## ```
		contains : Str, Str -> Bool

		## Return the [Str] with all whitespace removed from both the beginning
		## as well as the end.
		## ```roc
		## expect "   Hello      \n\n".trim() == "Hello"
		## ```
		trim : Str -> Str

		## Return the [Str] with all whitespace removed from the beginning.
		## ```roc
		## expect "   Hello      \n\n".trim_start() == "Hello      \n\n"
		## ```
		trim_start : Str -> Str

		## Return the [Str] with all whitespace removed from the end.
		## ```roc
		## expect "   Hello      \n\n".trim_end() == "   Hello"
		## ```
		trim_end : Str -> Str

		## Returns `True` if all the [ASCII characters](https://en.wikipedia.org/wiki/ASCII) in both strings are the same,
		## ignoring differences in capitalization.
		## Non-ASCII characters must all be exactly the same,
		## including capitalization. For example:
		##
		## ```roc
		##  expect "café".caseless_ascii_equals("CAFé")
		##
		##  expect !"café".caseless_ascii_equals("CAFÉ")
		## ```
		##
		## The first call returns `True` because all the ASCII characters are the same
		## when ignoring differences in capitalization, and the only non-ASCII character
		## (`é`) is the same in both strings. The second call returns `False` because
		## `é` and `É` are not ASCII characters, and they are different.
		##
		## This function is useful for things like [command-line flags](https://en.wikipedia.org/wiki/Command-line_interface#Command-line_option)
		## and [environment variable names](https://en.wikipedia.org/wiki/Environment_variable)
		## where you know in advance that you're dealing with a string containing only ASCII characters.
		## It has better performance than lowercasing operations which take Unicode into account.
		##
		## That said, strings received from user input can always contain
		## non-ASCII Unicode characters, and lowercasing [Unicode](https://unicode.org) works
		## differently in different languages. For example, the string `"I"` lowercases to `"i"`
		## in English and to `"ı"` (a [dotless i](https://en.wikipedia.org/wiki/Dotless_I))
		## in Turkish. These rules can also change in each [Unicode release](https://www.unicode.org/releases/),
		## so we have separate [`unicode` package](https://github.com/roc-lang/unicode)
		## for Unicode capitalization that can be upgraded independently from the language's builtins.
		##
		## To convert a string's ASCII characters to uppercase or lowercase, you can use [Str.with_ascii_uppercased]
		## or [Str.with_ascii_lowercased].
		caseless_ascii_equals : Str, Str -> Bool

		## Returns a version of the string with all [ASCII characters](https://en.wikipedia.org/wiki/ASCII) lowercased.
		## Non-ASCII characters are left unmodified. For example:
		##
		## ```roc
		## expect "CALFÉ".with_ascii_lowercased() == "calfÉ"
		## ```
		##
		## This function is useful for things like [command-line flags](https://en.wikipedia.org/wiki/Command-line_interface#Command-line_option)
		## and [environment variable names](https://en.wikipedia.org/wiki/Environment_variable)
		## where you know in advance that you're dealing with a string containing only ASCII characters.
		## It has better performance than lowercasing operations which take Unicode into account.
		##
		## That said, strings received from user input can always contain
		## non-ASCII Unicode characters, and lowercasing [Unicode](https://unicode.org) works
		## differently in different languages. For example, the string `"I"` lowercases to `"i"`
		## in English and to `"ı"` (a [dotless i](https://en.wikipedia.org/wiki/Dotless_I))
		## in Turkish. These rules can also change in each [Unicode release](https://www.unicode.org/releases/),
		## so we have separate [`unicode` package](https://github.com/roc-lang/unicode)
		## for Unicode capitalization that can be upgraded independently from the language's builtins.
		##
		## To do a case-insensitive comparison of the ASCII characters in a string,
		## you can use [Str.caseless_ascii_equals].
		with_ascii_lowercased : Str -> Str

		## Returns a version of the string with all [ASCII characters](https://en.wikipedia.org/wiki/ASCII) uppercased.
		## Non-ASCII characters are left unmodified. For example:
		##
		## ```roc
		##  expect "café".with_ascii_uppercased() == "CAFé"
		## ```
		##
		## This function is useful for things like
		## [command-line flags](https://en.wikipedia.org/wiki/Command-line_interface#Command-line_option)
		## and [environment variable names](https://en.wikipedia.org/wiki/Environment_variable)
		## where you know in advance that you're dealing with a string containing only ASCII characters.
		## It has better performance than uppercasing operations which take Unicode into account.
		##
		## That said, strings received from user input can always contain
		## non-ASCII Unicode characters, and uppercasing [Unicode](https://unicode.org)
		## works differently in different languages.
		## For example, the string `"i"` uppercases to `"I"` in English and to `"İ"`
		## (a [dotted I](https://en.wikipedia.org/wiki/%C4%B0)) in Turkish.
		## These rules can also change in each Unicode release,
		## so we have a separate [`unicode` package](https://github.com/roc-lang/unicode) for Unicode capitalization
		## that can be upgraded independently from the language's builtins.
		##
		## To do a case-insensitive comparison of the ASCII characters in a string,
		## you can use [Str.caseless_ascii_equals].
		with_ascii_uppercased : Str -> Str

		## Check if the given [Str] starts with a value.
		## ```roc
		## expect "ABC".starts_with("A") == Bool.True
		## expect "ABC".starts_with("X") == Bool.False
		## ```
		starts_with : Str, Str -> Bool

		## Check if the given [Str] ends with a value.
		## ```roc
		## expect "ABC".ends_with("C") == Bool.True
		## expect "ABC".ends_with("X") == Bool.False
		## ```
		ends_with : Str, Str -> Bool

		## Repeats a string the given number of times.
		## ```roc
		## expect "z".repeat(3) == "zzz"
		## expect "na".repeat(8) == "nananananananana"
		## ```
		## Returns `""` when given `""` for the string or `0` for the count.
		## ```roc
		## expect "".repeat(10) == ""
		## expect "anything".repeat(0) == ""
		## ```
		repeat : Str, U64 -> Str

		## Adds a prefix to the given [Str].
		## ```roc
		## expect "Awesome".with_prefix("Roc") == "RocAwesome"
		## ```
		with_prefix : Str, Str -> Str
		with_prefix = |string, prefix| Str.concat(prefix, string)

		## Drops the given prefix [Str] from the start of a [Str]
		## If the prefix is not found, returns the original string.
		##
		## ```roc
		## expect "bar".drop_prefix("foo") == "bar"
		## expect "foobar".drop_prefix("foo") == "bar"
		## ```
		drop_prefix : Str, Str -> Str

		## Drops the given prefix from the start of a [Str], comparing ASCII
		## letters without regard to capitalization. Non-ASCII bytes must match
		## exactly.
		##
		## The returned [Str] is a slice of the original string. If the prefix is
		## not found, returns `Err(NotFound)`.
		##
		## ```roc
		## expect "Cache-Control: max-age=0".drop_prefix_caseless_ascii("cache-control") == Ok(": max-age=0")
		## expect "X-Api-Key".drop_prefix_caseless_ascii("x_api_key") == Err(NotFound)
		## ```
		drop_prefix_caseless_ascii : Str, Str -> Try(Str, [NotFound])
		drop_prefix_caseless_ascii = |source, prefix| {
			split = str_drop_prefix_caseless_ascii_raw(source, prefix)

			if split.found {
				Ok(split.after)
			} else {
				Err(NotFound)
			}
		}

		## Drops the given suffix [Str] from the end of a [Str]
		## If the suffix is not found, returns the original string.
		##
		## ```roc
		## expect "bar".drop_suffix("foo") == "bar"
		## expect "barfoo".drop_suffix("foo") == "bar"
		## ```
		drop_suffix : Str, Str -> Str

		## Splits the string on the first occurrence of a delimiter, returning the
		## parts before and after it.
		##
		## The returned strings are slices of the original string.
		##
		## ```roc
		## expect "foo: bar".split_first(":") == Ok({ before: "foo", after: " bar" })
		## expect "foo".split_first(":") == Err(NotFound)
		## ```
		split_first : Str, Str -> Try({ before : Str, after : Str }, [NotFound])
		split_first = |source, delimiter| {
			split = str_split_first_raw(source, delimiter)

			if split.found {
				Ok({ before: split.before, after: split.after })
			} else {
				Err(NotFound)
			}
		}

		## Splits the string on the last occurrence of a delimiter, returning the
		## parts before and after it.
		##
		## The returned strings are slices of the original string.
		##
		## ```roc
		## expect "a.b.c".split_last(".") == Ok({ before: "a.b", after: "c" })
		## expect "foo".split_last(":") == Err(NotFound)
		## ```
		split_last : Str, Str -> Try({ before : Str, after : Str }, [NotFound])
		split_last = |source, delimiter| {
			split = str_split_last_raw(source, delimiter)

			if split.found {
				Ok({ before: split.before, after: split.after })
			} else {
				Err(NotFound)
			}
		}

		## Replaces every occurrence of `delimiter` in a string with `replacement`.
		## Returns the string unchanged when `delimiter` is empty or not found.
		## ```roc
		## expect "a,b,c".replace_each(",", " and ") == "a and b and c"
		## expect "abc".replace_each("x", "y") == "abc"
		## ```
		replace_each : Str, Str, Str -> Str
		replace_each = |source, delimiter, replacement|
			Str.join_with(Str.split_on(source, delimiter), replacement)

		## Replaces the first occurrence of `delimiter` in a string with `replacement`.
		## Returns the string unchanged when `delimiter` is empty or not found.
		## ```roc
		## expect "a,b,a".replace_first(",", " and ") == "a and b,a"
		## expect "abc".replace_first("x", "y") == "abc"
		## ```
		replace_first : Str, Str, Str -> Str
		replace_first = |source, delimiter, replacement|
			if Str.is_empty(delimiter) {
				source
			} else {
				match Str.split_first(source, delimiter) {
					Ok({ before, after }) => before.concat(replacement).concat(after)
					Err(NotFound) => source
				}
			}

		## Replaces the last occurrence of `delimiter` in a string with `replacement`.
		## Returns the string unchanged when `delimiter` is empty or not found.
		## ```roc
		## expect "a,b,a".replace_last(",", " and ") == "a,b and a"
		## expect "abc".replace_last("x", "y") == "abc"
		## ```
		replace_last : Str, Str, Str -> Str
		replace_last = |source, delimiter, replacement|
			if Str.is_empty(delimiter) {
				source
			} else {
				match Str.split_last(source, delimiter) {
					Ok({ before, after }) => before.concat(replacement).concat(after)
					Err(NotFound) => source
				}
			}

		## Gives the number of bytes in a [Str] value.
		## ```roc
		## expect "Hello World".count_utf8_bytes() == 11
		## ```
		count_utf8_bytes : Str -> U64

		## Iterate over this string's UTF-8 code units in byte order. The iterator's
		## known length is the string's byte length. Iteration does not allocate.
		iter_utf8 : Str -> Iter(U8)
		iter_utf8 = |str| {
			make = |index| {
				byte_count = Str.count_utf8_bytes(str)

				Iter.{
					len_if_known: Ok(byte_count - index),
					step: {
						||
							if index == byte_count {
								Done
							} else {
								One({ item: str_get_utf8_byte_unsafe(str, index), rest: make(index + 1) })
							}
					},
				}
			}

			make(0)
		}

		## Drop a byte count from the start of a string. Counts at or beyond the
		## byte length return `Ok("")`; an in-range cut inside a UTF-8 code point
		## returns `Err(BadUtf8)`. Valid slices do not allocate.
		drop_first_bytes : Str, U64 -> Try(Str, [BadUtf8])
		drop_first_bytes = |str, count| {
			if count < Str.count_utf8_bytes(str) {
				byte = str_get_utf8_byte_unsafe(str, count)
				if byte >= 128 and byte < 192 {
					return Err(BadUtf8)
				}
			}
			Ok(str_drop_first_bytes_unsafe(str, count))
		}

		## Drop a byte count from the end of a string. Counts at or beyond the byte
		## length return `Ok("")`; an in-range cut inside a UTF-8 code point returns
		## `Err(BadUtf8)`. Valid slices do not allocate.
		drop_last_bytes : Str, U64 -> Try(Str, [BadUtf8])
		drop_last_bytes = |str, count| {
			if count == 0 {
				Ok(str)
			} else {
				byte_count = Str.count_utf8_bytes(str)
				if count >= byte_count {
					Ok("")
				} else {
					end = byte_count - count
					byte = str_get_utf8_byte_unsafe(str, end)
					if byte >= 128 and byte < 192 {
						Err(BadUtf8)
					} else {
						Ok(str_substring_unsafe(str, 0, end))
					}
				}
			}
		}

		## Returns a string of the specified capacity without any content.
		##
		## This is like calling [Str.reserve] on an empty string. It's intended for
		## building up a string incrementally, for example by calling [Str.concat] on it:
		##
		## ```roc
		## greeting = "Hello and welcome to Roc"
		## subject = "Awesome Programmer"
		##
		## # Evaluates to "Hello and welcome to Roc, Awesome Programmer!"
		## # Note that string interpolation with "${greeting}, ${subject}!" would be preferred here,
		## # this is just a simple example to demonstrate `Str.with_capacity`.
		## hello_world =
		##     Str.with_capacity(45)
		##         .concat(greeting)
		##         .concat(", ")
		##         .concat(subject)
		##         .concat("!")
		## ```
		##
		## When the final size is known up front, [Str.with_capacity] guarantees that
		## subsequent calls to [Str.concat] will not need to reallocate. Whether this
		## is faster than starting from `""` depends on the system allocator: many
		## allocators can extend an existing allocation in place, making the difference
		## small or negligible. The benefit is most pronounced when reallocation would
		## otherwise force a full copy of the string.
		##
		## If you don't know the exact capacity, passing a value larger than necessary
		## still avoids reallocation, at the cost of using more memory than is needed.
		##
		## For more details, see [Str.reserve].
		with_capacity : U64 -> Str

		## Increase a string's capacity by at least the given number of additional bytes.
		##
		## When you plan to append more bytes onto a string, [Str.reserve] can help
		## avoid intermediate reallocations during a chain of [Str.concat] calls.
		## Consider the following example, which does not use [Str.reserve]:
		##
		## ```roc
		## greeting = "Hello and welcome to Roc"
		## subject = "Awesome Programmer"
		##
		## # Evaluates to "Hello and welcome to Roc, Awesome Programmer!"
		## hello_world =
		##     greeting
		##         .concat(", ")
		##         .concat(subject)
		##         .concat("!")
		## ```
		##
		## In this example:
		## 1. We start with `greeting`, which has both a length and capacity of 24 bytes.
		## 2. `.concat(", ")` sees there isn't enough capacity for 2 more bytes, so
		##    it allocates a new 26-byte buffer, copies the existing 24 bytes into
		##    it, and writes `", "` at the end. The old allocation is deallocated.
		## 3. `.concat(subject)` repeats the process: allocate a 44-byte buffer,
		##    copy the 26 existing bytes, write `"Awesome Programmer"`.
		## 4. `.concat("!")` repeats once more: allocate 45 bytes, copy 44, write `"!"`.
		##
		## With [Str.reserve], the chain only needs one allocation up front:
		##
		## ```roc
		## greeting = "Hello and welcome to Roc"
		## subject = "Awesome Programmer"
		##
		## hello_world =
		##     greeting
		##         .reserve(21)
		##         .concat(", ")
		##         .concat(subject)
		##         .concat("!")
		## ```
		##
		## Here, `.reserve(21)` ensures there is room for an additional 21 bytes
		## (`", "` + `"Awesome Programmer"` + `"!"`), allocating a 45-byte buffer
		## and copying `greeting` into it. The subsequent [Str.concat] calls all fit
		## in that capacity and do not need to reallocate.
		##
		## Whether this is actually faster depends on the system allocator: many
		## allocators can extend an existing allocation in place, in which case the
		## per-concat reallocation is cheap and [Str.reserve] makes little observable
		## difference. The benefit is most pronounced when reallocation would
		## otherwise force a full copy of the string.
		##
		## [Str.reserve] is not free—when more capacity is needed, it always
		## performs a heap allocation. Only use it when you actually expect to make
		## use of the extra capacity.
		##
		## When you don't know exactly how many bytes you'll need, choosing a value
		## somewhat higher than necessary is usually safe; a value that's too low
		## may force later reallocation, while a value much higher than necessary
		## just wastes memory.
		##
		## If you plan to use [Str.reserve] on an empty string, use [Str.with_capacity]
		## instead.
		reserve : Str, U64 -> Str

		## Shrink the memory footprint of a str such that its capacity and length are equal.
		## Note: This will also convert seamless slices to regular lists.
		release_excess_capacity : Str -> Str

		## Returns a [List] of the string's [U8] UTF-8 [code units](https://unicode.org/glossary/#code_unit).
		## (To split the string into a [List] of smaller [Str] values instead of [U8] values,
		## see [Str.split_on].)
		## ```roc
		## expect "Roc".to_utf8() == [82, 111, 99]
		## expect "鹏".to_utf8() == [233, 185, 143]
		## expect "சி".to_utf8() == [224, 174, 154, 224, 174, 191]
		## expect "🐦".to_utf8() == [240, 159, 144, 166]
		## ```
		to_utf8 : Str -> List(U8)

		## No-op: leave a [Str] unchanged as a [Str].
		to_str : Str -> Str
		to_str = |self| self

		## Converts a [List] of [U8] UTF-8 [code units](https://unicode.org/glossary/#code_unit) to a string.
		## Any grouping of invalid byte sequences are replaced with a single unicode replacement character '�'.
		##
		## An invalid byte sequence is defined as
		## - a 2-byte-sequence starting byte, followed by less than 1 continuation byte
		## - a 3-byte-sequence starting byte, followed by less than 2 continuation bytes
		## - a 4-byte-sequence starting byte, followed by less than 3 continuation bytes
		## - an invalid codepoint from the surrogate pair block
		## - an invalid codepoint greater than 0x110000 encoded as a 4-byte sequence
		## - any valid codepoint encoded as an incorrect sequence, for instance a codepoint that should be a 2-byte sequence encoded as a 3- or 4-byte sequence
		##
		## ```roc
		## expect Str.from_utf8_lossy([82, 111, 99, 240, 159, 144, 166]) == "Roc🐦"
		## expect Str.from_utf8_lossy([82, 255, 99]) == "R�c"
		## expect Str.from_utf8_lossy([82, 0xED, 0xA0, 0xBD, 99]) == "R�c"
		## ```
		from_utf8_lossy : List(U8) -> Str

		## Converts a [List] of [U8] UTF-8 [code units](https://unicode.org/glossary/#code_unit) to a string.
		##
		## Returns `Err` if the given bytes are invalid UTF-8, and returns `Ok("")` when given `[]`.
		## ```roc
		## expect Str.from_utf8([82, 111, 99]) == Ok("Roc")
		## expect Str.from_utf8([233, 185, 143]) == Ok("鹏")
		## expect Str.from_utf8([224, 174, 154, 224, 174, 191]) == Ok("சி")
		## expect Str.from_utf8([240, 159, 144, 166]) == Ok("🐦")
		## expect Str.from_utf8([]) == Ok("")
		## expect Str.from_utf8([255]).is_err()
		## ```
		from_utf8 : List(U8) -> Try(Str, [BadUtf8({ problem : Str.Utf8Problem, index : U64 })])
		from_utf8 = |bytes| match str_from_utf8_raw(bytes) {
			Ok(str) => Ok(str)
			Err(problem) => Err(BadUtf8(problem))
		}

		## Decodes little-endian UTF-16 bytes. Preserves U+FEFF, including at the start.
		## Returns the first malformed sequence's zero-based byte offset and problem.
		## A partial final code unit reports `UnexpectedEndOfSequence`; empty input succeeds.
		## ```roc
		## expect Str.from_utf16_le([65, 0]) == Ok("A")
		## expect Str.from_utf16_le([]) == Ok("")
		## ```
		from_utf16_le : List(U8) -> Try(Str, [BadUtf16({ problem : Str.Utf16Problem, index : U64 })])
		from_utf16_le = |bytes| utf16_result(decode_utf16(bytes, True, False), 0)

		## Decodes little-endian UTF-16 bytes, preserving U+FEFF as text.
		## Replaces each unpaired surrogate and any partial final code unit with U+FFFD.
		## Empty input returns an empty string.
		## ```roc
		## expect Str.from_utf16_le_lossy([65, 0]) == "A"
		## expect Str.from_utf16_le_lossy([65]) == "�"
		## ```
		from_utf16_le_lossy : List(U8) -> Str
		from_utf16_le_lossy = |bytes| decode_utf16(bytes, True, True).string

		## Decodes big-endian UTF-16 bytes. Preserves U+FEFF, including at the start.
		## Returns the first malformed sequence's zero-based byte offset and problem.
		## A partial final code unit reports `UnexpectedEndOfSequence`; empty input succeeds.
		## ```roc
		## expect Str.from_utf16_be([0, 65]) == Ok("A")
		## expect Str.from_utf16_be([]) == Ok("")
		## ```
		from_utf16_be : List(U8) -> Try(Str, [BadUtf16({ problem : Str.Utf16Problem, index : U64 })])
		from_utf16_be = |bytes| utf16_result(decode_utf16(bytes, False, False), 0)

		## Decodes big-endian UTF-16 bytes, preserving U+FEFF as text.
		## Replaces each unpaired surrogate and any partial final code unit with U+FFFD.
		## Empty input returns an empty string.
		## ```roc
		## expect Str.from_utf16_be_lossy([0, 65]) == "A"
		## expect Str.from_utf16_be_lossy([65]) == "�"
		## ```
		from_utf16_be_lossy : List(U8) -> Str
		from_utf16_be_lossy = |bytes| decode_utf16(bytes, False, True).string

		## Decodes UTF-16 bytes with a required leading byte order mark.
		## Consumes exactly one marker; subsequent U+FEFF characters remain text.
		## Missing, incomplete, or unrecognized markers return `MissingByteOrderMark`.
		## Malformed payload indices are byte offsets in the original input, including the marker.
		## ```roc
		## expect Str.from_utf16_bom([255, 254]) == Ok("")
		## expect Str.from_utf16_bom([]) == Err(MissingByteOrderMark)
		## ```
		from_utf16_bom : List(U8) -> Try(Str, [BadUtf16({ problem : Str.Utf16Problem, index : U64 }), MissingByteOrderMark])
		from_utf16_bom = |bytes| {
			little_endian = utf16_byte_order(bytes)?
			utf16_result(decode_utf16(List.drop_first(bytes, 2), little_endian, False), 2)
		}

		## Requires and consumes a leading UTF-16 byte order mark, then decodes lossily.
		## A missing marker is an error; malformed payload is replaced with U+FFFD.
		## ```roc
		## expect Str.from_utf16_bom_lossy([255, 254]) == Ok("")
		## expect Str.from_utf16_bom_lossy([]) == Err(MissingByteOrderMark)
		## ```
		from_utf16_bom_lossy : List(U8) -> Try(Str, [MissingByteOrderMark])
		from_utf16_bom_lossy = |bytes| {
			little_endian = utf16_byte_order(bytes)?
			Ok(decode_utf16(List.drop_first(bytes, 2), little_endian, True).string)
		}

		## Decodes little-endian UTF-32 bytes. Preserves U+FEFF, including at the start.
		## Returns the first malformed sequence's zero-based byte offset and problem.
		## A partial final code unit reports `UnexpectedEndOfSequence`; empty input succeeds.
		## ```roc
		## expect Str.from_utf32_le([65, 0, 0, 0]) == Ok("A")
		## expect Str.from_utf32_le([]) == Ok("")
		## ```
		from_utf32_le : List(U8) -> Try(Str, [BadUtf32({ problem : Str.Utf32Problem, index : U64 })])
		from_utf32_le = |bytes| utf32_result(decode_utf32(bytes, True, False), 0)

		## Decodes little-endian UTF-32 bytes, preserving U+FEFF as text.
		## Replaces each invalid scalar and any partial final code unit with U+FFFD.
		## Empty input returns an empty string.
		## ```roc
		## expect Str.from_utf32_le_lossy([65, 0, 0, 0]) == "A"
		## expect Str.from_utf32_le_lossy([65]) == "�"
		## ```
		from_utf32_le_lossy : List(U8) -> Str
		from_utf32_le_lossy = |bytes| decode_utf32(bytes, True, True).string

		## Decodes big-endian UTF-32 bytes. Preserves U+FEFF, including at the start.
		## Returns the first malformed sequence's zero-based byte offset and problem.
		## A partial final code unit reports `UnexpectedEndOfSequence`; empty input succeeds.
		## ```roc
		## expect Str.from_utf32_be([0, 0, 0, 65]) == Ok("A")
		## expect Str.from_utf32_be([]) == Ok("")
		## ```
		from_utf32_be : List(U8) -> Try(Str, [BadUtf32({ problem : Str.Utf32Problem, index : U64 })])
		from_utf32_be = |bytes| utf32_result(decode_utf32(bytes, False, False), 0)

		## Decodes big-endian UTF-32 bytes, preserving U+FEFF as text.
		## Replaces each invalid scalar and any partial final code unit with U+FFFD.
		## Empty input returns an empty string.
		## ```roc
		## expect Str.from_utf32_be_lossy([0, 0, 0, 65]) == "A"
		## expect Str.from_utf32_be_lossy([65]) == "�"
		## ```
		from_utf32_be_lossy : List(U8) -> Str
		from_utf32_be_lossy = |bytes| decode_utf32(bytes, False, True).string

		## Decodes UTF-32 bytes with a required leading byte order mark.
		## Consumes exactly one marker; subsequent U+FEFF characters remain text.
		## Missing, incomplete, or unrecognized markers return `MissingByteOrderMark`.
		## Malformed payload indices are byte offsets in the original input, including the marker.
		## ```roc
		## expect Str.from_utf32_bom([255, 254, 0, 0]) == Ok("")
		## expect Str.from_utf32_bom([]) == Err(MissingByteOrderMark)
		## ```
		from_utf32_bom : List(U8) -> Try(Str, [BadUtf32({ problem : Str.Utf32Problem, index : U64 }), MissingByteOrderMark])
		from_utf32_bom = |bytes| {
			little_endian = utf32_byte_order(bytes)?
			utf32_result(decode_utf32(List.drop_first(bytes, 4), little_endian, False), 4)
		}

		## Requires and consumes a leading UTF-32 byte order mark, then decodes lossily.
		## A missing marker is an error; malformed payload is replaced with U+FFFD.
		## ```roc
		## expect Str.from_utf32_bom_lossy([255, 254, 0, 0]) == Ok("")
		## expect Str.from_utf32_bom_lossy([]) == Err(MissingByteOrderMark)
		## ```
		from_utf32_bom_lossy : List(U8) -> Try(Str, [MissingByteOrderMark])
		from_utf32_bom_lossy = |bytes| {
			little_endian = utf32_byte_order(bytes)?
			Ok(decode_utf32(List.drop_first(bytes, 4), little_endian, True).string)
		}

		## Converts a string literal to a [Str].
		##
		## The compiler calls this when a string literal's type is [Str], passing
		## the literal's contents after escape processing.
		## ```roc
		## expect Str.from_quote("Roc") == Ok("Roc")
		## ```
		from_quote : Str -> Try(Str, [BadQuotedBytes(Str)])
		from_quote = |str| Ok(str)

		## Converts an interpolated string literal to a [Str].
		##
		## The compiler calls this at compile time with the literal's segments: the
		## text before the first interpolation, then the text after each one. It
		## returns the function the compiler calls at runtime with an iterator over
		## the interpolated values, in order, to assemble the string.
		## ```roc
		## expect Str.from_interpolation(["a", "c"]).map_ok(|assemble| assemble(["b"].iter())) == Ok("abc")
		## ```
		from_interpolation : List(Str) -> Try((Iter(Str) -> Str), [InvalidInterpolation(Str)])
		from_interpolation = |segments|
			Ok(
				|values| {
					first = List.first(segments).ok_or("")
					values.with_index().fold(first, |acc, (index, value)| acc.concat(value).concat(List.get(segments, index + 1).ok_or("")))
				},
			)

		## Split a string around a separator.
		##
		## Passing `""` for the separator is not useful;
		## it returns the original string wrapped in a [List].
		## ```roc
		## expect "1,2,3".split_on(",") == ["1","2","3"]
		## expect "1,2,3".split_on("") == ["1,2,3"]
		## ```
		split_on : Str, Str -> List(Str)

		## Combines a [List] of strings into a single string, with a separator
		## string in between each.
		## ```roc
		## expect Str.join_with(["one", "two", "three"], ", ") == "one, two, three"
		## expect Str.join_with(["1", "2", "3", "4"], ".") == "1.2.3.4"
		## ```
		join_with : List(Str), Str -> Str

		## Returns `True` if the two strings are exactly the same.
		is_eq : Str, Str -> Bool

		## Feed a string into a [Hasher].
		to_hash : Str, Hasher -> Hasher
		to_hash = |str, hasher| Hasher.write_str(hasher, str)

		## Returns a human-readable representation of a value, useful for debugging.
		inspect : _val -> Str

		## Encode a string using a format that provides encode_str
		encode : Str, fmt -> Try(encoded, err)
			where [fmt.encode_str : fmt, Str -> Try(encoded, err)]
		encode = |self, format| {
			format.encode_str(self)
		}

		## Decode a string using a format that provides decode_str
		decode : src, fmt -> (Try(Str, err), src)
			where [fmt.decode_str : fmt, src -> (Try(Str, err), src)]
		decode = |source, format| {
			Fmt : fmt
			Fmt.decode_str(format, source)
		}
	}

	Hasher :: { state : U64 }.{

		## Feed a [Bool] into the hasher.
		write_bool : Hasher, Bool -> Hasher

		## Feed a [U8] into the hasher.
		write_u8 : Hasher, U8 -> Hasher

		## Feed a [U16] into the hasher.
		write_u16 : Hasher, U16 -> Hasher

		## Feed a [U32] into the hasher.
		write_u32 : Hasher, U32 -> Hasher

		## Feed a [U64] into the hasher.
		write_u64 : Hasher, U64 -> Hasher

		## Feed a [U128] into the hasher.
		write_u128 : Hasher, U128 -> Hasher

		## Feed an [I8] into the hasher.
		write_i8 : Hasher, I8 -> Hasher

		## Feed an [I16] into the hasher.
		write_i16 : Hasher, I16 -> Hasher

		## Feed an [I32] into the hasher.
		write_i32 : Hasher, I32 -> Hasher

		## Feed an [I64] into the hasher.
		write_i64 : Hasher, I64 -> Hasher

		## Feed an [I128] into the hasher.
		write_i128 : Hasher, I128 -> Hasher

		## Feed an [F32] into the hasher. Positive and negative zero hash
		## identically, and every `NaN` representation hashes identically.
		write_f32 : Hasher, F32 -> Hasher

		## Feed an [F64] into the hasher. Positive and negative zero hash
		## identically, and every `NaN` representation hashes identically.
		write_f64 : Hasher, F64 -> Hasher

		## Feed a [Dec] into the hasher.
		write_dec : Hasher, Dec -> Hasher

		## Feed bytes into the hasher.
		write_bytes : Hasher, List(U8) -> Hasher

		## Feed a string into the hasher.
		write_str : Hasher, Str -> Hasher
	}

	## Cryptographic digest functions for byte data.
	##
	## Use `Crypto.SHA256.hash(bytes)` or `Crypto.BLAKE3.hash(bytes)` when the
	## whole input is already in memory. The result is an algorithm-specific
	## typed digest, so SHA-256 digests compare only with SHA-256 digests and
	## BLAKE3 digests compare only with BLAKE3 digests.
	##
	## Digest bytes and hex are both available: `to_bytes` returns the raw
	## 32-byte digest, while `to_hex` returns 64 lowercase hexadecimal
	## characters. `from_bytes` and `from_hex` validate that external digest data
	## has the exact expected length before producing a typed digest.
	##
	## For input that arrives in pieces, use `hash_chunks(chunks)` with an
	## `Iter(List(U8))`, or use `Hasher.empty`, `Hasher.write`, and
	## `Hasher.finish` manually. `finish` observes the current hasher state; it
	## does not consume the prior value.
	##
	## These are digest APIs. They are not password hashing, KDF, HMAC, keyed
	## BLAKE3, or digital signature APIs.
	Crypto :: {}.{
		DigestBytesErr := [WrongLength({ expected : U64, actual : U64 })].{}
		DigestHexErr := [
			WrongLength({ expected : U64, actual : U64 }),
			InvalidHex({ index : U64, byte : U8 }),
		].{}

		## SHA-256 hashing.
		##
		## Use `hash` for one input list, `hash_chunks` for an iterator of byte
		## chunks, and `Hasher` when you want to thread the state yourself.
		SHA256 :: {}.{

			## A typed SHA-256 digest.
			Digest :: { bytes : List(U8) }.{

				## Return this SHA-256 digest as its 32 raw bytes.
				to_bytes : Digest -> List(U8)
				to_bytes = |digest| digest.bytes

				## Return this SHA-256 digest as 64 lowercase hexadecimal characters.
				to_hex : Digest -> Str
				to_hex = |digest| crypto_digest_to_hex(digest.bytes)

				## Build a SHA-256 digest from exactly 32 raw bytes.
				from_bytes : List(U8) -> Try(Digest, Crypto.DigestBytesErr)
				from_bytes = |bytes|
					match crypto_digest_from_bytes(bytes) {
						Ok(valid_bytes) => Ok(Digest.{ bytes: valid_bytes })
						Err(err) => Err(err)
					}

				## Build a SHA-256 digest from exactly 64 ASCII hex characters.
				## Uppercase and lowercase hex are accepted; `0x` prefixes are not.
				from_hex : Str -> Try(Digest, Crypto.DigestHexErr)
				from_hex = |hex|
					match crypto_digest_from_hex(hex) {
						Ok(bytes) => Ok(Digest.{ bytes })
						Err(err) => Err(err)
					}

				## Returns `True` if both SHA-256 digests contain the same bytes.
				##
				## The comparison takes the same time no matter where the digests
				## differ, so comparing a digest of secret data does not reveal how
				## many of its leading bytes matched.
				is_eq : Digest, Digest -> Bool
				is_eq = |left, right| crypto_digest_is_eq(left.bytes, right.bytes)

				## Feed the digest bytes into a regular non-cryptographic [Hasher].
				to_hash : Digest, Builtin.Hasher -> Builtin.Hasher
				to_hash = |digest, hasher| Builtin.Hasher.write_bytes(hasher, digest.bytes)

				## Return a typed, human-readable SHA-256 digest.
				to_inspect : Digest -> Str
				to_inspect = |digest| Str.concat("SHA256.Digest(\"", Str.concat(Digest.to_hex(digest), "\")"))
			}

			## Incremental SHA-256 state.
			Hasher :: { state : List(U8) }.{

				## Start a fresh SHA-256 hasher.
				empty : () -> Hasher
				empty = || Hasher.{ state: crypto_sha256_hasher_empty() }

				## Add bytes to this SHA-256 hasher and return the updated hasher.
				write : Hasher, List(U8) -> Hasher
				write = |hasher, bytes| Hasher.{ state: crypto_sha256_hasher_write(hasher.state, bytes) }

				## Finish a SHA-256 hasher snapshot and return its digest.
				## The hasher value is immutable, so callers can also continue writing to the prior state.
				finish : Hasher -> Digest
				finish = |hasher| Digest.{ bytes: crypto_sha256_hasher_finish(hasher.state) }
			}

			## Hash all bytes in one SHA-256 operation.
			##
			## ```roc
			## digest = Crypto.SHA256.hash("abc".to_utf8())
			## hex = digest.to_hex()
			## ```
			hash : List(U8) -> Digest
			hash = |bytes| Digest.{ bytes: crypto_sha256_hash_bytes(bytes) }

			## Hash byte chunks in order with SHA-256.
			##
			## ```roc
			## digest = Crypto.SHA256.hash_chunks(["a".to_utf8(), "bc".to_utf8()].iter())
			## ```
			hash_chunks : Iter(List(U8)) -> Digest
			hash_chunks = |chunks| Hasher.finish(Iter.fold(chunks, Hasher.empty(), Hasher.write))
		}

		## BLAKE3 hashing in the default unkeyed digest mode.
		##
		## Use `hash` for one input list, `hash_chunks` for an iterator of byte
		## chunks, and `Hasher` when you want to thread the state yourself.
		BLAKE3 :: {}.{

			## A typed BLAKE3 digest.
			Digest :: { bytes : List(U8) }.{

				## Return this BLAKE3 digest as its 32 raw bytes.
				to_bytes : Digest -> List(U8)
				to_bytes = |digest| digest.bytes

				## Return this BLAKE3 digest as 64 lowercase hexadecimal characters.
				to_hex : Digest -> Str
				to_hex = |digest| crypto_digest_to_hex(digest.bytes)

				## Build a BLAKE3 digest from exactly 32 raw bytes.
				from_bytes : List(U8) -> Try(Digest, Crypto.DigestBytesErr)
				from_bytes = |bytes|
					match crypto_digest_from_bytes(bytes) {
						Ok(valid_bytes) => Ok(Digest.{ bytes: valid_bytes })
						Err(err) => Err(err)
					}

				## Build a BLAKE3 digest from exactly 64 ASCII hex characters.
				## Uppercase and lowercase hex are accepted; `0x` prefixes are not.
				from_hex : Str -> Try(Digest, Crypto.DigestHexErr)
				from_hex = |hex|
					match crypto_digest_from_hex(hex) {
						Ok(bytes) => Ok(Digest.{ bytes })
						Err(err) => Err(err)
					}

				## Returns `True` if both BLAKE3 digests contain the same bytes.
				##
				## The comparison takes the same time no matter where the digests
				## differ, so comparing a digest of secret data does not reveal how
				## many of its leading bytes matched.
				is_eq : Digest, Digest -> Bool
				is_eq = |left, right| crypto_digest_is_eq(left.bytes, right.bytes)

				## Feed the digest bytes into a regular non-cryptographic [Hasher].
				to_hash : Digest, Builtin.Hasher -> Builtin.Hasher
				to_hash = |digest, hasher| Builtin.Hasher.write_bytes(hasher, digest.bytes)

				## Return a typed, human-readable BLAKE3 digest.
				to_inspect : Digest -> Str
				to_inspect = |digest| Str.concat("BLAKE3.Digest(\"", Str.concat(Digest.to_hex(digest), "\")"))
			}

			## Incremental BLAKE3 state.
			Hasher :: { state : List(U8) }.{

				## Start a fresh BLAKE3 hasher.
				empty : () -> Hasher
				empty = || Hasher.{ state: crypto_blake3_hasher_empty() }

				## Add bytes to this BLAKE3 hasher and return the updated hasher.
				write : Hasher, List(U8) -> Hasher
				write = |hasher, bytes| Hasher.{ state: crypto_blake3_hasher_write(hasher.state, bytes) }

				## Finish a BLAKE3 hasher snapshot and return its digest.
				## The hasher value is immutable, so callers can also continue writing to the prior state.
				finish : Hasher -> Digest
				finish = |hasher| Digest.{ bytes: crypto_blake3_hasher_finish(hasher.state) }
			}

			## Hash all bytes in one BLAKE3 operation.
			##
			## ```roc
			## digest = Crypto.BLAKE3.hash("abc".to_utf8())
			## hex = digest.to_hex()
			## ```
			hash : List(U8) -> Digest
			hash = |bytes| Digest.{ bytes: crypto_blake3_hash_bytes(bytes) }

			## Hash byte chunks in order with BLAKE3.
			##
			## ```roc
			## digest = Crypto.BLAKE3.hash_chunks(["a".to_utf8(), "bc".to_utf8()].iter())
			## ```
			hash_chunks : Iter(List(U8)) -> Digest
			hash_chunks = |chunks| Hasher.finish(Iter.fold(chunks, Hasher.empty(), Hasher.write))
		}
	}

	Iter(item) :: {
		# The sequence being iterated, or e.g. a range, is captured in the step thunk.
		# Every builtin `Iter` and `Stream` value is a record literal whose step
		# thunk is the value of a block (`step: { || ... }`): a lambda that supplies
		# a block's value is not generalized on its own, so the thunk's result has
		# exactly the closed type of this field and compiles to a fixed layout,
		# the thunk has no type variables of its own for a construction to fill,
		# and as part of the record's value it is the packing a loop's step slot
		# receives (design.md "Loop Step Slots").
		len_if_known : Try(U64, [Unknown]),
		step : () -> [One({ item : item, rest : Iter(item) }), Skip({ rest : Iter(item) }), Done],
	}.{
		# The general unfold. `advance` maps a seed to either the next item paired with the
		# next seed, or `NoMore`. `custom` owns rebuilding the rest from the new seed, so the
		# seed type stays hidden inside the step closure and never appears in `Iter(item)`.
		# `Ok(n)` is a promise: yielding more than n items crashes. Fewer is allowed.
		custom : state, Try(U64, [Unknown]), (state -> Try((item, state), [NoMore])) -> Iter(item)
		custom = |seed, known_len, advance|
			Iter.{
				len_if_known: known_len,
				step: {
					||
						match advance(seed) {
							Ok((item, next_seed)) =>
								One({
									item,
									rest: Iter.custom(
										next_seed,
										# A source that outlives its `Ok` count crashes on this
										# subtraction, before the extra item reaches the unchecked
										# append in `List.from_iter`. No extra branch here: ranges
										# are built on `custom`, and loops rely on this step
										# optimizing away completely.
										match known_len {
											Ok(l) => Ok(l - 1)
											Err(Unknown) => Err(Unknown)
										},
										advance,
									),
								})
							Err(NoMore) => Done
						}
				},
			}

		iter : Iter(item) -> Iter(item)
		iter = |self| self

		## Returns an iterator that yields no items.
		## ```roc
		## expect Iter.empty().collect() == []
		## ```
		empty : () -> Iter(item)
		empty = || Iter.{
			len_if_known: Ok(0),
			step: {
				|| Done
			},
		}

		## Returns an iterator that yields exactly one item.
		## ```roc
		## expect Iter.fold(Iter.single(42.I64), [], |acc, item| acc.append(item)) == [42]
		## ```
		single : item -> Iter(item)
		single = |item| {
			# The post-item empty state is a `pending = Bool.False` value of this
			# same iterator rather than the distinct `Iter.empty` type, so the
			# `rest` a consumer holds by value keeps one monomorphic type.
			make = |pending|
				Iter.{
					len_if_known: if pending {
						Ok(1)
					} else {
						Ok(0)
					},
					step: {
						||
							if pending {
								One({ item, rest: make(Bool.False) })
							} else {
								Done
							}
					},
				}

			make(Bool.True)
		}

		## Returns an iterator that yields the given item first, followed by
		## everything the given iterator yields.
		## ```roc
		## expect Iter.fold([2, 3].iter().prepended(1), [], |acc, item| acc.append(item)) == [1, 2, 3]
		## ```
		prepended : Iter(item), item -> Iter(item)
		prepended = |rest, item|
			Iter.{
				len_if_known: match rest.len_if_known {
					Ok(n) => if n == 18446744073709551615 {
						Err(Unknown)
					} else {
						Ok(n + 1)
					}
					Err(Unknown) => Err(Unknown)
				},
				step: {
					|| One({ item, rest })
				},
			}

		## Returns an iterator that yields all items from the first iterator,
		## then all items from the second iterator.
		## ```roc
		## expect Iter.fold([1.I64, 2].iter().concat([3, 4].iter()), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
		## ```
		concat : Iter(item), Iter(item) -> Iter(item)
		concat = |first_iterator, second_iterator| {
			make = |remaining_first, remaining_second|
				Iter.{
					len_if_known: match remaining_first.len_if_known {
						Ok(first_len) => match remaining_second.len_if_known {
							Ok(second_len) => if second_len > 18446744073709551615 - first_len {
								Err(Unknown)
							} else {
								Ok(first_len + second_len)
							}
							Err(Unknown) => Err(Unknown)
						}
						Err(Unknown) => Err(Unknown)
					},
					step: {
						||
							# Once `remaining_first` is exhausted it is kept (not swapped
							# for `Iter.empty()`) so `make`'s inner-iterator argument keeps
							# a single monomorphic type for the whole chain. An exhausted
							# iterator reports length 0 and its `next` stays `Done`, so this
							# is length- and result-equivalent.
							match Iter.next(remaining_first) {
								Done =>
									match Iter.next(remaining_second) {
										Done => Done
										Skip({ rest }) => Skip({ rest: make(remaining_first, rest) })
										One({ item, rest }) => One({ item, rest: make(remaining_first, rest) })
									}
								Skip({ rest }) => Skip({ rest: make(rest, remaining_second) })
								One({ item, rest }) => One({ item, rest: make(rest, remaining_second) })
							}
					},
				}

			make(first_iterator, second_iterator)
		}

		## Returns an iterator that yields everything from the given iterator,
		## followed by the given item.
		##
		## The compiler builds the iterator it passes to a `from_interpolation`
		## assembler with this, appending each interpolated value in order.
		## ```roc
		## expect Iter.fold([1.I64, 2].iter().append(3), [], |acc, item| acc.append(item)) == [1, 2, 3]
		## ```
		append : Iter(item), item -> Iter(item)
		append = |iterator, last| {
			make = |current, pending_last|
				Iter.{
					len_if_known: if pending_last {
						match current.len_if_known {
							Ok(len) =>
								if len == 18446744073709551615 {
									Err(Unknown)
								} else {
									Ok(len + 1)
								}
							Err(Unknown) => Err(Unknown)
						}
					} else {
						Ok(0)
					},
					step: {
						||
							if pending_last {
								match Iter.next(current) {
									Done => One({ item: last, rest: make(current, Bool.False) })
									Skip({ rest }) => Skip({ rest: make(rest, Bool.True) })
									One({ item, rest }) => One({ item, rest: make(rest, Bool.True) })
								}
							} else {
								Done
							}
					},
				}

			make(iterator, Bool.True)
		}

		next : Iter(item) -> [One({ item : item, rest : Iter(item) }), Skip({ rest : Iter(item) }), Done]
		next = |iterator| (iterator.step)()

		## Returns the first item of an iterator, or `Err(IterWasEmpty)` if the
		## iterator is empty.
		## ```roc
		## expect [3.I64, 1, 2].iter().first() == Ok(3)
		##
		## expect [1.I64, 2, 3, 4].iter().keep_if(|n| n > 2).first() == Ok(3)
		##
		## expect [7.I64].iter().drop_first(1).first() == Err(IterWasEmpty)
		## ```
		first : Iter(item) -> Try(item, [IterWasEmpty])
		first = |iterator|
			match Iter.next(iterator) {
				Done => Err(IterWasEmpty)
				One({ item, .. }) => Ok(item)
				Skip({ rest }) => Iter.first(rest)
			}

		map : Iter(a), (a -> b) -> Iter(b)
		map = |iterator, transform|
			match iterator {
				{ len_if_known: known_len, .. } =>
					Iter.{
						len_if_known: known_len,
						step: {
							||
								match Iter.next(iterator) {
									Done => Done
									Skip({ rest }) => Skip({ rest: Iter.map(rest, transform) })
									One({ item, rest }) => One({ item: transform(item), rest: Iter.map(rest, transform) })
								}
						},
					}
			}

		## Run the given function on each item of an iterator, and return an
		## iterator that yields every item of each iterator it returns, in order.
		##
		## Only the outer iterator and one inner iterator are held at a time, so
		## the cost of an item does not grow with the number of inner iterators.
		## In a chain of [Iter.concat], each item goes through many of the
		## chain's `concat`s instead.
		##
		## You may know a similar function named `flat_map` or `concat_map` in other languages.
		## ```roc
		## expect [1.U64, 2, 3].iter().join_map(|n| (0..<n).iter()).collect() == [0, 0, 1, 0, 1, 2]
		##
		## expect ["ab", "", "c"].iter().join_map(|s| s.to_utf8().iter()).collect() == [97, 98, 99]
		## ```
		join_map : Iter(a), (a -> Iter(b)) -> Iter(b)
		join_map = |iterator, transform| {
			# `current` is the inner iterator being drained, or `NoInner` before
			# the first item and after an inner iterator finishes. Advancing to
			# the next inner iterator yields `Skip`, so every step does constant
			# work even when many inner iterators in a row are empty.
			make = |outer, current|
				Iter.{
					len_if_known: match outer.len_if_known {
						Ok(outer_len) =>
							if outer_len == 0 {
								match current {
									Ok(inner) => inner.len_if_known
									Err(NoInner) => Ok(0)
								}
							} else {
								Err(Unknown)
							}
						Err(Unknown) => Err(Unknown)
					},
					step: {
						||
							match current {
								Ok(inner) =>
									match Iter.next(inner) {
										One({ item, rest }) => One({ item, rest: make(outer, Ok(rest)) })
										Skip({ rest }) => Skip({ rest: make(outer, Ok(rest)) })
										Done => Skip({ rest: make(outer, Err(NoInner)) })
									}
								Err(NoInner) =>
									match Iter.next(outer) {
										Done => Done
										Skip({ rest }) => Skip({ rest: make(rest, Err(NoInner)) })
										One({ item, rest }) => Skip({ rest: make(rest, Ok(transform(item))) })
									}
							}
					},
				}

			make(iterator, Err(NoInner))
		}

		## Returns an iterator that pairs each item with its position among the
		## items this iterator yields. The first yielded item gets index `0`, and
		## the index only advances for items that are actually yielded.
		## ```roc
		## expect Iter.fold(["a", "b"].iter().with_index(), [], |acc, item| acc.append(item)) == [(0, "a"), (1, "b")]
		##
		## expect Iter.fold([1, 2, 3, 4].iter().keep_if(|n| n > 2).with_index(), [], |acc, item| acc.append(item)) == [(0, 3), (1, 4)]
		## ```
		with_index : Iter(a) -> Iter((U64, a))
		with_index = |iterator| iter_with_index(iterator, 0)

		keep_if : Iter(a), (a -> Bool) -> Iter(a)
		keep_if = |iterator, predicate|
			Iter.{
				len_if_known: Err(Unknown),
				step: {
					||
						match Iter.next(iterator) {
							Done => Done
							Skip({ rest }) => Skip({ rest: Iter.keep_if(rest, predicate) })
							One({ item, rest }) =>
								if predicate(item) {
									One({ item, rest: Iter.keep_if(rest, predicate) })
								} else {
									Skip({ rest: Iter.keep_if(rest, predicate) })
								}
						}
				},
			}

		drop_if : Iter(a), (a -> Bool) -> Iter(a)
		drop_if = |iterator, predicate|
			Iter.{
				len_if_known: Err(Unknown),
				step: {
					||
						match Iter.next(iterator) {
							Done => Done
							Skip({ rest }) => Skip({ rest: Iter.drop_if(rest, predicate) })
							One({ item, rest }) =>
								if predicate(item) {
									Skip({ rest: Iter.drop_if(rest, predicate) })
								} else {
									One({ item, rest: Iter.drop_if(rest, predicate) })
								}
						}
				},
			}

		## Run the given function on each item of an iterator, and return an
		## iterator of the values it wrapped in `Ok`. Items the function maps
		## to `Err` are dropped. Use [Iter.keep_errs] to keep the `Err`
		## values instead.
		## ```roc
		## expect [1.I64, 2, 3, 4].iter()
		## 	   .keep_oks(|n| if (n.is_even()) Ok(n) else Err(n))
		## 	   .collect() == [2, 4]
		## ```
		keep_oks : Iter(before), (before -> Try(after, _err)) -> Iter(after)
		keep_oks = |iterator, transform|
			Iter.{
				len_if_known: Err(Unknown),
				step: {
					|| match Iter.next(iterator) {
						Done => Done
						Skip({ rest }) => Skip({ rest: Iter.keep_oks(rest, transform) })
						One({ item, rest }) => match transform(item) {
							Ok(after) => One({
								item: after,
								rest: Iter.keep_oks(rest, transform),
							})
							Err(_) => Skip({ rest: Iter.keep_oks(rest, transform) })
						}
					}
				},
			}

		## Run the given function on each item of an iterator, and return an
		## iterator of the values it wrapped in `Err`. Items the function maps
		## to `Ok` are dropped. Use [Iter.keep_oks] to keep the `Ok`
		## values instead.
		## ```roc
		## expect [1.I64, 2, 3, 4].iter()
		## 	   .keep_errs(|n| if (n.is_even()) Ok(n) else Err(n))
		## 	   .collect() == [1, 3]
		## ```
		keep_errs : Iter(before), (before -> Try(_ok, after)) -> Iter(after)
		keep_errs = |iterator, transform|
			Iter.{
				len_if_known: Err(Unknown),
				step: {
					|| match Iter.next(iterator) {
						Done => Done
						Skip({ rest }) => Skip({ rest: Iter.keep_errs(rest, transform) })
						One({ item, rest }) => match transform(item) {
							Err(after) => One({
								item: after,
								rest: Iter.keep_errs(rest, transform),
							})
							Ok(_) => Skip({ rest: Iter.keep_errs(rest, transform) })
						}
					}
				},
			}

		fold : Iter(a), acc, (acc, a -> acc) -> acc
		fold = |iterator, init, step| {
			var $state = init

			for item in iterator {
				$state = step($state, item)
			}

			$state
		}

		## Sum the items of an iterator, without collecting them into a list first.
		## Works for any type that implements `plus` and `default` methods, such as the
		## numeric types.
		##
		## `default` is called only when the iterator is empty; otherwise it is never
		## called at all. Summing begins at the first item and uses `plus` to combine
		## the rest, so a single-item iterator returns that item without calling
		## either method, and `default` does not need to be an identity value for `plus`.
		## ```roc
		## expect (1..=4).iter().sum() == 10
		##
		## expect [42.I64].iter().sum() == 42
		##
		## expect [].iter().sum() == 0.I64
		## ```
		sum : Iter(item) -> item
			where [item.plus : item, item -> item, item.default : () -> item]
		sum = |iterator| {
			Item : item
			match Iter.next(iterator) {
				Done => Item.default()
				Skip({ rest }) => Iter.sum(rest)
				One({ item: initial, rest }) => Iter.fold(rest, initial, |acc, item| acc + item)
			}
		}

		## Multiply the items of an iterator together, or `Err(IterWasEmpty)` if the
		## iterator is empty. Works for any type that implements `times`.
		##
		## Unlike [Iter.sum], this reports an empty iterator instead of answering it.
		## `default` is zero for the numeric types, which is the identity for `plus` but
		## not for `times`, so there is no value it could return for an empty iterator
		## that would keep `product` consistent with multiplication.
		## ```roc
		## expect (1..=4).iter().product() == Ok(24)
		##
		## expect [42.I64].iter().product() == Ok(42)
		##
		## expect [7.I64].iter().drop_first(1).product() == Err(IterWasEmpty)
		## ```
		product : Iter(item) -> Try(item, [IterWasEmpty])
			where [item.times : item, item -> item]
		product = |iterator|
			match Iter.next(iterator) {
				Done => Err(IterWasEmpty)
				Skip({ rest }) => Iter.product(rest)
				One({ item: initial, rest }) => Ok(Iter.fold(rest, initial, |acc, item| acc * item))
			}

		## Find the minimum item of an iterator, or `Err(IterWasEmpty)` if the
		## iterator is empty. Works for any type that implements `min`.
		## ```roc
		## expect [3.I64, 1, 2].iter().min() == Ok(1)
		##
		## expect [7.I64].iter().drop_first(1).min() == Err(IterWasEmpty)
		## ```
		min : Iter(item) -> Try(item, [IterWasEmpty])
			where [item.min : item, item -> item]
		min = |iterator|
			match Iter.next(iterator) {
				Done => Err(IterWasEmpty)
				Skip({ rest }) => Iter.min(rest)
				One({ item: initial, rest }) => Ok(Iter.fold(rest, initial, |best_so_far, item| best_so_far.min(item)))
			}

		## Find the maximum item of an iterator, or `Err(IterWasEmpty)` if the
		## iterator is empty. Works for any type that implements `max`.
		## ```roc
		## expect [3.I64, 1, 2].iter().max() == Ok(3)
		##
		## expect [7.I64].iter().drop_first(1).max() == Err(IterWasEmpty)
		## ```
		max : Iter(item) -> Try(item, [IterWasEmpty])
			where [item.max : item, item -> item]
		max = |iterator|
			match Iter.next(iterator) {
				Done => Err(IterWasEmpty)
				Skip({ rest }) => Iter.max(rest)
				One({ item: initial, rest }) => Ok(Iter.fold(rest, initial, |best_so_far, item| best_so_far.max(item)))
			}

		## Returns the iterator's length if it is known up front, so collections
		## can pre-size their allocation.
		len_if_known : Iter(item) -> Try(U64, [Unknown])
		len_if_known = |iterator| match iterator {
			{ len_if_known: known_len, .. } => known_len
		}

		## Collect this iterator into any output type that provides `from_iter`.
		collect : Iter(item) -> output
			where [output.from_iter : Iter(item) -> output]
		collect = |iterator| {
			Output : output
			Output.from_iter(iterator)
		}

		## Lift this pure iterator into an effectful [Stream], so it can be combined
		## with effectful operations like [Stream.map]. A `for!` loop calls this on
		## the iterator it loops over.
		stream : Iter(item) -> Stream(item)
		stream = |iterator| Stream.from_iter(iterator)

		## Returns an iterator that yields at most the first `n` items of this iterator.
		## If the source has fewer than `n` items, all of them are yielded.
		## ```roc
		## expect Iter.fold(Iter.take_first(List.iter([1, 2, 3, 4, 5]), 3), [], |acc, item| acc.append(item)) == [1, 2, 3]
		##
		## expect Iter.fold(Iter.take_first(List.iter([1, 2]), 5), [], |acc, item| acc.append(item)) == [1, 2]
		## ```
		take_first : Iter(item), U64 -> Iter(item)
		take_first = |iterator, n|
			match iterator {
				{ len_if_known: known_len, .. } =>
					Iter.{
						len_if_known: match known_len {
							Ok(len) => Ok(
								if len < n {
									len
								} else {
									n
								},
							)
							Err(Unknown) => if n == 0 {
								Ok(0)
							} else {
								Err(Unknown)
							}
						},
						step: {
							||
								if n == 0 {
									Done
								} else {
									match Iter.next(iterator) {
										Done => Done
										Skip({ rest }) => Skip({ rest: Iter.take_first(rest, n) })
										One({ item, rest }) => One({ item, rest: Iter.take_first(rest, n - 1) })
									}
								}
						},
					}
			}

		## Returns an iterator that skips the first `n` items of this iterator.
		## If the source has `n` or fewer items, the result is empty.
		## ```roc
		## expect Iter.fold(Iter.drop_first(List.iter([1, 2, 3, 4, 5]), 2), [], |acc, item| acc.append(item)) == [3, 4, 5]
		##
		## expect Iter.fold(Iter.drop_first(List.iter([1, 2, 3]), 10), [], |acc, item| acc.append(item)) == []
		## ```
		drop_first : Iter(item), U64 -> Iter(item)
		drop_first = |iterator, n|
			match iterator {
				{ len_if_known: known_len, .. } =>
					Iter.{
						len_if_known: match known_len {
							Ok(len) => Ok(
								if len < n {
									0
								} else {
									len - n
								},
							)
							Err(Unknown) => Err(Unknown)
						},
						step: {
							||
								match Iter.next(iterator) {
									Done => Done
									Skip({ rest }) => Skip({ rest: Iter.drop_first(rest, n) })
									One({ item, rest }) =>
										if n == 0 {
											One({ item, rest: Iter.drop_first(rest, 0) })
										} else {
											Skip({ rest: Iter.drop_first(rest, n - 1) })
										}
								}
						},
					}
			}

		## Returns an iterator that yields the first item and then every `n`th item
		## after it, skipping the `n - 1` items in between. A step of `0` yields an
		## empty iterator.
		## ```roc
		## expect Iter.fold(Iter.step_by(List.iter([1, 2, 3, 4, 5]), 2), [], |acc, item| acc.append(item)) == [1, 3, 5]
		##
		## expect Iter.fold(Iter.step_by(List.iter([1, 2, 3]), 0), [], |acc, item| acc.append(item)) == []
		## ```
		step_by : Iter(item), U64 -> Iter(item)
		step_by = |iterator, n| iter_step_by(iterator, (n, 0))
	}

	## An effectful iterator: identical to [Iter] except that its `step!` thunk is
	## effectful, so combinators like [Stream.map] can run effects per item while
	## staying lazy. Produced from an [Iter] via [Iter.stream], or from an effectful
	## source via [Stream.custom], and consumed by a `for!` loop, [Stream.fold!],
	## [Stream.for_each!], or [Stream.collect!].
	Stream(item) :: {
		len_if_known : Try(U64, [Unknown]),
		step! : () => [One({ item : item, rest : Stream(item) }), Skip({ rest : Stream(item) }), Done],
	}.{

		## Lift a pure [Iter] into a [Stream]. The lifted steps do no effect themselves,
		## but the stream can then be combined with effectful operations like [Stream.map].
		## Carries the source's length forward so [Stream.collect!] can pre-size.
		from_iter : Iter(item) -> Stream(item)
		from_iter = |iterator|
			Stream.{
				len_if_known: Iter.len_if_known(iterator),
				step!: {
					||
						match Iter.next(iterator) {
							Done => Done
							Skip({ rest }) => Skip({ rest: Stream.from_iter(rest) })
							One({ item, rest }) => One({ item, rest: Stream.from_iter(rest) })
						}
				},
			}

		## Build a lazy, effectful stream from a seed; the effectful counterpart of [Iter.custom].
		## Each pull runs `advance!` exactly once: `Ok((item, next_state))` yields `item` and
		## continues from `next_state`, while `Err(NoMore)` ends the stream. Building the
		## stream runs no effects. `Ok(n)` promises exactly n items; sources whose length
		## is only discovered by reading (files, stdin, sockets) use `Err(Unknown)`. A source that
		## yields more items than its `Ok` count reports `Err(Unknown)` from then on.
		##
		## Source errors belong in `item` (e.g. `Try(List(U8), ReadErr)`). To stop after an
		## error, yield it paired with a terminal state that holds no resource, so the
		## resource is released rather than retained by the rest of the stream.
		custom : state, Try(U64, [Unknown]), (state => Try((item, state), [NoMore])) -> Stream(item)
		custom = |seed, known_len, advance!|
			Stream.{
				len_if_known: known_len,
				step!: {
					||
						match advance!(seed) {
							Ok((item, next_seed)) =>
								One({
									item,
									rest: Stream.custom(
										next_seed,
										# A source that outlives its `Ok` count degrades to
										# `Err(Unknown)` instead of underflowing the countdown.
										match known_len {
											Ok(0) => Err(Unknown)
											Ok(l) => Ok(l - 1)
											Err(Unknown) => Err(Unknown)
										},
										advance!,
									),
								})
							Err(NoMore) => Done
						}
				},
			}

		## Transform each item of this stream. The transform may run effects; because
		## the stream's steps are already effectful, building the mapped stream stays
		## lazy (the transform runs only as the stream is driven).
		map : Stream(a), (a => b) -> Stream(b)
		map = |source, transform!|
			match source {
				{ len_if_known: known_len, .. } =>
					Stream.{
						len_if_known: known_len,
						step!: {
							||
								match Stream.next!(source) {
									Done => Done
									Skip({ rest }) => Skip({ rest: Stream.map(rest, transform!) })
									One({ item, rest }) => One({ item: transform!(item), rest: Stream.map(rest, transform!) })
								}
						},
					}
			}

		## Transform each item of this stream with an effectful function.
		map! : Stream(a), (a => b) => Stream(b)
		map! = |source, transform!| Stream.map(source, transform!)

		## Returns a stream that pairs each item with its position among the items
		## this stream yields. The first yielded item gets index `0`, and the index
		## only advances for items that are actually yielded.
		with_index : Stream(a) -> Stream((U64, a))
		with_index = |source| stream_with_index(source, 0)

		## Returns a stream of only the items for which `predicate!` returns `Bool.True`.
		## The predicate may run effects; it runs once per item as the stream is driven.
		keep_if : Stream(a), (a => Bool) -> Stream(a)
		keep_if = |source, predicate!|
			Stream.{
				len_if_known: Err(Unknown),
				step!: {
					||
						match Stream.next!(source) {
							Done => Done
							Skip({ rest }) => Skip({ rest: Stream.keep_if(rest, predicate!) })
							One({ item, rest }) =>
								if predicate!(item) {
									One({ item, rest: Stream.keep_if(rest, predicate!) })
								} else {
									Skip({ rest: Stream.keep_if(rest, predicate!) })
								}
						}
				},
			}

		## Returns a stream without the items for which `predicate!` returns `Bool.True`.
		## The predicate may run effects; it runs once per item as the stream is driven.
		drop_if : Stream(a), (a => Bool) -> Stream(a)
		drop_if = |source, predicate!|
			Stream.{
				len_if_known: Err(Unknown),
				step!: {
					||
						match Stream.next!(source) {
							Done => Done
							Skip({ rest }) => Skip({ rest: Stream.drop_if(rest, predicate!) })
							One({ item, rest }) =>
								if predicate!(item) {
									Skip({ rest: Stream.drop_if(rest, predicate!) })
								} else {
									One({ item, rest: Stream.drop_if(rest, predicate!) })
								}
						}
				},
			}

		## Returns a stream that yields at most the first `n` items of this stream.
		## Once `n` items have been yielded, the source is not pulled again.
		take_first : Stream(item), U64 -> Stream(item)
		take_first = |source, n|
			match source {
				{ len_if_known: known_len, .. } => Stream.{
					len_if_known: match known_len {
						Ok(len) => Ok(
							if len < n {
								len
							} else {
								n
							},
						)
						Err(Unknown) => if n == 0 {
							Ok(0)
						} else {
							Err(Unknown)
						}
					},
					step!: {
						||
							if n == 0 {
								Done
							} else {
								match Stream.next!(source) {
									Done => Done
									Skip({ rest }) => Skip({ rest: Stream.take_first(rest, n) })
									One({ item, rest }) => One({ item, rest: Stream.take_first(rest, n - 1) })
								}
							}
					},
				}
			}

		## Returns a stream that skips the first `n` items of this stream. The skipped
		## items are still pulled from the source, so their effects still run.
		drop_first : Stream(item), U64 -> Stream(item)
		drop_first = |source, n|
			match source {
				{ len_if_known: known_len, .. } => Stream.{
					len_if_known: match known_len {
						Ok(len) => Ok(
							if len < n {
								0
							} else {
								len - n
							},
						)
						Err(Unknown) => Err(Unknown)
					},
					step!: {
						||
							match Stream.next!(source) {
								Done => Done
								Skip({ rest }) => Skip({ rest: Stream.drop_first(rest, n) })
								One({ item, rest }) =>
									if n == 0 {
										One({ item, rest: Stream.drop_first(rest, 0) })
									} else {
										Skip({ rest: Stream.drop_first(rest, n - 1) })
									}
							}
					},
				}
			}

		## Returns this stream unchanged. A `for!` loop calls `stream` on the value it
		## loops over, so this is what lets `for!` consume a [Stream] directly.
		stream : Stream(item) -> Stream(item)
		stream = |self| self

		## Drive the stream to completion, combining its items into one value.
		fold! : Stream(a), acc, (acc, a => acc) => acc
		fold! = |source, init, step!| {
			var $acc = init
			for! item in source {
				$acc = step!($acc, item)
			}
			$acc
		}

		## Drive the stream to completion, running `f!` on each item in order.
		for_each! : Stream(a), (a => {}) => {}
		for_each! = |source, f!|
			for! item in source {
				f!(item)
			}

		## Advance the stream by one step.
		next! : Stream(item) => [One({ item : item, rest : Stream(item) }), Skip({ rest : Stream(item) }), Done]
		next! = |source| (source.step!)()

		## Returns the stream's length if it is known up front.
		len_if_known : Stream(item) -> Try(U64, [Unknown])
		len_if_known = |source| match source {
			{ len_if_known: known_len, .. } => known_len
		}

		## Drive the stream to completion with an explicit loop, collecting its items
		## into a [List] (pre-sized from `len_if_known` when known).
		collect! : Stream(item) => List(item)
		collect! = |source| {
			# `Ok(n)` promises n items (count-changing combinators report
			# `Err(Unknown)`), so reserve up front and use the unchecked append while
			# the reservation lasts. `Stream.custom` hints come from the caller and
			# may undercount, so past `cap` use the reserving append instead: the
			# unchecked append would write past the list's capacity.
			length = Stream.len_if_known(source)
			cap = match length {
				Ok(n) => n
				Err(Unknown) => 0
			}
			var $list = List.with_capacity(cap)
			var $rest = source
			while Bool.True {
				match Stream.next!($rest) {
					Done => {
						break
					}
					Skip({ rest }) => {
						$rest = rest
					}
					One({ item, rest }) => {
						$list = if List.len($list) < cap {
							list_append_unsafe($list, item)
						} else {
							List.append($list, item)
						}
						$rest = rest
					}
				}
			}
			$list
		}
	}

	## A type has a default sort order when its module provides
	## `order_relative_to : item, item -> [Before, Same, After]`.
	## These tags say which argument comes first; they deliberately do not tie
	## sorting to "less than" or to the `<` and `>` operators.
	item.Sort : where [item.order_relative_to : item, item -> [Before, Same, After]]

	List(_item) :: [ProvidedByCompiler].{
		parser_for : _

		## Returns the length of the list, which is equal to the number of items it contains.
		##
		## One [List] can store up to [I64.highest] items on 64-bit targets and [I32.highest] on 32-bit targets like wasm.
		## This means the #U64 this function returns can always be safely converted to #I64 or #I32, depending on the target.
		len : List(_item) -> U64

		## Returns the number of items the list can hold without triggering a memory allocation.
		## The capacity is always greater than or equal to the [List.len]. A list of zero-sized
		## items, such as `{}`, never allocates at all: its capacity is the number of items
		## reserved for it, or its length when that is larger.
		capacity : List(_item) -> U64

		##  Check if the list is empty.
		## ```roc
		## [1, 2, 3].is_empty()
		##
		## [].is_empty()
		## ```
		is_empty : List(_item) -> Bool
		is_empty = |list| List.len(list) == 0

		## Iterate over the list from first to last.
		iter : List(item) -> Iter(item)
		iter = |list| {
			make = |index| {
				length = List.len(list)

				Iter.{
					len_if_known: Ok(length - index),
					step: {
						||
							if index == length {
								Done
							} else {
								One({ item: list_get_unsafe(list, index), rest: make(index + 1) })
							}
					},
				}
			}

			make(0)
		}

		## Iterate over the list from last to first.
		##
		## This walks the list backwards in place; it does not build a reversed
		## copy the way [List.rev] does.
		## ```roc
		## expect Iter.fold([1, 2, 3].iter_rev(), [], |acc, item| acc.append(item)) == [3, 2, 1]
		##
		## expect Iter.fold([].iter_rev(), [], |acc, item| acc.append(item)) == []
		## ```
		iter_rev : List(item) -> Iter(item)
		iter_rev = |list| {
			# `remaining` is both the number of items still to yield and the index
			# just past the next one, so the length stays exact as it counts down.
			make = |remaining|
				Iter.{
					len_if_known: Ok(remaining),
					step: {
						||
							if remaining == 0 {
								Done
							} else {
								One({ item: list_get_unsafe(list, remaining - 1), rest: make(remaining - 1) })
							}
					},
				}

			make(List.len(list))
		}

		## Returns an empty iterator when the list is empty, or an infinite lazy
		## iterator that repeatedly cycles through a nonempty list's items. Bound a
		## nonempty cycle (for example with [Iter.take_first]) before collecting it.
		## ```roc
		## expect [1, 2].cycle().take_first(4).collect() == [1, 2, 1, 2]
		## expect [].cycle().collect() == []
		## ```
		cycle : List(item) -> Iter(item)
		cycle = |list| {
			make = |index| {
				length = List.len(list)

				Iter.{
					len_if_known: if length == 0 {
						Ok(0)
					} else {
						Err(Unknown)
					},
					step: {
						||
							if length == 0 {
								Done
							} else {
								next_index = index + 1
								wrapped_index = if next_index == length {
									0
								} else {
									next_index
								}

								One({
									item: list_get_unsafe(list, index),
									rest: make(wrapped_index),
								})
							}
					},
				}
			}

			make(0)
		}

		## Build a list from a pure [Iter], pre-sizing the allocation from the
		## iterator's `len_if_known` when it is known up front. This is the `from_iter`
		## that [Iter.collect] dispatches to.
		from_iter : Iter(item) -> List(item)
		from_iter = |iterator| {
			# `Ok(n)` guarantees the iterator yields exactly n items: every
			# combinator that can change the count (e.g. keep_if) reports `Err(Unknown)`.
			# So when the length is known we reserve the whole allocation up front
			# and write each item with the unchecked append; when it is unknown we
			# start empty and grow with the reserving append instead.
			length = iterator.len_if_known
			cap = match length {
				Ok(n) => n
				Err(Unknown) => 0
			}

			var $list = List.with_capacity(cap)
			var $rest = iterator

			while Bool.True {
				match Iter.next($rest) {
					Done => {
						break
					}
					Skip({ rest }) => {
						$rest = rest
					}
					One({ item, rest }) => {
						$list = match length {
							Ok(_) => list_append_unsafe($list, item)
							Err(Unknown) => List.append($list, item)
						}
						$rest = rest
					}
				}
			}

			$list
		}

		## Put two lists together.
		## ```roc
		## [1.I64, 2, 3].concat([4, 5])
		##
		## [0.I64, 1, 2].concat([3, 4])
		## ```
		concat : List(item), List(item) -> List(item)

		## Concatenate a list of lists into a single list, preserving order.
		##
		## You may know a similar function named `flatten` in other languages, although
		## `flatten` sometimes flattens multiple levels of nesting; this only "flattens"
		## one level.
		## ```roc
		## expect [[1.I64, 2], [3], [], [4, 5]].join() == [1, 2, 3, 4, 5]
		##
		## expect List.join([["a", "b"], ["c"]]) == ["a", "b", "c"]
		## ```
		join : List(List(item)) -> List(item)
		join = |lists| {
			# `$total` counts exactly the items appended below, so every
			# unchecked append stays in bounds.
			lists_len = List.len(lists)
			var $total = 0
			var $counted = 0
			while $counted < lists_len {
				$total = $total + List.len(list_get_unsafe(lists, $counted))
				$counted = $counted + 1
			}

			var $joined = List.with_capacity($total)
			var $outer = 0
			while $outer < lists_len {
				inner = list_get_unsafe(lists, $outer)
				inner_len = List.len(inner)
				var $index = 0
				while $index < inner_len {
					$joined = list_append_unsafe($joined, list_get_unsafe(inner, $index))
					$index = $index + 1
				}
				$outer = $outer + 1
			}

			$joined
		}

		## Map each item to a list and concatenate the results, preserving order.
		##
		## You may know a similar function named `flat_map` or `concat_map` in other languages.
		## ```roc
		## expect [1.I64, 2, 3].join_map(|n| [n, n * 10]) == [1, 10, 2, 20, 3, 30]
		##
		## expect ["a", "b"].join_map(|s| [s, s]) == ["a", "a", "b", "b"]
		## ```
		join_map : List(a), (a -> List(b)) -> List(b)
		join_map = |list, transform| List.join(List.map(list, transform))

		## Insert a separator between every pair of items in a list.
		## ```roc
		## expect [1.I64, 2, 3].intersperse(0) == [1, 0, 2, 0, 3]
		##
		## expect [1.I64].intersperse(0) == [1]
		## ```
		intersperse : List(a), a -> List(a)
		intersperse = |list, separator| {
			length = List.len(list)

			if length < 2 {
				list
			} else {
				# `2 * length - 1` counts exactly the items appended below, so every
				# unchecked append stays in bounds.
				var $new_list = List.with_capacity(2 * length - 1)
				var $index = 0
				while $index < length {
					if $index > 0 {
						$new_list = list_append_unsafe($new_list, separator)
					}
					$new_list = list_append_unsafe($new_list, list_get_unsafe(list, $index))
					$index = $index + 1
				}
				$new_list
			}
		}

		## Returns a list of the specified capacity without any items.
		##
		## This is like calling [List.reserve] on an empty list. It's intended for
		## building up a list incrementally, for example by calling [List.append] on it:
		##
		## ```roc
		## expect {
		##     var $squares = List.with_capacity(5)
		##     for n in 1..=5 {
		##         $squares = $squares.append(n * n)
		##     }
		##     $squares == [1, 4, 9, 16, 25]
		## }
		## ```
		##
		## When the final length is known up front, [List.with_capacity] guarantees that
		## the appends which follow will not need to reallocate. Whether this is faster
		## than starting from `[]` is often marginal: [List.append] grows capacity
		## geometrically on its own, so the reallocations it performs are few and
		## amortized. The benefit is most pronounced when reallocation would otherwise
		## force a full copy of the list.
		##
		## If you don't know the exact capacity, passing a value larger than necessary
		## still avoids reallocation, at the cost of using more memory than is needed.
		##
		## For more details, see [List.reserve].
		with_capacity : U64 -> List(item)

		## Increase a list's capacity by at least the given number of additional items.
		##
		## When you already know how many items you are about to append, one
		## [List.reserve] up front replaces every reallocation those appends would
		## otherwise perform along the way:
		##
		## ```roc
		## expect {
		##     ids = [1.U64, 2, 3]
		##
		##     # 1000 more items are coming, so make room for them all at once
		##     var $all = ids.reserve(1000)
		##     for id in 4..=1003 {
		##         $all = $all.append(id)
		##     }
		##
		##     $all.len() == 1003
		## }
		## ```
		##
		## `reserve(spare)` aims for a capacity of exactly `List.len(list) + spare`
		## items; it trusts the request rather than rounding it up. If the list is not
		## shared and already has room for `spare` more items, it does nothing.
		## Otherwise it asks the allocator to grow the list to that size.
		##
		## Note that the reserve above sits before the loop. Because [List.reserve] aims
		## for the exact size requested, it is a poor fit for use inside one: a reserve
		## that then gets filled completely leaves no room for the next one, so every
		## iteration goes back to the allocator, and the loop risks taking quadratic time
		## in the final length:
		##
		## ```roc
		## expect {
		##     # The two appends fill the list back up to its exact capacity, so the
		##     # next `reserve(2)` has to grow it again: one reallocation per iteration.
		##     var $xs = []
		##     while $xs.len() < 10 {
		##         $xs = $xs.reserve(2)
		##         $xs = $xs.append(0)
		##         $xs = $xs.append(0)
		##     }
		##     $xs.len() == 10
		## }
		## ```
		##
		## Reserve the whole amount once before the loop instead, or start from
		## [List.with_capacity]. A loop of plain [List.append] calls needs no help at
		## all: when an append has to grow the list, it grows the capacity
		## geometrically, which keeps such a loop linear in the number of items
		## appended.
		##
		## Whether reserving is actually faster depends on the system allocator: many
		## allocators can extend an existing allocation in place, in which case the
		## reallocations that appends do on their own are cheap and [List.reserve] makes
		## little observable difference. The benefit is most pronounced when reallocation
		## would otherwise force a full copy of the list.
		##
		## [List.reserve] is not free—when more capacity is needed, it calls into the
		## allocator, which may or may not have to move the existing items. Only use it
		## when you actually expect to make use of the extra capacity.
		##
		## When you don't know exactly how many items you'll need, choosing a value
		## somewhat higher than necessary is usually safe; a value that's too low may
		## force later reallocation, while a value much higher than necessary just wastes
		## memory.
		##
		## If you plan to use [List.reserve] on an empty list, use [List.with_capacity]
		## instead.
		reserve : List(item), U64 -> List(item)
		reserve = |list, spare| list_reserve(list, spare)

		## Reduce memory usage by trimming unused capacity.
		release_excess_capacity : List(item) -> List(item)
		release_excess_capacity = |list| list_release_excess_capacity(list)

		## Sort a list using its items' default ordering.
		sort : List(item) -> List(item)
			where [item.Sort]
		sort = |list| sort_impl(list, |left, right| left.order_relative_to(right))

		## Sort a list by a projected field. The projection is evaluated once per item,
		## and items with equal fields retain their input order.
		sort_by : List(item), (item -> field) -> List(item)
			where [field.Sort]
		sort_by = |list, project| {
			decorated = List.map(list, |item| (project(item), item))
			sorted = sort_impl(decorated, |(left, _), (right, _)| left.order_relative_to(right))
			List.map(sorted, |(_, item)| item)
		}

		## Sort a list using a custom three-way comparison function.
		sort_with : List(item), (item, item -> [Before, Same, After]) -> List(item)
		sort_with = |list, compare_items| sort_impl(list, compare_items)

		## Sort a list in reverse using its items' default ordering.
		sort_reversed : List(item) -> List(item)
			where [item.Sort]
		sort_reversed = |list| sort_impl(list, |left, right| reverse_order(left.order_relative_to(right)))

		## Sort a list in reverse by a projected field. The projection is evaluated
		## once per item, and items with equal fields retain their input order.
		sort_by_reversed : List(item), (item -> field) -> List(item)
			where [field.Sort]
		sort_by_reversed = |list, project| {
			decorated = List.map(list, |item| (project(item), item))
			sorted = sort_impl(decorated, |(left, _), (right, _)| reverse_order(left.order_relative_to(right)))
			List.map(sorted, |(_, item)| item)
		}

		## Sort a list in reverse using a custom three-way comparison function.
		sort_with_reversed : List(item), (item, item -> [Before, Same, After]) -> List(item)
		sort_with_reversed = |list, compare_items|
			sort_impl(list, |left, right| reverse_order(compare_items(left, right)))

		## Returns `True` if the two lists have the same length and their items are pairwise equal.
		is_eq : List(item), List(item) -> Bool
			where [item.is_eq : item, item -> Bool]
		is_eq = |self, other| {
			if self.len() != other.len() {
				return False
			}

			var $index = 0

			while $index < self.len() {
				if list_get_unsafe(self, $index) != list_get_unsafe(other, $index) {
					return False
				}

				$index = $index + 1
			}

			True
		}

		## Feed a list into a [Hasher].
		to_hash : List(item), Hasher -> Hasher
			where [item.to_hash : item, Hasher -> Hasher]
		to_hash = |list, hasher| {
			Item : item
			length = List.len(list)
			var $next = Hasher.write_u64(hasher, length)
			var $index = 0
			while $index < length {
				$next = Item.to_hash(list_get_unsafe(list, $index), $next)
				$index = $index + 1
			}
			$next
		}

		## Add a single item to the end of a list.
		## ```roc
		## [1.I64, 2, 3].append(4)
		##
		## [0.I64, 1, 2].append(3)
		## ```
		append : List(a), a -> List(a)
		append = |list, item| {
			reserved = list_reserve_for_append(list, 1)
			list_append_unsafe(reserved, item)
		}

		## Add the `Ok` payload to the end of a list, or leave the list unchanged
		## if the value is `Err`.
		## ```roc
		## expect List.append_if_ok([1, 2], Ok(3)) == [1, 2, 3]
		##
		## expect List.append_if_ok([1, 2], Err(NotFound)) == [1, 2]
		## ```
		append_if_ok : List(a), Try(a, err) -> List(a)
		append_if_ok = |list, maybe_item| list_append_if_ok(list, maybe_item)

		## Append `count` items to the end of the list, copying them from the
		## list itself beginning at index `start`.
		##
		## The items are copied one at a time, and an item this call has just
		## appended can itself be copied. So if the copy reaches the original
		## end of the list, it keeps going into the freshly appended items,
		## which repeats the items from `start` onward for as long as
		## requested—copying 4 items from the last index of `[1, 2]`
		## appends `2, 2, 2, 2`, and copying 3 items from index 0 of `[1, 2]`
		## appends `1, 2, 1`.
		##
		## Returns `Err(OutOfBounds)` if `start` is not an index in the list,
		## unless `count` is zero, which appends nothing.
		## ```roc
		## expect [1, 2, 3].append_range_within(1, 2) == Ok([1, 2, 3, 2, 3])
		##
		## expect [1, 2, 3].append_range_within(2, 4) == Ok([1, 2, 3, 3, 3, 3, 3])
		##
		## expect [1, 2].append_range_within(0, 3) == Ok([1, 2, 1, 2, 1])
		##
		## expect [1, 2].append_range_within(5, 1) == Err(OutOfBounds)
		## ```
		append_range_within : List(a), U64, U64 -> Try(List(a), [OutOfBounds])
		append_range_within = |list, start, count| {
			if count == 0 {
				Ok(list)
			} else if start >= List.len(list) {
				Err(OutOfBounds)
			} else {
				Ok(list_append_range_within(list, start, count))
			}
		}

		## Copy `count` items within this list, from `src_index` onward to
		## `dest_index` onward, overwriting what was there. The ranges may
		## overlap; the result is as if every source item were read before any
		## destination item were overwritten.
		##
		## Returns `Err(OutOfBounds)` unless both whole ranges lie inside the
		## list, except that a zero `count` copies nothing.
		## ```roc
		## expect [1, 2, 3, 4].copy_range_within(2, 0, 2) == Ok([1, 2, 1, 2])
		##
		## expect [1, 2, 3, 4].copy_range_within(0, 1, 3) == Ok([2, 3, 4, 4])
		##
		## expect [1, 2, 3].copy_range_within(2, 0, 2) == Err(OutOfBounds)
		## ```
		copy_range_within : List(a), U64, U64, U64 -> Try(List(a), [OutOfBounds])
		copy_range_within = |list, dest_index, src_index, count| {
			length = List.len(list)
			# Compare each start against a limit rather than subtracting from it;
			# wrapping is safe because the first check has already ruled out
			# `count > length`.
			if count == 0 {
				Ok(list)
			} else if count > length or dest_index > length.minus_wrap(count) or src_index > length.minus_wrap(count) {
				Err(OutOfBounds)
			} else {
				Ok(list_copy_range_within(list, dest_index, src_index, count))
			}
		}

		## Append a range of another list to this one, without building the
		## sublist as its own list first. Out-of-bounds ranges are clamped
		## exactly as [List.sublist] clamps them, producing a shorter or empty
		## append.
		## ```roc
		## expect [1, 2].append_sublist([3, 4, 5, 6], { start: 1, len: 2 }) == [1, 2, 4, 5]
		##
		## expect [1, 2].append_sublist([3, 4], { start: 1, len: 10 }) == [1, 2, 4]
		##
		## expect [1, 2].append_sublist([3, 4], { start: 10, len: 2 }) == [1, 2]
		## ```
		append_sublist : List(a), List(a), { start : U64, len : U64 } -> List(a)
		append_sublist = |list, src, range| {
			src_len = List.len(src)
			start = range.start.min(src_len)
			count = range.len.min(src_len - start)
			list_append_sublist(list, src, start, count)
		}

		## Add the `Ok` payload to the beginning of a list, or leave the list unchanged
		## if the value is `Err`.
		## ```roc
		## expect List.prepend_if_ok([2, 3], Ok(1)) == [1, 2, 3]
		##
		## expect List.prepend_if_ok([2, 3], Err(NotFound)) == [2, 3]
		## ```
		prepend_if_ok : List(a), Try(a, err) -> List(a)
		prepend_if_ok = |list, maybe_item| list_prepend_if_ok(list, maybe_item)

		## Add a single item to the beginning of a list.
		##
		## This is usually O(n), because every existing item has to move over by
		## one to make room at the front. To build up a list one item at a time,
		## `append` is much faster; if you need the items in the opposite order,
		## `reverse` the list once at the end.
		##
		## The one exception is a list that is unique (nothing else refers to it)
		## and has had items removed from its front, for example by `drop_first`.
		## Removing items from the front leaves free space there, so prepending
		## onto such a list is O(1). This makes a pop-then-push pattern like
		## `list.drop_first(1).prepend(item)` fast.
		## ```roc
		## expect [2, 3, 4].prepend(1) == [1, 2, 3, 4]
		##
		## expect [].prepend(0) == [0]
		## ```
		prepend : List(a), a -> List(a)

		## Returns the first item in the list, or `ListWasEmpty` if it was empty.
		## ```roc
		## expect [1, 2, 3].first() == Ok(1)
		## expect [].first() == Err(ListWasEmpty)
		## ```
		first : List(item) -> Try(item, [ListWasEmpty])
		first = |list| if List.is_empty(list) {
			Try.Err(ListWasEmpty)
		} else {
			Try.Ok(list_get_unsafe(list, 0))
		}

		## Returns an item from a list at the given index.
		##
		## Returns `Err OutOfBounds` if the given index exceeds the List's length
		## ```roc
		## expect [100, 200, 300].get(1) == Ok(200)
		## expect [100, 200, 300].get(5) == Err(OutOfBounds)
		## ```
		get : List(item), U64 -> Try(item, [OutOfBounds])
		get = |list, index| if bool_likely(index < List.len(list)) {
			Try.Ok(list_get_unsafe(list, index))
		} else {
			Try.Err(OutOfBounds)
		}

		## Returns the list unchanged, hinting to the processor that the item
		## at the given index is about to be read or written so it can start
		## bringing that memory into its cache.
		##
		## This is a no-op as far as the program's results go: it reads
		## nothing, changes nothing, and an index past the end of the list is
		## fine. Its only possible effect is on speed, and that effect can go
		## either way. A hint for memory that was about to be loaded anyway,
		## or that is never used, costs time; a hint issued too late does
		## nothing. Only use it together with careful measurement, and keep it
		## only where the measurement shows it helping.
		##
		## It tends to pay off when the index is unpredictable, the list is
		## much larger than the cache, and the index is known some steps
		## before the item is used, as with a hash table's next bucket.
		## ```roc
		## expect List.prefetched([10.U64, 20, 30], 1) == [10, 20, 30]
		## ```
		prefetched : List(item), U64 -> List(item)
		prefetched = |list, index| list_prefetched(list, index)

		## Alias for [List.get], enabling the future `list[index]` subscript operator.
		## Returns an item from a list at the given index.
		##
		## Returns `Err OutOfBounds` if the given index exceeds the List's length
		## ```roc
		## expect ["bird", "lizard"].subscript(0) == Ok("bird")
		## expect ["bird", "lizard"].subscript(5) == Err(OutOfBounds)
		## ```
		subscript : List(item), U64 -> Try(item, [OutOfBounds])
		subscript = |list, index| List.get(list, index)

		## Returns the item at the given index, wrapping back to the start when the
		## index is past the end (the index is taken modulo the length).
		##
		## You may know a similar function named `getWrap`, or indexing that wraps a
		## negative or out-of-range index, in other languages.
		##
		## Returns `Err(ListWasEmpty)` if the list is empty.
		## ```roc
		## expect ["a", "b", "c"].get_wrap(4) == Ok("b")
		## ```
		get_wrap : List(item), U64 -> Try(item, [ListWasEmpty])
		get_wrap = |list, index| {
			length = List.len(list)
			if length == 0 {
				Try.Err(ListWasEmpty)
			} else {
				Try.Ok(list_get_unsafe(list, index % length))
			}
		}

		## Replaces the item at the given index with a new value.
		## ```roc
		## expect [10, 20, 30].set(1, 99) == Ok([10, 99, 30])
		##
		## expect [10, 20, 30].set(5, 99) == Err(OutOfBounds)
		## ```
		set : List(a), U64, a -> Try(List(a), [OutOfBounds])
		set = |list, index, value|
			if bool_likely(index < List.len(list)) {
				Ok(list_set_unsafe(list, index, value))
			} else {
				Err(OutOfBounds)
			}

		## Replaces the item at the given index, returning both the updated list
		## and the value that was replaced.
		## ```roc
		## expect [10, 20, 30].replace(1, 99) == Ok({ list: [10, 99, 30], prev: 20 })
		## expect [10, 20, 30].replace(5, 99) == Err(OutOfBounds)
		## ```
		replace : List(a), U64, a -> Try({ list : List(a), prev : a }, [OutOfBounds])
		replace = |list, index, new_value|
			if index < List.len(list) {
				Ok(list_replace_unsafe(list, index, new_value))
			} else {
				Err(OutOfBounds)
			}

		## Updates the item at the given index by applying a function to it.
		## ```roc
		## expect [10, 20, 30].update(1, |x| x + 5) == Ok([10, 25, 30])
		##
		## expect [10, 20, 30].update(5, |x| x + 5) == Err(OutOfBounds)
		## ```
		update : List(a), U64, (a -> a) -> Try(List(a), [OutOfBounds])
		update = |list, index, func| {
			if index < List.len(list) {
				prepared_list = list_map_prepare_reuse(list)
				match list_owned_unique(prepared_list) {
					1 => {
						item = list_move_out_unsafe(prepared_list, index)
						Ok(list_move_in_unsafe(prepared_list, index, func(item)))
					}
					_ => Ok(list_set_unsafe(prepared_list, index, func(list_get_unsafe(prepared_list, index))))
				}
			} else {
				Err(OutOfBounds)
			}
		}

		## Exchanges the items at the two given indices.
		## ```roc
		## expect [10, 20, 30, 40].swap(0, 3) == Ok([40, 20, 30, 10])
		##
		## expect [10, 20, 30].swap(0, 5) == Err(OutOfBounds)
		## ```
		swap : List(a), U64, U64 -> Try(List(a), [OutOfBounds])
		swap = |list, index_1, index_2| {
			length = List.len(list)
			if index_1 < length and index_2 < length {
				Ok(list_swap_unsafe(list, index_1, index_2))
			} else {
				Err(OutOfBounds)
			}
		}

		## Inserts an item at the given index, shifting later items toward the end.
		## An index equal to the length appends the item; a greater index is out of bounds.
		## ```roc
		## expect [1.I64, 2, 3].insert(1, 9) == Ok([1, 9, 2, 3])
		##
		## expect [1.I64, 2, 3].insert(5, 9) == Err(OutOfBounds)
		## ```
		insert : List(a), U64, a -> Try(List(a), [OutOfBounds])
		insert = |list, index, item| {
			length = List.len(list)
			if index > length {
				Err(OutOfBounds)
			} else {
				# The reserved list is uniquely owned and not a slice, so its items
				# can be moved within the buffer without refcount work. Appending
				# puts the item at the end; when it belongs earlier, it is taken back
				# out, the items from `index` on shift one slot toward the end, and
				# the item fills the vacated slot.
				appended = list_append_unsafe(list_reserve_for_append(list, 1), item)
				if index == length {
					Ok(appended)
				} else {
					inserted = list_move_out_unsafe(appended, length)
					var $out = appended
					var $slot = length
					while $slot > index {
						previous = minus_infallible($slot, 1)
						$out = list_move_in_unsafe($out, $slot, list_move_out_unsafe($out, previous))
						$slot = previous
					}
					Ok(list_move_in_unsafe($out, index, inserted))
				}
			}
		}

		## Returns the reversed list.
		## ```roc
		## expect [1, 2, 3].rev() == [3, 2, 1]
		## expect [].rev() == []
		## ```
		rev : List(item) -> List(item)
		rev = |list| list_reverse(list)

		for_each! : List(item), (item => {}) => {}
		for_each! = |items, fun!| {
			length = List.len(items)
			var $index = 0
			while $index < length {
				fun!(list_get_unsafe(items, $index))
				$index = $index + 1
			}
		}

		## Convert each item in the list to something new, by calling a conversion
		## function on each of them. Then return a new list of the converted values.
		## ```roc
		## expect [1, 2, 3].map(|num| num + 1) == [2, 3, 4]
		##
		## expect ["", "a", "bc"].map(Str.is_empty) == [Bool.True, Bool.False, Bool.False]
		## ```
		map : List(a), (a -> b) -> List(b)
		map = |list, transform| {
			prepared_list = list_map_prepare_reuse(list)
			# Read only for its type, the returned list's, which the reuse check
			# compares with the input's and the retyped buffer takes.
			output = []
			match list_map_can_reuse(prepared_list, output) {
				1 => {
					length = prepared_list.len()
					var $out = list_map_cast_unsafe(prepared_list, output)
					var $index = 0
					while $index < length {
						item = list_map_extract_unsafe($out, $index, prepared_list)
						$out = list_map_write_unsafe($out, $index, transform(item))
						$index = $index + 1
					}
					$out
				}
				_ => {
					length = prepared_list.len()
					var $new_list = List.with_capacity(length)
					var $index = 0
					while $index < length {
						$new_list = list_append_unsafe($new_list, transform(list_get_unsafe(prepared_list, $index)))
						$index = $index + 1
					}
					$new_list
				}
			}
		}

		## This works like [List.map], except it also passes the index
		## of the item to the conversion function.
		## ```roc
		## expect List.map_with_index([10, 20, 30], (|num, index| num + index)) == [10, 21, 32]
		## ```
		map_with_index : List(a), (a, U64 -> b) -> List(b)
		map_with_index = |list, transform| {
			length = list.len()
			var $new_list = List.with_capacity(length)
			var $index = 0
			while $index < length {
				$new_list = list_append_unsafe($new_list, transform(list_get_unsafe(list, $index), $index))
				$index = $index + 1
			}
			$new_list
		}

		## Apply a binary function to pairs of items from two lists, returning a list of results.
		## The result's length is the length of the shorter input list.
		## ```
		## expect [1, 2, 3].map2([10, 20, 30], |a, b| a + b) == [11, 22, 33]
		## expect [1, 2, 3, 4, 5].map2([10, 20], |a, b| a + b) == [11, 22]
		## ```
		map2 : List(a), List(b), (a, b -> c) -> List(c)
		map2 = |a_list, b_list, transform| {
			var $result = []
			var $index = 0
			while ($index < a_list.len() and $index < b_list.len()) {
				match (a_list.get($index), b_list.get($index)) {
					(Ok(a), Ok(b)) => {
						$result = $result.append(transform(a, b))
					}
					_ => {
						break
					}
				}
				$index = $index + 1
			}
			$result
		}

		## Apply a ternary function to triples of items from three lists, returning a list of results.
		## The result's length is the length of the shortest input list.
		## ```
		## expect [1, 2, 3].map3([10, 20, 30], [100, 200, 300], |a, b, c| a + b + c) == [111, 222, 333]
		## expect [1, 2, 3, 4, 5].map3([10, 20], [100, 200, 300], |a, b, c| a + b + c) == [111, 222]
		## ```
		map3 : List(a), List(b), List(c), (a, b, c -> d) -> List(d)
		map3 = |a_list, b_list, c_list, transform| {
			var $result = []
			var $index = 0
			while ($index < a_list.len() and $index < b_list.len() and $index < c_list.len()) {
				match (a_list.get($index), b_list.get($index), c_list.get($index)) {
					(Ok(a), Ok(b), Ok(c)) => {
						$result = $result.append(transform(a, b, c))
					}
					_ => {
						break
					}
				}
				$index = $index + 1
			}
			$result
		}

		## Apply a quaternary function to groups of items from four lists, returning a list of results.
		## The result's length is the length of the shortest input list.
		## ```
		## expect [1, 2, 3].map4([10, 20, 30], [100, 200, 300], [1000, 2000, 3000], |a, b, c, d| a + b + c + d) == [1111, 2222, 3333]
		## expect [1, 2, 3, 4, 5].map4([10, 20], [100, 200, 300], [1000, 2000, 3000, 4000], |a, b, c, d| a + b + c + d) == [1111, 2222]
		## ```
		map4 : List(a), List(b), List(c), List(d), (a, b, c, d -> e) -> List(e)
		map4 = |a_list, b_list, c_list, d_list, transform| {
			var $result = []
			var $index = 0
			while ($index < a_list.len() and $index < b_list.len() and $index < c_list.len() and $index < d_list.len()) {
				match (a_list.get($index), b_list.get($index), c_list.get($index), d_list.get($index)) {
					(Ok(a), Ok(b), Ok(c), Ok(d)) => {
						$result = $result.append(transform(a, b, c, d))
					}
					_ => {
						break
					}
				}
				$index = $index + 1
			}
			$result
		}

		## Run the given function on each item of a list, and return all the
		## items for which the function returned `Bool.True`.
		## ```roc
		## [1.I64, 2, 3, 4].keep_if(|num| num > 2)
		## ```
		## ## Performance Details
		##
		## [List.keep_if] always returns a list that takes up exactly the same amount
		## of memory as the original, even if its length decreases. This is because it
		## can't know in advance exactly how much space it will need, and if it guesses a
		## length that's too low, it would have to re-allocate.
		##
		## (If you want to do an operation like this which reduces the memory footprint
		## of the resulting list, you can do two passes over the list with [List.fold] - one
		## to calculate the precise new size, and another to populate the new list.)
		##
		## If given a unique list, [List.keep_if] will mutate it in place to assemble the appropriate list.
		## If that happens, this function will not allocate any new memory on the heap.
		## If all items in the list end up being kept, Roc will return the original
		## list unaltered. Otherwise, a shared list is copied into one new list with
		## the original's length as its capacity.
		##
		keep_if : List(a), (a -> Bool) -> List(a)
		keep_if = |list, predicate| {
			prepared = list_map_prepare_reuse(list)
			length = prepared.len()
			match list_owned_unique(prepared) {
				1 => {
					# Each kept item trades slots with the first dropped item, so the
					# kept items stay in order and every slot still holds exactly one
					# item. Dropping the last items then releases the dropped ones,
					# and a seamless slice keeps them for the allocation it shares to
					# release, which is all a list that is the only reference to its
					# items can promise.
					var $out = prepared
					var $kept = 0
					var $index = 0
					while $index < length {
						if predicate(list_get_unsafe($out, $index)) {
							if $kept != $index {
								dropped = list_move_out_unsafe($out, $kept)
								$out = list_move_in_unsafe($out, $kept, list_move_out_unsafe($out, $index))
								$out = list_move_in_unsafe($out, $index, dropped)
							}
							$kept = $kept + 1
						}
						$index = $index + 1
					}
					List.drop_last($out, length - $kept)
				}
				_ => {
					# A shared list is returned as it is when every item is kept.
					var $first_dropped = 0
					while $first_dropped < length and predicate(list_get_unsafe(prepared, $first_dropped)) {
						$first_dropped = $first_dropped + 1
					}
					if $first_dropped == length {
						prepared
					} else {
						# The items before $first_dropped were already tested and kept,
						# so copy them in one step and test only the items after it.
						var $new_list = list_append_sublist(List.with_capacity(length), prepared, 0, $first_dropped)
						var $index = $first_dropped + 1
						while $index < length {
							item = list_get_unsafe(prepared, $index)
							if predicate(item) {
								$new_list = list_append_unsafe($new_list, item)
							}
							$index = $index + 1
						}
						$new_list
					}
				}
			}
		}

		## Run the given function on each item of a list, and return all the
		## items for which the function returned `Bool.False`.
		## ```roc
		## [1.I64, 2, 3, 4].drop_if(|num| num > 2)
		## ```
		## ## Performance Details
		##
		## `List.drop_if` has the same performance characteristics as [List.keep_if].
		## See its documentation for details on those characteristics!
		drop_if : List(a), (a -> Bool) -> List(a)
		drop_if = |list, predicate| List.keep_if(list, |item| !predicate(item))

		## Return the items before the first one for which the given function
		## returns `Bool.True`, or the whole list if it never does.
		##
		## The function isn't called on any item after that one, so those items are
		## dropped even if it would have returned `Bool.False` for them. Use
		## [List.drop_if] to test every item instead.
		## ```roc
		## expect [1, 2, 3].keep_until(|item| item == 2) == [1]
		## expect [1, 5, 2].keep_until(|item| item > 3) == [1]
		## expect [1, 2, 3].keep_until(|item| item > 3) == [1, 2, 3]
		## expect [1, 2, 3].keep_until(|item| item > 0) == []
		## ```
		## ## Performance Details
		##
		## The result is a prefix of the original list, so no items are copied and
		## no new list is allocated. Because the result uses the original list's
		## memory, that memory stays allocated for as long as the result is alive,
		## even if the result is much shorter.
		keep_until : List(item), (item -> Bool) -> List(item)
		keep_until = |items, predicate| {
			match List.find_first_index(items, predicate) {
				Ok(index) => List.take_first(items, index)
				Err(NotFound) => items
			}
		}

		## Return the items before the first one for which the given function
		## returns `Bool.False`, or the whole list if it never does.
		##
		## The function isn't called on any item after that one, so those items are
		## dropped even if it would have returned `Bool.True` for them. Use
		## [List.keep_if] to test every item instead.
		## ```roc
		## expect [1, 2, 3].keep_while(|item| item == 1) == [1]
		## expect [1, 5, 2].keep_while(|item| item < 3) == [1]
		## expect [1, 2, 3].keep_while(|item| item < 4) == [1, 2, 3]
		## expect [1, 2, 3].keep_while(|item| item < 1) == []
		## ```
		## ## Performance Details
		##
		## `List.keep_while` has the same performance characteristics as [List.keep_until].
		## See its documentation for details on those characteristics!
		keep_while : List(item), (item -> Bool) -> List(item)
		keep_while = |items, predicate| List.keep_until(items, |item| !predicate(item))

		## Run the given function on each item of a list, and return a list of
		## the values it wrapped in `Ok`. Items the function maps to `Err` are
		## dropped. Use [List.keep_errs] to keep the `Err` values instead.
		## ```roc
		## expect [1.I64, 2, 3, 4].keep_oks(|n| if (n.is_even()) Ok(n) else Err({})) == [2, 4]
		## ```
		keep_oks : List(before), (before -> Try(after, _err)) -> List(after)
		keep_oks = |list, transform| {
			prepared = list_map_prepare_reuse(list)
			length = prepared.len()
			# Read only for its type, the returned list's, which the reuse check
			# compares with the input's and the retyped buffer takes.
			output = []
			match list_map_can_reuse(prepared, output) {
				1 => {
					# Each Ok value goes into the lowest emptied slot, so the kept
					# values stay in order and the slots past them hold nothing to
					# release when the length is cut.
					var $out = list_map_cast_unsafe(prepared, output)
					var $kept = 0
					var $index = 0
					while $index < length {
						match transform(list_map_extract_unsafe($out, $index, prepared)) {
							Ok(after) => {
								$out = list_map_write_unsafe($out, $kept, after)
								$kept = $kept + 1
							}
							Err(_) => {}
						}
						$index = $index + 1
					}
					list_set_len_unsafe($out, $kept)
				}
				_ => {
					# Allocated when the first Ok value needs a place, so a list with
					# no Ok value allocates nothing.
					var $out = []
					var $index = 0
					while $index < length {
						$out = match transform(list_get_unsafe(prepared, $index)) {
							Ok(after) => {
								reserved = if $out.is_empty() {
									List.with_capacity(length)
								} else {
									$out
								}
								list_append_unsafe(reserved, after)
							}
							Err(_) => $out
						}
						$index = $index + 1
					}
					$out
				}
			}
		}

		## Run the given function on each item of a list, and return a list of
		## the values it wrapped in `Err`. Items the function maps to `Ok` are
		## dropped. Use [List.keep_oks] to keep the `Ok` values instead.
		## ```roc
		## expect [1.I64, 2, 3, 4].keep_errs(|n| if (n.is_even()) Ok(n) else Err(n)) == [1, 3]
		## ```
		keep_errs : List(before), (before -> Try(_ok, after)) -> List(after)
		keep_errs = |list, transform| {
			prepared = list_map_prepare_reuse(list)
			length = prepared.len()
			# Read only for its type, the returned list's, which the reuse check
			# compares with the input's and the retyped buffer takes.
			output = []
			match list_map_can_reuse(prepared, output) {
				1 => {
					# Each Err value goes into the lowest emptied slot, as in
					# List.keep_oks.
					var $out = list_map_cast_unsafe(prepared, output)
					var $kept = 0
					var $index = 0
					while $index < length {
						match transform(list_map_extract_unsafe($out, $index, prepared)) {
							Err(after) => {
								$out = list_map_write_unsafe($out, $kept, after)
								$kept = $kept + 1
							}
							Ok(_) => {}
						}
						$index = $index + 1
					}
					list_set_len_unsafe($out, $kept)
				}
				_ => {
					# Allocated when the first Err value needs a place, so a list
					# with no Err value allocates nothing.
					var $out = []
					var $index = 0
					while $index < length {
						$out = match transform(list_get_unsafe(prepared, $index)) {
							Err(after) => {
								reserved = if $out.is_empty() {
									List.with_capacity(length)
								} else {
									$out
								}
								list_append_unsafe(reserved, after)
							}
							Ok(_) => $out
						}
						$index = $index + 1
					}
					$out
				}
			}
		}

		## Run the given function on each item of a list, and return the
		## number of items for which the function returned `Bool.True`.
		## ```roc
		## expect [1, -2, -3].count_if(I64.is_negative) == 2
		## expect [1, 2, 3].count_if(|num| num > 1) == 2
		## ```
		count_if : List(a), (a -> Bool) -> U64
		count_if = |list, predicate|
			List.fold(
				list,
				0,
				|acc, item|
					if predicate(item) {
						acc + 1
					} else {
						acc
					},
			)

		## Count how many times each distinct item occurs in a list. Returns a
		## [Dict] from each item to its count (its frequency in the list).
		##
		## The entries are in the order each item first appears in the list. When
		## several items are equal, the first of them becomes the key.
		##
		## To count only the items for which a function returns `Bool.True`,
		## use [List.count_if].
		## ```roc
		## expect ["a", "b", "a", "c", "a"].tally() == Dict.from_list([("a", 3), ("b", 1), ("c", 1)])
		## expect [3, 1, 3, 2].tally().to_list() == [(3, 2), (1, 1), (2, 1)]
		## ```
		tally : List(a) -> Dict(a, U64)
			where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
		tally = |list|
			List.fold(
				list,
				Dict.empty(),
				|counts, item| match counts {
					HashMap(data) => match dict_find(data, item) {
						Found(found) => {
							# Keep the first key, like Set.insert, rather than Dict.update's latest one.
							(key, _) = list_get_unsafe(data.entries, found.entry_index)
							entries = list_set_unsafe(data.entries, found.entry_index, (key, found.value + 1))
							HashMap({ entries, buckets: data.buckets, max_entries_before_grow: data.max_entries_before_grow, shifts: data.shifts })
						}
						Missing(missing) => HashMap(dict_insert_absent_data(data, missing, item, 1))
					}
				},
			)

		## Like [List.map], but the transform can fail. Runs a `Try`-returning
		## function on each item and collects the `Ok` values. Stops at the first
		## `Err` and returns it, so the result is either all the transformed values
		## or the first failure.
		## ```roc
		## expect [1.I64, 2, 3].map_try(|n| if (n < 3) Ok(n) else Err(TooBig)) == Err(TooBig)
		## ```
		map_try : List(a), (a -> Try(b, err)) -> Try(List(b), err)
		map_try = |list, transform| {
			length = List.len(list)
			var $out = List.with_capacity(length)
			var $index = 0
			while $index < length {
				$out = list_append_unsafe($out, transform(list_get_unsafe(list, $index))?)
				$index = $index + 1
			}
			Ok($out)
		}

		## Like [List.map_try], but the transform is effectful. It runs on each
		## item until one returns `Err`, then stops.
		## ```roc
		## rows.map_try!(|row| SQL.insert!("INSERT INTO t VALUES (?)", [row]))
		## ```
		map_try! : List(a), (a => Try(b, err)) => Try(List(b), err)
		map_try! = |list, transform!| {
			length = List.len(list)
			var $out = List.with_capacity(length)
			var $index = 0
			while $index < length {
				$out = list_append_unsafe($out, transform!(list_get_unsafe(list, $index))?)
				$index = $index + 1
			}
			Ok($out)
		}

		## Like [List.keep_if], but the predicate can fail. Runs a `Try`-returning
		## predicate on each item, keeping the ones it maps to `Ok(Bool.True)`.
		## Stops at the first `Err` and returns it.
		## ```roc
		## expect [1.I64, 2, 3].keep_if_try(|n| Ok(n > 1)) == Ok([2, 3])
		## ```
		##
		## If given a unique list, [List.keep_if_try] will mutate it in place, and will
		## not allocate any new memory on the heap. If all items in a shared list end
		## up being kept, Roc will return the original list unaltered. Otherwise, a
		## shared list is copied into one new list with the original's length as its
		## capacity.
		keep_if_try : List(a), (a -> Try(Bool, err)) -> Try(List(a), err)
		keep_if_try = |list, predicate| {
			prepared = list_map_prepare_reuse(list)
			prepared_len = prepared.len()
			match list_owned_unique(prepared) {
				1 => {
					# Swap each kept item down to the end of the kept prefix. A swap
					# leaves every slot holding an item, so stopping at an Err
					# releases the whole list like any other list.
					var $out = prepared
					var $kept = 0
					var $index = 0
					while $index < prepared_len {
						if predicate(list_get_unsafe($out, $index))? {
							if $kept != $index {
								$out = list_swap_unsafe($out, $kept, $index)
							}
							$kept = $kept + 1
						}
						$index = $index + 1
					}
					Ok(List.drop_last($out, prepared_len - $kept))
				}
				_ => {
					# A shared list is returned as it is when every item is kept.
					var $first_dropped = 0
					while $first_dropped < prepared_len and predicate(list_get_unsafe(prepared, $first_dropped))? {
						$first_dropped = $first_dropped + 1
					}
					if $first_dropped == prepared_len {
						Ok(prepared)
					} else {
						# The items before $first_dropped were already tested and kept,
						# so copy them in one step and test only the items after it.
						var $new_list = list_append_sublist(List.with_capacity(prepared_len), prepared, 0, $first_dropped)
						var $index = $first_dropped + 1
						while $index < prepared_len {
							item = list_get_unsafe(prepared, $index)
							if predicate(item)? {
								$new_list = list_append_unsafe($new_list, item)
							}
							$index = $index + 1
						}
						Ok($new_list)
					}
				}
			}
		}

		## Like [List.keep_if_try], but the predicate is effectful. It runs on each
		## item until one returns `Err`, then stops.
		## ```roc
		## users.keep_if_try!(|user| SQL.query_bool!("SELECT is_active FROM users WHERE id = ?", [user.id]))
		## ```
		keep_if_try! : List(a), (a => Try(Bool, err)) => Try(List(a), err)
		keep_if_try! = |list, predicate!| {
			prepared = list_map_prepare_reuse(list)
			prepared_len = prepared.len()
			match list_owned_unique(prepared) {
				1 => {
					# Swap each kept item down to the end of the kept prefix. A swap
					# leaves every slot holding an item, so stopping at an Err
					# releases the whole list like any other list.
					var $out = prepared
					var $kept = 0
					var $index = 0
					while $index < prepared_len {
						if predicate!(list_get_unsafe($out, $index))? {
							if $kept != $index {
								$out = list_swap_unsafe($out, $kept, $index)
							}
							$kept = $kept + 1
						}
						$index = $index + 1
					}
					Ok(List.drop_last($out, prepared_len - $kept))
				}
				_ => {
					# A shared list is returned as it is when every item is kept.
					var $first_dropped = 0
					while $first_dropped < prepared_len and predicate!(list_get_unsafe(prepared, $first_dropped))? {
						$first_dropped = $first_dropped + 1
					}
					if $first_dropped == prepared_len {
						Ok(prepared)
					} else {
						# The items before $first_dropped were already tested and kept,
						# so copy them in one step and test only the items after it.
						var $new_list = list_append_sublist(List.with_capacity(prepared_len), prepared, 0, $first_dropped)
						var $index = $first_dropped + 1
						while $index < prepared_len {
							item = list_get_unsafe(prepared, $index)
							if predicate!(item)? {
								$new_list = list_append_unsafe($new_list, item)
							}
							$index = $index + 1
						}
						Ok($new_list)
					}
				}
			}
		}

		## Like [List.fold], but the step function can fail. Threads `state` through
		## the list, and if a step returns `Err`, stops and returns it.
		## ```roc
		## expect [1.I64, 2, 3].fold_try(0, |sum, n| if (n < 3) Ok(sum + n) else Err(Stop)) == Err(Stop)
		## ```
		fold_try : List(item), state, (state, item -> Try(state, err)) -> Try(state, err)
		fold_try = |list, initial, step| {
			length = List.len(list)
			var $state = initial
			var $index = 0
			while $index < length {
				$state = step($state, list_get_unsafe(list, $index))?
				$index = $index + 1
			}
			Ok($state)
		}

		## Like [List.fold_try], but the step function is effectful. It runs on each
		## item until one returns `Err`, then stops.
		## ```roc
		## events.fold_try!(State.init, |state, event| Store.apply!(state, event))
		## ```
		fold_try! : List(item), state, (state, item => Try(state, err)) => Try(state, err)
		fold_try! = |list, initial, step!| {
			length = List.len(list)
			var $state = initial
			var $index = 0
			while $index < length {
				$state = step!($state, list_get_unsafe(list, $index))?
				$index = $index + 1
			}
			Ok($state)
		}

		## Build a value using each item in the list.
		##
		## Starting with a given `state` value, this folds through each item in the
		## list from first to last, running a given `step` function on that item
		## which updates the `state`. It returns the final `state` at the end.
		## ```roc
		## [2, 4, 8].fold(0, U64.plus)
		## ```
		## This returns 14 because:
		## * `state` starts at 0
		## * Each `step` runs `state.plus(item)`, and the return value becomes the new `state`.
		##
		## Here is a table of how `state` changes as [List.fold] folds over the items
		## `[2, 4, 8]` using [U64.plus] as its `step` function to determine the next `state`.
		##
		## state | item  | U64.plus(state, item)
		## :---: | :---: | :----------------:
		## 0     |       |
		## 0     | 2     | 2
		## 2     | 4     | 6
		## 6     | 8     | 14
		##
		## The following returns -6:
		## ```roc
		## [1, 2, 3].fold(0, I64.minus)
		## ```
		## Note that in other languages, `fold` is sometimes called `reduce`,
		## `fold_left`, or `foldl`.
		fold : List(item), state, (state, item -> state) -> state
		fold = |list, init, step| {
			length = List.len(list)
			var $state = init
			var $index = 0

			while $index < length {
				$state = step($state, list_get_unsafe(list, $index))
				$index = $index + 1
			}

			$state
		}

		## Like [List.fold], but at each step the function also receives the index of the current item.
		fold_with_index : List(item), state, (state, item, U64 -> state) -> state
		fold_with_index = |list, init, step| {
			length = List.len(list)
			var $state = init
			var $index = 0

			while $index < length {
				$state = step($state, list_get_unsafe(list, $index), $index)
				$index = $index + 1
			}

			$state
		}

		## Same as [List.fold], except you can stop folding early.
		##
		## ## Performance Details
		##
		## Compared to [List.fold], this can potentially visit fewer items (which can
		## improve performance) at the cost of making each step take longer.
		## However, the added cost to each step is extremely small, and can easily
		## be outweighed if it results in skipping even a small number of items.
		##
		## As such, it is typically better for performance to use this over [List.fold]
		## if returning `Break` earlier than the last item is expected to be common.
		fold_until : List(item), state, (state, item -> [Continue(state), Break(state)]) -> state
		fold_until = |list, init, step| {
			length = List.len(list)
			var $state = init
			var $index = 0

			while $index < length {
				match step($state, list_get_unsafe(list, $index)) {
					Continue(new_state) => {
						$state = new_state
					}
					Break(final_state) => {
						$state = final_state
						break
					}
				}
				$index = $index + 1
			}

			$state
		}

		## Same as [List.fold_with_index], except you can stop folding early.
		fold_with_index_until : List(item), state, (state, item, U64 -> [Continue(state), Break(state)]) -> state
		fold_with_index_until = |list, init, step| {
			length = List.len(list)
			var $state = init
			var $index = 0

			while $index < length {
				match step($state, list_get_unsafe(list, $index), $index) {
					Continue(new_state) => {
						$state = new_state
					}
					Break(final_state) => {
						$state = final_state
						break
					}
				}
				$index = $index + 1
			}

			$state
		}

		## Like [List.fold], but walks the list from last to first. The `step` function
		## receives the item first and the current `state` second.
		##
		## ```roc
		## expect [1, 2, 3].fold_rev(0, I64.minus) == 2
		## ```
		##
		## Here is a table of how `state` changes as [List.fold_rev] folds over the
		## items `[1, 2, 3]` using [I64.minus] as its `step` function.
		##
		## state | item  | I64.minus(item, state)
		## :---: | :---: | :-------------------:
		## 0     |       |
		## 0     | 3     | 3
		## 3     | 2     | -1
		## -1    | 1     | 2
		##
		## Note that in other languages, `fold_rev` is sometimes called `reduce_right`,
		## `fold_right`, or `foldr`.
		fold_rev : List(item), state, (item, state -> state) -> state
		fold_rev = |list, init, step| {
			var $state = init
			var $index = list.len()

			while $index > 0 {
				$index = $index - 1
				item = list_get_unsafe(list, $index)
				$state = step(item, $state)
			}

			$state
		}

		## Returns `Bool.True` if the first list starts with the second list.
		##
		## If the second list is empty, this always returns `Bool.True`; every list
		## is considered to "start with" an empty list.
		##
		## If the first list is empty, this only returns `Bool.True` if the second list is empty.
		starts_with : List(a), List(a) -> Bool where [a.is_eq : a, a -> Bool]
		starts_with = |list, prefix|
			prefix == List.take_first(list, List.len(prefix))

		## Returns `Bool.True` if the first list ends with the second list.
		##
		## If the second list is empty, this always returns `Bool.True`; every list
		## is considered to "end with" an empty list.
		##
		## If the first list is empty, this only returns `Bool.True` if the second list is empty.
		ends_with : List(a), List(a) -> Bool where [a.is_eq : a, a -> Bool]
		ends_with = |list, suffix|
			suffix == List.take_last(list, List.len(suffix))

		## Run the given predicate on each item of the list, returning `Bool.True` if
		## any of the items satisfy it.
		## ```roc
		## expect [1, 2, 3].any(|n| n % 2 == 0)
		##
		## expect ![1, 2, 3].any(|n| n < 0)
		## ```
		any : List(a), (a -> Bool) -> Bool
		any = |list, predicate| {
			length = List.len(list)
			var $index = 0
			while $index < length {
				if predicate(list_get_unsafe(list, $index)) {
					return True
				}
				$index = $index + 1
			}
			False
		}

		## Returns `Bool.True` if the list contains an item equal to the given value.
		## ```roc
		## expect [1, 2, 3].contains(2)
		##
		## expect ![1, 2, 3].contains(4)
		## ```
		contains : List(a), a -> Bool where [a.is_eq : a, a -> Bool]
		contains = |list, elt| {
			List.any(list, |x| x == elt)
		}

		## Run the given predicate on each item of the list, returning `Bool.True` if
		## all of the items satisfy it.
		## ```roc
		## expect [2, 4, 6].all(|n| n % 2 == 0)
		##
		## expect ![1, 2, 3].all(|n| n % 2 == 0)
		## ```
		all : List(a), (a -> Bool) -> Bool
		all = |list, predicate| {
			length = List.len(list)
			var $index = 0
			while $index < length {
				if Bool.not(predicate(list_get_unsafe(list, $index))) {
					return False
				}
				$index = $index + 1
			}
			True
		}

		## Returns the last item in the list, or `ListWasEmpty` if it was empty.
		## ```roc
		## expect [1, 2, 3].last() == Ok(3.0)
		## expect [].last() == Err(ListWasEmpty)
		## ```
		last : List(item) -> Try(item, [ListWasEmpty])
		last = |list| if List.is_empty(list) {
			Try.Err(ListWasEmpty)
		} else {
			Try.Ok(list_get_unsafe(list, List.len(list) - 1))
		}

		## Create a list with a single item in it.
		##
		## ```roc
		## expect List.single(42) == [42.0]
		## ```
		single : item -> List(item)
		single = |x| [x]

		## Remove the item at the given index. If the index is out of bounds, the
		## list is returned unchanged.
		## ```roc
		## expect [10, 20, 30, 40].drop_at(1) == [10, 30, 40]
		##
		## expect [10, 20, 30].drop_at(5) == [10, 20, 30]
		## ```
		drop_at : List(a), U64 -> List(a)

		## Removes the item at the given index by moving the last item into its
		## place, so the order of the remaining items is not preserved. This is O(1),
		## unlike `drop_at`, which shifts every later item down.
		##
		## Returns the list unchanged if the index is out of bounds.
		## ```roc
		## expect [1.I64, 2, 3, 4].drop_swap(1) == [1, 4, 3]
		## ```
		drop_swap : List(a), U64 -> List(a)
		drop_swap = |list, index| {
			length = List.len(list)
			if index < length {
				List.drop_last(list_swap_unsafe(list, index, length - 1), 1)
			} else {
				list
			}
		}

		## Return a sublist of the list starting at `start` and containing up to `len`
		## items. Out-of-bounds ranges are clamped, producing a shorter or empty list.
		## ```roc
		## expect [1, 2, 3, 4, 5].sublist({ start: 1, len: 3 }) == [2, 3, 4]
		##
		## expect [1, 2, 3].sublist({ start: 1, len: 10 }) == [2, 3]
		##
		## expect [1, 2, 3].sublist({ start: 10, len: 2 }) == []
		## ```
		sublist : List(a), { start : U64, len : U64 } -> List(a)

		## Split a list into chunks of at most `chunk_size` items, in order. The
		## final chunk is shorter when the length is not a multiple of `chunk_size`,
		## and a `chunk_size` of 0 produces an empty list.
		## ```roc
		## expect [1.I64, 2, 3, 4, 5].chunks_of(2) == [[1, 2], [3, 4], [5]]
		##
		## expect [1.I64, 2, 3].chunks_of(10) == [[1, 2, 3]]
		## ```
		chunks_of : List(a), U64 -> List(List(a))
		chunks_of = |list, chunk_size| {
			length = List.len(list)

			if chunk_size == 0 or length == 0 {
				[]
			} else {
				# `(length - 1) / chunk_size + 1` is an overflow-safe ceil of `length / chunk_size`,
				# counting exactly the chunks appended below so every unchecked append stays
				# in bounds.
				var $chunks = List.with_capacity((length - 1) / chunk_size + 1)
				var $start = 0
				while ($start < length) {
					$chunks = list_append_unsafe($chunks, List.sublist(list, { start: $start, len: chunk_size }))
					$start = $start + chunk_size
				}
				$chunks
			}
		}

		## Return the first `n` items of the list. If the list has fewer than `n`
		## items, the entire list is returned.
		## ```roc
		## expect [1, 2, 3, 4, 5].take_first(3) == [1, 2, 3]
		##
		## expect [1, 2].take_first(10) == [1, 2]
		## ```
		take_first : List(a), U64 -> List(a)
		take_first = |list, n| {
			List.sublist(list, { len: n, start: 0 })
		}

		## Removes every item.
		##
		## A unique list (nothing else refers to it) is cleared in place and keeps
		## its allocation, so its capacity is unchanged and refilling it does not
		## allocate. A list built at compile time, such as a list literal, clears
		## to a new empty list with that list's capacity.
		##
		## A list that shares its items with another reference, or is a slice of
		## a larger list (for example from `drop_first` or `sublist`), clears to
		## an empty list with a capacity of 0 without allocating. The other
		## reference's items are left alone.
		## ```roc
		## expect [1.I64, 2, 3].clear() == []
		## ```
		clear : List(a) -> List(a)
		clear = |list| list_clear(list)

		## Returns the given number of items from the end of the list.
		## ```roc
		## expect [1, 2, 3, 4, 5, 6, 7, 8].take_last(4) == [5, 6, 7, 8]
		## ```
		## If there are fewer items in the list than the requested number,
		## the entire list is returned.
		## ```roc
		## expect [1, 2].take_last(5) == [1, 2]
		## ```
		## To *remove* items from the end of the list, use `List.take_first`.
		##
		## To remove items from both the beginning and end of the list,
		## use `List.sublist`.
		##
		take_last : List(a), U64 -> List(a)
		take_last = |list, n| {
			length = List.len(list)
			start = if (length <= n) 0 else length - n
			List.sublist(list, { start: start, len: length })
		}

		## Drops n items from the beginning of the list. If `n` is larger than the
		## list length, an empty list is returned.
		## ```roc
		## expect [1, 2, 3, 4, 5].drop_first(2) == [3, 4, 5]
		##
		## expect [1, 2, 3].drop_first(10) == []
		## ```
		drop_first : List(a), U64 -> List(a)
		drop_first = |list, n| {
			length = List.len(list)
			List.sublist(list, { start: n, len: length })
		}

		## Drops n items from the end of the list. If `n` is larger than the
		## list length, an empty list is returned.
		## ```roc
		## expect [1, 2, 3, 4, 5].drop_last(2) == [1, 2, 3]
		##
		## expect [1, 2, 3].drop_last(10) == []
		## ```
		drop_last : List(a), U64 -> List(a)
		drop_last = |list, n| {
			length = List.len(list)
			take_len = if (length <= n) 0 else length - n
			List.sublist(list, { start: 0, len: take_len })
		}

		## Find the first item in a list that satisfies a given predicate, returning it wrapped in `Ok` if found, or `Err(NotFound)` if no such item exists.
		## ```
		## expect [1, 2, 3, 4].find_first(|x| x % 2 == 0) == Ok(2)
		## ```
		find_first : List(a), (a -> Bool) -> Try(a, [NotFound])
		find_first = |list, predicate| {
			length = List.len(list)
			var $index = 0
			while $index < length {
				item = list_get_unsafe(list, $index)
				if predicate(item) {
					return Ok(item)
				}
				$index = $index + 1
			}
			Err(NotFound)
		}

		## Find the last item in a list that satisfies a given predicate, returning it wrapped in `Ok` if found, or `Err(NotFound)` if no such item exists.
		## ```
		## expect [1, 2, 3, 4].find_last(|x| x % 2 == 0) == Ok(4)
		## ```
		find_last : List(a), (a -> Bool) -> Try(a, [NotFound])
		find_last = |list, predicate| {
			var $remaining = List.len(list)
			while $remaining > 0 {
				$remaining = $remaining - 1
				item = list_get_unsafe(list, $remaining)
				if predicate(item) {
					return Ok(item)
				}
			}
			Err(NotFound)
		}

		## Find the index of the first item in a list that satisfies a given predicate, returning it wrapped in `Ok` if found, or `Err(NotFound)` if no such item exists.
		## ```
		## expect [1, 2, 3, 4].find_first_index(|x| x > 1) == Ok(1)
		## ```
		find_first_index : List(a), (a -> Bool) -> Try(U64, [NotFound])
		find_first_index = |list, predicate| {
			length = List.len(list)
			var $idx = 0
			while $idx < length {
				if predicate(list_get_unsafe(list, $idx)) {
					return Ok($idx)
				}
				$idx = $idx + 1
			}
			Err(NotFound)
		}

		## Find the index of the last item in a list that satisfies a given predicate, returning it wrapped in `Ok` if found, or `Err(NotFound)` if no such item exists.
		## ```
		## expect [1, 2, 3, 4].find_last_index(|x| x < 4) == Ok(2)
		## ```
		find_last_index : List(a), (a -> Bool) -> Try(U64, [NotFound])
		find_last_index = |list, predicate| {
			var $idx = list.len()

			while $idx > 0 {
				$idx = $idx - 1
				item = list_get_unsafe(list, $idx)
				if predicate(item) {
					return Ok($idx)
				}
			}
			Err(NotFound)
		}

		# Split a list into two parts at a specified index, returning the part before the index and the part from the index onward.
		## ```
		## expect [0, 1, 2, 3, 4].split_at(2) == { before: [0, 1], others: [2, 3, 4] }
		## ```
		split_at : List(a), U64 -> { before : List(a), others : List(a) }
		split_at = |list, idx| {
			before = list.sublist({ start: 0, len: idx })
			length = list.len()
			others = if (idx > length)
				[]
			else
				list.sublist({ start: idx, len: length - idx })
			{ before, others }
		}

		## Split a list into sublists using a specified delimiter item.
		##
		## Consecutive delimiters and delimiters at the start or end of the list
		## produce empty sublists at the corresponding positions.
		## ```
		## expect [1, 2, 1, 2, 3].split_on(1) == [[], [2], [2, 3]]
		## expect [1, 1, 2].split_on(1) == [[], [], [2]]
		## ```
		split_on : List(a), a -> List(List(a)) where [a.is_eq : a, a -> Bool]
		split_on = |list, delim| list |> split_if(|x| x == delim)

		## Split a list into sublists using a predicate function to identify delimiters.
		##
		## Consecutive delimiters and delimiters at the start or end of the list
		## produce empty sublists at the corresponding positions.
		## ```
		## expect [0, 1, 2, 3, 4].split_if(|x| x % 2 == 0) == [[], [1], [3], []]
		## ```
		split_if : List(a), (a -> Bool) -> List(List(a))
		split_if = |list, predicate| {
			length = List.len(list)
			var $acc = []
			var $current = []
			var $index = 0

			while $index < length {
				item = list_get_unsafe(list, $index)
				if predicate(item) {
					$acc = $acc.append($current)
					$current = []
				} else {
					$current = $current.append(item)
				}
				$index = $index + 1
			}
			$acc.append($current)
		}

		## Split a list into sublists using a specified delimiter list.
		## ```
		## expect [1, 2, 3, 4, 5].split_on_list([2, 3]) == [[1], [4, 5]]
		## ```
		split_on_list : List(a), List(a) -> List(List(a))
			where [a.is_eq : a, a -> Bool]
		split_on_list = |list, delim_l| {
			if delim_l.is_empty() {
				return [list]
			}

			delim_len = delim_l.len()
			list_len = list.len()
			var $lists = []
			var $current = []
			var $skip = 0
			var $i = 0

			while $i < list_len {
				if $skip > 0 {
					$skip = $skip - 1
				} else if $i + delim_len <= list_len
					and list.sublist({ start: $i, len: delim_len }) == delim_l {
					$lists = $lists.append($current)
					$current = []
					$skip = delim_len - 1
				} else {
					$current = $current.append(list_get_unsafe(list, $i))
				}
				$i = $i + 1
			}

			$lists.append($current)
		}

		## Split a list into two parts at the first occurrence of a specified delimiter item, returning the part before the delimiter and the part after it. If the delimiter is not found, return `Err(NotFound)`.
		## ```
		## expect [0, 1, 2, 1, 2].split_first(2) == Ok({ before: [0, 1], after: [1, 2] })
		## ```
		split_first : List(a), a -> Try({ before : List(a), after : List(a) }, [NotFound])
			where [a.is_eq : a, a -> Bool]
		split_first = |list, delim|
			match list |> find_first_index(|x| x == delim) {
				Ok(index) => Ok({
					before: list.sublist({ start: 0, len: index }),
					after: list.drop_first(index + 1),
				})
				Err(NotFound) => Err(NotFound)
			}

		## Split a list into two parts at the last occurrence of a specified delimiter item, returning the part before the delimiter and the part after it. If the delimiter is not found, return `Err(NotFound)`.
		## ```
		## expect [0, 1, 2, 1, 2].split_last(1) == Ok({ before: [0, 1, 2], after: [2] })
		## ```
		split_last : List(a), a -> Try({ before : List(a), after : List(a) }, [NotFound])
			where [a.is_eq : a, a -> Bool]
		split_last = |list, delim|
			match list |> find_last_index(|x| x == delim) {
				Ok(index) => Ok({
					before: list.sublist({ start: 0, len: index }),
					after: list.drop_first(index + 1),
				})
				Err(NotFound) => Err(NotFound)
			}

		## Build a list by repeating the given value `n` times.
		## ```roc
		## expect List.repeat(0, 3) == [0, 0, 0]
		##
		## expect List.repeat("hi", 0) == []
		## ```
		repeat : a, U64 -> List(a)
		repeat = |item, n| {
			var $list = List.with_capacity(n)
			var $count = 0
			while $count < n {
				$list = list_append_unsafe($list, item)
				$count = $count + 1
			}
			$list
		}

		## Sum the items of a list. Works for any type that implements `plus` and
		## `default` methods, such as the numeric types.
		##
		## `default` is called only when the list is empty; otherwise it is never called
		## at all. Summing begins at the first item and uses `plus` to combine the
		## rest, so a single-item list returns that item without calling either
		## method, and `default` does not need to be an identity value for `plus`.
		## ```roc
		## expect List.sum([1.I64, 2, 3, 4]) == 10
		##
		## expect List.sum([42.I64]) == 42
		##
		## expect List.sum([]) == 0.I64
		## ```
		sum : List(item) -> item
			where [item.plus : item, item -> item, item.default : () -> item]
		sum = |list| list.iter().sum()

		## Find the minimum item in a list, or `Err(ListWasEmpty)` if the list is empty.
		## Works for any type that implements `min`.
		min : List(a) -> Try(a, [ListWasEmpty])
			where [a.min : a, a -> a]
		min = |list|
			match List.first(list) {
				Ok(initial) =>
					Ok(
						List.fold(
							list,
							initial,
							|best_so_far, item| best_so_far.min(item),
						),
					)

				Err(ListWasEmpty) =>
					Err(ListWasEmpty)
			}

		## Find the maximum item in a list, or `Err(ListWasEmpty)` if the list is empty.
		## Works for any type that implements `max`.
		max : List(a) -> Try(a, [ListWasEmpty])
			where [a.max : a, a -> a]
		max = |list|
			match List.first(list) {
				Ok(initial) =>
					Ok(
						List.fold(
							list,
							initial,
							|best_so_far, item| best_so_far.max(item),
						),
					)

				Err(ListWasEmpty) =>
					Err(ListWasEmpty)
			}

		## Build an encoder for a list using a format that provides a list encoding method.
		encoder_for : encoding -> (List(item), state -> Try(state, err))
			where [
				item.encoder_for : encoding -> (item, state -> Try(state, err)),
				encoding.encode_list : state, U64, (container_state, (container_state, (state -> Try(state, err)) -> Try(container_state, err)) -> Try(container_state, err)) -> Try(state, err),
			]
		encoder_for = |encoding| {
			Encoding : encoding
			Item : item
			encode_item = Item.encoder_for(encoding)

			|self, state| {
				Encoding.encode_list(
					state,
					List.len(self),
					|current, write_item|
						List.fold(
							self,
							Ok(current),
							|state_result, item|
								match state_result {
									Ok(item_state) =>
										write_item(item_state, |value_state| encode_item(item, value_state))

									Err(err) => Err(err)
								},
						),
				)
			}
		}

		## Decode a list using a format that provides decode_list
		decode : src, fmt -> (Try(List(item), err), src)
			where [
				fmt.decode_list : fmt, src, (src, fmt -> (Try(item, err), src)) -> (Try(List(item), err), src),
				item.decode : src, fmt -> (Try(item, err), src),
			]
		decode = |source, format| {
			Fmt : fmt
			Item : item
			Fmt.decode_list(format, source, |s, f| Item.decode(s, f))
		}

	}

	Bool := [False, True].{
		parser_for : _
		encoder_for : _

		## Returns `Bool.False` when given `Bool.True`, and vice versa. This is
		## equivalent to the logic [NOT](https://en.wikipedia.org/wiki/Negation)
		## gate. The operator `!` can also be used as shorthand for `Bool.not`.
		## ```roc
		## expect Bool.not(Bool.False) == Bool.True
		## expect !Bool.False == Bool.True
		## ```
		not : Bool -> Bool

		## Returns `Bool.True` if the two booleans are the same, and `Bool.False` if they are different.
		is_eq : Bool, Bool -> Bool
		is_eq = |a, b| match a {
			Bool.True => match b {
				Bool.True => Bool.True
				Bool.False => Bool.False
			}
			Bool.False => match b {
				Bool.True => Bool.False
				Bool.False => Bool.True
			}
		}

		## Feed a boolean into a [Hasher].
		to_hash : Bool, Hasher -> Hasher
		to_hash = |bool, hasher| Hasher.write_bool(hasher, bool)

		## Encode a bool using a format that provides encode_bool
		encode : Bool, fmt -> Try(encoded, err)
			where [fmt.encode_bool : fmt, Bool -> Try(encoded, err)]
		encode = |self, format| {
			format.encode_bool(self)
		}

		## Decode a bool using a format that provides decode_bool
		decode : src, fmt -> (Try(Bool, err), src)
			where [fmt.decode_bool : fmt, src -> (Try(Bool, err), src)]
		decode = |source, format| {
			Fmt : fmt
			Fmt.decode_bool(format, source)
		}
	}

	Box(item) :: [ProvidedByCompiler(item)].{
		parser_for : _
		encoder_for : _

		## Wraps a value in a generic, opaque representation (box) that can easily be passed to the platform.
		## Boxing is an expensive process because it copies the value from the stack to the heap.
		## This may provide a performance optimization for advanced use cases with large values.
		box : item -> Box(item)

		## Unwraps a value from a box. This is the inverse of `Box.box`, and is also an expensive operation.
		unbox : Box(item) -> item
	}

	Try(ok, err) := [Ok(ok), Err(err)].{
		parser_for : _
		encoder_for : _

		## Returns `Bool.True` if the result indicates a success, else returns `Bool.False`.
		## ```roc
		## expect Try.Ok(5).is_ok()
		## ```
		is_ok : Try(_ok, _err) -> Bool
		is_ok = |try| match try {
			Ok(_) => True
			Err(_) => False
		}

		## Returns `Bool.True` if the result indicates a failure, else returns `Bool.False`.
		## ```roc
		## expect Try.Err("uh oh").is_err()
		## ```
		is_err : Try(_ok, _err) -> Bool
		is_err = |try| match try {
			Ok(_) => False
			Err(_) => True
		}

		## If the result is `Ok`, returns the value it holds. Otherwise, returns
		## the given default value.
		##
		## Note: This function should be used sparingly, because it hides that an error
		## happened, which will make debugging harder. Prefer using `?` to forward errors or
		## handle them explicitly with `match`.
		## ```roc
		## expect Try.Err("uh oh").ok_or(42) == 42
		##
		## expect Try.Ok(7).ok_or(42) == 7
		## ```
		ok_or : Try(ok, _err), ok -> ok
		ok_or = |try, fallback| match try {
			Ok(val) => val
			Err(_) => fallback
		}

		## If the result is `Err`, returns the value it holds. Otherwise, returns
		## the given default value.
		## ```roc
		## expect Try.Err("uh oh").err_or("fallback") == "uh oh"
		##
		## expect Try.Ok(7).err_or("fallback") == "fallback"
		## ```
		err_or : Try(_ok, err), err -> err
		err_or = |try, fallback| match try {
			Err(val) => val
			Ok(_) => fallback
		}

		## If the result is `Ok`, transforms the value it holds by running a conversion
		## function on it. Then returns a new `Ok` holding the transformed value. If the
		## result is `Err`, this has no effect. Use [Try.map_err] to transform an `Err`.
		## ```roc
		## expect Try.Ok(12.I64).map_ok(|n| -n) == Ok(-12)
		##
		## expect {
		## 	err : Try(I64, Str)
		## 	err = Err("yipes!")
		## 	err.map_ok(|n| -n) == Err("yipes!")
		## }
		## ```
		## Functions like `map` are common in Roc; see for example [List.map] and [Set.map].
		map_ok : Try(a, err), (a -> b) -> Try(b, err)
		map_ok = |try, transform| match try {
			Err(err) => Err(err)
			Ok(a) => Ok(transform(a))
		}

		## Like [Try.map_ok], but the transform function is effectful. If the argument is
		## an `Ok`, the effect is run and its return value is wrapped in a new `Ok`. If
		## the result is `Err`, the effect is not run and the `Err` is returned unchanged.
		## ```roc
		## artist_try.map_ok!(|a| SQL.query!("SELECT * FROM albums WHERE artist_id = ?", [a.id]))
		## ```
		map_ok! : Try(a, err), (a => b) => Try(b, err)
		map_ok! = |try, transform!| match try {
			Err(err) => Err(err)
			Ok(a) => Ok(transform!(a))
		}

		## If the result is `Err`, transforms the value it holds by running a conversion
		## function on it. Then returns a new `Err` holding the transformed value. If
		## the result is `Ok`, this has no effect. Use [Try.map_ok] to transform an `Ok`.
		## ```roc
		## expect [].last().map_err(|_| ProvidedListIsEmpty) == Err(ProvidedListIsEmpty)
		##
		## expect [4].last().map_err(|_| ProvidedListIsEmpty) == Ok(4.0)
		## ```
		map_err : Try(ok, a), (a -> b) -> Try(ok, b)
		map_err = |try, transform| match try {
			Err(a) => Err(transform(a))
			Ok(ok) => Ok(ok)
		}

		## Like [Try.map_err], but the transform function is effectful. If the argument is
		## an `Err`, the effect is run and its return value is wrapped in a new `Err`. If
		## the result is `Ok`, the effect is not run and the `Ok` is returned unchanged.
		## ```roc
		## # Log the failure to the database only when the request errored.
		## request.map_err!(|e| SQL.execute!("INSERT INTO errors (message) VALUES (?)", [e.message]))
		## ```
		map_err! : Try(ok, a), (a => b) => Try(ok, b)
		map_err! = |try, transform!| match try {
			Err(a) => Err(transform!(a))
			Ok(ok) => Ok(ok)
		}

		## Transforms whichever value this result holds, by running one conversion
		## function on an `Ok` and a different one on an `Err`. Only the function
		## matching the variant is run. Use [Try.map_ok] or [Try.map_err] to transform
		## just one variant, and [Try.catch] when both should produce the same type.
		## ```roc
		## expect {
		## 	ok : Try(I64, Str)
		## 	ok = Ok(12)
		## 	ok.map_both(|n| -n, |_| Failed) == Ok(-12)
		## }
		##
		## expect {
		## 	err : Try(I64, Str)
		## 	err = Err("uh oh")
		## 	err.map_both(|n| -n, |_| Failed) == Err(Failed)
		## }
		## ```
		map_both : Try(a, b), (a -> c), (b -> d) -> Try(c, d)
		map_both = |try, ok_transform, err_transform| match try {
			Err(b) => Err(err_transform(b))
			Ok(a) => Ok(ok_transform(a))
		}

		## Like [Try.map_both], but the transform functions are effectful. Only the
		## effect matching the variant this result holds is run; the other is not.
		## ```roc
		## request.map_both!(|ok| Log.info!("succeeded: ${ok}"), |e| Log.warn!("failed: ${e}"))
		## ```
		map_both! : Try(a, b), (a => c), (b => d) => Try(c, d)
		map_both! = |try, ok_transform!, err_transform!| match try {
			Err(b) => Err(err_transform!(b))
			Ok(a) => Ok(ok_transform!(a))
		}

		## Combines two results by running a function on both `Ok` values. If either
		## is an `Err`, that `Err` is returned instead and the function is not run.
		## When both are `Err`, the first one wins.
		## ```roc
		## expect Try.map2(Try.Ok(2.I64), Try.Ok(3), |a, b| a * b) == Ok(6)
		##
		## expect {
		## 	err : Try(I64, Str)
		## 	err = Err("uh oh")
		## 	Try.map2(Try.Ok(2), err, |a, b| a * b) == Err("uh oh")
		## }
		## ```
		map2 : Try(a, err), Try(b, err), (a, b -> c) -> Try(c, err)
		map2 = |first, second, transform| match (first, second) {
			(Err(err), _) => Err(err)
			(_, Err(err)) => Err(err)
			(Ok(a), Ok(b)) => Ok(transform(a, b))
		}

		## Like [Try.map2], but the combining function is effectful. It runs only when
		## both arguments are `Ok`.
		## ```roc
		## Try.map2!(user_try, album_try, |u, a| SQL.execute!("INSERT INTO plays (user, album) VALUES (?, ?)", [u.id, a.id]))
		## ```
		map2! : Try(a, err), Try(b, err), (a, b => c) => Try(c, err)
		map2! = |first, second, transform!| match (first, second) {
			(Err(err), _) => Err(err)
			(_, Err(err)) => Err(err)
			(Ok(a), Ok(b)) => Ok(transform!(a, b))
		}

		## If the result is `Ok`, runs a function on the value it holds. That function
		## returns a new result, so the next step can itself fail. If the result is
		## `Err`, the function is not run and the `Err` is returned unchanged. Use
		## [Try.map_ok] when the transform cannot fail, and [Try.on_err] to continue
		## from an `Err` instead.
		## ```roc
		## expect Try.Ok(4.I64).join_map(|n| if (n > 0) Ok(n * 2) else Err("not positive")) == Ok(8)
		##
		## expect Try.Ok(-4.I64).join_map(|n| if (n > 0) Ok(n * 2) else Err("not positive")) == Err("not positive")
		##
		## expect {
		## 	err : Try(I64, Str)
		## 	err = Err("uh oh")
		## 	err.join_map(|n| Ok(n * 2)) == Err("uh oh")
		## }
		## ```
		join_map : Try(a, err), (a -> Try(b, err)) -> Try(b, err)
		join_map = |try, next| match try {
			Err(err) => Err(err)
			Ok(a) => next(a)
		}

		## Like [Try.join_map], but the function is effectful. It runs only when the
		## result is an `Ok`.
		## ```roc
		## user_try.join_map!(|u| Http.get!("https://example.com/users/${u.id}/avatar"))
		## ```
		join_map! : Try(a, err), (a => Try(b, err)) => Try(b, err)
		join_map! = |try, next!| match try {
			Err(err) => Err(err)
			Ok(a) => next!(a)
		}

		## Flattens a result nested inside another result's `Ok`. An outer `Err`, or an
		## inner `Err` inside an outer `Ok`, is returned as the `Err`. This is
		## [Try.join_map] with the identity function.
		## ```roc
		## expect Try.Ok(Try.Ok(5.I64)).join() == Ok(5)
		##
		## expect {
		## 	nested : Try(Try(I64, Str), Str)
		## 	nested = Ok(Err("inner"))
		## 	nested.join() == Err("inner")
		## }
		##
		## expect {
		## 	nested : Try(Try(I64, Str), Str)
		## 	nested = Err("outer")
		## 	nested.join() == Err("outer")
		## }
		## ```
		join : Try(Try(a, err), err) -> Try(a, err)
		join = |try| match try {
			Err(err) => Err(err)
			Ok(inner) => inner
		}

		## If the result is `Err`, runs a recovery function on the value it holds. That
		## function returns a new result, so recovering can itself fail—with a
		## different error type if you like. If the result is `Ok`, this has no effect.
		## Use [Try.map_err] when you only want to transform the error without
		## recovering from it.
		## ```roc
		## expect {
		## 	err : Try(I64, Str)
		## 	err = Err("uh oh")
		## 	err.on_err(|_| Ok(0)) == Ok(0)
		## }
		##
		## expect {
		## 	ok : Try(I64, Str)
		## 	ok = Ok(7)
		## 	ok.on_err(|_| Ok(0)) == Ok(7)
		## }
		## ```
		on_err : Try(ok, a), (a -> Try(ok, b)) -> Try(ok, b)
		on_err = |try, recover| match try {
			Err(a) => recover(a)
			Ok(ok) => Ok(ok)
		}

		## Like [Try.on_err], but the recovery function is effectful. It runs only when
		## the result is an `Err`.
		## ```roc
		## config_try.on_err!(|_| Http.get!("https://example.com/fallback-config"))
		## ```
		on_err! : Try(ok, a), (a => Try(ok, b)) => Try(ok, b)
		on_err! = |try, recover!| match try {
			Err(a) => recover!(a)
			Ok(ok) => Ok(ok)
		}

		## Collapses the result into a plain value by converting whichever variant it
		## holds into a common type: `err_transform` runs on an `Err`, `ok_transform`
		## on an `Ok`. Unlike [Try.map_both], both functions return the same type, so
		## the answer is a plain value rather than another result.
		## ```roc
		## expect Try.Ok(12.I64).catch(|_| 0, |n| n * 2) == 24
		##
		## expect {
		## 	err : Try(I64, Str)
		## 	err = Err("uh oh")
		## 	err.catch(|_| 0, |n| n * 2) == 0
		## }
		## ```
		catch : Try(ok, err), (err -> a), (ok -> a) -> a
		catch = |try, err_transform, ok_transform| match try {
			Err(err) => err_transform(err)
			Ok(ok) => ok_transform(ok)
		}

		## Like [Try.catch], but the conversion functions are effectful. Only the
		## effect matching the variant this result holds is run.
		## ```roc
		## response.catch!(|e| Log.error!("request failed: ${e}"), |body| Log.info!("got ${body}"))
		## ```
		catch! : Try(ok, err), (err => a), (ok => a) => a
		catch! = |try, err_transform!, ok_transform!| match try {
			Err(err) => err_transform!(err)
			Ok(ok) => ok_transform!(ok)
		}

		## Returns whichever value this result holds, for a result whose `Ok` and `Err`
		## hold the same type. This is [Try.catch] with two identity functions.
		## ```roc
		## expect Try.Ok(5.I64).collapse() == 5
		##
		## expect Try.Err(7.I64).collapse() == 7
		## ```
		collapse : Try(a, a) -> a
		collapse = |try| match try {
			Err(a) => a
			Ok(a) => a
		}

		## Returns `Bool.True` if the two `Try` values are the same variant (`Ok` or `Err`) and their contents are pairwise equal. Otherwise, returns `Bool.False`.
		is_eq : Try(ok, err), Try(ok, err) -> Bool
			where [
				ok.is_eq : ok, ok -> Bool,
				err.is_eq : err, err -> Bool,
			]
		is_eq = |a, b| match a {
			Ok(a_val) => {
				match b {
					Ok(b_val) => a_val.is_eq(b_val)
					Err(_) => False
				}
			}
			Err(a_val) => {
				match b {
					Ok(_) => False
					Err(b_val) => a_val.is_eq(b_val)
				}
			}
		}

		## Feed a [Try] into a [Hasher].
		to_hash : Try(ok, err), Hasher -> Hasher
			where [
				ok.to_hash : ok, Hasher -> Hasher,
				err.to_hash : err, Hasher -> Hasher,
			]
		to_hash = |try, hasher| match try {
			Ok(ok) => ok.to_hash(Hasher.write_u64(hasher, 0))
			Err(err) => err.to_hash(Hasher.write_u64(hasher, 1))
		}
	}

	Dict(k, v) :: [
		HashMap({ entries : List((k, v)), buckets : List({ dist_and_fingerprint : U32, entry_index : U32 }), max_entries_before_grow : U64, shifts : U8 }),
	].{
		parser_for : _
		encoder_for : _

		DictBucket : { dist_and_fingerprint : U32, entry_index : U32 }

		# INTERNAL SEED-DOMAIN REPRESENTATION INVARIANT
		#
		# The high bit of `shifts` records which seed was used to build the current
		# bucket table; the low seven bits store the actual shift count:
		#
		#   0 means the buckets use the deterministic compile-time seed 0.
		#   1 means the buckets use the randomized process runtime seed.
		#
		# This bit and the two seed domains are compiler/host implementation data.
		# They are not part of Dict's userspace API and must never be exposed as a
		# source-level option or observable Dict property. Trusted host code may
		# deliberately construct seed-0 constants when that is correct, but normal
		# runtime Dict construction always uses the runtime seed.
		#
		# Lookup expands the bit to an all-zero or all-one U64 mask and bitwise-ANDs
		# that mask with the runtime seed. This selects seed 0 or the runtime seed
		# without a branch, a larger Dict value, a different hash algorithm, or any
		# startup initialization. Compile-time evaluation must produce seed 0
		# directly; it must never derive constant data from an address or any other
		# process-specific state, so identical compiler inputs remain deterministic.
		#
		# The bit describes the seed used by the buckets, not when or where the
		# surrounding value was allocated. Operations that preserve a bucket table
		# preserve its bit. However, whenever an ordinary runtime operation rehashes
		# a seed-0 Dict, it must rebuild every bucket with the runtime seed and set
		# the bit to 1. This is required even when uniqueness permits the buckets to
		# be updated in place: in-place mutation does not permit seed 0 to survive a
		# runtime rehash. In particular, runtime-controlled keys must never be added
		# to a seed-0 bucket table; convert it to the runtime seed first. This rule is
		# what preserves hash-flooding protection for malicious runtime input.
		#
		# Hosts and generated glue that inspect or mutate Dict values must follow the
		# same rules and use the same authoritative process runtime seed as Roc.
		DictData(k, v) : {
			entries : List((k, v)),
			buckets : List(DictBucket),
			max_entries_before_grow : U64,
			shifts : U8,
		}

		DictMetadata : {
			buckets : List(DictBucket),
			max_entries_before_grow : U64,
			shifts : U8,
		}

		## Returns [True] if the two dictionaries contain the same key-value
		## pairs, and [False] otherwise.
		is_eq : Dict(k, v), Dict(k, v) -> Bool
			where [
				k.is_eq : k, k -> Bool,
				k.to_hash : k, Hasher -> Hasher,
				v.is_eq : v, v -> Bool,
			]
		is_eq = |dict_a, dict_b| {
			if Dict.len(dict_a) != Dict.len(dict_b) {
				return False
			}

			list_a = Dict.to_list(dict_a)
			var $index = 0

			while $index < List.len(list_a) {
				(key, value) = list_get_unsafe(list_a, $index)
				match Dict.get(dict_b, key) {
					Try.Ok(value_b) => {
						if value != value_b {
							return False
						}
					}
					Try.Err(_) => {
						return False
					}
				}
				$index = $index + 1
			}

			True
		}

		## Feed a [Dict] into a [Hasher]. The hash is independent of insertion order.
		to_hash : Dict(k, v), Hasher -> Hasher
			where [
				k.to_hash : k, Hasher -> Hasher,
				v.to_hash : v, Hasher -> Hasher,
			]
		to_hash = |dict, hasher| match dict {
			HashMap(data) => {
				Key : k
				Value : v
				length = List.len(data.entries)
				var $entry_hashes = 0
				var $index = 0

				while $index < length {
					(key, value) = list_get_unsafe(data.entries, $index)
					entry_hash = hasher_finish(Value.to_hash(value, Key.to_hash(key, hasher)))
					$entry_hashes = combine_unordered_hashes($entry_hashes, entry_hash)
					$index = $index + 1
				}

				Hasher.write_u64(Hasher.write_u64(hasher, List.len(data.entries)), $entry_hashes)
			}
		}

		## Returns a human-readable representation of a [Dict], with keys and values
		## rendered using [Str.inspect].
		## ```roc
		## expect Str.inspect(Dict.from_list([("one", 1.I64), ("two", 2)])) ==
		## 	"Dict.from_list([(\"one\", 1), (\"two\", 2)])"
		## ```
		to_inspect : Dict(k, v) -> Str
		to_inspect = |dict| "Dict.from_list(${Str.inspect(dict.to_list())})"

		## Returns an empty `Dict`.
		## ```roc
		## empty_dict = Dict.empty()
		## ```
		empty : () -> Dict(_k, _v)
		empty = || HashMap({ entries: [], buckets: [], max_entries_before_grow: 0, shifts: dict_shifts_for_current_seed(dict_initial_shifts) })

		## Returns an empty `Dict` with room for at least the requested number of entries.
		with_capacity : U64 -> Dict(_k, _v)
		with_capacity = |requested| {
			metadata = dict_allocate_buckets_for_capacity(requested)
			HashMap({
				entries: List.with_capacity(requested),
				buckets: metadata.buckets,
				max_entries_before_grow: metadata.max_entries_before_grow,
				shifts: metadata.shifts,
			})
		}

		## Returns the number of entries the dictionary can hold before growing:
		## inserting new keys until it holds this many reallocates neither its
		## entries nor its hash table.
		capacity : Dict(_k, _v) -> U64
		capacity = |dict| match dict {
			HashMap(data) => dict_data_capacity(data)
		}

		## Ensure this dictionary has room for at least this many additional entries.
		##
		## Like [List.reserve], this aims for the exact size requested rather than
		## rounding up, so call it once with the total number of entries you expect to
		## add rather than repeatedly inside a loop.
		reserve : Dict(k, v), U64 -> Dict(k, v)
			where [k.to_hash : k, Hasher -> Hasher]
		reserve = |dict, additional| match dict {
			HashMap(data) => {
				length = List.len(data.entries)
				desired = dict_add_capacity(length, additional)
				prepared = dict_ensure_capacity(data, desired)
				entries = List.reserve(prepared.entries, additional)
				HashMap({ entries, buckets: prepared.buckets, max_entries_before_grow: prepared.max_entries_before_grow, shifts: prepared.shifts })
			}
		}

		## Reduce unused dictionary capacity.
		release_excess_capacity : Dict(k, v) -> Dict(k, v)
			where [k.to_hash : k, Hasher -> Hasher]
		release_excess_capacity = |dict| match dict {
			HashMap(data) => {
				entries = List.release_excess_capacity(data.entries)
				metadata = dict_allocate_buckets_for_capacity(List.len(entries))
				buckets = dict_fill_buckets_from_entries(metadata.buckets, entries, metadata.shifts)
				HashMap({ entries, buckets, max_entries_before_grow: metadata.max_entries_before_grow, shifts: metadata.shifts })
			}
		}

		## Removes every entry.
		##
		## A unique dictionary (nothing else refers to its storage) is cleared in
		## place and keeps its allocations, so its capacity is unchanged and
		## refilling it does not allocate. A dictionary built at compile time
		## clears to a new empty dictionary with that dictionary's capacity.
		##
		## A dictionary that shares any of its storage with another reference
		## clears to an empty dictionary with a capacity of 0 without allocating.
		## The other reference's entries are left alone. Overwriting or mapping
		## the values of a shared dictionary gives the result entries of its own,
		## but it still shares the original's hash table.
		clear : Dict(k, v) -> Dict(k, v)
		clear = |dict| match dict {
			HashMap(data) => {
				entries = List.clear(data.entries)
				# When the entries left no room there is nothing to keep a table
				# for. Otherwise the table is cleared by the same rule as the
				# entries, so one another reference holds is dropped, not copied.
				buckets = if (List.capacity(entries) == 0) [] else dict_clear_buckets(data.buckets)
				if List.is_empty(buckets) {
					HashMap({ entries, buckets, max_entries_before_grow: 0, shifts: dict_shifts_for_current_seed(dict_initial_shifts) })
				} else {
					HashMap({
						entries,
						buckets,
						max_entries_before_grow: data.max_entries_before_grow,
						shifts: dict_shifts_for_current_seed(data.shifts),
					})
				}
			}
		}

		## Returns a `Dict` containing the key and value provided as input.
		## ```roc
		## expect Dict.single("A", "B") == Dict.empty().insert("A", "B")
		## ```
		single : k, v -> Dict(k, v)
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		single = |key, value| Dict.insert(Dict.empty(), key, value)

		## Returns the number of key-value pairs in the dictionary.
		## ```roc
		## expect Dict.empty()
		##            .insert("One", "A Song")
		##            .insert("Two", "Candy Canes")
		##            .insert("Three", "Boughs of Holly")
		##            .len() == 3
		## ```
		len : Dict(_k, _v) -> U64
		len = |dict| match dict {
			HashMap(data) => List.len(data.entries)
		}

		## Check if the dictionary is empty.
		## ```roc
		## expect !Dict.empty().insert("key", 42).is_empty()
		##
		## expect Dict.empty().is_empty()
		## ```
		is_empty : Dict(_k, _v) -> Bool
		is_empty = |dict| Dict.len(dict) == 0

		## Get the value for a given key. If there is a value for the specified
		## key it will return `Ok(value)`, otherwise return `Err(KeyNotFound)`.
		## ```roc
		## dictionary = Dict.empty()
		##                  .insert(1, "Apple")
		##                  .insert(2, "Orange")
		##
		## expect dictionary.get(1) == Ok("Apple")
		## expect dictionary.get(2000) == Err(KeyNotFound)
		## ```
		get : Dict(k, v), k -> Try(v, [KeyNotFound])
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		get = |dict, key| match dict {
			HashMap(data) => match dict_find(data, key) {
				Found(found) => Try.Ok(found.value)
				Missing(_) => Try.Err(KeyNotFound)
			}
		}

		## Alias for [Dict.get], enabling the future `dict[key]` subscript operator.
		## Returns the value for a given key.
		##
		## Returns `Err KeyNotFound` if the dictionary has no value for the key.
		## ```roc
		## expect Dict.empty()
		##            .insert("Apples", 12.U64)
		##            .subscript("Apples") == Ok(12)
		##
		## expect Dict.empty()
		##            .insert("Apples", 12.U64)
		##            .subscript("Oranges") == Err(KeyNotFound)
		## ```
		subscript : Dict(k, v), k -> Try(v, [KeyNotFound])
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		subscript = |dict, key| Dict.get(dict, key)

		## Check if the dictionary has a value for a specified key.
		## ```roc
		## expect Dict.empty().insert(1234, "5678").contains(1234)
		## ```
		contains : Dict(k, _v), k -> Bool
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		contains = |dict, key| match dict {
			HashMap(data) => match dict_find(data, key) {
				Found(_) => True
				Missing(_) => False
			}
		}

		## Insert a value into the dictionary at a specified key. If the key
		## already exists, the existing value is replaced.
		## ```roc
		## expect Dict.empty()
		##            .insert("Apples", 12)
		##            .get("Apples") == Ok(12)
		## ```
		insert : Dict(k, v), k, v -> Dict(k, v)
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		insert = |dict, key, value| match dict {
			HashMap(data) => {
				match dict_find_for_insert(data, key) {
					Found({ data: next_data, entry_index, .. }) => {
						entries = list_set_unsafe(next_data.entries, entry_index, (key, value))
						HashMap({ entries, buckets: next_data.buckets, max_entries_before_grow: next_data.max_entries_before_grow, shifts: next_data.shifts })
					}
					Missing({ data: next_data, bucket_index, dist_and_fingerprint }) => {
						HashMap(
							dict_insert_absent_data(
								next_data,
								{ bucket_index, dist_and_fingerprint },
								key,
								value,
							),
						)
					}
				}
			}
		}

		## Remove a value from the dictionary for a specified key. Removal may
		## change the iteration order of the remaining key-value pairs because
		## the last pair can be moved into the removed pair's position.
		## ```roc
		## expect Dict.empty()
		##            .insert("Some", "Value")
		##            .remove("Some")
		##            .len() == 0
		## ```
		remove : Dict(k, v), k -> Dict(k, v)
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		remove = |dict, key| match dict {
			HashMap(data) => match dict_find_for_insert(data, key) {
				Found({ data: next_data, bucket_index, .. }) => HashMap(dict_remove_bucket_data(next_data, bucket_index))
				Missing({ data: next_data, .. }) => HashMap(next_data)
			}
		}

		## Returns the key-value pairs of a dictionary as a `List`.
		## ```roc
		## expect Dict.single(1, "One")
		##            .insert(2, "Two")
		##            .to_list() == [(1, "One"), (2, "Two")]
		## ```
		to_list : Dict(k, v) -> List((k, v))
		to_list = |dict| match dict {
			HashMap(data) => data.entries
		}

		## Iterate over the dictionary's key-value pairs in their current internal
		## order. This matches insertion order until an entry is removed;
		## [Dict.remove] may reorder the remaining pairs.
		## ```roc
		## expect Iter.fold(Dict.single(1, "One").insert(2, "Two").iter(), [], |acc, pair| acc.append(pair)) == [(1, "One"), (2, "Two")]
		## ```
		iter : Dict(k, v) -> Iter((k, v))
		iter = |dict| match dict {
			HashMap(data) => List.iter(data.entries)
		}

		## Iterate over the dictionary's key-value pairs in reverse current
		## internal order. This is reverse insertion order until an entry is
		## removed; [Dict.remove] may reorder the remaining pairs. Like
		## [List.iter_rev], this reads the entries in place rather than building a
		## reversed copy.
		## ```roc
		## expect Iter.fold(Dict.single(1, "One").insert(2, "Two").iter_rev(), [], |acc, pair| acc.append(pair)) == [(2, "Two"), (1, "One")]
		## ```
		iter_rev : Dict(k, v) -> Iter((k, v))
		iter_rev = |dict| match dict {
			HashMap(data) => List.iter_rev(data.entries)
		}

		## Create a `Dict` from a `List` of key-value pairs. If the list
		## contains duplicate keys, later values overwrite earlier ones.
		## ```roc
		## expect Dict.from_list([(1, "One"), (2, "Two")]) ==
		## 	Dict.single(1, "One").insert(2, "Two")
		## ```
		from_list : List((k, v)) -> Dict(k, v)
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		from_list = |list|
			List.fold(list, Dict.with_capacity(List.len(list)), |dict, (k, v)| Dict.insert(dict, k, v))

		## Create a `Dict` from an [Iter] of key-value pairs. If the iterator
		## yields duplicate keys, later values overwrite earlier ones.
		## ```roc
		## expect Dict.from_iter([(1, "One"), (2, "Two")].iter()) ==
		## 	Dict.single(1, "One").insert(2, "Two")
		## ```
		from_iter : Iter((k, v)) -> Dict(k, v)
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		from_iter = |iterator| {
			var $dict = match iterator.len_if_known {
				Ok(n) => Dict.with_capacity(n)
				Err(Unknown) => Dict.empty()
			}
			var $rest = iterator
			while Bool.True {
				match Iter.next($rest) {
					Done => {
						break
					}
					Skip({ rest }) => {
						$rest = rest
					}
					One({ item: (key, value), rest }) => {
						$dict = Dict.insert($dict, key, value)
						$rest = rest
					}
				}
			}
			$dict
		}

		## Returns the keys of a dictionary as a `List`.
		## ```roc
		## expect Dict.single(1, "One")
		##            .insert(2, "Two")
		##            .keys() == [1, 2]
		## ```
		keys : Dict(k, _v) -> List(k)
		keys = |dict| match dict {
			HashMap(data) => {
				length = List.len(data.entries)
				var $keys = List.with_capacity(length)
				var $index = 0
				while $index < length {
					(key, _) = list_get_unsafe(data.entries, $index)
					$keys = List.append($keys, key)
					$index = $index + 1
				}
				$keys
			}
		}

		## Returns the values of a dictionary as a `List`.
		## ```roc
		## expect Dict.single(1, "One")
		##            .insert(2, "Two")
		##            .values() == ["One", "Two"]
		## ```
		values : Dict(_k, v) -> List(v)
		values = |dict| match dict {
			HashMap(data) => {
				length = List.len(data.entries)
				var $values = List.with_capacity(length)
				var $index = 0
				while $index < length {
					(_, value) = list_get_unsafe(data.entries, $index)
					$values = List.append($values, value)
					$index = $index + 1
				}
				$values
			}
		}

		## Build a value by folding through each key-value pair in the
		## dictionary. Starting with a given `state` value, this runs the
		## given `step` function on each pair, using its return value as
		## the new `state`. It returns the final `state` at the end.
		## ```roc
		## expect Dict.empty()
		##            .insert("Apples", 12.U64)
		##            .insert("Oranges", 24)
		##            .fold(0, |count, _key, qty| count + qty) == 36
		## ```
		fold : Dict(k, v), state, (state, k, v -> state) -> state
		fold = |dict, init, step| match dict {
			HashMap(data) => {
				length = List.len(data.entries)
				var $state = init
				var $index = 0
				while $index < length {
					(key, value) = list_get_unsafe(data.entries, $index)
					$state = step($state, key, value)
					$index = $index + 1
				}
				$state
			}
		}

		## Same as [Dict.fold], except you can stop folding early.
		## ```roc
		## expect Dict.empty()
		##            .insert("Apples", 12.U64)
		##            .insert("Oranges", 24)
		##            .fold_until(0, |count, _key, qty| if count + qty >= 30 {
		##                Break(count + qty)
		##            } else {
		##                Continue(count + qty)
		##            }) == 36
		## ```
		fold_until : Dict(k, v), state, (state, k, v -> [Continue(state), Break(state)]) -> state
		fold_until = |dict, init, step| match dict {
			HashMap(data) => {
				length = List.len(data.entries)
				var $state = init
				var $index = 0
				while $index < length {
					(key, value) = list_get_unsafe(data.entries, $index)
					match step($state, key, value) {
						Continue(new_state) => {
							$state = new_state
						}
						Break(final_state) => {
							$state = final_state
							break
						}
					}
					$index = $index + 1
				}
				$state
			}
		}

		## Run the given function on each key-value pair of a dictionary, and
		## return a dictionary with just the pairs for which the function
		## returned `Bool.True`.
		## ```roc
		## expect Dict.empty()
		##            .insert("Alice", 17.U64)
		##            .insert("Bob", 18)
		##            .insert("Charlie", 19)
		##            .keep_if(|(_k, v)| v >= 18)
		##            .len() == 2
		## ```
		## ## Performance Details
		##
		## A unique dictionary (nothing else refers to its storage) is filtered in
		## place. It allocates nothing and keeps its capacity.
		##
		## If the dictionary is shared and every pair is kept, Roc returns the
		## original dictionary unaltered. Otherwise the result gets storage of its
		## own, sized for the pairs it had and kept rather than for any extra
		## capacity the original had reserved.
		keep_if : Dict(k, v), ((k, v) -> Bool) -> Dict(k, v)
			where [k.to_hash : k, Hasher -> Hasher]
		keep_if = |dict, predicate| match dict {
			HashMap(data) => {
				length = List.len(data.entries)
				entries = List.keep_if(data.entries, predicate)
				kept = List.len(entries)
				if kept == length {
					# Every entry kept its index, so the bucket table still
					# describes them.
					HashMap({ entries, buckets: data.buckets, max_entries_before_grow: data.max_entries_before_grow, shifts: data.shifts })
				} else {
					table = { buckets: data.buckets, max_entries_before_grow: data.max_entries_before_grow, shifts: data.shifts }
					metadata = dict_empty_table(table, kept)
					if List.is_empty(metadata.buckets) {
						Dict.empty()
					} else {
						buckets = dict_fill_buckets_from_entries(metadata.buckets, entries, metadata.shifts)
						HashMap({ entries, buckets, max_entries_before_grow: metadata.max_entries_before_grow, shifts: metadata.shifts })
					}
				}
			}
		}

		## Run the given function on each key-value pair of a dictionary, and
		## return a dictionary with just the pairs for which the function
		## returned `Bool.False`.
		## ```roc
		## expect Dict.empty()
		##            .insert("Alice", 17.U64)
		##            .insert("Bob", 18)
		##            .insert("Charlie", 19)
		##            .drop_if(|(_k, v)| v >= 18)
		##            .len() == 1
		## ```
		## ## Performance Details
		##
		## `Dict.drop_if` has the same performance characteristics as [Dict.keep_if].
		drop_if : Dict(k, v), ((k, v) -> Bool) -> Dict(k, v)
			where [k.to_hash : k, Hasher -> Hasher]
		drop_if = |dict, predicate| Dict.keep_if(dict, |pair| !predicate(pair))

		## Convert each value in the dictionary to something new, by calling a
		## conversion function on each of them which receives both the key
		## and the old value. Then return a new dictionary containing the same
		## keys and the converted values.
		## ```roc
		## expect Dict.empty()
		##            .insert("a", 1.I64)
		##            .insert("b", 2)
		##            .map(|_k, v| v * 10)
		##            == Dict.empty()
		##                   .insert("a", 10)
		##                   .insert("b", 20)
		## ```
		map : Dict(k, a), (k, a -> b) -> Dict(k, b)
		map = |dict, transform| match dict {
			HashMap(data) => {
				length = List.len(data.entries)
				var $entries = List.with_capacity(length)
				var $index = 0
				while $index < length {
					(key, value) = list_get_unsafe(data.entries, $index)
					$entries = List.append($entries, (key, transform(key, value)))
					$index = $index + 1
				}
				HashMap({ entries: $entries, buckets: data.buckets, max_entries_before_grow: data.max_entries_before_grow, shifts: data.shifts })
			}
		}

		## Like [Dict.map], except the transformation function returns a
		## dictionary. At the end, all the dictionaries are joined together
		## (using [Dict.insert_all]) into one dictionary.
		##
		## You may know a similar function named `concat_map` in other languages.
		join_map : Dict(a, b), (a, b -> Dict(x, y)) -> Dict(x, y)
			where [x.is_eq : x, x -> Bool, x.to_hash : x, Hasher -> Hasher]
		join_map = |dict, transform| {
			entries = Dict.to_list(dict)
			length = List.len(entries)
			var $acc = Dict.empty()
			var $index = 0
			while $index < length {
				(k, v) = list_get_unsafe(entries, $index)
				$acc = Dict.insert_all($acc, transform(k, v))
				$index = $index + 1
			}
			$acc
		}

		## Combine two dictionaries by keeping the
		## [union](https://en.wikipedia.org/wiki/Union_(set_theory)) of all the
		## key-value pairs. Where the same key is present in both dictionaries,
		## the value from the second input is kept.
		## ```roc
		## expect {
		## 	first = Dict.single(1, "Not Me").insert(2, "And Me")
		## 	second = Dict.single(1, "Keep Me").insert(3, "Me Too")
		## 	expected = Dict.single(1, "Keep Me").insert(2, "And Me").insert(3, "Me Too")
		## 	Dict.is_eq(Dict.insert_all(first, second), expected)
		## }
		## ```
		insert_all : Dict(k, v), Dict(k, v) -> Dict(k, v)
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		insert_all = |xs, ys| {
			var $acc = Dict.reserve(xs, Dict.len(ys))
			entries = Dict.to_list(ys)
			length = List.len(entries)
			var $index = 0
			while $index < length {
				(k, v) = list_get_unsafe(entries, $index)
				$acc = Dict.insert($acc, k, v)
				$index = $index + 1
			}
			$acc
		}

		## Combine two dictionaries by keeping the
		## [intersection](https://en.wikipedia.org/wiki/Intersection_(set_theory))
		## of all the key-value pairs. Only pairs where the key exists in both
		## dictionaries and the values are equal are kept.
		## ```roc
		## expect {
		## 	first = Dict.single(1, "Keep Me").insert(2, "And Me").insert(3, "Not this one")
		## 	second = Dict.single(1, "Keep Me").insert(2, "And Me").insert(3, "Different")
		## 	expected = Dict.single(1, "Keep Me").insert(2, "And Me")
		##
		## 	Dict.is_eq(Dict.keep_shared(first, second), expected)
		## }
		## ```
		keep_shared : Dict(k, v), Dict(k, v) -> Dict(k, v)
			where [
				k.is_eq : k, k -> Bool,
				k.to_hash : k, Hasher -> Hasher,
				v.is_eq : v, v -> Bool,
			]
		keep_shared = |xs, ys| {
			var $acc = Dict.with_capacity(Dict.len(xs))
			entries = Dict.to_list(xs)
			length = List.len(entries)
			var $index = 0
			while $index < length {
				(k, v) = list_get_unsafe(entries, $index)
				match Dict.get(ys, k) {
					Try.Ok(yv) => if yv == v {
						$acc = Dict.insert($acc, k, v)
					}
					Try.Err(_) => {}
				}
				$index = $index + 1
			}
			$acc
		}

		## Remove the key-value pairs in the first input whose keys are also in
		## the second using the
		## [set difference](https://en.wikipedia.org/wiki/Complement_(set_theory)#Relative_complement).
		## ```roc
		## expect {
		## 	first = Dict.single(1, "Keep Me").insert(2, "And Me").insert(3, "Remove Me")
		## 	second = Dict.single(3, "Remove Me").insert(4, "I do nothing...")
		## 	expected = Dict.single(1, "Keep Me").insert(2, "And Me")
		##
		## 	Dict.is_eq(Dict.remove_all(first, second), expected)
		## }
		## ```
		remove_all : Dict(k, v), Dict(k, _w) -> Dict(k, v)
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		remove_all = |xs, ys| {
			var $acc = xs
			entries = Dict.to_list(ys)
			length = List.len(entries)
			var $index = 0
			while $index < length {
				(k, _) = list_get_unsafe(entries, $index)
				$acc = Dict.remove($acc, k)
				$index = $index + 1
			}
			$acc
		}

		## Insert, update or remove a value for a specified key. This is more efficient
		## than doing a `Dict.get` and then a `Dict.insert` call.
		##
		## The provided function receives:
		## - `Ok(value)` if the key is currently in the dictionary.
		## - `Err(Missing)` if the key is not currently in the dictionary.
		##
		## It should return:
		## - `Ok(new_value)` to insert or update the value at the key.
		## - `Err(Missing)` to remove the key (or leave it absent).
		## ```roc
		## alter = |possible_value| match possible_value {
		## 	Err(Missing) => Ok(Bool.False)
		## 	Ok(value) => if (value) Err(Missing) else Ok(Bool.True)
		## }
		##
		## expect Dict.is_eq(
		## 	Dict.update(Dict.empty(), "a", alter),
		## 	Dict.single("a", Bool.False),
		## )
		## ```
		update : Dict(k, v), k, (Try(v, [Missing]) -> Try(v, [Missing])) -> Dict(k, v)
			where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
		update = |dict, key, alter| match dict {
			HashMap(data) => match dict_find_for_insert(data, key) {
				Found({ data: next_data, bucket_index, entry_index }) => {
					# A uniquely owned entries list hands the present value to `alter`
					# by moving its entry out of the slot, as `List.update` does, so
					# `alter` can mutate a refcounted value in place. A shared list
					# reads the value and leaves the original entries unchanged.
					prepared = list_map_prepare_reuse(next_data.entries)
					unique = list_owned_unique(prepared)
					(_, found_value) = match unique {
						1 => list_move_out_unsafe(prepared, entry_index)
						_ => list_get_unsafe(prepared, entry_index)
					}
					match alter(Try.Ok(found_value)) {
						Try.Ok(new_value) => {
							entries = match unique {
								1 => list_move_in_unsafe(prepared, entry_index, (key, new_value))
								_ => list_set_unsafe(prepared, entry_index, (key, new_value))
							}
							HashMap({ entries, buckets: next_data.buckets, max_entries_before_grow: next_data.max_entries_before_grow, shifts: next_data.shifts })
						}
						Try.Err(Missing) => {
							prepared_data = { entries: prepared, buckets: next_data.buckets, max_entries_before_grow: next_data.max_entries_before_grow, shifts: next_data.shifts }
							match unique {
								1 => HashMap(dict_remove_vacated_bucket_data(prepared_data, bucket_index))
								_ => HashMap(dict_remove_bucket_data(prepared_data, bucket_index))
							}
						}
					}
				}
				Missing({ data: next_data, bucket_index, dist_and_fingerprint }) =>
					match alter(Try.Err(Missing)) {
						Try.Ok(new_value) => HashMap(dict_insert_absent_data(next_data, { bucket_index, dist_and_fingerprint }, key, new_value))
						Try.Err(Missing) => HashMap(next_data)
					}
			}
		}
	}

	Set(item) :: Dict(item, {}).{
		parser_for : _
		encoder_for : _

		## Returns `Bool.True` if the two sets contain the same values, and `Bool.False` otherwise.
		is_eq : Set(a), Set(a) -> Bool
			where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
		is_eq = |Set.(a), Set.(b)| Dict.is_eq(a, b)

		## Feed a [Set] into a [Hasher]. The hash is independent of insertion order.
		to_hash : Set(a), Hasher -> Hasher
			where [a.to_hash : a, Hasher -> Hasher]
		to_hash = |set, hasher| match set {
			Set.(dict) => {
				entries = Dict.to_list(dict)
				length = List.len(entries)
				var $item_hashes = 0
				var $index = 0

				while $index < length {
					(item, _) = list_get_unsafe(entries, $index)
					item_hash = hasher_finish(item.to_hash(hasher))
					$item_hashes = combine_unordered_hashes($item_hashes, item_hash)
					$index = $index + 1
				}

				Hasher.write_u64(Hasher.write_u64(hasher, Dict.len(dict)), $item_hashes)
			}
		}

		## Returns a human-readable representation of a [Set], with items rendered
		## using [Str.inspect].
		## ```roc
		## expect Str.inspect(Set.from_list([1.I64, 2, 3])) == "Set.from_list([1, 2, 3])"
		## ```
		to_inspect : Set(a) -> Str
		to_inspect = |set| "Set.from_list(${Str.inspect(set.to_list())})"

		## Creates a new empty `Set`.
		empty : () -> Set(_item)
		empty = || Set.(Dict.empty())

		## Creates a new `Set` with a single value.
		## ```roc
		## Set.single(42.I64)
		## ```
		single : item -> Set(item)
			where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
		single = |item| Set.(Dict.single(item, {}))

		## Counts the number of values in a given `Set`.
		## ```roc
		## expect Set.single(42).len() == 1
		## ```
		len : Set(_item) -> U64
		len = |Set.(dict)| Dict.len(dict)

		## Check if the set is empty.
		is_empty : Set(_item) -> Bool
		is_empty = |Set.(dict)| Dict.is_empty(dict)

		## Test if a value is in the `Set`.
		contains : Set(a), a -> Bool
			where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
		contains = |Set.(dict), item| Dict.contains(dict, item)

		## Insert a value into a `Set`. An equal value already present is retained.
		insert : Set(a), a -> Set(a)
			where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
		insert = |set, item| match set {
			Set.(HashMap(data)) => match dict_find(data, item) {
				Found(_) => set
				Missing(missing) => Set.(HashMap(dict_insert_absent_data(data, missing, item, {})))
			}
		}

		## Removes the value from the given `Set`. May reorder the remaining values
		## by moving the last value into the removed value's position.
		remove : Set(a), a -> Set(a)
			where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
		remove = |Set.(dict), item| Set.(Dict.remove(dict, item))

		## Retrieve the values in a `Set` as a `List`.
		to_list : Set(a) -> List(a)
		to_list = |Set.(dict)| Dict.keys(dict)

		## Build a value by folding through each value in the set. Starting with
		## a given `state` value, this runs the given `step` function on each
		## value, using its return value as the new `state`. It returns the final
		## `state` at the end.
		## ```roc
		## expect Set.from_list([1, 2, 3.U64]).fold(0, |sum, item| sum + item) == 6
		##
		## expect Set.empty().fold(0, |sum, item| sum + item) == 0.U64
		## ```
		fold : Set(a), state, (state, a -> state) -> state
		fold = |Set.(dict), init, step| Dict.fold(dict, init, |state, item, _| step(state, item))

		## Iterate over the set's values without allocating a list of keys.
		## New values are appended, and inserting an existing value preserves its
		## position. [Set.remove] may reorder the remaining values.
		iter : Set(a) -> Iter(a)
		iter = |Set.(dict)| Iter.map(Dict.iter(dict), |(item, _)| item)

		## Iterate in reverse of [Set.iter]'s order without allocating a reversed list.
		iter_rev : Set(a) -> Iter(a)
		iter_rev = |Set.(dict)| Iter.map(Dict.iter_rev(dict), |(item, _)| item)

		## Create a `Set` from a `List` of values.
		from_list : List(a) -> Set(a)
			where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
		from_list = |list| List.fold(list, Set.with_capacity(List.len(list)), |set, item| Set.insert(set, item))

		## Run the given function on each item in the `Set`, and return
		## a `Set` with just the items for which the function returned `Bool.True`.
		## ```roc
		## expect Set.from_list([1, 2, 3, 4]).keep_if(|num| num > 2) == Set.from_list([3, 4])
		## ```
		keep_if : Set(a), (a -> Bool) -> Set(a)
			where [a.to_hash : a, Hasher -> Hasher]
		keep_if = |Set.(dict), predicate| Set.(Dict.keep_if(dict, |(item, _)| predicate(item)))

		## Run the given function on each item in the `Set`, and return
		## a `Set` with just the items for which the function returned `Bool.False`.
		## ```roc
		## expect Set.from_list([1, 2, 3, 4]).drop_if(|num| num > 2) == Set.from_list([1, 2])
		## ```
		drop_if : Set(a), (a -> Bool) -> Set(a)
			where [a.to_hash : a, Hasher -> Hasher]
		drop_if = |set, predicate| Set.keep_if(set, |item| !predicate(item))

		## Combine two `Set`s by keeping the
		## [union](https://en.wikipedia.org/wiki/Union_(set_theory))
		## of all the values.
		## ```roc
		## expect {
		## 	  a = Set.from_list([1, 2, 3])
		## 	  b = Set.from_list([3, 4, 5])
		## 	  Set.union(a, b) == Set.from_list([1, 2, 3, 4, 5])
		## }
		## ```
		union : Set(a), Set(a) -> Set(a)
			where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
		union = |set_a, set_b| Set.fold(set_b, set_a, |acc, item| Set.insert(acc, item))

		## Combine two `Set`s by keeping the
		## [intersection](https://en.wikipedia.org/wiki/Intersection_(set_theory))
		## of all the values.
		## ```roc
		## expect {
		## 	  a = Set.from_list([1, 2, 3])
		## 	  b = Set.from_list([2, 3, 4])
		## 	  Set.intersection(a, b) == Set.from_list([2, 3])
		## }
		## ```
		intersection : Set(a), Set(a) -> Set(a)
			where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
		intersection = |set_a, set_b| Set.keep_if(set_a, |item| Set.contains(set_b, item))

		## Remove the values in the first `Set` that are also in the second `Set`
		## using the [set difference](https://en.wikipedia.org/wiki/Complement_(set_theory)#Relative_complement).
		## ```roc
		## expect {
		## 	a = Set.from_list([1, 2, 3])
		## 	b = Set.from_list([2, 3, 4])
		## 	Set.difference(a, b) == Set.from_list([1])
		## }
		## ```
		difference : Set(a), Set(a) -> Set(a)
			where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
		difference = |set_a, set_b| Set.drop_if(set_a, |item| Set.contains(set_b, item))

		## Convert each value in the set to something new, by calling a conversion
		## function on each of them. Then return a new set containing the unique
		## converted values.
		## ```roc
		## expect Set.from_list([1, 2, 3]).map(|n| n * 2) == Set.from_list([2, 4, 6])
		##
		## # Duplicates in the mapped output are collapsed—the result is a Set.
		## expect Set.from_list([1, -1, 2, -2]).map(|n| n * n) == Set.from_list([1, 4])
		## ```
		map : Set(a), (a -> b) -> Set(b)
			where [b.is_eq : b, b -> Bool, b.to_hash : b, Hasher -> Hasher]
		map = |set, transform| Set.fold(set, Set.empty(), |acc, item| Set.insert(acc, transform(item)))

		## Creates an empty set with room for at least the requested number of values.
		with_capacity : U64 -> Set(_item)
		with_capacity = |requested| Set.(Dict.with_capacity(requested))

		## Returns the number of values the set can hold before growing: inserting
		## new values until it holds this many reallocates neither its storage nor
		## its hash table.
		capacity : Set(_item) -> U64
		capacity = |Set.(dict)| Dict.capacity(dict)

		## Ensures room for at least this many additional values.
		reserve : Set(item), U64 -> Set(item)
			where [item.to_hash : item, Hasher -> Hasher]
		reserve = |Set.(dict), additional| Set.(Dict.reserve(dict, additional))

		## Reduces unused capacity while retaining every value.
		release_excess_capacity : Set(item) -> Set(item)
			where [item.to_hash : item, Hasher -> Hasher]
		release_excess_capacity = |Set.(dict)| Set.(Dict.release_excess_capacity(dict))

		## Removes every value.
		##
		## A unique set (nothing else refers to its storage) is cleared in place
		## and keeps its allocations, so its capacity is unchanged and refilling
		## it does not allocate. A set built at compile time clears to a new empty
		## set with that set's capacity.
		##
		## A set that shares its values with another reference clears to an empty
		## set with a capacity of 0 without allocating. The other reference's
		## values are left alone.
		clear : Set(item) -> Set(item)
		clear = |Set.(dict)| Set.(Dict.clear(dict))

		## Alias for [Set.contains].
		subscript : Set(item), item -> Bool
			where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
		subscript = |set, item| Set.contains(set, item)

		## Creates a set from an iterator, retaining the first position of each value.
		## Uses the iterator's known length to reserve storage when available.
		from_iter : Iter(item) -> Set(item)
			where [item.is_eq : item, item -> Bool, item.to_hash : item, Hasher -> Hasher]
		from_iter = |iterator| {
			initial = match iterator.len_if_known {
				Ok(n) => Set.with_capacity(n)
				Err(Unknown) => Set.empty()
			}
			Iter.fold(iterator, initial, |set, item| Set.insert(set, item))
		}

		## Folds values in iteration order, stopping immediately on `Break(state)`.
		## Returns the initial state when the set is empty.
		fold_until : Set(item), state, (state, item -> [Continue(state), Break(state)]) -> state
		fold_until = |Set.(dict), init, step| Dict.fold_until(dict, init, |state, item, _| step(state, item))

		## Transforms each value into a set and combines the results, removing duplicates.
		join_map : Set(a), (a -> Set(b)) -> Set(b)
			where [b.is_eq : b, b -> Bool, b.to_hash : b, Hasher -> Hasher]
		join_map = |set, transform| Set.fold(set, Set.empty(), |acc, item| Set.union(acc, transform(item)))
	}

	Num :: {}.{

		# The result of the compiler's numeric comparison (design.md "Builtins
		# Build Their Own Tag Unions"). A nominal union, so its tags' runtime
		# order is this declaration's own; `order_relative_to` converts it in
		# Roc.
		RawOrder := [After, Before, Same]

		## A reusable numeric range description. Range syntax constructs one of these
		## values; call [Range.iter] to iterate it, or use it directly in a `for` loop.
		##
		## `lower` anchors the range's members even when `direction` is `From`. The
		## `upper_bound` therefore always applies to `upper`, and [Range.step_by]
		## replaces `step` rather than composing it with the previous step.
		Range(num) :: {
			lower : num,
			upper : num,
			step : num,
			upper_bound : [Exclusive, Inclusive],
			direction : [To, From],
			len_if_known : Try(U64, [Unknown]),
		}.{

			## Construct a range description for a builtin or third-party numeric type.
			## An `Ok` length must be the exact number of values the range will yield.
			custom : {
				lower : num,
				upper : num,
				step : num,
				upper_bound : [Exclusive, Inclusive],
				direction : [To, From],
				len_if_known : Try(U64, [Unknown]),
			} -> Range(num)
			custom = |config|
				Range.{
					lower: config.lower,
					upper: config.upper,
					step: config.step,
					upper_bound: config.upper_bound,
					direction: config.direction,
					len_if_known: config.len_if_known,
				}

			## Return the exact range length when it fits in a [U64].
			len_if_known : Range(num) -> Try(U64, [Unknown])
			len_if_known = |Range.{ len_if_known: known_len, .. }| known_len

			## Replace this range's absolute step. The new step is expressed in the
			## range's numeric type so third-party numbers need no [U64] conversion.
			step_by : Range(num), num -> Range(num)
				where [num.range_len_if_known : num, num, num, [Exclusive, Inclusive] -> Try(U64, [Unknown])]
			step_by = |Range.{ lower, upper, upper_bound, direction, .. }, new_step|
				Range.{
					lower,
					upper,
					step: new_step,
					upper_bound,
					direction,
					len_if_known: lower.range_len_if_known(upper, new_step, upper_bound),
				}

			## Iterate this range in its stored direction.
			iter : Range(num) -> Iter(num)
				where [num.range_iter : num, num, num, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(num)]
			iter = |Range.{ lower, upper, step, upper_bound, direction, len_if_known: known_len }|
				lower.range_iter(upper, step, upper_bound, direction, known_len)

			## Iterate this range in the opposite direction. Reversal reconstructs the
			## corresponding range through the numeric type's `_to`/`_from` methods,
			## which means a type can support forward ranges without claiming that its
			## ranges are exactly reversible.
			iter_rev : Range(num) -> Iter(num)
				where [
					num.range_exclusive_to : num, num -> Range(num),
					num.range_inclusive_to : num, num -> Range(num),
					num.range_exclusive_from : num, num -> Range(num),
					num.range_inclusive_from : num, num -> Range(num),
					num.range_len_if_known : num, num, num, [Exclusive, Inclusive] -> Try(U64, [Unknown]),
					num.range_iter : num, num, num, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(num),
				]
			iter_rev = |Range.{ lower, upper, step, upper_bound, direction, .. }| {
				reversed = match (direction, upper_bound) {
					(To, Exclusive) => upper.range_exclusive_from(lower)
					(To, Inclusive) => upper.range_inclusive_from(lower)
					(From, Exclusive) => lower.range_exclusive_to(upper)
					(From, Inclusive) => lower.range_inclusive_to(upper)
				}

				Range.iter(Range.step_by(reversed, step))
			}
		}

		Numeral :: [
			Literal(
				{ # TODO get rid of this wrapper once we have nominal records"
					# True iff there was a minus sign in front of the literal
					is_negative : Bool,
					# Base-256 digits before and after the decimal point, with any underscores
					# removed from the source code.
					#
					# Example: If I write "0356.5170" in the source file, that will be:
					# - [1, 100] before the pt, because in base-256, 356 = (1 * 256^1) + (100 * 256^0)
					# - [20, 50] after the pt, because in base-256, 5170 = (20 * 256^1) + (50 * 256^0)
					#
					# This design compactly represents the digits without wasting any memory
					# (because base-256 stores each digit using every single bit of the U8), and also
					# allows arbitrary digit length so that userspace custom number types can work with
					# arbitrarily long number literals as long as the number types can support them.
					digits_before_pt : List(U8),
					digits_after_pt : List(U8),
					digits_after_pt_count : U64,
				},
			),
		].{
			is_negative : Numeral -> Bool
			is_negative = |self| match self {
				# TODO make this a nominal record once we have those
				Literal({ is_negative: neg, digits_before_pt: _, digits_after_pt: _, digits_after_pt_count: _ }) => neg
			}

			digits_before_pt : Numeral -> List(U8)
			digits_before_pt = |self| match self {
				Literal({ is_negative: _, digits_before_pt: digits, digits_after_pt: _, digits_after_pt_count: _ }) => digits
			}

			digits_after_pt : Numeral -> List(U8)
			digits_after_pt = |self| match self {
				Literal({ is_negative: _, digits_before_pt: _, digits_after_pt: digits, digits_after_pt_count: _ }) => digits
			}

			digits_after_pt_count : Numeral -> U64
			digits_after_pt_count = |self| match self {
				Literal({ is_negative: _, digits_before_pt: _, digits_after_pt: _, digits_after_pt_count: count }) => count
			}
		}

		U8 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [U8] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect U8.default() == 0
			## ```
			default : () -> U8
			default = || 0

			## The highest value representable by a [U8], which is `255`.
			## ```roc
			## expect U8.highest == 255
			## ```
			highest : U8
			highest = 255

			## The lowest value representable by a [U8], which is `0`.
			## ```roc
			## expect U8.lowest == 0
			## ```
			lowest : U8
			lowest = 0

			## Convert a [U8] to its decimal string representation.
			## ```roc
			## expect U8.to_str(42) == "42"
			## ```
			to_str : U8 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect U8.is_zero(0)
			##
			## expect !U8.is_zero(7)
			## ```
			is_zero : U8 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect U8.is_eq(3, 3)
			##
			## expect !U8.is_eq(3, 4)
			## ```
			is_eq : U8, U8 -> Bool

			## Feed a [U8] into a [Hasher].
			to_hash : U8, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_u8(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect U8.is_gt(5, 3)
			##
			## expect !U8.is_gt(3, 3)
			## ```

			is_gt : U8, U8 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect U8.is_gte(3, 3)
			##
			## expect !U8.is_gte(2, 3)
			## ```
			is_gte : U8, U8 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect U8.is_lt(3, 5)
			##
			## expect !U8.is_lt(3, 3)
			## ```
			is_lt : U8, U8 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect U8.is_lte(3, 3)
			##
			## expect !U8.is_lte(5, 3)
			## ```
			is_lte : U8, U8 -> Bool

			## Compare two [U8] values and return their ordering.
			## ```roc
			## expect U8.order_relative_to(1, 2) == Before
			##
			## expect U8.order_relative_to(2, 2) == Same
			##
			## expect U8.order_relative_to(3, 2) == After
			## ```
			order_relative_to : U8, U8 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(u8_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect U8.is_even(4)
			##
			## expect !U8.is_even(5)
			## ```
			is_even : U8 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect U8.is_odd(5)
			##
			## expect !U8.is_odd(4)
			## ```
			is_odd : U8 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect U8.is_multiple_of(12, 3)
			##
			## expect U8.is_multiple_of(0, 0)
			##
			## expect !U8.is_multiple_of(5, 0)
			## ```
			is_multiple_of : U8, U8 -> Bool
			is_multiple_of = |value, divisor| unsigned_is_multiple_of(0, value, divisor)

			## Returns the greater of two [U8] values.
			## ```roc
			## expect U8.max(5, 3) == 5
			## ```
			max : U8, U8 -> U8
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [U8] values.
			## ```roc
			## expect U8.min(5, 3) == 3
			## ```
			min : U8, U8 -> U8
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Add two [U8] values.
			## ```roc
			## expect U8.plus(2, 3) == 5
			## ```
			plus : U8, U8 -> U8

			## Add two [U8] values, wrapping on overflow.
			## ```roc
			## expect U8.plus_wrap(U8.highest, 1) == 0
			## ```
			plus_wrap : U8, U8 -> U8

			## Return `Bool.True` if adding these values would overflow a [U8].
			plus_overflows : U8, U8 -> Bool

			## Add two [U8] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in a [U8].
			plus_try : U8, U8 -> Try(U8, [Overflow])
			plus_try = |a, b| unsigned_plus_try(a, b)

			range_len_if_known : U8, U8, U8, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step == 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u64(lower.abs_diff(upper).to_u64(), step.to_u64(), upper_bound)
				}

			range_iter : U8, U8, U8, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(U8)
			range_iter = range_iter_standard

			range_exclusive_to : U8, U8 -> Range(U8)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : U8, U8 -> Range(U8)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : U8, U8 -> Range(U8)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : U8, U8 -> Range(U8)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [U8] values, saturating at [U8.highest] on overflow rather than wrapping around.
			## ```roc
			## expect U8.plus_saturated(U8.highest, 1) == U8.highest
			##
			## expect U8.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : U8, U8 -> U8
			plus_saturated = |a, b| unsigned_plus_saturated(U8.highest, a, b)

			## Subtract the second [U8] from the first.
			## ```roc
			## expect U8.minus(5, 3) == 2
			## ```
			minus : U8, U8 -> U8

			## Subtract the second [U8] from the first, wrapping on overflow.
			## ```roc
			## expect U8.minus_wrap(0, 1) == U8.highest
			## ```
			minus_wrap : U8, U8 -> U8

			## Return `Bool.True` if subtracting these values would overflow a [U8].
			minus_overflows : U8, U8 -> Bool

			## Subtract the second [U8] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in a [U8].
			minus_try : U8, U8 -> Try(U8, [Overflow])
			minus_try = |a, b| unsigned_minus_try(a, b)

			## Subtract the second [U8] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect U8.minus_saturated(0, 1) == 0
			##
			## expect U8.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : U8, U8 -> U8
			minus_saturated = |a, b| unsigned_minus_saturated(0, a, b)

			## Multiply two [U8] values.
			## ```roc
			## expect U8.times(4, 3) == 12
			## ```
			times : U8, U8 -> U8

			## Multiply two [U8] values, wrapping on overflow.
			## ```roc
			## expect U8.times_wrap(U8.highest, 2) == U8.highest - 1
			## ```
			times_wrap : U8, U8 -> U8

			## Return `Bool.True` if multiplying these values would overflow a [U8].
			times_overflows : U8, U8 -> Bool

			## Multiply two [U8] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in a [U8].
			times_try : U8, U8 -> Try(U8, [Overflow])
			times_try = |a, b| unsigned_times_try(a, b)

			## Multiply two [U8] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect U8.times_saturated(U8.highest, 2) == U8.highest
			##
			## expect U8.times_saturated(4, 3) == 12
			## ```
			times_saturated : U8, U8 -> U8
			times_saturated = |a, b| unsigned_times_saturated(U8.highest, a, b)

			## Raise the first [U8] value to the power of the second.
			## Crashes if the exact result does not fit in [U8].
			## ```roc
			## expect U8.pow(2, 3) == 8
			##
			## expect U8.pow(5, 0) == 1
			## ```
			pow : U8, U8 -> U8
			pow = |base, exponent|
				match U8.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
				}

			## Raise the first [U8] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect U8.pow_try(2, 3) == Ok(8)
			##
			## expect U8.pow_try(U8.highest, 2) == Err(Overflow)
			## ```
			pow_try : U8, U8 -> Try(U8, [Overflow])
			pow_try = |base, exponent| unsigned_pow_try(U8.highest, 0, 1, 2, base, exponent)

			## Divide the first [U8] by the second, discarding any remainder. Crashes if the second [U8] is zero.
			## ```roc
			## expect U8.div_by(10, 2) == 5
			##
			## expect U8.div_by(11, 2) == 5
			## ```
			div_by : U8, U8 -> U8

			## Divide the first [U8] by the second, returning `Err(DivByZero)`
			## instead of crashing if the divisor is zero.
			div_try : U8, U8 -> Try(U8, [DivByZero])
			div_try = |a, b| unsigned_div_try(0, a, b)

			## Divide the first [U8] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [U8].
			## ```roc
			## expect U8.div_ceil_by(7, 2) == 4
			##
			## expect U8.div_ceil_by(8, 2) == 4
			## ```
			div_ceil_by : U8, U8 -> U8
			div_ceil_by = |a, b|
				match U8.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
				}

			## Divide the first [U8] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect U8.div_ceil_try(7, 2) == Ok(4)
			##
			## expect U8.div_ceil_try(1, 0) == Err(DivByZero)
			## ```
			div_ceil_try : U8, U8 -> Try(U8, [DivByZero])
			div_ceil_try = |a, b| unsigned_div_ceil_try(0, 1, a, b)

			## Divide the first [U8] by the second, rounding the result toward negative infinity.
			## For unsigned integers this behaves the same as [U8.div_by].
			## ```roc
			## expect U8.div_floor_by(7, 2) == 3
			## ```
			div_floor_by : U8, U8 -> U8
			div_floor_by = |a, b| U8.div_by(a, b)

			## Divide the first [U8] by the second, truncating down (toward zero). For unsigned
			## integers this behaves the same as [U8.div_by].
			## ```roc
			## expect U8.div_trunc_by(7, 2) == 3
			## ```
			div_trunc_by : U8, U8 -> U8

			## Return the remainder of dividing the first [U8] by the second.
			## ```roc
			## expect U8.rem_by(7, 3) == 1
			## ```
			rem_by : U8, U8 -> U8

			## Return the modulus of the first [U8] by the second. The modulus is the
			## remainder left after dividing one number by another, and is always in
			## the range `0` up to (but not including) the divisor. For unsigned
			## integers this behaves the same as [U8.rem_by].
			## ```roc
			## expect U8.mod_by(7, 3) == 1
			## ```
			mod_by : U8, U8 -> U8

			## Return the absolute difference between two [U8] values.
			## ```roc
			## expect U8.abs_diff(2, 5) == 3
			##
			## expect U8.abs_diff(5, 2) == 3
			## ```
			abs_diff : U8, U8 -> U8

			## Shift the bits of a [U8] to the left by the given number of positions.
			## Bits shifted past the most significant bit are discarded, and zeros
			## are shifted in on the right. Each left shift by one is equivalent to
			## multiplying by 2 (modulo 256).
			## The count is taken modulo 8, so shifting by 8 leaves the value unchanged and shifting by 9 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect U8.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect U8.shl_wrap(0b0000_0001, 8) == 0b0000_0001
			## ```
			shl_wrap : U8, U8 -> U8

			## Shift the bits of a [U8] to the right by the given number of positions.
			## Bits shifted past the least significant bit are discarded, and zeros
			## are shifted in on the left. Each right shift by one is equivalent to
			## integer division by 2. For unsigned integers this behaves the same as
			## [U8.shr_zf_wrap].
			## The count is taken modulo 8, so shifting by 8 leaves the value unchanged and shifting by 9 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U8.shr_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U8.shr_wrap(0b0010_0000, 8) == 0b0010_0000
			## ```
			shr_wrap : U8, U8 -> U8

			## Shift the bits of a [U8] to the right by the given number of positions,
			## filling the vacated high bits with zeros ("zero-fill"). For unsigned
			## integers this behaves the same as [U8.shr_wrap].
			## The count is taken modulo 8, so shifting by 8 leaves the value unchanged and shifting by 9 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U8.shr_zf_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U8.shr_zf_wrap(0b0010_0000, 8) == 0b0010_0000
			## ```
			shr_zf_wrap : U8, U8 -> U8

			## Returns the bitwise AND of two [U8] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect U8.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			## ```
			bitwise_and : U8, U8 -> U8

			## Returns the bitwise OR of two [U8] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect U8.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			## ```
			bitwise_or : U8, U8 -> U8

			## Returns the bitwise XOR of two [U8] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect U8.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			## ```
			bitwise_xor : U8, U8 -> U8

			## Returns the bitwise NOT of a [U8] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b1111_1010 == 250
			## expect U8.bitwise_not(0b0000_0101) == 0b1111_1010
			## ```
			bitwise_not : U8 -> U8

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # 0b0000_0001 == 1
			## expect U8.count_leading_zero_bits(0b0000_0001) == 7
			##
			## # 0b0000_0000 == 0
			## expect U8.count_leading_zero_bits(0b0000_0000) == 8
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : U8 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # 0b0000_1000 == 8
			## expect U8.count_trailing_zero_bits(0b0000_1000) == 3
			##
			## # 0b0000_0000 == 0
			## expect U8.count_trailing_zero_bits(0b0000_0000) == 8
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : U8 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # 0b0000_1011 == 11
			## expect U8.count_one_bits(0b0000_1011) == 3
			##
			## # 0b0000_0000 == 0
			## expect U8.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : U8 -> U8

			## Build a [U8] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in a
			## [U8] (`0` to `255`), or if any item is not a valid digit.
			## ```roc
			## expect U8.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(U8, [OutOfRange])
			from_int_digits = |digits| u8_from_int_digits(digits)

			## Convert a numeric literal into a [U8]. This is the hook the
			## compiler uses when a literal is given type [U8]; most code should
			## parse user text with [U8.from_str] instead.
			from_numeral : Numeral -> Try(U8, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| u8_from_str(str))

			## Parse a [U8] from a [Str]. Returns `Err(BadNumStr)` if the string is
			## not a valid non-negative integer, or if the parsed value does not fit
			## in a [U8] (`0` to `255`).
			## ```roc
			## expect U8.from_str("42") == Ok(42)
			##
			## expect U8.from_str("-1") == Err(BadNumStr)
			## ```
			from_str : Str -> Try(U8, [BadNumStr])
			from_str = |str| u8_from_str(str)

			## Parse a [U8] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [U8.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [U8], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect U8.from_str_prefix("42,rest") == Ok({ value: 42, rest: ",rest" })
			##
			## expect U8.from_str_prefix("300,") == Err(OutOfRange)
			##
			## expect U8.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : U8, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = u8_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [U8] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [U8.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect U8.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			##
			## expect U8.from_utf8_prefix([0x33, 0x30, 0x30]) == Err(OutOfRange)
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : U8, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = u8_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Iterator of integers beginning with this `U8` and ending with the other `U8`.
			## (Use [U8.until] instead to end with the other `U8` minus one.)
			## Returns an empty iterator if this `U8` is greater than the other.
			## ```roc
			## expect Iter.fold(U8.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(U8.to(3, 3), [], |acc, item| acc.append(item)) == [3]
			##
			## expect Iter.fold(U8.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : U8, U8 -> Iter(U8)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						Ok(U8.to_u64(end) - U8.to_u64(start) + 1)
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match U8.plus_try(start, 1) {
										Ok(next) => if next <= end {
											U8.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `U8` and ending with the other `U8` minus one.
			## (Use [U8.to] instead to end with the other `U8` exactly, instead of minus one.)
			## Returns an empty iterator if this `U8` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(U8.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(U8.until(3, 3), [], |acc, item| acc.append(item)) == []
			##
			## expect Iter.fold(U8.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : U8, U8 -> Iter(U8)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						Ok(U8.to_u64(end) - U8.to_u64(start))
					},
					|current|
						if current < end {
							match U8.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			# Conversions to signed integers (I8 is lossy, others are safe)

			## Convert a [U8] to an [I8], wrapping on overflow. Values from `0` to
			## `127` are preserved; values from `128` to `255` wrap into the negative
			## range `-128` to `-1` (two's complement reinterpretation of the bits).
			## ```roc
			## expect U8.to_i8_wrap(42) == 42
			##
			## expect U8.to_i8_wrap(200) == -56
			## ```
			to_i8_wrap : U8 -> I8

			## Convert a [U8] to an [I8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `127` succeed; values from `128` to
			## `255` return `Err(OutOfRange)`.
			## ```roc
			## expect U8.to_i8_try(42) == Ok(42)
			##
			## expect U8.to_i8_try(200) == Err(OutOfRange)
			## ```
			to_i8_try : U8 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range(u8_to_i8_try_raw(num))

			## Convert a [U8] to an [I16]. This widening conversion preserves
			## every [U8] value exactly.
			to_i16 : U8 -> I16

			## Convert a [U8] to an [I32]. This widening conversion preserves
			## every [U8] value exactly.
			to_i32 : U8 -> I32

			## Convert a [U8] to an [I64]. This widening conversion preserves
			## every [U8] value exactly.
			to_i64 : U8 -> I64

			## Convert a [U8] to an [I128]. This widening conversion preserves
			## every [U8] value exactly.
			to_i128 : U8 -> I128

			## No-op: leave a [U8] unchanged as a [U8].
			to_u8 : U8 -> U8
			to_u8 = |self| self

			## Leave a [U8] unchanged as a [U8]. Always succeeds.
			to_u8_try : U8 -> Try(U8, _never_fails)
			to_u8_try = |self| Ok(self)

			## No-op: leave a [U8] unchanged as a [U8].
			to_u8_wrap : U8 -> U8
			to_u8_wrap = |self| self

			# Conversions to unsigned integers (all safe widening)
			## Convert a [U8] to a [U16]. This widening conversion preserves
			## every [U8] value exactly.
			to_u16 : U8 -> U16

			## Convert a [U8] to a [U32]. This widening conversion preserves
			## every [U8] value exactly.
			to_u32 : U8 -> U32

			## Convert a [U8] to a [U64]. This widening conversion preserves
			## every [U8] value exactly.
			to_u64 : U8 -> U64

			## Convert a [U8] to a [U128]. This widening conversion preserves
			## every [U8] value exactly.
			to_u128 : U8 -> U128

			# Conversions to floating point (all safe)
			## Convert a [U8] to an [F32]. Every [U8] value is exactly
			## representable as an [F32].
			to_f32 : U8 -> F32

			## Convert a [U8] to an [F64]. Every [U8] value is exactly
			## representable as an [F64].
			to_f64 : U8 -> F64

			## Convert a [U8] to a [Dec]. Every [U8] value is exactly
			## representable as a [Dec].
			to_dec : U8 -> Dec

			## Encode a U8 using a format that provides encode_u8
			encode : U8, fmt -> Try(encoded, err)
				where [fmt.encode_u8 : fmt, U8 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_u8(self)
			}

			## Decode a U8 using a format that provides decode_u8
			decode : src, fmt -> (Try(U8, err), src)
				where [fmt.decode_u8 : fmt, src -> (Try(U8, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_u8(format, source)
			}
		}

		I8 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [I8] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect I8.default() == 0
			## ```
			default : () -> I8
			default = || 0

			## The highest value representable by an [I8], which is `127`.
			## ```roc
			## expect I8.highest == 127
			## ```
			highest : I8
			highest = 127

			## The lowest value representable by an [I8], which is `-128`.
			## ```roc
			## expect I8.lowest == -128
			## ```
			lowest : I8
			lowest = -128

			## Convert an [I8] to its decimal string representation.
			## ```roc
			## expect I8.to_str(42) == "42"
			##
			## expect I8.to_str(-42) == "-42"
			## ```
			to_str : I8 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect I8.is_zero(0)
			##
			## expect !I8.is_zero(7)
			## ```
			is_zero : I8 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the value is less than `0`.
			## ```roc
			## expect I8.is_negative(-3)
			##
			## expect !I8.is_negative(0)
			## ```
			is_negative : I8 -> Bool
			is_negative = |self| self < 0

			## Returns `Bool.True` if the value is greater than `0`.
			## ```roc
			## expect I8.is_positive(3)
			##
			## expect !I8.is_positive(0)
			## ```
			is_positive : I8 -> Bool
			is_positive = |self| self > 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect I8.is_eq(3, 3)
			##
			## expect !I8.is_eq(3, 4)
			## ```
			is_eq : I8, I8 -> Bool

			## Feed an [I8] into a [Hasher].
			to_hash : I8, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_i8(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect I8.is_gt(5, 3)
			##
			## expect !I8.is_gt(3, 3)
			## ```
			is_gt : I8, I8 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect I8.is_gte(3, 3)
			##
			## expect !I8.is_gte(2, 3)
			## ```
			is_gte : I8, I8 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect I8.is_lt(3, 5)
			##
			## expect !I8.is_lt(3, 3)
			## ```
			is_lt : I8, I8 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect I8.is_lte(3, 3)
			##
			## expect !I8.is_lte(5, 3)
			## ```
			is_lte : I8, I8 -> Bool

			## Compare two [I8] values and return their ordering.
			## ```roc
			## expect I8.order_relative_to(1, 2) == Before
			##
			## expect I8.order_relative_to(2, 2) == Same
			##
			## expect I8.order_relative_to(3, 2) == After
			## ```
			order_relative_to : I8, I8 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(i8_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect I8.is_even(4)
			##
			## expect !I8.is_even(5)
			## ```
			is_even : I8 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect I8.is_odd(5)
			##
			## expect !I8.is_odd(4)
			## ```
			is_odd : I8 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect I8.is_multiple_of(12, 3)
			##
			## expect I8.is_multiple_of(0, 0)
			##
			## expect !I8.is_multiple_of(5, 0)
			##
			## expect I8.is_multiple_of(I8.lowest, -1)
			## ```
			is_multiple_of : I8, I8 -> Bool
			is_multiple_of = |value, divisor| signed_is_multiple_of(0, -1, value, divisor)

			## Returns the greater of two [I8] values.
			## ```roc
			## expect I8.max(5, 3) == 5
			##
			## expect I8.max(-3, -1) == -1
			## ```
			max : I8, I8 -> I8
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [I8] values.
			## ```roc
			## expect I8.min(5, 3) == 3
			##
			## expect I8.min(-3, -1) == -3
			## ```
			min : I8, I8 -> I8
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Negate an [I8]. Crashes on `-128`, since `128` does not fit in an [I8].
			## ```roc
			## expect I8.negate(3) == -3
			##
			## expect I8.negate(-3) == 3
			## ```
			negate : I8 -> I8

			## Return the absolute value of an [I8]. Crashes on `-128`, since `128`
			## does not fit in an [I8].
			## ```roc
			## expect I8.abs(3) == 3
			##
			## expect I8.abs(-3) == 3
			## ```
			abs : I8 -> I8

			## Add two [I8] values.
			## ```roc
			## expect I8.plus(2, 3) == 5
			## ```
			plus : I8, I8 -> I8

			## Add two [I8] values, wrapping on overflow.
			## ```roc
			## expect I8.plus_wrap(I8.highest, 1) == I8.lowest
			## ```
			plus_wrap : I8, I8 -> I8

			## Return `Bool.True` if adding these values would overflow an [I8].
			plus_overflows : I8, I8 -> Bool

			## Add two [I8] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in an [I8].
			plus_try : I8, I8 -> Try(I8, [Overflow])
			plus_try = |a, b| signed_plus_try(a, b)

			range_len_if_known : I8, I8, I8, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step <= 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u64(lower.abs_diff(upper).to_u64(), step.abs_diff(0).to_u64(), upper_bound)
				}

			range_iter : I8, I8, I8, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(I8)
			range_iter = range_iter_standard

			range_exclusive_to : I8, I8 -> Range(I8)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : I8, I8 -> Range(I8)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : I8, I8 -> Range(I8)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : I8, I8 -> Range(I8)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [I8] values, saturating at [I8.highest] or [I8.lowest] on overflow rather than wrapping around.
			## ```roc
			## expect I8.plus_saturated(I8.highest, 1) == I8.highest
			##
			## expect I8.plus_saturated(I8.lowest, -1) == I8.lowest
			##
			## expect I8.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : I8, I8 -> I8
			plus_saturated = |a, b|
				if (a.plus_overflows(b))
					if (b > 0)
						highest
					else
						lowest
				else
					a.plus_wrap(b)

			## Subtract the second [I8] from the first.
			## ```roc
			## expect I8.minus(5, 3) == 2
			## ```
			minus : I8, I8 -> I8

			## Subtract the second [I8] from the first, wrapping on overflow.
			## ```roc
			## expect I8.minus_wrap(I8.lowest, 1) == I8.highest
			## ```
			minus_wrap : I8, I8 -> I8

			## Return `Bool.True` if subtracting these values would overflow an [I8].
			minus_overflows : I8, I8 -> Bool

			## Subtract the second [I8] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in an [I8].
			minus_try : I8, I8 -> Try(I8, [Overflow])
			minus_try = |a, b| signed_minus_try(a, b)

			## Subtract the second [I8] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect I8.minus_saturated(I8.lowest, 1) == I8.lowest
			##
			## expect I8.minus_saturated(I8.highest, -1) == I8.highest
			##
			## expect I8.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : I8, I8 -> I8
			minus_saturated = |a, b| signed_minus_saturated(I8.lowest, I8.highest, 0, a, b)

			## Multiply two [I8] values.
			## ```roc
			## expect I8.times(4, 3) == 12
			## ```
			times : I8, I8 -> I8

			## Multiply two [I8] values, wrapping on overflow.
			## ```roc
			## expect I8.times_wrap(I8.lowest, -1) == I8.lowest
			## ```
			times_wrap : I8, I8 -> I8

			## Return `Bool.True` if multiplying these values would overflow an [I8].
			times_overflows : I8, I8 -> Bool

			## Multiply two [I8] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in an [I8].
			times_try : I8, I8 -> Try(I8, [Overflow])
			times_try = |a, b| signed_times_try(a, b)

			## Multiply two [I8] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect I8.times_saturated(I8.highest, 2) == I8.highest
			##
			## expect I8.times_saturated(I8.lowest, 2) == I8.lowest
			##
			## expect I8.times_saturated(4, 3) == 12
			## ```
			times_saturated : I8, I8 -> I8
			times_saturated = |a, b| signed_times_saturated(I8.lowest, I8.highest, 0, a, b)

			## Raise the first [I8] value to the power of the second.
			## Crashes if the exact result does not fit in [I8].
			## ```roc
			## expect I8.pow(2, 3) == 8
			##
			## expect I8.pow(5, 0) == 1
			## ```
			pow : I8, I8 -> I8
			pow = |base, exponent|
				match I8.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
					Err(Underflow) => {
						crash "Integer exponentiation underflowed"
					}
				}

			## Raise the first [I8] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect I8.pow_try(2, 3) == Ok(8)
			##
			## expect I8.pow_try(I8.highest, 2) == Err(Overflow)
			##
			## expect I8.pow_try(2, -1) == Err(Underflow)
			##
			## expect I8.pow_try(-1, -3) == Ok(-1)
			## ```
			pow_try : I8, I8 -> Try(I8, [Overflow, Underflow])
			pow_try = |base, exponent| signed_pow_try(I8.lowest, I8.highest, 0, 1, 2, -1, base, exponent)

			## Divide the first [I8] by the second, discarding any remainder. Crashes if the second [I8] is zero.
			## ```roc
			## expect I8.div_by(10, 2) == 5
			##
			## expect I8.div_by(11, 2) == 5
			## ```
			div_by : I8, I8 -> I8

			## Divide the first [I8] by the second. Returns `Err(DivByZero)` if
			## the divisor is zero, or `Err(Overflow)` for `I8.lowest / -1`.
			div_try : I8, I8 -> Try(I8, [DivByZero, Overflow])
			div_try = |a, b| signed_div_try(I8.lowest, 0, -1, a, b)

			## Divide the first [I8] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [I8].
			## ```roc
			## expect I8.div_ceil_by(7, 2) == 4
			##
			## expect I8.div_ceil_by(8, 2) == 4
			##
			## expect I8.div_ceil_by(-7, 2) == -3
			##
			## expect I8.div_ceil_by(-7, -2) == 4
			## ```
			div_ceil_by : I8, I8 -> I8
			div_ceil_by = |a, b|
				match I8.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
					Err(Overflow) => {
						crash "integer ceiling division overflowed"
					}
				}

			## Divide the first [I8] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect I8.div_ceil_try(7, 2) == Ok(4)
			##
			## expect I8.div_ceil_try(1, 0) == Err(DivByZero)
			##
			## expect I8.div_ceil_try(I8.lowest, -1) == Err(Overflow)
			## ```
			div_ceil_try : I8, I8 -> Try(I8, [DivByZero, Overflow])
			div_ceil_try = |a, b| signed_div_ceil_try(I8.lowest, 0, 1, -1, a, b)

			## Divide the first [I8] by the second, rounding the result toward negative infinity.
			## ```roc
			## expect I8.div_floor_by(7, 2) == 3
			##
			## expect I8.div_floor_by(-7, 2) == -4
			##
			## expect I8.div_floor_by(7, -2) == -4
			##
			## expect I8.div_floor_by(-7, -2) == 3
			## ```
			div_floor_by : I8, I8 -> I8
			div_floor_by = |a, b| {
				quotient = I8.div_trunc_by(a, b)
				remainder = I8.rem_by(a, b)
				if remainder != 0 and ((a < 0 and b > 0) or (a > 0 and b < 0)) {
					quotient - 1
				} else {
					quotient
				}
			}

			## Divide the first [I8] by the second, truncating toward zero.
			## ```roc
			## expect I8.div_trunc_by(7, 2) == 3
			##
			## expect I8.div_trunc_by(-7, 2) == -3
			## ```
			div_trunc_by : I8, I8 -> I8

			## Return the remainder of dividing the first [I8] by the second. The
			## sign of the result matches the sign of the dividend.
			## ```roc
			## expect I8.rem_by(7, 3) == 1
			##
			## expect I8.rem_by(-7, 3) == -1
			## ```
			rem_by : I8, I8 -> I8

			## Return the modulus of the first [I8] by the second: the remainder left
			## after dividing with the quotient rounded toward negative infinity, as
			## [I8.div_floor_by] does. The result is `0` or has the sign of the
			## divisor, and its absolute value is less than the absolute value of the
			## divisor. Unlike [I8.rem_by], whose result has the sign of the dividend,
			## a negative divisor gives a result from just above the divisor up to `0`.
			## ```roc
			## expect I8.mod_by(7, 3) == 1
			##
			## expect I8.mod_by(-7, 3) == 2
			##
			## expect I8.mod_by(7, -3) == -2
			## ```
			mod_by : I8, I8 -> I8

			## Return the absolute difference between two [I8] values as a [U8].
			## The result is a [U8] because the difference between two [I8] values
			## can be as large as `255`, which does not fit in an [I8].
			## ```roc
			## expect I8.abs_diff(2, 5) == 3
			##
			## expect I8.abs_diff(-1, 5) == 6
			## ```
			abs_diff : I8, I8 -> U8

			## Shift the bits of an [I8] to the left by the given number of
			## positions. Bits shifted past the most significant bit are discarded,
			## and zeros are shifted in on the right.
			## The count is taken modulo 8, so shifting by 8 leaves the value unchanged and shifting by 9 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect I8.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect I8.shl_wrap(0b0000_0001, 8) == 0b0000_0001
			## ```
			shl_wrap : I8, U8 -> I8

			## Shift the bits of an [I8] to the right by the given number of
			## positions, preserving the sign ("arithmetic shift"). The sign bit
			## is shifted in on the left, so negative values remain negative. Each
			## right shift by one is equivalent to integer division by 2 (rounding
			## toward negative infinity).
			## The count is taken modulo 8, so shifting by 8 leaves the value unchanged and shifting by 9 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I8.shr_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -32 == 0b1110_0000
			## # -8 == 0b1111_1000
			## expect I8.shr_wrap(-32, 2) == -8
			##
			## # 0b0010_0000 == 32
			## expect I8.shr_wrap(0b0010_0000, 8) == 0b0010_0000
			## ```
			shr_wrap : I8, U8 -> I8

			## Shift the bits of an [I8] to the right by the given number of
			## positions, filling the vacated high bits with zeros ("zero-fill").
			## The count is taken modulo 8, so shifting by 8 leaves the value unchanged and shifting by 9 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I8.shr_zf_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -1 == 0b1111_1111
			## # 0b0000_1111 == 15
			## expect I8.shr_zf_wrap(-1, 4) == 0b0000_1111
			##
			## # 0b0010_0000 == 32
			## expect I8.shr_zf_wrap(0b0010_0000, 8) == 0b0010_0000
			## ```
			shr_zf_wrap : I8, U8 -> I8

			## Returns the bitwise AND of two [I8] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect I8.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			##
			## # -8 == 0b1111_1000
			## # 0b0001_1111 == 31
			## # 0b0001_1000 == 24
			## expect I8.bitwise_and(-8, 0b0001_1111) == 0b0001_1000
			## ```
			bitwise_and : I8, I8 -> I8

			## Returns the bitwise OR of two [I8] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect I8.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			##
			## # -8 == 0b1111_1000
			## # 0b0000_0101 == 5
			## # -3 == 0b1111_1101
			## expect I8.bitwise_or(-8, 0b0000_0101) == -3
			## ```
			bitwise_or : I8, I8 -> I8

			## Returns the bitwise XOR of two [I8] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect I8.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			##
			## # -1 == 0b1111_1111
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1010
			## expect I8.bitwise_xor(-1, 0b0000_0101) == -6
			## ```
			bitwise_xor : I8, I8 -> I8

			## Returns the bitwise NOT of an [I8] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`. For signed integers
			## this is equivalent to `-value - 1`.
			## ```roc
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1010
			## expect I8.bitwise_not(0b0000_0101) == -6
			## ```
			bitwise_not : I8 -> I8

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # -1 == 0b1111_1111
			## expect I8.count_leading_zero_bits(-1) == 0
			##
			## # 0b0000_0000 == 0
			## expect I8.count_leading_zero_bits(0b0000_0000) == 8
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : I8 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # -8 == 0b1111_1000
			## expect I8.count_trailing_zero_bits(-8) == 3
			##
			## # 0b0000_0000 == 0
			## expect I8.count_trailing_zero_bits(0b0000_0000) == 8
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : I8 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # -1 == 0b1111_1111
			## expect I8.count_one_bits(-1) == 8
			##
			## # 0b0000_0000 == 0
			## expect I8.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : I8 -> U8

			## Iterator of integers beginning with this `I8` and ending with the other `I8`.
			## (Use [I8.until] instead to end with the other `I8` minus one.)
			## Returns an empty iterator if this `I8` is greater than the other.
			## ```roc
			## expect Iter.fold(I8.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(I8.to(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0, 1]
			##
			## expect Iter.fold(I8.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : I8, I8 -> Iter(I8)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						Ok(I64.to_u64_wrap(I8.to_i64(end) - I8.to_i64(start) + 1))
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match I8.plus_try(start, 1) {
										Ok(next) => if next <= end {
											I8.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `I8` and ending with the other `I8` minus one.
			## (Use [I8.to] instead to end with the other `I8` exactly, instead of minus one.)
			## Returns an empty iterator if this `I8` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(I8.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(I8.until(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0]
			##
			## expect Iter.fold(I8.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : I8, I8 -> Iter(I8)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						Ok(I64.to_u64_wrap(I8.to_i64(end) - I8.to_i64(start)))
					},
					|current|
						if current < end {
							match I8.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Build an [I8] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in an
			## [I8] (`-128` to `127`), or if any item is not a valid digit. The
			## result is always non-negative; to build a negative value, [I8.negate]
			## the result.
			## ```roc
			## expect I8.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(I8, [OutOfRange])
			from_int_digits = |digits| i8_from_int_digits(digits)

			## Convert a numeric literal into an [I8]. This is the hook the
			## compiler uses when a literal is given type [I8]; most code should
			## parse user text with [I8.from_str] instead.
			from_numeral : Numeral -> Try(I8, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| i8_from_str(str))

			## Parse an [I8] from a [Str]. Returns `Err(BadNumStr)` if the string
			## is not a valid integer, or if the parsed value does not fit in an
			## [I8] (`-128` to `127`).
			## ```roc
			## expect I8.from_str("42") == Ok(42)
			##
			## expect I8.from_str("-1") == Ok(-1)
			##
			## expect I8.from_str("200") == Err(BadNumStr)
			## ```
			from_str : Str -> Try(I8, [BadNumStr])
			from_str = |str| i8_from_str(str)

			## Parse a [I8] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [I8.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [I8], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect I8.from_str_prefix("12,34") == Ok({ value: 12, rest: ",34" })
			##
			## expect I8.from_str_prefix("-7abc") == Ok({ value: -7, rest: "abc" })
			##
			## expect I8.from_str_prefix("0b12") == Ok({ value: 1, rest: "2" })
			##
			## expect I8.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : I8, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = i8_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [I8] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [I8.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect I8.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : I8, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = i8_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## No-op: leave an [I8] unchanged as an [I8].
			to_i8 : I8 -> I8
			to_i8 = |self| self

			## Leave an [I8] unchanged as an [I8]. Always succeeds.
			to_i8_try : I8 -> Try(I8, _never_fails)
			to_i8_try = |self| Ok(self)

			## No-op: leave an [I8] unchanged as an [I8].
			to_i8_wrap : I8 -> I8
			to_i8_wrap = |self| self

			# Conversions to signed integers (all safe widening)
			## Convert an [I8] to an [I16]. This widening conversion preserves
			## every [I8] value exactly.
			to_i16 : I8 -> I16

			## Convert an [I8] to an [I32]. This widening conversion preserves
			## every [I8] value exactly.
			to_i32 : I8 -> I32

			## Convert an [I8] to an [I64]. This widening conversion preserves
			## every [I8] value exactly.
			to_i64 : I8 -> I64

			## Convert an [I8] to an [I128]. This widening conversion preserves
			## every [I8] value exactly.
			to_i128 : I8 -> I128

			# Conversions to unsigned integers (all lossy for negative values)

			## Convert an [I8] to a [U8], wrapping on overflow. Values from `0` to
			## `127` are preserved; values from `-128` to `-1` wrap into the range
			## `128` to `255` (two's complement reinterpretation of the bits).
			## ```roc
			## expect I8.to_u8_wrap(42) == 42
			##
			## expect I8.to_u8_wrap(-56) == 200
			## ```
			to_u8_wrap : I8 -> U8

			## Convert an [I8] to a [U8], returning `Err(OutOfRange)` if the value
			## is negative. Values from `0` to `127` succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I8.to_u8_try(42) == Ok(42)
			##
			## expect I8.to_u8_try(-1) == Err(OutOfRange)
			## ```
			to_u8_try : I8 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range(i8_to_u8_try_raw(num))

			## Convert an [I8] to a [U16], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U16] range (two's complement reinterpretation of
			## the sign-extended bits).
			## ```roc
			## expect I8.to_u16_wrap(42) == 42
			##
			## expect I8.to_u16_wrap(-1) == 65535
			## ```
			to_u16_wrap : I8 -> U16

			## Convert an [I8] to a [U16], returning `Err(OutOfRange)` if the
			## value is negative. Values from `0` to `127` succeed; negative
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect I8.to_u16_try(42) == Ok(42)
			##
			## expect I8.to_u16_try(-1) == Err(OutOfRange)
			## ```
			to_u16_try : I8 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range(i8_to_u16_try_raw(num))

			## Convert an [I8] to a [U32], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U32] range (two's complement reinterpretation of
			## the sign-extended bits).
			## ```roc
			## expect I8.to_u32_wrap(42) == 42
			##
			## expect I8.to_u32_wrap(-1) == 4294967295
			## ```
			to_u32_wrap : I8 -> U32

			## Convert an [I8] to a [U32], returning `Err(OutOfRange)` if the
			## value is negative. Values from `0` to `127` succeed; negative
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect I8.to_u32_try(42) == Ok(42)
			##
			## expect I8.to_u32_try(-1) == Err(OutOfRange)
			## ```
			to_u32_try : I8 -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range(i8_to_u32_try_raw(num))

			## Convert an [I8] to a [U64], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U64] range (two's complement reinterpretation of
			## the sign-extended bits).
			## ```roc
			## expect I8.to_u64_wrap(42) == 42
			##
			## expect I8.to_u64_wrap(-1) == 18446744073709551615
			## ```
			to_u64_wrap : I8 -> U64

			## Convert an [I8] to a [U64], returning `Err(OutOfRange)` if the
			## value is negative. Values from `0` to `127` succeed; negative
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect I8.to_u64_try(42) == Ok(42)
			##
			## expect I8.to_u64_try(-1) == Err(OutOfRange)
			## ```
			to_u64_try : I8 -> Try(U64, [OutOfRange])
			to_u64_try = |num| out_of_range(i8_to_u64_try_raw(num))

			## Convert an [I8] to a [U128], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U128] range (two's complement reinterpretation
			## of the sign-extended bits).
			## ```roc
			## expect I8.to_u128_wrap(42) == 42
			## ```
			to_u128_wrap : I8 -> U128

			## Convert an [I8] to a [U128], returning `Err(OutOfRange)` if the
			## value is negative. Values from `0` to `127` succeed; negative
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect I8.to_u128_try(42) == Ok(42)
			##
			## expect I8.to_u128_try(-1) == Err(OutOfRange)
			## ```
			to_u128_try : I8 -> Try(U128, [OutOfRange])
			to_u128_try = |num| out_of_range(i8_to_u128_try_raw(num))

			# Conversions to floating point (all safe)
			## Convert an [I8] to an [F32]. Every [I8] value is exactly
			## representable as an [F32].
			to_f32 : I8 -> F32

			## Convert an [I8] to an [F64]. Every [I8] value is exactly
			## representable as an [F64].
			to_f64 : I8 -> F64

			## Convert an [I8] to a [Dec]. Every [I8] value is exactly
			## representable as a [Dec].
			to_dec : I8 -> Dec

			## Encode an I8 using a format that provides encode_i8
			encode : I8, fmt -> Try(encoded, err)
				where [fmt.encode_i8 : fmt, I8 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_i8(self)
			}

			## Decode an I8 using a format that provides decode_i8
			decode : src, fmt -> (Try(I8, err), src)
				where [fmt.decode_i8 : fmt, src -> (Try(I8, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_i8(format, source)
			}
		}

		U16 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [U16] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect U16.default() == 0
			## ```
			default : () -> U16
			default = || 0

			## The highest value representable by a [U16], which is `65535`.
			## ```roc
			## expect U16.highest == 65535
			## ```
			highest : U16
			highest = 65535

			## The lowest value representable by a [U16], which is `0`.
			## ```roc
			## expect U16.lowest == 0
			## ```
			lowest : U16
			lowest = 0

			## Convert a [U16] to its decimal string representation.
			## ```roc
			## expect U16.to_str(42) == "42"
			## ```
			to_str : U16 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect U16.is_zero(0)
			##
			## expect !U16.is_zero(7)
			## ```
			is_zero : U16 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect U16.is_eq(3, 3)
			##
			## expect !U16.is_eq(3, 4)
			## ```
			is_eq : U16, U16 -> Bool

			## Feed a [U16] into a [Hasher].
			to_hash : U16, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_u16(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect U16.is_gt(5, 3)
			##
			## expect !U16.is_gt(3, 3)
			## ```
			is_gt : U16, U16 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect U16.is_gte(3, 3)
			##
			## expect !U16.is_gte(2, 3)
			## ```
			is_gte : U16, U16 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect U16.is_lt(3, 5)
			##
			## expect !U16.is_lt(3, 3)
			## ```
			is_lt : U16, U16 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect U16.is_lte(3, 3)
			##
			## expect !U16.is_lte(5, 3)
			## ```
			is_lte : U16, U16 -> Bool

			## Compare two [U16] values and return their ordering.
			## ```roc
			## expect U16.order_relative_to(1, 2) == Before
			##
			## expect U16.order_relative_to(2, 2) == Same
			##
			## expect U16.order_relative_to(3, 2) == After
			## ```
			order_relative_to : U16, U16 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(u16_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect U16.is_even(4)
			##
			## expect !U16.is_even(5)
			## ```
			is_even : U16 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect U16.is_odd(5)
			##
			## expect !U16.is_odd(4)
			## ```
			is_odd : U16 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect U16.is_multiple_of(12, 3)
			##
			## expect U16.is_multiple_of(0, 0)
			##
			## expect !U16.is_multiple_of(5, 0)
			## ```
			is_multiple_of : U16, U16 -> Bool
			is_multiple_of = |value, divisor| unsigned_is_multiple_of(0, value, divisor)

			## Returns the greater of two [U16] values.
			## ```roc
			## expect U16.max(5, 3) == 5
			## ```
			max : U16, U16 -> U16
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [U16] values.
			## ```roc
			## expect U16.min(5, 3) == 3
			## ```
			min : U16, U16 -> U16
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Add two [U16] values.
			## ```roc
			## expect U16.plus(2, 3) == 5
			## ```
			plus : U16, U16 -> U16

			## Add two [U16] values, wrapping on overflow.
			## ```roc
			## expect U16.plus_wrap(U16.highest, 1) == 0
			## ```
			plus_wrap : U16, U16 -> U16

			## Return `Bool.True` if adding these values would overflow a [U16].
			plus_overflows : U16, U16 -> Bool

			## Add two [U16] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in a [U16].
			plus_try : U16, U16 -> Try(U16, [Overflow])
			plus_try = |a, b| unsigned_plus_try(a, b)

			range_len_if_known : U16, U16, U16, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step == 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u64(lower.abs_diff(upper).to_u64(), step.to_u64(), upper_bound)
				}

			range_iter : U16, U16, U16, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(U16)
			range_iter = range_iter_standard

			range_exclusive_to : U16, U16 -> Range(U16)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : U16, U16 -> Range(U16)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : U16, U16 -> Range(U16)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : U16, U16 -> Range(U16)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [U16] values, saturating at [U16.highest] on overflow rather than wrapping around.
			## ```roc
			## expect U16.plus_saturated(U16.highest, 1) == U16.highest
			##
			## expect U16.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : U16, U16 -> U16
			plus_saturated = |a, b| unsigned_plus_saturated(U16.highest, a, b)

			## Subtract the second [U16] from the first.
			## ```roc
			## expect U16.minus(5, 3) == 2
			## ```
			minus : U16, U16 -> U16

			## Subtract the second [U16] from the first, wrapping on overflow.
			## ```roc
			## expect U16.minus_wrap(0, 1) == U16.highest
			## ```
			minus_wrap : U16, U16 -> U16

			## Return `Bool.True` if subtracting these values would overflow a [U16].
			minus_overflows : U16, U16 -> Bool

			## Subtract the second [U16] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in a [U16].
			minus_try : U16, U16 -> Try(U16, [Overflow])
			minus_try = |a, b| unsigned_minus_try(a, b)

			## Subtract the second [U16] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect U16.minus_saturated(0, 1) == 0
			##
			## expect U16.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : U16, U16 -> U16
			minus_saturated = |a, b| unsigned_minus_saturated(0, a, b)

			## Multiply two [U16] values.
			## ```roc
			## expect U16.times(4, 3) == 12
			## ```
			times : U16, U16 -> U16

			## Multiply two [U16] values, wrapping on overflow.
			## ```roc
			## expect U16.times_wrap(U16.highest, 2) == U16.highest - 1
			## ```
			times_wrap : U16, U16 -> U16

			## Return `Bool.True` if multiplying these values would overflow a [U16].
			times_overflows : U16, U16 -> Bool

			## Multiply two [U16] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in a [U16].
			times_try : U16, U16 -> Try(U16, [Overflow])
			times_try = |a, b| unsigned_times_try(a, b)

			## Multiply two [U16] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect U16.times_saturated(U16.highest, 2) == U16.highest
			##
			## expect U16.times_saturated(4, 3) == 12
			## ```
			times_saturated : U16, U16 -> U16
			times_saturated = |a, b| unsigned_times_saturated(U16.highest, a, b)

			## Raise the first [U16] value to the power of the second.
			## Crashes if the exact result does not fit in [U16].
			## ```roc
			## expect U16.pow(2, 3) == 8
			##
			## expect U16.pow(5, 0) == 1
			## ```
			pow : U16, U16 -> U16
			pow = |base, exponent|
				match U16.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
				}

			## Raise the first [U16] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect U16.pow_try(2, 3) == Ok(8)
			##
			## expect U16.pow_try(U16.highest, 2) == Err(Overflow)
			## ```
			pow_try : U16, U16 -> Try(U16, [Overflow])
			pow_try = |base, exponent| unsigned_pow_try(U16.highest, 0, 1, 2, base, exponent)

			## Divide the first [U16] by the second, discarding any remainder. Crashes if the second [U16] is zero.
			## ```roc
			## expect U16.div_by(10, 2) == 5
			##
			## expect U16.div_by(11, 2) == 5
			## ```
			div_by : U16, U16 -> U16

			## Divide the first [U16] by the second, returning `Err(DivByZero)`
			## instead of crashing if the divisor is zero.
			div_try : U16, U16 -> Try(U16, [DivByZero])
			div_try = |a, b| unsigned_div_try(0, a, b)

			## Divide the first [U16] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [U16].
			## ```roc
			## expect U16.div_ceil_by(7, 2) == 4
			##
			## expect U16.div_ceil_by(8, 2) == 4
			## ```
			div_ceil_by : U16, U16 -> U16
			div_ceil_by = |a, b|
				match U16.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
				}

			## Divide the first [U16] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect U16.div_ceil_try(7, 2) == Ok(4)
			##
			## expect U16.div_ceil_try(1, 0) == Err(DivByZero)
			## ```
			div_ceil_try : U16, U16 -> Try(U16, [DivByZero])
			div_ceil_try = |a, b| unsigned_div_ceil_try(0, 1, a, b)

			## Divide the first [U16] by the second, rounding the result toward negative infinity.
			## For unsigned integers this behaves the same as [U16.div_by].
			## ```roc
			## expect U16.div_floor_by(7, 2) == 3
			## ```
			div_floor_by : U16, U16 -> U16
			div_floor_by = |a, b| U16.div_by(a, b)

			## Divide the first [U16] by the second, truncating down (toward zero). For unsigned
			## integers this behaves the same as [U16.div_by].
			## ```roc
			## expect U16.div_trunc_by(7, 2) == 3
			## ```
			div_trunc_by : U16, U16 -> U16

			## Return the remainder of dividing the first [U16] by the second.
			## ```roc
			## expect U16.rem_by(7, 3) == 1
			## ```
			rem_by : U16, U16 -> U16

			## Return the modulus of the first [U16] by the second. The modulus is the
			## remainder left after dividing one number by another, and is always in
			## the range `0` up to (but not including) the divisor. For unsigned
			## integers this behaves the same as [U16.rem_by].
			## ```roc
			## expect U16.mod_by(7, 3) == 1
			## ```
			mod_by : U16, U16 -> U16

			## Return the absolute difference between two [U16] values.
			## ```roc
			## expect U16.abs_diff(2, 5) == 3
			##
			## expect U16.abs_diff(5, 2) == 3
			## ```
			abs_diff : U16, U16 -> U16

			## Shift the bits of a [U16] to the left by the given number of positions.
			## Bits shifted past the most significant bit are discarded, and zeros
			## are shifted in on the right. Each left shift by one is equivalent to
			## multiplying by 2 (modulo 65536).
			## The count is taken modulo 16, so shifting by 16 leaves the value unchanged and shifting by 17 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect U16.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect U16.shl_wrap(0b0000_0001, 16) == 0b0000_0001
			## ```
			shl_wrap : U16, U8 -> U16

			## Shift the bits of a [U16] to the right by the given number of positions.
			## Bits shifted past the least significant bit are discarded, and zeros
			## are shifted in on the left. Each right shift by one is equivalent to
			## integer division by 2. For unsigned integers this behaves the same as
			## [U16.shr_zf_wrap].
			## The count is taken modulo 16, so shifting by 16 leaves the value unchanged and shifting by 17 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U16.shr_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U16.shr_wrap(0b0010_0000, 16) == 0b0010_0000
			## ```
			shr_wrap : U16, U8 -> U16

			## Shift the bits of a [U16] to the right by the given number of positions,
			## filling the vacated high bits with zeros ("zero-fill"). For unsigned
			## integers this behaves the same as [U16.shr_wrap].
			## The count is taken modulo 16, so shifting by 16 leaves the value unchanged and shifting by 17 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U16.shr_zf_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U16.shr_zf_wrap(0b0010_0000, 16) == 0b0010_0000
			## ```
			shr_zf_wrap : U16, U8 -> U16

			## Returns the bitwise AND of two [U16] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect U16.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			## ```
			bitwise_and : U16, U16 -> U16

			## Returns the bitwise OR of two [U16] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect U16.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			## ```
			bitwise_or : U16, U16 -> U16

			## Returns the bitwise XOR of two [U16] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect U16.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			## ```
			bitwise_xor : U16, U16 -> U16

			## Returns the bitwise NOT of a [U16] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b1111_1111_1111_1010 == 65530
			## expect U16.bitwise_not(0b0000_0101) == 0b1111_1111_1111_1010
			## ```
			bitwise_not : U16 -> U16

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # 0b0000_0001 == 1
			## expect U16.count_leading_zero_bits(0b0000_0001) == 15
			##
			## # 0b0000_0000 == 0
			## expect U16.count_leading_zero_bits(0b0000_0000) == 16
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : U16 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # 0b0000_1000 == 8
			## expect U16.count_trailing_zero_bits(0b0000_1000) == 3
			##
			## # 0b0000_0000 == 0
			## expect U16.count_trailing_zero_bits(0b0000_0000) == 16
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : U16 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # 0b0000_1011 == 11
			## expect U16.count_one_bits(0b0000_1011) == 3
			##
			## # 0b0000_0000 == 0
			## expect U16.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : U16 -> U8

			## Read a little-endian [U16] from the two bytes at the given byte
			## index. Returns `Err(OutOfBounds)` unless
			## `index + 2 <= List.len(bytes)`.
			## ```roc
			## expect U16.from_le_bytes([0x34, 0x12], 0) == Ok(0x1234)
			##
			## expect U16.from_le_bytes([0x34], 0) == Err(OutOfBounds)
			## ```
			from_le_bytes : List(U8), U64 -> Try(U16, [OutOfBounds])
			from_le_bytes = |bytes, index| {
				len = List.len(bytes)
				# 2 items starting at `index` fit when `index < len - 1`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(1) {
					Err(OutOfBounds)
				} else {
					Ok(u16_from_le_bytes_unchecked(bytes, index))
				}
			}

			## Iterator of integers beginning with this `U16` and ending with the other `U16`.
			## (Use [U16.until] instead to end with the other `U16` minus one.)
			## Returns an empty iterator if this `U16` is greater than the other.
			## ```roc
			## expect Iter.fold(U16.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(U16.to(3, 3), [], |acc, item| acc.append(item)) == [3]
			##
			## expect Iter.fold(U16.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : U16, U16 -> Iter(U16)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						Ok(U16.to_u64(end) - U16.to_u64(start) + 1)
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match U16.plus_try(start, 1) {
										Ok(next) => if next <= end {
											U16.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `U16` and ending with the other `U16` minus one.
			## (Use [U16.to] instead to end with the other `U16` exactly, instead of minus one.)
			## Returns an empty iterator if this `U16` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(U16.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(U16.until(3, 3), [], |acc, item| acc.append(item)) == []
			##
			## expect Iter.fold(U16.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : U16, U16 -> Iter(U16)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						Ok(U16.to_u64(end) - U16.to_u64(start))
					},
					|current|
						if current < end {
							match U16.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Build a [U16] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in a
			## [U16] (`0` to `65535`), or if any item is not a valid digit.
			## ```roc
			## expect U16.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(U16, [OutOfRange])
			from_int_digits = |digits| u16_from_int_digits(digits)

			## Convert a numeric literal into a [U16]. This is the hook the
			## compiler uses when a literal is given type [U16]; most code should
			## parse user text with [U16.from_str] instead.
			from_numeral : Numeral -> Try(U16, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| u16_from_str(str))

			## Parse a [U16] from a [Str]. Returns `Err(BadNumStr)` if the string is
			## not a valid non-negative integer, or if the parsed value does not fit
			## in a [U16] (`0` to `65535`).
			## ```roc
			## expect U16.from_str("42") == Ok(42)
			##
			## expect U16.from_str("-1") == Err(BadNumStr)
			## ```
			from_str : Str -> Try(U16, [BadNumStr])
			from_str = |str| u16_from_str(str)

			## Parse a [U16] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [U16.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [U16], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect U16.from_str_prefix("12,34") == Ok({ value: 12, rest: ",34" })
			##
			## expect U16.from_str_prefix("-5") == Err(OutOfRange)
			##
			## expect U16.from_str_prefix("0b12") == Ok({ value: 1, rest: "2" })
			##
			## expect U16.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : U16, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = u16_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [U16] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [U16.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect U16.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : U16, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = u16_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers

			## Convert a [U16] to an [I8], wrapping on overflow. Values from `0` to
			## `127` are preserved; larger values wrap by truncating to the low 8
			## bits and reinterpreting them in two's complement.
			## ```roc
			## expect U16.to_i8_wrap(42) == 42
			##
			## expect U16.to_i8_wrap(200) == -56
			## ```
			to_i8_wrap : U16 -> I8

			## Convert a [U16] to an [I8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `127` succeed; values from `128` to
			## `65535` return `Err(OutOfRange)`.
			## ```roc
			## expect U16.to_i8_try(42) == Ok(42)
			##
			## expect U16.to_i8_try(200) == Err(OutOfRange)
			## ```
			to_i8_try : U16 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range(u16_to_i8_try_raw(num))

			## Convert a [U16] to an [I16], wrapping on overflow. Values from `0` to
			## `32767` are preserved; values from `32768` to `65535` wrap into the
			## negative range `-32768` to `-1` (two's complement reinterpretation of
			## the bits).
			## ```roc
			## expect U16.to_i16_wrap(42) == 42
			##
			## expect U16.to_i16_wrap(40000) == -25536
			## ```
			to_i16_wrap : U16 -> I16

			## Convert a [U16] to an [I16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `32767` succeed; values from `32768`
			## to `65535` return `Err(OutOfRange)`.
			## ```roc
			## expect U16.to_i16_try(42) == Ok(42)
			##
			## expect U16.to_i16_try(40000) == Err(OutOfRange)
			## ```
			to_i16_try : U16 -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range(u16_to_i16_try_raw(num))

			## Convert a [U16] to an [I32]. This widening conversion preserves
			## every [U16] value exactly.
			to_i32 : U16 -> I32

			## Convert a [U16] to an [I64]. This widening conversion preserves
			## every [U16] value exactly.
			to_i64 : U16 -> I64

			## Convert a [U16] to an [I128]. This widening conversion preserves
			## every [U16] value exactly.
			to_i128 : U16 -> I128

			# Conversions to unsigned integers

			## Convert a [U16] to a [U8], wrapping on overflow. Values from `0` to
			## `255` are preserved; larger values wrap by truncating to the low 8
			## bits.
			## ```roc
			## expect U16.to_u8_wrap(42) == 42
			##
			## expect U16.to_u8_wrap(300) == 44
			## ```
			to_u8_wrap : U16 -> U8

			## Convert a [U16] to a [U8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `255` succeed; values from `256` to
			## `65535` return `Err(OutOfRange)`.
			## ```roc
			## expect U16.to_u8_try(42) == Ok(42)
			##
			## expect U16.to_u8_try(300) == Err(OutOfRange)
			## ```
			to_u8_try : U16 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range(u16_to_u8_try_raw(num))

			## No-op: leave a [U16] unchanged as a [U16].
			to_u16 : U16 -> U16
			to_u16 = |self| self

			## Leave a [U16] unchanged as a [U16]. Always succeeds.
			to_u16_try : U16 -> Try(U16, _never_fails)
			to_u16_try = |self| Ok(self)

			## No-op: leave a [U16] unchanged as a [U16].
			to_u16_wrap : U16 -> U16
			to_u16_wrap = |self| self

			## Convert a [U16] to a [U32]. This widening conversion preserves
			## every [U16] value exactly.
			to_u32 : U16 -> U32

			## Convert a [U16] to a [U64]. This widening conversion preserves
			## every [U16] value exactly.
			to_u64 : U16 -> U64

			## Convert a [U16] to a [U128]. This widening conversion preserves
			## every [U16] value exactly.
			to_u128 : U16 -> U128

			# Conversions to floating point (all safe)
			## Convert a [U16] to an [F32]. Every [U16] value is exactly
			## representable as an [F32].
			to_f32 : U16 -> F32

			## Convert a [U16] to an [F64]. Every [U16] value is exactly
			## representable as an [F64].
			to_f64 : U16 -> F64

			## Convert a [U16] to a [Dec]. Every [U16] value is exactly
			## representable as a [Dec].
			to_dec : U16 -> Dec

			# Encode a U16 using a format that provides encode_u16
			encode : U16, fmt -> Try(encoded, err)
				where [fmt.encode_u16 : fmt, U16 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_u16(self)
			}

			decode : src, fmt -> (Try(U16, err), src)
				where [fmt.decode_u16 : fmt, src -> (Try(U16, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_u16(format, source)
			}
		}

		I16 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [I16] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect I16.default() == 0
			## ```
			default : () -> I16
			default = || 0

			## The highest value representable by an [I16], which is `32767`.
			## ```roc
			## expect I16.highest == 32767
			## ```
			highest : I16
			highest = 32767

			## The lowest value representable by an [I16], which is `-32768`.
			## ```roc
			## expect I16.lowest == -32768
			## ```
			lowest : I16
			lowest = -32768

			## Convert an [I16] to its decimal string representation.
			## ```roc
			## expect I16.to_str(42) == "42"
			##
			## expect I16.to_str(-42) == "-42"
			## ```
			to_str : I16 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect I16.is_zero(0)
			##
			## expect !I16.is_zero(7)
			## ```
			is_zero : I16 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the value is less than `0`.
			## ```roc
			## expect I16.is_negative(-3)
			##
			## expect !I16.is_negative(0)
			## ```
			is_negative : I16 -> Bool
			is_negative = |self| self < 0

			## Returns `Bool.True` if the value is greater than `0`.
			## ```roc
			## expect I16.is_positive(3)
			##
			## expect !I16.is_positive(0)
			## ```
			is_positive : I16 -> Bool
			is_positive = |self| self > 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect I16.is_eq(3, 3)
			##
			## expect !I16.is_eq(3, 4)
			## ```
			is_eq : I16, I16 -> Bool

			## Feed an [I16] into a [Hasher].
			to_hash : I16, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_i16(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect I16.is_gt(5, 3)
			##
			## expect !I16.is_gt(3, 3)
			## ```
			is_gt : I16, I16 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect I16.is_gte(3, 3)
			##
			## expect !I16.is_gte(2, 3)
			## ```
			is_gte : I16, I16 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect I16.is_lt(3, 5)
			##
			## expect !I16.is_lt(3, 3)
			## ```
			is_lt : I16, I16 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect I16.is_lte(3, 3)
			##
			## expect !I16.is_lte(5, 3)
			## ```
			is_lte : I16, I16 -> Bool

			## Compare two [I16] values and return their ordering.
			## ```roc
			## expect I16.order_relative_to(1, 2) == Before
			##
			## expect I16.order_relative_to(2, 2) == Same
			##
			## expect I16.order_relative_to(3, 2) == After
			## ```
			order_relative_to : I16, I16 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(i16_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect I16.is_even(4)
			##
			## expect !I16.is_even(5)
			## ```
			is_even : I16 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect I16.is_odd(5)
			##
			## expect !I16.is_odd(4)
			## ```
			is_odd : I16 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect I16.is_multiple_of(12, 3)
			##
			## expect I16.is_multiple_of(0, 0)
			##
			## expect !I16.is_multiple_of(5, 0)
			##
			## expect I16.is_multiple_of(I16.lowest, -1)
			## ```
			is_multiple_of : I16, I16 -> Bool
			is_multiple_of = |value, divisor| signed_is_multiple_of(0, -1, value, divisor)

			## Returns the greater of two [I16] values.
			## ```roc
			## expect I16.max(5, 3) == 5
			##
			## expect I16.max(-3, -1) == -1
			## ```
			max : I16, I16 -> I16
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [I16] values.
			## ```roc
			## expect I16.min(5, 3) == 3
			##
			## expect I16.min(-3, -1) == -3
			## ```
			min : I16, I16 -> I16
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Negate an [I16]. Crashes on `-32768`, since `32768` does not fit in an [I16].
			## ```roc
			## expect I16.negate(3) == -3
			##
			## expect I16.negate(-3) == 3
			## ```
			negate : I16 -> I16

			## Return the absolute value of an [I16]. Crashes on `-32768`, since `32768`
			## does not fit in an [I16].
			## ```roc
			## expect I16.abs(3) == 3
			##
			## expect I16.abs(-3) == 3
			## ```
			abs : I16 -> I16

			## Add two [I16] values.
			## ```roc
			## expect I16.plus(2, 3) == 5
			## ```
			plus : I16, I16 -> I16

			## Add two [I16] values, wrapping on overflow.
			## ```roc
			## expect I16.plus_wrap(I16.highest, 1) == I16.lowest
			## ```
			plus_wrap : I16, I16 -> I16

			## Return `Bool.True` if adding these values would overflow an [I16].
			plus_overflows : I16, I16 -> Bool

			## Add two [I16] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in an [I16].
			plus_try : I16, I16 -> Try(I16, [Overflow])
			plus_try = |a, b| signed_plus_try(a, b)

			range_len_if_known : I16, I16, I16, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step <= 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u64(lower.abs_diff(upper).to_u64(), step.abs_diff(0).to_u64(), upper_bound)
				}

			range_iter : I16, I16, I16, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(I16)
			range_iter = range_iter_standard

			range_exclusive_to : I16, I16 -> Range(I16)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : I16, I16 -> Range(I16)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : I16, I16 -> Range(I16)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : I16, I16 -> Range(I16)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [I16] values, saturating at [I16.highest] or [I16.lowest] on overflow rather than wrapping around.
			## ```roc
			## expect I16.plus_saturated(I16.highest, 1) == I16.highest
			##
			## expect I16.plus_saturated(I16.lowest, -1) == I16.lowest
			##
			## expect I16.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : I16, I16 -> I16
			plus_saturated = |a, b|
				if (a.plus_overflows(b))
					if (b > 0)
						highest
					else
						lowest
				else
					a.plus_wrap(b)

			## Subtract the second [I16] from the first.
			## ```roc
			## expect I16.minus(5, 3) == 2
			## ```
			minus : I16, I16 -> I16

			## Subtract the second [I16] from the first, wrapping on overflow.
			## ```roc
			## expect I16.minus_wrap(I16.lowest, 1) == I16.highest
			## ```
			minus_wrap : I16, I16 -> I16

			## Return `Bool.True` if subtracting these values would overflow an [I16].
			minus_overflows : I16, I16 -> Bool

			## Subtract the second [I16] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in an [I16].
			minus_try : I16, I16 -> Try(I16, [Overflow])
			minus_try = |a, b| signed_minus_try(a, b)

			## Subtract the second [I16] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect I16.minus_saturated(I16.lowest, 1) == I16.lowest
			##
			## expect I16.minus_saturated(I16.highest, -1) == I16.highest
			##
			## expect I16.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : I16, I16 -> I16
			minus_saturated = |a, b| signed_minus_saturated(I16.lowest, I16.highest, 0, a, b)

			## Multiply two [I16] values.
			## ```roc
			## expect I16.times(4, 3) == 12
			## ```
			times : I16, I16 -> I16

			## Multiply two [I16] values, wrapping on overflow.
			## ```roc
			## expect I16.times_wrap(I16.lowest, -1) == I16.lowest
			## ```
			times_wrap : I16, I16 -> I16

			## Return `Bool.True` if multiplying these values would overflow an [I16].
			times_overflows : I16, I16 -> Bool

			## Multiply two [I16] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in an [I16].
			times_try : I16, I16 -> Try(I16, [Overflow])
			times_try = |a, b| signed_times_try(a, b)

			## Multiply two [I16] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect I16.times_saturated(I16.highest, 2) == I16.highest
			##
			## expect I16.times_saturated(I16.lowest, 2) == I16.lowest
			##
			## expect I16.times_saturated(4, 3) == 12
			## ```
			times_saturated : I16, I16 -> I16
			times_saturated = |a, b| signed_times_saturated(I16.lowest, I16.highest, 0, a, b)

			## Raise the first [I16] value to the power of the second.
			## Crashes if the exact result does not fit in [I16].
			## ```roc
			## expect I16.pow(2, 3) == 8
			##
			## expect I16.pow(5, 0) == 1
			## ```
			pow : I16, I16 -> I16
			pow = |base, exponent|
				match I16.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
					Err(Underflow) => {
						crash "Integer exponentiation underflowed"
					}
				}

			## Raise the first [I16] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect I16.pow_try(2, 3) == Ok(8)
			##
			## expect I16.pow_try(I16.highest, 2) == Err(Overflow)
			##
			## expect I16.pow_try(2, -1) == Err(Underflow)
			##
			## expect I16.pow_try(-1, -3) == Ok(-1)
			## ```
			pow_try : I16, I16 -> Try(I16, [Overflow, Underflow])
			pow_try = |base, exponent| signed_pow_try(I16.lowest, I16.highest, 0, 1, 2, -1, base, exponent)

			## Divide the first [I16] by the second, discarding any remainder. Crashes if the second [I16] is zero.
			## ```roc
			## expect I16.div_by(10, 2) == 5
			##
			## expect I16.div_by(11, 2) == 5
			## ```
			div_by : I16, I16 -> I16

			## Divide the first [I16] by the second. Returns `Err(DivByZero)` if
			## the divisor is zero, or `Err(Overflow)` for `I16.lowest / -1`.
			div_try : I16, I16 -> Try(I16, [DivByZero, Overflow])
			div_try = |a, b| signed_div_try(I16.lowest, 0, -1, a, b)

			## Divide the first [I16] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [I16].
			## ```roc
			## expect I16.div_ceil_by(7, 2) == 4
			##
			## expect I16.div_ceil_by(8, 2) == 4
			##
			## expect I16.div_ceil_by(-7, 2) == -3
			##
			## expect I16.div_ceil_by(-7, -2) == 4
			## ```
			div_ceil_by : I16, I16 -> I16
			div_ceil_by = |a, b|
				match I16.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
					Err(Overflow) => {
						crash "integer ceiling division overflowed"
					}
				}

			## Divide the first [I16] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect I16.div_ceil_try(7, 2) == Ok(4)
			##
			## expect I16.div_ceil_try(1, 0) == Err(DivByZero)
			##
			## expect I16.div_ceil_try(I16.lowest, -1) == Err(Overflow)
			## ```
			div_ceil_try : I16, I16 -> Try(I16, [DivByZero, Overflow])
			div_ceil_try = |a, b| signed_div_ceil_try(I16.lowest, 0, 1, -1, a, b)

			## Divide the first [I16] by the second, rounding the result toward negative infinity.
			## ```roc
			## expect I16.div_floor_by(7, 2) == 3
			##
			## expect I16.div_floor_by(-7, 2) == -4
			##
			## expect I16.div_floor_by(7, -2) == -4
			##
			## expect I16.div_floor_by(-7, -2) == 3
			## ```
			div_floor_by : I16, I16 -> I16
			div_floor_by = |a, b| {
				quotient = I16.div_trunc_by(a, b)
				remainder = I16.rem_by(a, b)
				if remainder != 0 and ((a < 0 and b > 0) or (a > 0 and b < 0)) {
					quotient - 1
				} else {
					quotient
				}
			}

			## Divide the first [I16] by the second, truncating toward zero.
			## ```roc
			## expect I16.div_trunc_by(7, 2) == 3
			##
			## expect I16.div_trunc_by(-7, 2) == -3
			## ```
			div_trunc_by : I16, I16 -> I16

			## Return the remainder of dividing the first [I16] by the second. The
			## sign of the result matches the sign of the dividend.
			## ```roc
			## expect I16.rem_by(7, 3) == 1
			##
			## expect I16.rem_by(-7, 3) == -1
			## ```
			rem_by : I16, I16 -> I16

			## Return the modulus of the first [I16] by the second: the remainder left
			## after dividing with the quotient rounded toward negative infinity, as
			## [I16.div_floor_by] does. The result is `0` or has the sign of the
			## divisor, and its absolute value is less than the absolute value of the
			## divisor. Unlike [I16.rem_by], whose result has the sign of the dividend,
			## a negative divisor gives a result from just above the divisor up to `0`.
			## ```roc
			## expect I16.mod_by(7, 3) == 1
			##
			## expect I16.mod_by(-7, 3) == 2
			##
			## expect I16.mod_by(7, -3) == -2
			## ```
			mod_by : I16, I16 -> I16

			## Return the absolute difference between two [I16] values as a [U16].
			## The result is a [U16] because the difference between two [I16] values
			## can be as large as `65535`, which does not fit in an [I16].
			## ```roc
			## expect I16.abs_diff(2, 5) == 3
			##
			## expect I16.abs_diff(-1, 5) == 6
			## ```
			abs_diff : I16, I16 -> U16

			## Shift the bits of an [I16] to the left by the given number of
			## positions. Bits shifted past the most significant bit are discarded,
			## and zeros are shifted in on the right.
			## The count is taken modulo 16, so shifting by 16 leaves the value unchanged and shifting by 17 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect I16.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect I16.shl_wrap(0b0000_0001, 16) == 0b0000_0001
			## ```
			shl_wrap : I16, U8 -> I16

			## Shift the bits of an [I16] to the right by the given number of
			## positions, preserving the sign ("arithmetic shift"). The sign bit
			## is shifted in on the left, so negative values remain negative. Each
			## right shift by one is equivalent to integer division by 2 (rounding
			## toward negative infinity).
			## The count is taken modulo 16, so shifting by 16 leaves the value unchanged and shifting by 17 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I16.shr_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -32 == 0b1111_1111_1110_0000
			## # -8 == 0b1111_1111_1111_1000
			## expect I16.shr_wrap(-32, 2) == -8
			##
			## # 0b0010_0000 == 32
			## expect I16.shr_wrap(0b0010_0000, 16) == 0b0010_0000
			## ```
			shr_wrap : I16, U8 -> I16

			## Shift the bits of an [I16] to the right by the given number of
			## positions, filling the vacated high bits with zeros ("zero-fill").
			## The count is taken modulo 16, so shifting by 16 leaves the value unchanged and shifting by 17 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I16.shr_zf_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -1 == 0b1111_1111_1111_1111
			## # 0b0000_1111 == 15
			## expect I16.shr_zf_wrap(-1, 12) == 0b0000_1111
			##
			## # 0b0010_0000 == 32
			## expect I16.shr_zf_wrap(0b0010_0000, 16) == 0b0010_0000
			## ```
			shr_zf_wrap : I16, U8 -> I16

			## Returns the bitwise AND of two [I16] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect I16.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			##
			## # -8 == 0b1111_1111_1111_1000
			## # 0b0001_1111 == 31
			## # 0b0001_1000 == 24
			## expect I16.bitwise_and(-8, 0b0001_1111) == 0b0001_1000
			## ```
			bitwise_and : I16, I16 -> I16

			## Returns the bitwise OR of two [I16] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect I16.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			##
			## # -8 == 0b1111_1111_1111_1000
			## # 0b0000_0101 == 5
			## # -3 == 0b1111_1111_1111_1101
			## expect I16.bitwise_or(-8, 0b0000_0101) == -3
			## ```
			bitwise_or : I16, I16 -> I16

			## Returns the bitwise XOR of two [I16] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect I16.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			##
			## # -1 == 0b1111_1111_1111_1111
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1010
			## expect I16.bitwise_xor(-1, 0b0000_0101) == -6
			## ```
			bitwise_xor : I16, I16 -> I16

			## Returns the bitwise NOT of an [I16] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`. For signed integers
			## this is equivalent to `-value - 1`.
			## ```roc
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1010
			## expect I16.bitwise_not(0b0000_0101) == -6
			## ```
			bitwise_not : I16 -> I16

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # -1 == 0b1111_1111_1111_1111
			## expect I16.count_leading_zero_bits(-1) == 0
			##
			## # 0b0000_0000 == 0
			## expect I16.count_leading_zero_bits(0b0000_0000) == 16
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : I16 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # -8 == 0b1111_1111_1111_1000
			## expect I16.count_trailing_zero_bits(-8) == 3
			##
			## # 0b0000_0000 == 0
			## expect I16.count_trailing_zero_bits(0b0000_0000) == 16
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : I16 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # -1 == 0b1111_1111_1111_1111
			## expect I16.count_one_bits(-1) == 16
			##
			## # 0b0000_0000 == 0
			## expect I16.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : I16 -> U8

			## Read a little-endian [I16] from the two bytes at the given byte
			## index. Returns `Err(OutOfBounds)` unless
			## `index + 2 <= List.len(bytes)`.
			## ```roc
			## expect I16.from_le_bytes([0x00, 0x80], 0) == Ok(I16.lowest)
			##
			## expect I16.from_le_bytes([0x00], 0) == Err(OutOfBounds)
			## ```
			from_le_bytes : List(U8), U64 -> Try(I16, [OutOfBounds])
			from_le_bytes = |bytes, index| {
				len = List.len(bytes)
				# 2 items starting at `index` fit when `index < len - 1`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(1) {
					Err(OutOfBounds)
				} else {
					Ok(i16_from_le_bytes_unchecked(bytes, index))
				}
			}

			## Iterator of integers beginning with this `I16` and ending with the other `I16`.
			## (Use [I16.until] instead to end with the other `I16` minus one.)
			## Returns an empty iterator if this `I16` is greater than the other.
			## ```roc
			## expect Iter.fold(I16.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(I16.to(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0, 1]
			##
			## expect Iter.fold(I16.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : I16, I16 -> Iter(I16)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						Ok(I64.to_u64_wrap(I16.to_i64(end) - I16.to_i64(start) + 1))
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match I16.plus_try(start, 1) {
										Ok(next) => if next <= end {
											I16.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `I16` and ending with the other `I16` minus one.
			## (Use [I16.to] instead to end with the other `I16` exactly, instead of minus one.)
			## Returns an empty iterator if this `I16` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(I16.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(I16.until(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0]
			##
			## expect Iter.fold(I16.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : I16, I16 -> Iter(I16)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						Ok(I64.to_u64_wrap(I16.to_i64(end) - I16.to_i64(start)))
					},
					|current|
						if current < end {
							match I16.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Build an [I16] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in an
			## [I16] (`-32768` to `32767`), or if any item is not a valid digit.
			## The result is always non-negative; to build a negative value, [I16.negate]
			## the result.
			## ```roc
			## expect I16.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(I16, [OutOfRange])
			from_int_digits = |digits| i16_from_int_digits(digits)

			## Convert a numeric literal into an [I16]. This is the hook the
			## compiler uses when a literal is given type [I16]; most code should
			## parse user text with [I16.from_str] instead.
			from_numeral : Numeral -> Try(I16, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| i16_from_str(str))

			## Parse an [I16] from a [Str]. Returns `Err(BadNumStr)` if the string
			## is not a valid integer, or if the parsed value does not fit in an
			## [I16] (`-32768` to `32767`).
			## ```roc
			## expect I16.from_str("42") == Ok(42)
			##
			## expect I16.from_str("-1") == Ok(-1)
			##
			## expect I16.from_str("40000") == Err(BadNumStr)
			## ```
			from_str : Str -> Try(I16, [BadNumStr])
			from_str = |str| i16_from_str(str)

			## Parse a [I16] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [I16.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [I16], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect I16.from_str_prefix("12,34") == Ok({ value: 12, rest: ",34" })
			##
			## expect I16.from_str_prefix("-7abc") == Ok({ value: -7, rest: "abc" })
			##
			## expect I16.from_str_prefix("0b12") == Ok({ value: 1, rest: "2" })
			##
			## expect I16.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : I16, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = i16_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [I16] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [I16.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect I16.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : I16, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = i16_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers

			## Convert an [I16] to an [I8], wrapping on overflow. Values from `-128`
			## to `127` are preserved; other values wrap by truncating to the low 8
			## bits and reinterpreting them in two's complement.
			## ```roc
			## expect I16.to_i8_wrap(42) == 42
			##
			## expect I16.to_i8_wrap(200) == -56
			## ```
			to_i8_wrap : I16 -> I8

			## Convert an [I16] to an [I8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-128` to `127` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I16.to_i8_try(42) == Ok(42)
			##
			## expect I16.to_i8_try(200) == Err(OutOfRange)
			## ```
			to_i8_try : I16 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range(i16_to_i8_try_raw(num))

			## No-op: leave an [I16] unchanged as an [I16].
			to_i16 : I16 -> I16
			to_i16 = |self| self

			## Leave an [I16] unchanged as an [I16]. Always succeeds.
			to_i16_try : I16 -> Try(I16, _never_fails)
			to_i16_try = |self| Ok(self)

			## No-op: leave an [I16] unchanged as an [I16].
			to_i16_wrap : I16 -> I16
			to_i16_wrap = |self| self

			## Convert an [I16] to an [I32]. This widening conversion preserves
			## every [I16] value exactly.
			to_i32 : I16 -> I32

			## Convert an [I16] to an [I64]. This widening conversion preserves
			## every [I16] value exactly.
			to_i64 : I16 -> I64

			## Convert an [I16] to an [I128]. This widening conversion preserves
			## every [I16] value exactly.
			to_i128 : I16 -> I128

			# Conversions to unsigned integers (all lossy for negative values)

			## Convert an [I16] to a [U8], wrapping on overflow. Values from `0` to
			## `255` are preserved; other values wrap by truncating to the low 8
			## bits (two's complement reinterpretation of those bits).
			## ```roc
			## expect I16.to_u8_wrap(42) == 42
			##
			## expect I16.to_u8_wrap(-1) == 255
			## ```
			to_u8_wrap : I16 -> U8

			## Convert an [I16] to a [U8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `255` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I16.to_u8_try(42) == Ok(42)
			##
			## expect I16.to_u8_try(-1) == Err(OutOfRange)
			## ```
			to_u8_try : I16 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range(i16_to_u8_try_raw(num))

			## Convert an [I16] to a [U16], wrapping on overflow. Non-negative
			## values are preserved; negative values wrap into the upper end of the
			## [U16] range (two's complement reinterpretation of the bits).
			## ```roc
			## expect I16.to_u16_wrap(42) == 42
			##
			## expect I16.to_u16_wrap(-1) == 65535
			## ```
			to_u16_wrap : I16 -> U16

			## Convert an [I16] to a [U16], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I16.to_u16_try(42) == Ok(42)
			##
			## expect I16.to_u16_try(-1) == Err(OutOfRange)
			## ```
			to_u16_try : I16 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range(i16_to_u16_try_raw(num))

			## Convert an [I16] to a [U32], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U32] range (two's complement reinterpretation of
			## the sign-extended bits).
			## ```roc
			## expect I16.to_u32_wrap(42) == 42
			##
			## expect I16.to_u32_wrap(-1) == 4294967295
			## ```
			to_u32_wrap : I16 -> U32

			## Convert an [I16] to a [U32], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I16.to_u32_try(42) == Ok(42)
			##
			## expect I16.to_u32_try(-1) == Err(OutOfRange)
			## ```
			to_u32_try : I16 -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range(i16_to_u32_try_raw(num))

			## Convert an [I16] to a [U64], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U64] range (two's complement reinterpretation of
			## the sign-extended bits).
			## ```roc
			## expect I16.to_u64_wrap(42) == 42
			##
			## expect I16.to_u64_wrap(-1) == 18446744073709551615
			## ```
			to_u64_wrap : I16 -> U64

			## Convert an [I16] to a [U64], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I16.to_u64_try(42) == Ok(42)
			##
			## expect I16.to_u64_try(-1) == Err(OutOfRange)
			## ```
			to_u64_try : I16 -> Try(U64, [OutOfRange])
			to_u64_try = |num| out_of_range(i16_to_u64_try_raw(num))

			## Convert an [I16] to a [U128], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U128] range (two's complement reinterpretation
			## of the sign-extended bits).
			## ```roc
			## expect I16.to_u128_wrap(42) == 42
			## ```
			to_u128_wrap : I16 -> U128

			## Convert an [I16] to a [U128], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I16.to_u128_try(42) == Ok(42)
			##
			## expect I16.to_u128_try(-1) == Err(OutOfRange)
			## ```
			to_u128_try : I16 -> Try(U128, [OutOfRange])
			to_u128_try = |num| out_of_range(i16_to_u128_try_raw(num))

			# Conversions to floating point (all safe)
			## Convert an [I16] to an [F32]. Every [I16] value is exactly
			## representable as an [F32].
			to_f32 : I16 -> F32

			## Convert an [I16] to an [F64]. Every [I16] value is exactly
			## representable as an [F64].
			to_f64 : I16 -> F64

			## Convert an [I16] to a [Dec]. Every [I16] value is exactly
			## representable as a [Dec].
			to_dec : I16 -> Dec

			# Encode an I16 using a format that provides encode_i16
			encode : I16, fmt -> Try(encoded, err)
				where [fmt.encode_i16 : fmt, I16 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_i16(self)
			}

			decode : src, fmt -> (Try(I16, err), src)
				where [fmt.decode_i16 : fmt, src -> (Try(I16, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_i16(format, source)
			}
		}

		U32 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [U32] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect U32.default() == 0
			## ```
			default : () -> U32
			default = || 0

			## The highest value representable by a [U32], which is `4294967295`.
			## ```roc
			## expect U32.highest == 4294967295
			## ```
			highest : U32
			highest = 4294967295

			## The lowest value representable by a [U32], which is `0`.
			## ```roc
			## expect U32.lowest == 0
			## ```
			lowest : U32
			lowest = 0

			## Convert a [U32] to its decimal string representation.
			## ```roc
			## expect U32.to_str(42) == "42"
			## ```
			to_str : U32 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect U32.is_zero(0)
			##
			## expect !U32.is_zero(7)
			## ```
			is_zero : U32 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect U32.is_eq(3, 3)
			##
			## expect !U32.is_eq(3, 4)
			## ```
			is_eq : U32, U32 -> Bool

			## Feed a [U32] into a [Hasher].
			to_hash : U32, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_u32(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect U32.is_gt(5, 3)
			##
			## expect !U32.is_gt(3, 3)
			## ```
			is_gt : U32, U32 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect U32.is_gte(3, 3)
			##
			## expect !U32.is_gte(2, 3)
			## ```
			is_gte : U32, U32 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect U32.is_lt(3, 5)
			##
			## expect !U32.is_lt(3, 3)
			## ```
			is_lt : U32, U32 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect U32.is_lte(3, 3)
			##
			## expect !U32.is_lte(5, 3)
			## ```
			is_lte : U32, U32 -> Bool

			## Compare two [U32] values and return their ordering.
			## ```roc
			## expect U32.order_relative_to(1, 2) == Before
			##
			## expect U32.order_relative_to(2, 2) == Same
			##
			## expect U32.order_relative_to(3, 2) == After
			## ```
			order_relative_to : U32, U32 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(u32_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect U32.is_even(4)
			##
			## expect !U32.is_even(5)
			## ```
			is_even : U32 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect U32.is_odd(5)
			##
			## expect !U32.is_odd(4)
			## ```
			is_odd : U32 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect U32.is_multiple_of(12, 3)
			##
			## expect U32.is_multiple_of(0, 0)
			##
			## expect !U32.is_multiple_of(5, 0)
			## ```
			is_multiple_of : U32, U32 -> Bool
			is_multiple_of = |value, divisor| unsigned_is_multiple_of(0, value, divisor)

			## Returns the greater of two [U32] values.
			## ```roc
			## expect U32.max(5, 3) == 5
			## ```
			max : U32, U32 -> U32
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [U32] values.
			## ```roc
			## expect U32.min(5, 3) == 3
			## ```
			min : U32, U32 -> U32
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Add two [U32] values.
			## ```roc
			## expect U32.plus(2, 3) == 5
			## ```
			plus : U32, U32 -> U32

			## Add two [U32] values, wrapping on overflow.
			## ```roc
			## expect U32.plus_wrap(U32.highest, 1) == 0
			## ```
			plus_wrap : U32, U32 -> U32

			## Return `Bool.True` if adding these values would overflow a [U32].
			plus_overflows : U32, U32 -> Bool

			## Add two [U32] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in a [U32].
			plus_try : U32, U32 -> Try(U32, [Overflow])
			plus_try = |a, b| unsigned_plus_try(a, b)

			range_len_if_known : U32, U32, U32, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step == 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u64(lower.abs_diff(upper).to_u64(), step.to_u64(), upper_bound)
				}

			range_iter : U32, U32, U32, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(U32)
			range_iter = range_iter_standard

			range_exclusive_to : U32, U32 -> Range(U32)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : U32, U32 -> Range(U32)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : U32, U32 -> Range(U32)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : U32, U32 -> Range(U32)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [U32] values, saturating at [U32.highest] on overflow rather than wrapping around.
			## ```roc
			## expect U32.plus_saturated(U32.highest, 1) == U32.highest
			##
			## expect U32.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : U32, U32 -> U32
			plus_saturated = |a, b| unsigned_plus_saturated(U32.highest, a, b)

			## Subtract the second [U32] from the first.
			## ```roc
			## expect U32.minus(5, 3) == 2
			## ```
			minus : U32, U32 -> U32

			## Subtract the second [U32] from the first, wrapping on overflow.
			## ```roc
			## expect U32.minus_wrap(0, 1) == U32.highest
			## ```
			minus_wrap : U32, U32 -> U32

			## Return `Bool.True` if subtracting these values would overflow a [U32].
			minus_overflows : U32, U32 -> Bool

			## Subtract the second [U32] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in a [U32].
			minus_try : U32, U32 -> Try(U32, [Overflow])
			minus_try = |a, b| unsigned_minus_try(a, b)

			## Subtract the second [U32] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect U32.minus_saturated(0, 1) == 0
			##
			## expect U32.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : U32, U32 -> U32
			minus_saturated = |a, b| unsigned_minus_saturated(0, a, b)

			## Multiply two [U32] values.
			## ```roc
			## expect U32.times(4, 3) == 12
			## ```
			times : U32, U32 -> U32

			## Multiply two [U32] values, wrapping on overflow.
			## ```roc
			## expect U32.times_wrap(U32.highest, 2) == U32.highest - 1
			## ```
			times_wrap : U32, U32 -> U32

			## Return `Bool.True` if multiplying these values would overflow a [U32].
			times_overflows : U32, U32 -> Bool

			## Multiply two [U32] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in a [U32].
			times_try : U32, U32 -> Try(U32, [Overflow])
			times_try = |a, b| unsigned_times_try(a, b)

			## Multiply two [U32] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect U32.times_saturated(U32.highest, 2) == U32.highest
			##
			## expect U32.times_saturated(4, 3) == 12
			## ```
			times_saturated : U32, U32 -> U32
			times_saturated = |a, b| unsigned_times_saturated(U32.highest, a, b)

			## Raise the first [U32] value to the power of the second.
			## Crashes if the exact result does not fit in [U32].
			## ```roc
			## expect U32.pow(2, 3) == 8
			##
			## expect U32.pow(5, 0) == 1
			## ```
			pow : U32, U32 -> U32
			pow = |base, exponent|
				match U32.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
				}

			## Raise the first [U32] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect U32.pow_try(2, 3) == Ok(8)
			##
			## expect U32.pow_try(U32.highest, 2) == Err(Overflow)
			## ```
			pow_try : U32, U32 -> Try(U32, [Overflow])
			pow_try = |base, exponent| unsigned_pow_try(U32.highest, 0, 1, 2, base, exponent)

			## Divide the first [U32] by the second, discarding any remainder. Crashes if the second [U32] is zero.
			## ```roc
			## expect U32.div_by(10, 2) == 5
			##
			## expect U32.div_by(11, 2) == 5
			## ```
			div_by : U32, U32 -> U32

			## Divide the first [U32] by the second, returning `Err(DivByZero)`
			## instead of crashing if the divisor is zero.
			div_try : U32, U32 -> Try(U32, [DivByZero])
			div_try = |a, b| unsigned_div_try(0, a, b)

			## Divide the first [U32] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [U32].
			## ```roc
			## expect U32.div_ceil_by(7, 2) == 4
			##
			## expect U32.div_ceil_by(8, 2) == 4
			## ```
			div_ceil_by : U32, U32 -> U32
			div_ceil_by = |a, b|
				match U32.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
				}

			## Divide the first [U32] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect U32.div_ceil_try(7, 2) == Ok(4)
			##
			## expect U32.div_ceil_try(1, 0) == Err(DivByZero)
			## ```
			div_ceil_try : U32, U32 -> Try(U32, [DivByZero])
			div_ceil_try = |a, b| unsigned_div_ceil_try(0, 1, a, b)

			## Divide the first [U32] by the second, rounding the result toward negative infinity.
			## For unsigned integers this behaves the same as [U32.div_by].
			## ```roc
			## expect U32.div_floor_by(7, 2) == 3
			## ```
			div_floor_by : U32, U32 -> U32
			div_floor_by = |a, b| U32.div_by(a, b)

			## Divide the first [U32] by the second, truncating down (toward zero). For unsigned
			## integers this behaves the same as [U32.div_by].
			## ```roc
			## expect U32.div_trunc_by(7, 2) == 3
			## ```
			div_trunc_by : U32, U32 -> U32

			## Return the remainder of dividing the first [U32] by the second.
			## ```roc
			## expect U32.rem_by(7, 3) == 1
			## ```
			rem_by : U32, U32 -> U32

			## Return the modulus of the first [U32] by the second. The modulus is the
			## remainder left after dividing one number by another, and is always in
			## the range `0` up to (but not including) the divisor. For unsigned
			## integers this behaves the same as [U32.rem_by].
			## ```roc
			## expect U32.mod_by(7, 3) == 1
			## ```
			mod_by : U32, U32 -> U32

			## Return the absolute difference between two [U32] values.
			## ```roc
			## expect U32.abs_diff(2, 5) == 3
			##
			## expect U32.abs_diff(5, 2) == 3
			## ```
			abs_diff : U32, U32 -> U32

			## Shift the bits of a [U32] to the left by the given number of positions.
			## Bits shifted past the most significant bit are discarded, and zeros
			## are shifted in on the right. Each left shift by one is equivalent to
			## multiplying by 2 (modulo 4294967296).
			## The count is taken modulo 32, so shifting by 32 leaves the value unchanged and shifting by 33 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect U32.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect U32.shl_wrap(0b0000_0001, 32) == 0b0000_0001
			## ```
			shl_wrap : U32, U8 -> U32

			## Shift the bits of a [U32] to the right by the given number of positions.
			## Bits shifted past the least significant bit are discarded, and zeros
			## are shifted in on the left. Each right shift by one is equivalent to
			## integer division by 2. For unsigned integers this behaves the same as
			## [U32.shr_zf_wrap].
			## The count is taken modulo 32, so shifting by 32 leaves the value unchanged and shifting by 33 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U32.shr_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U32.shr_wrap(0b0010_0000, 32) == 0b0010_0000
			## ```
			shr_wrap : U32, U8 -> U32

			## Shift the bits of a [U32] to the right by the given number of positions,
			## filling the vacated high bits with zeros ("zero-fill"). For unsigned
			## integers this behaves the same as [U32.shr_wrap].
			## The count is taken modulo 32, so shifting by 32 leaves the value unchanged and shifting by 33 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U32.shr_zf_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U32.shr_zf_wrap(0b0010_0000, 32) == 0b0010_0000
			## ```
			shr_zf_wrap : U32, U8 -> U32

			## Returns the bitwise AND of two [U32] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect U32.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			## ```
			bitwise_and : U32, U32 -> U32

			## Returns the bitwise OR of two [U32] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect U32.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			## ```
			bitwise_or : U32, U32 -> U32

			## Returns the bitwise XOR of two [U32] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect U32.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			## ```
			bitwise_xor : U32, U32 -> U32

			## Returns the bitwise NOT of a [U32] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b1111_1111_1111_1111_1111_1111_1111_1010 == 4294967290
			## expect U32.bitwise_not(0b0000_0101) == 0b1111_1111_1111_1111_1111_1111_1111_1010
			## ```
			bitwise_not : U32 -> U32

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # 0b0000_0001 == 1
			## expect U32.count_leading_zero_bits(0b0000_0001) == 31
			##
			## # 0b0000_0000 == 0
			## expect U32.count_leading_zero_bits(0b0000_0000) == 32
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : U32 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # 0b0000_1000 == 8
			## expect U32.count_trailing_zero_bits(0b0000_1000) == 3
			##
			## # 0b0000_0000 == 0
			## expect U32.count_trailing_zero_bits(0b0000_0000) == 32
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : U32 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # 0b0000_1011 == 11
			## expect U32.count_one_bits(0b0000_1011) == 3
			##
			## # 0b0000_0000 == 0
			## expect U32.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : U32 -> U8

			## Read a little-endian [U32] from the four bytes at the given byte
			## index. Returns `Err(OutOfBounds)` unless
			## `index + 4 <= List.len(bytes)`.
			## ```roc
			## expect U32.from_le_bytes([0x78, 0x56, 0x34, 0x12], 0) == Ok(0x12345678)
			##
			## expect U32.from_le_bytes([0x78, 0x56, 0x34], 0) == Err(OutOfBounds)
			## ```
			from_le_bytes : List(U8), U64 -> Try(U32, [OutOfBounds])
			from_le_bytes = |bytes, index| {
				len = List.len(bytes)
				# 4 items starting at `index` fit when `index < len - 3`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(3) {
					Err(OutOfBounds)
				} else {
					Ok(u32_from_le_bytes_unchecked(bytes, index))
				}
			}

			## Iterator of integers beginning with this `U32` and ending with the other `U32`.
			## (Use [U32.until] instead to end with the other `U32` minus one.)
			## Returns an empty iterator if this `U32` is greater than the other.
			## ```roc
			## expect Iter.fold(U32.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(U32.to(3, 3), [], |acc, item| acc.append(item)) == [3]
			##
			## expect Iter.fold(U32.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : U32, U32 -> Iter(U32)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						Ok(U32.to_u64(end) - U32.to_u64(start) + 1)
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match U32.plus_try(start, 1) {
										Ok(next) => if next <= end {
											U32.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `U32` and ending with the other `U32` minus one.
			## (Use [U32.to] instead to end with the other `U32` exactly, instead of minus one.)
			## Returns an empty iterator if this `U32` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(U32.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(U32.until(3, 3), [], |acc, item| acc.append(item)) == []
			##
			## expect Iter.fold(U32.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : U32, U32 -> Iter(U32)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						Ok(U32.to_u64(end) - U32.to_u64(start))
					},
					|current|
						if current < end {
							match U32.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Build a [U32] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in a
			## [U32] (`0` to `4294967295`), or if any item is not a valid digit.
			## ```roc
			## expect U32.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(U32, [OutOfRange])
			from_int_digits = |digits| u32_from_int_digits(digits)

			## Convert a numeric literal into a [U32]. This is the hook the
			## compiler uses when a literal is given type [U32]; most code should
			## parse user text with [U32.from_str] instead.
			from_numeral : Numeral -> Try(U32, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| u32_from_str(str))

			## Parse a [U32] from a [Str]. Returns `Err(BadNumStr)` if the string is
			## not a valid non-negative integer, or if the parsed value does not fit
			## in a [U32] (`0` to `4294967295`).
			## ```roc
			## expect U32.from_str("42") == Ok(42)
			##
			## expect U32.from_str("-1") == Err(BadNumStr)
			## ```
			from_str : Str -> Try(U32, [BadNumStr])
			from_str = |str| u32_from_str(str)

			## Parse a [U32] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [U32.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [U32], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect U32.from_str_prefix("12,34") == Ok({ value: 12, rest: ",34" })
			##
			## expect U32.from_str_prefix("-5") == Err(OutOfRange)
			##
			## expect U32.from_str_prefix("0b12") == Ok({ value: 1, rest: "2" })
			##
			## expect U32.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : U32, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = u32_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [U32] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [U32.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect U32.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : U32, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = u32_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers

			## Convert a [U32] to an [I8], wrapping on overflow. Values from `0` to
			## `127` are preserved; larger values wrap by truncating to the low 8
			## bits and reinterpreting them in two's complement.
			## ```roc
			## expect U32.to_i8_wrap(42) == 42
			##
			## expect U32.to_i8_wrap(200) == -56
			## ```
			to_i8_wrap : U32 -> I8

			## Convert a [U32] to an [I8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `127` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U32.to_i8_try(42) == Ok(42)
			##
			## expect U32.to_i8_try(200) == Err(OutOfRange)
			## ```
			to_i8_try : U32 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range(u32_to_i8_try_raw(num))

			## Convert a [U32] to an [I16], wrapping on overflow. Values from `0` to
			## `32767` are preserved; larger values wrap by truncating to the low 16
			## bits and reinterpreting them in two's complement.
			## ```roc
			## expect U32.to_i16_wrap(42) == 42
			##
			## expect U32.to_i16_wrap(40000) == -25536
			## ```
			to_i16_wrap : U32 -> I16

			## Convert a [U32] to an [I16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `32767` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U32.to_i16_try(42) == Ok(42)
			##
			## expect U32.to_i16_try(40000) == Err(OutOfRange)
			## ```
			to_i16_try : U32 -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range(u32_to_i16_try_raw(num))

			## Convert a [U32] to an [I32], wrapping on overflow. Values from `0` to
			## `2147483647` are preserved; values from `2147483648` to `4294967295`
			## wrap into the negative range `-2147483648` to `-1` (two's complement
			## reinterpretation of the bits).
			## ```roc
			## expect U32.to_i32_wrap(42) == 42
			##
			## expect U32.to_i32_wrap(3000000000) == -1294967296
			## ```
			to_i32_wrap : U32 -> I32

			## Convert a [U32] to an [I32], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `2147483647` succeed; values from
			## `2147483648` to `4294967295` return `Err(OutOfRange)`.
			## ```roc
			## expect U32.to_i32_try(42) == Ok(42)
			##
			## expect U32.to_i32_try(3000000000) == Err(OutOfRange)
			## ```
			to_i32_try : U32 -> Try(I32, [OutOfRange])
			to_i32_try = |num| out_of_range(u32_to_i32_try_raw(num))

			## Convert a [U32] to an [I64]. This widening conversion preserves
			## every [U32] value exactly.
			to_i64 : U32 -> I64

			## Convert a [U32] to an [I128]. This widening conversion preserves
			## every [U32] value exactly.
			to_i128 : U32 -> I128

			# Conversions to unsigned integers

			## Convert a [U32] to a [U8], wrapping on overflow. Values from `0` to
			## `255` are preserved; larger values wrap by truncating to the low 8
			## bits.
			## ```roc
			## expect U32.to_u8_wrap(42) == 42
			##
			## expect U32.to_u8_wrap(300) == 44
			## ```
			to_u8_wrap : U32 -> U8

			## Convert a [U32] to a [U8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `255` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U32.to_u8_try(42) == Ok(42)
			##
			## expect U32.to_u8_try(300) == Err(OutOfRange)
			## ```
			to_u8_try : U32 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range(u32_to_u8_try_raw(num))

			## Convert a [U32] to a [U16], wrapping on overflow. Values from `0` to
			## `65535` are preserved; larger values wrap by truncating to the low 16
			## bits.
			## ```roc
			## expect U32.to_u16_wrap(42) == 42
			##
			## expect U32.to_u16_wrap(70000) == 4464
			## ```
			to_u16_wrap : U32 -> U16

			## Convert a [U32] to a [U16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `65535` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U32.to_u16_try(42) == Ok(42)
			##
			## expect U32.to_u16_try(70000) == Err(OutOfRange)
			## ```
			to_u16_try : U32 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range(u32_to_u16_try_raw(num))

			## No-op: leave a [U32] unchanged as a [U32].
			to_u32 : U32 -> U32
			to_u32 = |self| self

			## Leave a [U32] unchanged as a [U32]. Always succeeds.
			to_u32_try : U32 -> Try(U32, _never_fails)
			to_u32_try = |self| Ok(self)

			## No-op: leave a [U32] unchanged as a [U32].
			to_u32_wrap : U32 -> U32
			to_u32_wrap = |self| self

			## Convert a [U32] to a [U64]. This widening conversion preserves
			## every [U32] value exactly.
			to_u64 : U32 -> U64

			## Convert a [U32] to a [U128]. This widening conversion preserves
			## every [U32] value exactly.
			to_u128 : U32 -> U128

			# Conversions to floating point (all safe)
			## Convert a [U32] to an [F32]. This conversion may round because
			## [F32] has fewer integer precision bits than [U32].
			to_f32 : U32 -> F32

			## Convert a [U32] to an [F64]. Every [U32] value is exactly
			## representable as an [F64].
			to_f64 : U32 -> F64

			## Convert a [U32] to a [Dec]. Every [U32] value is exactly
			## representable as a [Dec].
			to_dec : U32 -> Dec

			# Encode a U32 using a format that provides encode_u32
			encode : U32, fmt -> Try(encoded, err)
				where [fmt.encode_u32 : fmt, U32 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_u32(self)
			}

			decode : src, fmt -> (Try(U32, err), src)
				where [fmt.decode_u32 : fmt, src -> (Try(U32, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_u32(format, source)
			}
		}

		I32 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [I32] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect I32.default() == 0
			## ```
			default : () -> I32
			default = || 0

			## The highest value representable by an [I32], which is `2147483647`.
			## ```roc
			## expect I32.highest == 2147483647
			## ```
			highest : I32
			highest = 2147483647

			## The lowest value representable by an [I32], which is `-2147483648`.
			## ```roc
			## expect I32.lowest == -2147483648
			## ```
			lowest : I32
			lowest = -2147483648

			## Convert an [I32] to its decimal string representation.
			## ```roc
			## expect I32.to_str(42) == "42"
			##
			## expect I32.to_str(-42) == "-42"
			## ```
			to_str : I32 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect I32.is_zero(0)
			##
			## expect !I32.is_zero(7)
			## ```
			is_zero : I32 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the value is less than `0`.
			## ```roc
			## expect I32.is_negative(-3)
			##
			## expect !I32.is_negative(0)
			## ```
			is_negative : I32 -> Bool
			is_negative = |self| self < 0

			## Returns `Bool.True` if the value is greater than `0`.
			## ```roc
			## expect I32.is_positive(3)
			##
			## expect !I32.is_positive(0)
			## ```
			is_positive : I32 -> Bool
			is_positive = |self| self > 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect I32.is_eq(3, 3)
			##
			## expect !I32.is_eq(3, 4)
			## ```
			is_eq : I32, I32 -> Bool

			## Feed an [I32] into a [Hasher].
			to_hash : I32, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_i32(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect I32.is_gt(5, 3)
			##
			## expect !I32.is_gt(3, 3)
			## ```
			is_gt : I32, I32 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect I32.is_gte(3, 3)
			##
			## expect !I32.is_gte(2, 3)
			## ```
			is_gte : I32, I32 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect I32.is_lt(3, 5)
			##
			## expect !I32.is_lt(3, 3)
			## ```
			is_lt : I32, I32 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect I32.is_lte(3, 3)
			##
			## expect !I32.is_lte(5, 3)
			## ```
			is_lte : I32, I32 -> Bool

			## Compare two [I32] values and return their ordering.
			## ```roc
			## expect I32.order_relative_to(1, 2) == Before
			##
			## expect I32.order_relative_to(2, 2) == Same
			##
			## expect I32.order_relative_to(3, 2) == After
			## ```
			order_relative_to : I32, I32 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(i32_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect I32.is_even(4)
			##
			## expect !I32.is_even(5)
			## ```
			is_even : I32 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect I32.is_odd(5)
			##
			## expect !I32.is_odd(4)
			## ```
			is_odd : I32 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect I32.is_multiple_of(12, 3)
			##
			## expect I32.is_multiple_of(0, 0)
			##
			## expect !I32.is_multiple_of(5, 0)
			##
			## expect I32.is_multiple_of(I32.lowest, -1)
			## ```
			is_multiple_of : I32, I32 -> Bool
			is_multiple_of = |value, divisor| signed_is_multiple_of(0, -1, value, divisor)

			## Returns the greater of two [I32] values.
			## ```roc
			## expect I32.max(5, 3) == 5
			##
			## expect I32.max(-3, -1) == -1
			## ```
			max : I32, I32 -> I32
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [I32] values.
			## ```roc
			## expect I32.min(5, 3) == 3
			##
			## expect I32.min(-3, -1) == -3
			## ```
			min : I32, I32 -> I32
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Negate an [I32]. Crashes on `-2147483648`, since `2147483648` does not fit in an [I32].
			## ```roc
			## expect I32.negate(3) == -3
			##
			## expect I32.negate(-3) == 3
			## ```
			negate : I32 -> I32

			## Return the absolute value of an [I32]. Crashes on `-2147483648`, since
			## `2147483648` does not fit in an [I32].
			## ```roc
			## expect I32.abs(3) == 3
			##
			## expect I32.abs(-3) == 3
			## ```
			abs : I32 -> I32

			## Add two [I32] values.
			## ```roc
			## expect I32.plus(2, 3) == 5
			## ```
			plus : I32, I32 -> I32

			## Add two [I32] values, wrapping on overflow.
			## ```roc
			## expect I32.plus_wrap(I32.highest, 1) == I32.lowest
			## ```
			plus_wrap : I32, I32 -> I32

			## Return `Bool.True` if adding these values would overflow an [I32].
			plus_overflows : I32, I32 -> Bool

			## Add two [I32] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in an [I32].
			plus_try : I32, I32 -> Try(I32, [Overflow])
			plus_try = |a, b| signed_plus_try(a, b)

			range_len_if_known : I32, I32, I32, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step <= 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u64(lower.abs_diff(upper).to_u64(), step.abs_diff(0).to_u64(), upper_bound)
				}

			range_iter : I32, I32, I32, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(I32)
			range_iter = range_iter_standard

			range_exclusive_to : I32, I32 -> Range(I32)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : I32, I32 -> Range(I32)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : I32, I32 -> Range(I32)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : I32, I32 -> Range(I32)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [I32] values, saturating at [I32.highest] or [I32.lowest] on overflow rather than wrapping around.
			## ```roc
			## expect I32.plus_saturated(I32.highest, 1) == I32.highest
			##
			## expect I32.plus_saturated(I32.lowest, -1) == I32.lowest
			##
			## expect I32.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : I32, I32 -> I32
			plus_saturated = |a, b|
				if (a.plus_overflows(b))
					if (b > 0)
						highest
					else
						lowest
				else
					a.plus_wrap(b)

			## Subtract the second [I32] from the first.
			## ```roc
			## expect I32.minus(5, 3) == 2
			## ```
			minus : I32, I32 -> I32

			## Subtract the second [I32] from the first, wrapping on overflow.
			## ```roc
			## expect I32.minus_wrap(I32.lowest, 1) == I32.highest
			## ```
			minus_wrap : I32, I32 -> I32

			## Return `Bool.True` if subtracting these values would overflow an [I32].
			minus_overflows : I32, I32 -> Bool

			## Subtract the second [I32] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in an [I32].
			minus_try : I32, I32 -> Try(I32, [Overflow])
			minus_try = |a, b| signed_minus_try(a, b)

			## Subtract the second [I32] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect I32.minus_saturated(I32.lowest, 1) == I32.lowest
			##
			## expect I32.minus_saturated(I32.highest, -1) == I32.highest
			##
			## expect I32.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : I32, I32 -> I32
			minus_saturated = |a, b| signed_minus_saturated(I32.lowest, I32.highest, 0, a, b)

			## Multiply two [I32] values.
			## ```roc
			## expect I32.times(4, 3) == 12
			## ```
			times : I32, I32 -> I32

			## Multiply two [I32] values, wrapping on overflow.
			## ```roc
			## expect I32.times_wrap(I32.lowest, -1) == I32.lowest
			## ```
			times_wrap : I32, I32 -> I32

			## Return `Bool.True` if multiplying these values would overflow an [I32].
			times_overflows : I32, I32 -> Bool

			## Multiply two [I32] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in an [I32].
			times_try : I32, I32 -> Try(I32, [Overflow])
			times_try = |a, b| signed_times_try(a, b)

			## Multiply two [I32] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect I32.times_saturated(I32.highest, 2) == I32.highest
			##
			## expect I32.times_saturated(I32.lowest, 2) == I32.lowest
			##
			## expect I32.times_saturated(4, 3) == 12
			## ```
			times_saturated : I32, I32 -> I32
			times_saturated = |a, b| signed_times_saturated(I32.lowest, I32.highest, 0, a, b)

			## Raise the first [I32] value to the power of the second.
			## Crashes if the exact result does not fit in [I32].
			## ```roc
			## expect I32.pow(2, 3) == 8
			##
			## expect I32.pow(5, 0) == 1
			## ```
			pow : I32, I32 -> I32
			pow = |base, exponent|
				match I32.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
					Err(Underflow) => {
						crash "Integer exponentiation underflowed"
					}
				}

			## Raise the first [I32] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect I32.pow_try(2, 3) == Ok(8)
			##
			## expect I32.pow_try(I32.highest, 2) == Err(Overflow)
			##
			## expect I32.pow_try(2, -1) == Err(Underflow)
			##
			## expect I32.pow_try(-1, -3) == Ok(-1)
			## ```
			pow_try : I32, I32 -> Try(I32, [Overflow, Underflow])
			pow_try = |base, exponent| signed_pow_try(I32.lowest, I32.highest, 0, 1, 2, -1, base, exponent)

			## Divide the first [I32] by the second, discarding any remainder. Crashes if the second [I32] is zero.
			## ```roc
			## expect I32.div_by(10, 2) == 5
			##
			## expect I32.div_by(11, 2) == 5
			## ```
			div_by : I32, I32 -> I32

			## Divide the first [I32] by the second. Returns `Err(DivByZero)` if
			## the divisor is zero, or `Err(Overflow)` for `I32.lowest / -1`.
			div_try : I32, I32 -> Try(I32, [DivByZero, Overflow])
			div_try = |a, b| signed_div_try(I32.lowest, 0, -1, a, b)

			## Divide the first [I32] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [I32].
			## ```roc
			## expect I32.div_ceil_by(7, 2) == 4
			##
			## expect I32.div_ceil_by(8, 2) == 4
			##
			## expect I32.div_ceil_by(-7, 2) == -3
			##
			## expect I32.div_ceil_by(-7, -2) == 4
			## ```
			div_ceil_by : I32, I32 -> I32
			div_ceil_by = |a, b|
				match I32.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
					Err(Overflow) => {
						crash "integer ceiling division overflowed"
					}
				}

			## Divide the first [I32] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect I32.div_ceil_try(7, 2) == Ok(4)
			##
			## expect I32.div_ceil_try(1, 0) == Err(DivByZero)
			##
			## expect I32.div_ceil_try(I32.lowest, -1) == Err(Overflow)
			## ```
			div_ceil_try : I32, I32 -> Try(I32, [DivByZero, Overflow])
			div_ceil_try = |a, b| signed_div_ceil_try(I32.lowest, 0, 1, -1, a, b)

			## Divide the first [I32] by the second, rounding the result toward negative infinity.
			## ```roc
			## expect I32.div_floor_by(7, 2) == 3
			##
			## expect I32.div_floor_by(-7, 2) == -4
			##
			## expect I32.div_floor_by(7, -2) == -4
			##
			## expect I32.div_floor_by(-7, -2) == 3
			## ```
			div_floor_by : I32, I32 -> I32
			div_floor_by = |a, b| {
				quotient = I32.div_trunc_by(a, b)
				remainder = I32.rem_by(a, b)
				if remainder != 0 and ((a < 0 and b > 0) or (a > 0 and b < 0)) {
					quotient - 1
				} else {
					quotient
				}
			}

			## Divide the first [I32] by the second, truncating toward zero.
			## ```roc
			## expect I32.div_trunc_by(7, 2) == 3
			##
			## expect I32.div_trunc_by(-7, 2) == -3
			## ```
			div_trunc_by : I32, I32 -> I32

			## Return the remainder of dividing the first [I32] by the second. The
			## sign of the result matches the sign of the dividend.
			## ```roc
			## expect I32.rem_by(7, 3) == 1
			##
			## expect I32.rem_by(-7, 3) == -1
			## ```
			rem_by : I32, I32 -> I32

			## Return the modulus of the first [I32] by the second: the remainder left
			## after dividing with the quotient rounded toward negative infinity, as
			## [I32.div_floor_by] does. The result is `0` or has the sign of the
			## divisor, and its absolute value is less than the absolute value of the
			## divisor. Unlike [I32.rem_by], whose result has the sign of the dividend,
			## a negative divisor gives a result from just above the divisor up to `0`.
			## ```roc
			## expect I32.mod_by(7, 3) == 1
			##
			## expect I32.mod_by(-7, 3) == 2
			##
			## expect I32.mod_by(7, -3) == -2
			## ```
			mod_by : I32, I32 -> I32

			## Return the absolute difference between two [I32] values as a [U32].
			## The result is a [U32] because the difference between two [I32] values
			## can be as large as `4294967295`, which does not fit in an [I32].
			## ```roc
			## expect I32.abs_diff(2, 5) == 3
			##
			## expect I32.abs_diff(-1, 5) == 6
			## ```
			abs_diff : I32, I32 -> U32

			## Shift the bits of an [I32] to the left by the given number of
			## positions. Bits shifted past the most significant bit are discarded,
			## and zeros are shifted in on the right.
			## The count is taken modulo 32, so shifting by 32 leaves the value unchanged and shifting by 33 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect I32.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect I32.shl_wrap(0b0000_0001, 32) == 0b0000_0001
			## ```
			shl_wrap : I32, U8 -> I32

			## Shift the bits of an [I32] to the right by the given number of
			## positions, preserving the sign ("arithmetic shift"). The sign bit
			## is shifted in on the left, so negative values remain negative. Each
			## right shift by one is equivalent to integer division by 2 (rounding
			## toward negative infinity).
			## The count is taken modulo 32, so shifting by 32 leaves the value unchanged and shifting by 33 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I32.shr_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -32 == 0b1111_1111_1111_1111_1111_1111_1110_0000
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1000
			## expect I32.shr_wrap(-32, 2) == -8
			##
			## # 0b0010_0000 == 32
			## expect I32.shr_wrap(0b0010_0000, 32) == 0b0010_0000
			## ```
			shr_wrap : I32, U8 -> I32

			## Shift the bits of an [I32] to the right by the given number of
			## positions, filling the vacated high bits with zeros ("zero-fill").
			## The count is taken modulo 32, so shifting by 32 leaves the value unchanged and shifting by 33 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I32.shr_zf_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_1111 == 15
			## expect I32.shr_zf_wrap(-1, 28) == 0b0000_1111
			##
			## # 0b0010_0000 == 32
			## expect I32.shr_zf_wrap(0b0010_0000, 32) == 0b0010_0000
			## ```
			shr_zf_wrap : I32, U8 -> I32

			## Returns the bitwise AND of two [I32] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect I32.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			##
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1000
			## # 0b0001_1111 == 31
			## # 0b0001_1000 == 24
			## expect I32.bitwise_and(-8, 0b0001_1111) == 0b0001_1000
			## ```
			bitwise_and : I32, I32 -> I32

			## Returns the bitwise OR of two [I32] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect I32.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			##
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1000
			## # 0b0000_0101 == 5
			## # -3 == 0b1111_1111_1111_1111_1111_1111_1111_1101
			## expect I32.bitwise_or(-8, 0b0000_0101) == -3
			## ```
			bitwise_or : I32, I32 -> I32

			## Returns the bitwise XOR of two [I32] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect I32.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1111_1111_1111_1111_1010
			## expect I32.bitwise_xor(-1, 0b0000_0101) == -6
			## ```
			bitwise_xor : I32, I32 -> I32

			## Returns the bitwise NOT of an [I32] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`. For signed integers
			## this is equivalent to `-value - 1`.
			## ```roc
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1111_1111_1111_1111_1010
			## expect I32.bitwise_not(0b0000_0101) == -6
			## ```
			bitwise_not : I32 -> I32

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111
			## expect I32.count_leading_zero_bits(-1) == 0
			##
			## # 0b0000_0000 == 0
			## expect I32.count_leading_zero_bits(0b0000_0000) == 32
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : I32 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1000
			## expect I32.count_trailing_zero_bits(-8) == 3
			##
			## # 0b0000_0000 == 0
			## expect I32.count_trailing_zero_bits(0b0000_0000) == 32
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : I32 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111
			## expect I32.count_one_bits(-1) == 32
			##
			## # 0b0000_0000 == 0
			## expect I32.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : I32 -> U8

			## Read a little-endian [I32] from the four bytes at the given byte
			## index. Returns `Err(OutOfBounds)` unless
			## `index + 4 <= List.len(bytes)`.
			## ```roc
			## expect I32.from_le_bytes([0x00, 0x00, 0x00, 0x80], 0) == Ok(I32.lowest)
			##
			## expect I32.from_le_bytes([0x00, 0x00, 0x00], 0) == Err(OutOfBounds)
			## ```
			from_le_bytes : List(U8), U64 -> Try(I32, [OutOfBounds])
			from_le_bytes = |bytes, index| {
				len = List.len(bytes)
				# 4 items starting at `index` fit when `index < len - 3`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(3) {
					Err(OutOfBounds)
				} else {
					Ok(i32_from_le_bytes_unchecked(bytes, index))
				}
			}

			## Iterator of integers beginning with this `I32` and ending with the other `I32`.
			## (Use [I32.until] instead to end with the other `I32` minus one.)
			## Returns an empty iterator if this `I32` is greater than the other.
			## ```roc
			## expect Iter.fold(I32.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(I32.to(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0, 1]
			##
			## expect Iter.fold(I32.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : I32, I32 -> Iter(I32)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						Ok(I64.to_u64_wrap(I32.to_i64(end) - I32.to_i64(start) + 1))
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match I32.plus_try(start, 1) {
										Ok(next) => if next <= end {
											I32.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `I32` and ending with the other `I32` minus one.
			## (Use [I32.to] instead to end with the other `I32` exactly, instead of minus one.)
			## Returns an empty iterator if this `I32` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(I32.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(I32.until(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0]
			##
			## expect Iter.fold(I32.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : I32, I32 -> Iter(I32)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						Ok(I64.to_u64_wrap(I32.to_i64(end) - I32.to_i64(start)))
					},
					|current|
						if current < end {
							match I32.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Build an [I32] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in an
			## [I32] (`-2147483648` to `2147483647`), or if any item is not a valid digit.
			## The result is always non-negative; to build a negative value, [I32.negate]
			## the result.
			## ```roc
			## expect I32.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(I32, [OutOfRange])
			from_int_digits = |digits| i32_from_int_digits(digits)

			## Convert a numeric literal into an [I32]. This is the hook the
			## compiler uses when a literal is given type [I32]; most code should
			## parse user text with [I32.from_str] instead.
			from_numeral : Numeral -> Try(I32, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| i32_from_str(str))

			## Parse an [I32] from a [Str]. Returns `Err(BadNumStr)` if the string
			## is not a valid integer, or if the parsed value does not fit in an
			## [I32] (`-2147483648` to `2147483647`).
			## ```roc
			## expect I32.from_str("42") == Ok(42)
			##
			## expect I32.from_str("-1") == Ok(-1)
			##
			## expect I32.from_str("3000000000") == Err(BadNumStr)
			## ```
			from_str : Str -> Try(I32, [BadNumStr])
			from_str = |str| i32_from_str(str)

			## Parse a [I32] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [I32.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [I32], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect I32.from_str_prefix("12,34") == Ok({ value: 12, rest: ",34" })
			##
			## expect I32.from_str_prefix("-7abc") == Ok({ value: -7, rest: "abc" })
			##
			## expect I32.from_str_prefix("0b12") == Ok({ value: 1, rest: "2" })
			##
			## expect I32.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : I32, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = i32_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [I32] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [I32.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect I32.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : I32, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = i32_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers

			## Convert an [I32] to an [I8], wrapping on overflow. Values from `-128`
			## to `127` are preserved; other values wrap by truncating to the low 8
			## bits and reinterpreting them in two's complement.
			## ```roc
			## expect I32.to_i8_wrap(42) == 42
			##
			## expect I32.to_i8_wrap(200) == -56
			## ```
			to_i8_wrap : I32 -> I8

			## Convert an [I32] to an [I8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-128` to `127` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I32.to_i8_try(42) == Ok(42)
			##
			## expect I32.to_i8_try(200) == Err(OutOfRange)
			## ```
			to_i8_try : I32 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range(i32_to_i8_try_raw(num))

			## Convert an [I32] to an [I16], wrapping on overflow. Values from
			## `-32768` to `32767` are preserved; other values wrap by truncating
			## to the low 16 bits and reinterpreting them in two's complement.
			## ```roc
			## expect I32.to_i16_wrap(42) == 42
			##
			## expect I32.to_i16_wrap(40000) == -25536
			## ```
			to_i16_wrap : I32 -> I16

			## Convert an [I32] to an [I16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-32768` to `32767` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I32.to_i16_try(42) == Ok(42)
			##
			## expect I32.to_i16_try(40000) == Err(OutOfRange)
			## ```
			to_i16_try : I32 -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range(i32_to_i16_try_raw(num))

			## No-op: leave an [I32] unchanged as an [I32].
			to_i32 : I32 -> I32
			to_i32 = |self| self

			## Leave an [I32] unchanged as an [I32]. Always succeeds.
			to_i32_try : I32 -> Try(I32, _never_fails)
			to_i32_try = |self| Ok(self)

			## No-op: leave an [I32] unchanged as an [I32].
			to_i32_wrap : I32 -> I32
			to_i32_wrap = |self| self

			## Convert an [I32] to an [I64]. This widening conversion preserves
			## every [I32] value exactly.
			to_i64 : I32 -> I64

			## Convert an [I32] to an [I128]. This widening conversion preserves
			## every [I32] value exactly.
			to_i128 : I32 -> I128

			# Conversions to unsigned integers (all lossy for negative values)

			## Convert an [I32] to a [U8], wrapping on overflow. Values from `0` to
			## `255` are preserved; other values wrap by truncating to the low 8
			## bits (two's complement reinterpretation of those bits).
			## ```roc
			## expect I32.to_u8_wrap(42) == 42
			##
			## expect I32.to_u8_wrap(-1) == 255
			## ```
			to_u8_wrap : I32 -> U8

			## Convert an [I32] to a [U8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `255` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I32.to_u8_try(42) == Ok(42)
			##
			## expect I32.to_u8_try(-1) == Err(OutOfRange)
			## ```
			to_u8_try : I32 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range(i32_to_u8_try_raw(num))

			## Convert an [I32] to a [U16], wrapping on overflow. Values from `0` to
			## `65535` are preserved; other values wrap by truncating to the low 16
			## bits (two's complement reinterpretation of those bits).
			## ```roc
			## expect I32.to_u16_wrap(42) == 42
			##
			## expect I32.to_u16_wrap(-1) == 65535
			## ```
			to_u16_wrap : I32 -> U16

			## Convert an [I32] to a [U16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `65535` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I32.to_u16_try(42) == Ok(42)
			##
			## expect I32.to_u16_try(-1) == Err(OutOfRange)
			## ```
			to_u16_try : I32 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range(i32_to_u16_try_raw(num))

			## Convert an [I32] to a [U32], wrapping on overflow. Non-negative
			## values are preserved; negative values wrap into the upper end of the
			## [U32] range (two's complement reinterpretation of the bits).
			## ```roc
			## expect I32.to_u32_wrap(42) == 42
			##
			## expect I32.to_u32_wrap(-1) == 4294967295
			## ```
			to_u32_wrap : I32 -> U32

			## Convert an [I32] to a [U32], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I32.to_u32_try(42) == Ok(42)
			##
			## expect I32.to_u32_try(-1) == Err(OutOfRange)
			## ```
			to_u32_try : I32 -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range(i32_to_u32_try_raw(num))

			## Convert an [I32] to a [U64], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U64] range (two's complement reinterpretation of
			## the sign-extended bits).
			## ```roc
			## expect I32.to_u64_wrap(42) == 42
			##
			## expect I32.to_u64_wrap(-1) == 18446744073709551615
			## ```
			to_u64_wrap : I32 -> U64

			## Convert an [I32] to a [U64], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I32.to_u64_try(42) == Ok(42)
			##
			## expect I32.to_u64_try(-1) == Err(OutOfRange)
			## ```
			to_u64_try : I32 -> Try(U64, [OutOfRange])
			to_u64_try = |num| out_of_range(i32_to_u64_try_raw(num))

			## Convert an [I32] to a [U128], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U128] range (two's complement reinterpretation
			## of the sign-extended bits).
			## ```roc
			## expect I32.to_u128_wrap(42) == 42
			## ```
			to_u128_wrap : I32 -> U128

			## Convert an [I32] to a [U128], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I32.to_u128_try(42) == Ok(42)
			##
			## expect I32.to_u128_try(-1) == Err(OutOfRange)
			## ```
			to_u128_try : I32 -> Try(U128, [OutOfRange])
			to_u128_try = |num| out_of_range(i32_to_u128_try_raw(num))

			# Conversions to floating point (all safe)
			## Convert an [I32] to an [F32]. This conversion may round because
			## [F32] has fewer integer precision bits than [I32].
			to_f32 : I32 -> F32

			## Convert an [I32] to an [F64]. Every [I32] value is exactly
			## representable as an [F64].
			to_f64 : I32 -> F64

			## Convert an [I32] to a [Dec]. Every [I32] value is exactly
			## representable as a [Dec].
			to_dec : I32 -> Dec

			# Encode an I32 using a format that provides encode_i32
			encode : I32, fmt -> Try(encoded, err)
				where [fmt.encode_i32 : fmt, I32 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_i32(self)
			}

			# Decode an I32 using a format that provides decode_i32
			decode : src, fmt -> (Try(I32, err), src)
				where [fmt.decode_i32 : fmt, src -> (Try(I32, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_i32(format, source)
			}
		}

		U64 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [U64] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect U64.default() == 0
			## ```
			default : () -> U64
			default = || 0

			## The highest value representable by a [U64], which is
			## `18446744073709551615`.
			## ```roc
			## expect U64.highest == 18446744073709551615
			## ```
			highest : U64
			highest = 18446744073709551615

			## The lowest value representable by a [U64], which is `0`.
			## ```roc
			## expect U64.lowest == 0
			## ```
			lowest : U64
			lowest = 0

			## Convert a [U64] to its decimal string representation.
			## ```roc
			## expect U64.to_str(42) == "42"
			## ```
			to_str : U64 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect U64.is_zero(0)
			##
			## expect !U64.is_zero(7)
			## ```
			is_zero : U64 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect U64.is_eq(3, 3)
			##
			## expect !U64.is_eq(3, 4)
			## ```
			is_eq : U64, U64 -> Bool

			## Feed a [U64] into a [Hasher].
			to_hash : U64, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_u64(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect U64.is_gt(5, 3)
			##
			## expect !U64.is_gt(3, 3)
			## ```
			is_gt : U64, U64 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect U64.is_gte(3, 3)
			##
			## expect !U64.is_gte(2, 3)
			## ```
			is_gte : U64, U64 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect U64.is_lt(3, 5)
			##
			## expect !U64.is_lt(3, 3)
			## ```
			is_lt : U64, U64 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect U64.is_lte(3, 3)
			##
			## expect !U64.is_lte(5, 3)
			## ```
			is_lte : U64, U64 -> Bool

			## Compare two [U64] values and return their ordering.
			## ```roc
			## expect U64.order_relative_to(1, 2) == Before
			##
			## expect U64.order_relative_to(2, 2) == Same
			##
			## expect U64.order_relative_to(3, 2) == After
			## ```
			order_relative_to : U64, U64 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(u64_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect U64.is_even(4)
			##
			## expect !U64.is_even(5)
			## ```
			is_even : U64 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect U64.is_odd(5)
			##
			## expect !U64.is_odd(4)
			## ```
			is_odd : U64 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect U64.is_multiple_of(12, 3)
			##
			## expect U64.is_multiple_of(0, 0)
			##
			## expect !U64.is_multiple_of(5, 0)
			## ```
			is_multiple_of : U64, U64 -> Bool
			is_multiple_of = |value, divisor| unsigned_is_multiple_of(0, value, divisor)

			## Returns the greater of two [U64] values.
			## ```roc
			## expect U64.max(5, 3) == 5
			## ```
			max : U64, U64 -> U64
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [U64] values.
			## ```roc
			## expect U64.min(5, 3) == 3
			## ```
			min : U64, U64 -> U64
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Add two [U64] values.
			## ```roc
			## expect U64.plus(2, 3) == 5
			## ```
			plus : U64, U64 -> U64

			## Add two [U64] values, wrapping on overflow.
			## ```roc
			## expect U64.plus_wrap(U64.highest, 1) == 0
			## ```
			plus_wrap : U64, U64 -> U64

			## Return `Bool.True` if adding these values would overflow a [U64].
			plus_overflows : U64, U64 -> Bool

			## Add two [U64] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in a [U64].
			plus_try : U64, U64 -> Try(U64, [Overflow])
			plus_try = |a, b| unsigned_plus_try(a, b)

			range_len_if_known : U64, U64, U64, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step == 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u64(lower.abs_diff(upper), step, upper_bound)
				}

			range_iter : U64, U64, U64, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(U64)
			range_iter = range_iter_standard

			range_exclusive_to : U64, U64 -> Range(U64)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : U64, U64 -> Range(U64)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : U64, U64 -> Range(U64)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : U64, U64 -> Range(U64)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [U64] values, saturating at [U64.highest] on overflow rather than wrapping around.
			## ```roc
			## expect U64.plus_saturated(U64.highest, 1) == U64.highest
			##
			## expect U64.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : U64, U64 -> U64
			plus_saturated = |a, b| unsigned_plus_saturated(U64.highest, a, b)

			## Subtract the second [U64] from the first.
			## ```roc
			## expect U64.minus(5, 3) == 2
			## ```
			minus : U64, U64 -> U64

			## Subtract the second [U64] from the first, wrapping on overflow.
			## ```roc
			## expect U64.minus_wrap(0, 1) == U64.highest
			## ```
			minus_wrap : U64, U64 -> U64

			## Return `Bool.True` if subtracting these values would overflow a [U64].
			minus_overflows : U64, U64 -> Bool

			## Subtract the second [U64] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in a [U64].
			minus_try : U64, U64 -> Try(U64, [Overflow])
			minus_try = |a, b| unsigned_minus_try(a, b)

			## Subtract the second [U64] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect U64.minus_saturated(0, 1) == 0
			##
			## expect U64.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : U64, U64 -> U64
			minus_saturated = |a, b| unsigned_minus_saturated(0, a, b)

			## Multiply two [U64] values.
			## ```roc
			## expect U64.times(4, 3) == 12
			## ```
			times : U64, U64 -> U64

			## Multiply two [U64] values, wrapping on overflow.
			## ```roc
			## expect U64.times_wrap(U64.highest, 2) == U64.highest - 1
			## ```
			times_wrap : U64, U64 -> U64

			## Return `Bool.True` if multiplying these values would overflow a [U64].
			times_overflows : U64, U64 -> Bool

			## Multiply two [U64] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in a [U64].
			times_try : U64, U64 -> Try(U64, [Overflow])
			times_try = |a, b| unsigned_times_try(a, b)

			## Multiply two [U64] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect U64.times_saturated(U64.highest, 2) == U64.highest
			##
			## expect U64.times_saturated(4, 3) == 12
			## ```
			times_saturated : U64, U64 -> U64
			times_saturated = |a, b| unsigned_times_saturated(U64.highest, a, b)

			## Raise the first [U64] value to the power of the second.
			## Crashes if the exact result does not fit in [U64].
			## ```roc
			## expect U64.pow(2, 3) == 8
			##
			## expect U64.pow(5, 0) == 1
			## ```
			pow : U64, U64 -> U64
			pow = |base, exponent|
				match U64.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
				}

			## Raise the first [U64] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect U64.pow_try(2, 3) == Ok(8)
			##
			## expect U64.pow_try(U64.highest, 2) == Err(Overflow)
			## ```
			pow_try : U64, U64 -> Try(U64, [Overflow])
			pow_try = |base, exponent| unsigned_pow_try(U64.highest, 0, 1, 2, base, exponent)

			## Divide the first [U64] by the second, discarding any remainder. Crashes if the second [U64] is zero.
			## ```roc
			## expect U64.div_by(10, 2) == 5
			##
			## expect U64.div_by(11, 2) == 5
			## ```
			div_by : U64, U64 -> U64

			## Divide the first [U64] by the second, returning `Err(DivByZero)`
			## instead of crashing if the divisor is zero.
			div_try : U64, U64 -> Try(U64, [DivByZero])
			div_try = |a, b| unsigned_div_try(0, a, b)

			## Divide the first [U64] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [U64].
			## ```roc
			## expect U64.div_ceil_by(7, 2) == 4
			##
			## expect U64.div_ceil_by(8, 2) == 4
			## ```
			div_ceil_by : U64, U64 -> U64
			div_ceil_by = |a, b|
				match U64.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
				}

			## Divide the first [U64] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect U64.div_ceil_try(7, 2) == Ok(4)
			##
			## expect U64.div_ceil_try(1, 0) == Err(DivByZero)
			## ```
			div_ceil_try : U64, U64 -> Try(U64, [DivByZero])
			div_ceil_try = |a, b| unsigned_div_ceil_try(0, 1, a, b)

			## Divide the first [U64] by the second, rounding the result toward negative infinity.
			## For unsigned integers this behaves the same as [U64.div_by].
			## ```roc
			## expect U64.div_floor_by(7, 2) == 3
			## ```
			div_floor_by : U64, U64 -> U64
			div_floor_by = |a, b| U64.div_by(a, b)

			## Divide the first [U64] by the second, truncating down (toward zero). For unsigned
			## integers this behaves the same as [U64.div_by].
			## ```roc
			## expect U64.div_trunc_by(7, 2) == 3
			## ```
			div_trunc_by : U64, U64 -> U64

			## Return the remainder of dividing the first [U64] by the second.
			## ```roc
			## expect U64.rem_by(7, 3) == 1
			## ```
			rem_by : U64, U64 -> U64

			## Return the modulus of the first [U64] by the second. The modulus is the
			## remainder left after dividing one number by another, and is always in
			## the range `0` up to (but not including) the divisor. For unsigned
			## integers this behaves the same as [U64.rem_by].
			## ```roc
			## expect U64.mod_by(7, 3) == 1
			## ```
			mod_by : U64, U64 -> U64

			## Return the absolute difference between two [U64] values.
			## ```roc
			## expect U64.abs_diff(2, 5) == 3
			##
			## expect U64.abs_diff(5, 2) == 3
			## ```
			abs_diff : U64, U64 -> U64

			## Shift the bits of a [U64] to the left by the given number of positions.
			## Bits shifted past the most significant bit are discarded, and zeros
			## are shifted in on the right. Each left shift by one is equivalent to
			## multiplying by 2 (modulo 2^64).
			## The count is taken modulo 64, so shifting by 64 leaves the value unchanged and shifting by 65 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect U64.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect U64.shl_wrap(0b0000_0001, 64) == 0b0000_0001
			## ```
			shl_wrap : U64, U8 -> U64

			## Shift the bits of a [U64] to the right by the given number of positions.
			## Bits shifted past the least significant bit are discarded, and zeros
			## are shifted in on the left. Each right shift by one is equivalent to
			## integer division by 2. For unsigned integers this behaves the same as
			## [U64.shr_zf_wrap].
			## The count is taken modulo 64, so shifting by 64 leaves the value unchanged and shifting by 65 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U64.shr_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U64.shr_wrap(0b0010_0000, 64) == 0b0010_0000
			## ```
			shr_wrap : U64, U8 -> U64

			## Shift the bits of a [U64] to the right by the given number of positions,
			## filling the vacated high bits with zeros ("zero-fill"). For unsigned
			## integers this behaves the same as [U64.shr_wrap].
			## The count is taken modulo 64, so shifting by 64 leaves the value unchanged and shifting by 65 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U64.shr_zf_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U64.shr_zf_wrap(0b0010_0000, 64) == 0b0010_0000
			## ```
			shr_zf_wrap : U64, U8 -> U64

			## Returns the bitwise AND of two [U64] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect U64.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			## ```
			bitwise_and : U64, U64 -> U64

			## Returns the bitwise OR of two [U64] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect U64.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			## ```
			bitwise_or : U64, U64 -> U64

			## Returns the bitwise XOR of two [U64] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect U64.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			## ```
			bitwise_xor : U64, U64 -> U64

			## Returns the bitwise NOT of a [U64] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1010 == 18446744073709551610
			## expect U64.bitwise_not(0b0000_0101) == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1010
			## ```
			bitwise_not : U64 -> U64

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # 0b0000_0001 == 1
			## expect U64.count_leading_zero_bits(0b0000_0001) == 63
			##
			## # 0b0000_0000 == 0
			## expect U64.count_leading_zero_bits(0b0000_0000) == 64
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : U64 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # 0b0000_1000 == 8
			## expect U64.count_trailing_zero_bits(0b0000_1000) == 3
			##
			## # 0b0000_0000 == 0
			## expect U64.count_trailing_zero_bits(0b0000_0000) == 64
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : U64 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # 0b0000_1011 == 11
			## expect U64.count_one_bits(0b0000_1011) == 3
			##
			## # 0b0000_0000 == 0
			## expect U64.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : U64 -> U8

			## Read a little-endian [U64] from the eight bytes at the given byte
			## index. Returns `Err(OutOfBounds)` unless
			## `index + 8 <= List.len(bytes)`.
			## ```roc
			## expect U64.from_le_bytes([1, 0, 0, 0, 0, 0, 0, 0], 0) == Ok(1)
			##
			## expect U64.from_le_bytes([1, 0, 0, 0, 0, 0, 0], 0) == Err(OutOfBounds)
			## ```
			from_le_bytes : List(U8), U64 -> Try(U64, [OutOfBounds])
			from_le_bytes = |bytes, index| {
				len = List.len(bytes)
				# 8 items starting at `index` fit when `index < len - 7`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(7) {
					Err(OutOfBounds)
				} else {
					Ok(u64_from_le_bytes_unchecked(bytes, index))
				}
			}

			## Append this U64's `count` lowest bytes to the end of the list,
			## least significant byte first—that is, in
			## [little-endian](https://en.wikipedia.org/wiki/Endianness) byte
			## order, which is what the `le` in the name refers to.
			##
			## This is the writing mirror of [U64.from_le_bytes].
			## Returns `Err(OutOfBounds)` when
			## `count > 8`, since a `U64` has 8 bytes.
			## ```roc
			## expect 0x1234.U64.append_le_bytes_to([], 2) == Ok([0x34, 0x12])
			##
			## expect 0xFF.U64.append_le_bytes_to([9], 1) == Ok([9, 0xFF])
			##
			## expect 1.U64.append_le_bytes_to([], 9) == Err(OutOfBounds)
			## ```
			append_le_bytes_to : U64, List(U8), U8 -> Try(List(U8), [OutOfBounds])
			append_le_bytes_to = |value, bytes, count| {
				if count > 8 {
					Err(OutOfBounds)
				} else {
					Ok(list_append_le_bytes(bytes, value, count.to_u64()))
				}
			}

			## Iterator of integers beginning with this `U64` and ending with the other `U64`.
			## (Use [U64.until] instead to end with the other `U64` minus one.)
			## Returns an empty iterator if this `U64` is greater than the other.
			## ```roc
			## expect Iter.fold(U64.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(U64.to(3, 3), [], |acc, item| acc.append(item)) == [3]
			##
			## expect Iter.fold(U64.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : U64, U64 -> Iter(U64)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						match U64.plus_try(end - start, 1) {
							Ok(len) => Ok(len)
							Err(Overflow) => Err(Unknown)
						}
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match U64.plus_try(start, 1) {
										Ok(next) => if next <= end {
											U64.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `U64` and ending with the other `U64` minus one.
			## (Use [U64.to] instead to end with the other `U64` exactly, instead of minus one.)
			## Returns an empty iterator if this `U64` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(U64.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(U64.until(3, 3), [], |acc, item| acc.append(item)) == []
			##
			## expect Iter.fold(U64.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : U64, U64 -> Iter(U64)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						Ok(end - start)
					},
					|current|
						if current < end {
							match U64.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Build a [U64] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in a
			## [U64] (`0` to `18446744073709551615`), or if any item is not a valid digit.
			## ```roc
			## expect U64.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(U64, [OutOfRange])
			from_int_digits = |digits| u64_from_int_digits(digits)

			## Convert a numeric literal into a [U64]. This is the hook the
			## compiler uses when a literal is given type [U64]; most code should
			## parse user text with [U64.from_str] instead.
			from_numeral : Numeral -> Try(U64, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| u64_from_str(str))

			## Parse a [U64] from a [Str]. Returns `Err(BadNumStr)` if the string is
			## not a valid non-negative integer, or if the parsed value does not fit
			## in a [U64] (`0` to `18446744073709551615`).
			## ```roc
			## expect U64.from_str("42") == Ok(42)
			##
			## expect U64.from_str("-1") == Err(BadNumStr)
			## ```
			from_str : Str -> Try(U64, [BadNumStr])
			from_str = |str| u64_from_str(str)

			## Parse a [U64] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [U64.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [U64], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect U64.from_str_prefix("12,34") == Ok({ value: 12, rest: ",34" })
			##
			## expect U64.from_str_prefix("-5") == Err(OutOfRange)
			##
			## expect U64.from_str_prefix("0b12") == Ok({ value: 1, rest: "2" })
			##
			## expect U64.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : U64, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = u64_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [U64] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [U64.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect U64.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : U64, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = u64_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers

			## Convert a [U64] to an [I8], wrapping on overflow. Values from `0` to
			## `127` are preserved; larger values wrap by truncating to the low 8
			## bits and reinterpreting them in two's complement.
			## ```roc
			## expect U64.to_i8_wrap(42) == 42
			##
			## expect U64.to_i8_wrap(200) == -56
			## ```
			to_i8_wrap : U64 -> I8

			## Convert a [U64] to an [I8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `127` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U64.to_i8_try(42) == Ok(42)
			##
			## expect U64.to_i8_try(200) == Err(OutOfRange)
			## ```
			to_i8_try : U64 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range(u64_to_i8_try_raw(num))

			## Convert a [U64] to an [I16], wrapping on overflow. Values from `0` to
			## `32767` are preserved; larger values wrap by truncating to the low 16
			## bits and reinterpreting them in two's complement.
			## ```roc
			## expect U64.to_i16_wrap(42) == 42
			##
			## expect U64.to_i16_wrap(40000) == -25536
			## ```
			to_i16_wrap : U64 -> I16

			## Convert a [U64] to an [I16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `32767` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U64.to_i16_try(42) == Ok(42)
			##
			## expect U64.to_i16_try(40000) == Err(OutOfRange)
			## ```
			to_i16_try : U64 -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range(u64_to_i16_try_raw(num))

			## Convert a [U64] to an [I32], wrapping on overflow. Values from `0` to
			## `2147483647` are preserved; larger values wrap by truncating to the
			## low 32 bits and reinterpreting them in two's complement.
			## ```roc
			## expect U64.to_i32_wrap(42) == 42
			##
			## expect U64.to_i32_wrap(3000000000) == -1294967296
			## ```
			to_i32_wrap : U64 -> I32

			## Convert a [U64] to an [I32], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `2147483647` succeed; larger values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect U64.to_i32_try(42) == Ok(42)
			##
			## expect U64.to_i32_try(3000000000) == Err(OutOfRange)
			## ```
			to_i32_try : U64 -> Try(I32, [OutOfRange])
			to_i32_try = |num| out_of_range(u64_to_i32_try_raw(num))

			## Convert a [U64] to an [I64], wrapping on overflow. Values from `0` to
			## `9223372036854775807` are preserved; values from `9223372036854775808`
			## to `18446744073709551615` wrap into the negative range
			## `-9223372036854775808` to `-1` (two's complement reinterpretation of
			## the bits).
			## ```roc
			## expect U64.to_i64_wrap(42) == 42
			##
			## expect U64.to_i64_wrap(10000000000000000000) == -8446744073709551616
			## ```
			to_i64_wrap : U64 -> I64

			## Convert a [U64] to an [I64], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `9223372036854775807` succeed; larger
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect U64.to_i64_try(42) == Ok(42)
			##
			## expect U64.to_i64_try(10000000000000000000) == Err(OutOfRange)
			## ```
			to_i64_try : U64 -> Try(I64, [OutOfRange])
			to_i64_try = |num| out_of_range(u64_to_i64_try_raw(num))

			## Convert a [U64] to an [I128]. This widening conversion preserves
			## every [U64] value exactly.
			to_i128 : U64 -> I128

			# Conversions to unsigned integers

			## Convert a [U64] to a [U8], wrapping on overflow. Values from `0` to
			## `255` are preserved; larger values wrap by truncating to the low 8
			## bits.
			## ```roc
			## expect U64.to_u8_wrap(42) == 42
			##
			## expect U64.to_u8_wrap(300) == 44
			## ```
			to_u8_wrap : U64 -> U8

			## Convert a [U64] to a [U8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `255` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U64.to_u8_try(42) == Ok(42)
			##
			## expect U64.to_u8_try(300) == Err(OutOfRange)
			## ```
			to_u8_try : U64 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range(u64_to_u8_try_raw(num))

			## Convert a [U64] to a [U16], wrapping on overflow. Values from `0` to
			## `65535` are preserved; larger values wrap by truncating to the low 16
			## bits.
			## ```roc
			## expect U64.to_u16_wrap(42) == 42
			##
			## expect U64.to_u16_wrap(70000) == 4464
			## ```
			to_u16_wrap : U64 -> U16

			## Convert a [U64] to a [U16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `65535` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U64.to_u16_try(42) == Ok(42)
			##
			## expect U64.to_u16_try(70000) == Err(OutOfRange)
			## ```
			to_u16_try : U64 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range(u64_to_u16_try_raw(num))

			## Convert a [U64] to a [U32], wrapping on overflow. Values from `0` to
			## `4294967295` are preserved; larger values wrap by truncating to the
			## low 32 bits.
			## ```roc
			## expect U64.to_u32_wrap(42) == 42
			##
			## expect U64.to_u32_wrap(5000000000) == 705032704
			## ```
			to_u32_wrap : U64 -> U32

			## Convert a [U64] to a [U32], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `4294967295` succeed; larger values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect U64.to_u32_try(42) == Ok(42)
			##
			## expect U64.to_u32_try(5000000000) == Err(OutOfRange)
			## ```
			to_u32_try : U64 -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range(u64_to_u32_try_raw(num))

			## No-op: leave a [U64] unchanged as a [U64].
			to_u64 : U64 -> U64
			to_u64 = |self| self

			## Leave a [U64] unchanged as a [U64]. Always succeeds.
			to_u64_try : U64 -> Try(U64, _never_fails)
			to_u64_try = |self| Ok(self)

			## No-op: leave a [U64] unchanged as a [U64].
			to_u64_wrap : U64 -> U64
			to_u64_wrap = |self| self

			## Convert a [U64] to a [U128]. This widening conversion preserves
			## every [U64] value exactly.
			to_u128 : U64 -> U128

			# Conversions to floating point (all safe)
			## Convert a [U64] to an [F32]. This conversion may round because
			## [F32] has fewer integer precision bits than [U64].
			to_f32 : U64 -> F32

			## Convert a [U64] to an [F64]. This conversion may round because
			## [F64] has fewer integer precision bits than [U64].
			to_f64 : U64 -> F64

			## Convert a [U64] to a [Dec]. Every [U64] value is exactly
			## representable as a [Dec].
			to_dec : U64 -> Dec

			# Encode a U64 using a format that provides encode_u64
			encode : U64, fmt -> Try(encoded, err)
				where [fmt.encode_u64 : fmt, U64 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_u64(self)
			}

			decode : src, fmt -> (Try(U64, err), src)
				where [fmt.decode_u64 : fmt, src -> (Try(U64, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_u64(format, source)
			}
		}

		I64 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [I64] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect I64.default() == 0
			## ```
			default : () -> I64
			default = || 0

			## The highest value representable by an [I64], which is
			## `9223372036854775807`.
			## ```roc
			## expect I64.highest == 9223372036854775807
			## ```
			highest : I64
			highest = 9223372036854775807

			## The lowest value representable by an [I64], which is
			## `-9223372036854775808`.
			## ```roc
			## expect I64.lowest == -9223372036854775808
			## ```
			lowest : I64
			lowest = -9223372036854775808

			## Convert an [I64] to its decimal string representation.
			## ```roc
			## expect I64.to_str(42) == "42"
			##
			## expect I64.to_str(-42) == "-42"
			## ```
			to_str : I64 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect I64.is_zero(0)
			##
			## expect !I64.is_zero(7)
			## ```
			is_zero : I64 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the value is less than `0`.
			## ```roc
			## expect I64.is_negative(-3)
			##
			## expect !I64.is_negative(0)
			## ```
			is_negative : I64 -> Bool
			is_negative = |self| self < 0

			## Returns `Bool.True` if the value is greater than `0`.
			## ```roc
			## expect I64.is_positive(3)
			##
			## expect !I64.is_positive(0)
			## ```
			is_positive : I64 -> Bool
			is_positive = |self| self > 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect I64.is_eq(3, 3)
			##
			## expect !I64.is_eq(3, 4)
			## ```
			is_eq : I64, I64 -> Bool

			## Feed an [I64] into a [Hasher].
			to_hash : I64, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_i64(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect I64.is_gt(5, 3)
			##
			## expect !I64.is_gt(3, 3)
			## ```
			is_gt : I64, I64 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect I64.is_gte(3, 3)
			##
			## expect !I64.is_gte(2, 3)
			## ```
			is_gte : I64, I64 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect I64.is_lt(3, 5)
			##
			## expect !I64.is_lt(3, 3)
			## ```
			is_lt : I64, I64 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect I64.is_lte(3, 3)
			##
			## expect !I64.is_lte(5, 3)
			## ```
			is_lte : I64, I64 -> Bool

			## Compare two [I64] values and return their ordering.
			## ```roc
			## expect I64.order_relative_to(1, 2) == Before
			##
			## expect I64.order_relative_to(2, 2) == Same
			##
			## expect I64.order_relative_to(3, 2) == After
			## ```
			order_relative_to : I64, I64 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(i64_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect I64.is_even(4)
			##
			## expect !I64.is_even(5)
			## ```
			is_even : I64 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect I64.is_odd(5)
			##
			## expect !I64.is_odd(4)
			## ```
			is_odd : I64 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect I64.is_multiple_of(12, 3)
			##
			## expect I64.is_multiple_of(0, 0)
			##
			## expect !I64.is_multiple_of(5, 0)
			##
			## expect I64.is_multiple_of(I64.lowest, -1)
			## ```
			is_multiple_of : I64, I64 -> Bool
			is_multiple_of = |value, divisor| signed_is_multiple_of(0, -1, value, divisor)

			## Returns the greater of two [I64] values.
			## ```roc
			## expect I64.max(5, 3) == 5
			##
			## expect I64.max(-3, -1) == -1
			## ```
			max : I64, I64 -> I64
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [I64] values.
			## ```roc
			## expect I64.min(5, 3) == 3
			##
			## expect I64.min(-3, -1) == -3
			## ```
			min : I64, I64 -> I64
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Negate an [I64]. Crashes on `-9223372036854775808`, since
			## `9223372036854775808` does not fit in an [I64].
			## ```roc
			## expect I64.negate(3) == -3
			##
			## expect I64.negate(-3) == 3
			## ```
			negate : I64 -> I64

			## Return the absolute value of an [I64]. Crashes on `-9223372036854775808`,
			## since `9223372036854775808` does not fit in an [I64].
			## ```roc
			## expect I64.abs(3) == 3
			##
			## expect I64.abs(-3) == 3
			## ```
			abs : I64 -> I64

			## Add two [I64] values.
			## ```roc
			## expect I64.plus(2, 3) == 5
			## ```
			plus : I64, I64 -> I64

			## Add two [I64] values, wrapping on overflow.
			## ```roc
			## expect I64.plus_wrap(I64.highest, 1) == I64.lowest
			## ```
			plus_wrap : I64, I64 -> I64

			## Return `Bool.True` if adding these values would overflow an [I64].
			plus_overflows : I64, I64 -> Bool

			## Add two [I64] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in an [I64].
			plus_try : I64, I64 -> Try(I64, [Overflow])
			plus_try = |a, b| signed_plus_try(a, b)

			range_len_if_known : I64, I64, I64, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step <= 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u64(lower.abs_diff(upper), step.abs_diff(0), upper_bound)
				}

			range_iter : I64, I64, I64, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(I64)
			range_iter = range_iter_standard

			range_exclusive_to : I64, I64 -> Range(I64)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : I64, I64 -> Range(I64)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : I64, I64 -> Range(I64)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : I64, I64 -> Range(I64)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [I64] values, saturating at [I64.highest] or [I64.lowest] on overflow rather than wrapping around.
			## ```roc
			## expect I64.plus_saturated(I64.highest, 1) == I64.highest
			##
			## expect I64.plus_saturated(I64.lowest, -1) == I64.lowest
			##
			## expect I64.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : I64, I64 -> I64
			plus_saturated = |a, b|
				if (a.plus_overflows(b))
					if (b > 0)
						highest
					else
						lowest
				else
					a.plus_wrap(b)

			## Subtract the second [I64] from the first.
			## ```roc
			## expect I64.minus(5, 3) == 2
			## ```
			minus : I64, I64 -> I64

			## Subtract the second [I64] from the first, wrapping on overflow.
			## ```roc
			## expect I64.minus_wrap(I64.lowest, 1) == I64.highest
			## ```
			minus_wrap : I64, I64 -> I64

			## Return `Bool.True` if subtracting these values would overflow an [I64].
			minus_overflows : I64, I64 -> Bool

			## Subtract the second [I64] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in an [I64].
			minus_try : I64, I64 -> Try(I64, [Overflow])
			minus_try = |a, b| signed_minus_try(a, b)

			## Subtract the second [I64] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect I64.minus_saturated(I64.lowest, 1) == I64.lowest
			##
			## expect I64.minus_saturated(I64.highest, -1) == I64.highest
			##
			## expect I64.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : I64, I64 -> I64
			minus_saturated = |a, b| signed_minus_saturated(I64.lowest, I64.highest, 0, a, b)

			## Multiply two [I64] values.
			## ```roc
			## expect I64.times(4, 3) == 12
			## ```
			times : I64, I64 -> I64

			## Multiply two [I64] values, wrapping on overflow.
			## ```roc
			## expect I64.times_wrap(I64.lowest, -1) == I64.lowest
			## ```
			times_wrap : I64, I64 -> I64

			## Return `Bool.True` if multiplying these values would overflow an [I64].
			times_overflows : I64, I64 -> Bool

			## Multiply two [I64] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in an [I64].
			times_try : I64, I64 -> Try(I64, [Overflow])
			times_try = |a, b| signed_times_try(a, b)

			## Multiply two [I64] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect I64.times_saturated(I64.highest, 2) == I64.highest
			##
			## expect I64.times_saturated(I64.lowest, 2) == I64.lowest
			##
			## expect I64.times_saturated(4, 3) == 12
			## ```
			times_saturated : I64, I64 -> I64
			times_saturated = |a, b| signed_times_saturated(I64.lowest, I64.highest, 0, a, b)

			## Raise the first [I64] value to the power of the second.
			## Crashes if the exact result does not fit in [I64].
			## ```roc
			## expect I64.pow(2, 3) == 8
			##
			## expect I64.pow(5, 0) == 1
			## ```
			pow : I64, I64 -> I64
			pow = |base, exponent|
				match I64.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
					Err(Underflow) => {
						crash "Integer exponentiation underflowed"
					}
				}

			## Raise the first [I64] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect I64.pow_try(2, 3) == Ok(8)
			##
			## expect I64.pow_try(I64.highest, 2) == Err(Overflow)
			##
			## expect I64.pow_try(2, -1) == Err(Underflow)
			##
			## expect I64.pow_try(-1, -3) == Ok(-1)
			## ```
			pow_try : I64, I64 -> Try(I64, [Overflow, Underflow])
			pow_try = |base, exponent| signed_pow_try(I64.lowest, I64.highest, 0, 1, 2, -1, base, exponent)

			## Divide the first [I64] by the second, discarding any remainder. Crashes if the second [I64] is zero.
			## ```roc
			## expect I64.div_by(10, 2) == 5
			##
			## expect I64.div_by(11, 2) == 5
			## ```
			div_by : I64, I64 -> I64

			## Divide the first [I64] by the second. Returns `Err(DivByZero)` if
			## the divisor is zero, or `Err(Overflow)` for `I64.lowest / -1`.
			div_try : I64, I64 -> Try(I64, [DivByZero, Overflow])
			div_try = |a, b| signed_div_try(I64.lowest, 0, -1, a, b)

			## Divide the first [I64] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [I64].
			## ```roc
			## expect I64.div_ceil_by(7, 2) == 4
			##
			## expect I64.div_ceil_by(8, 2) == 4
			##
			## expect I64.div_ceil_by(-7, 2) == -3
			##
			## expect I64.div_ceil_by(-7, -2) == 4
			## ```
			div_ceil_by : I64, I64 -> I64
			div_ceil_by = |a, b|
				match I64.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
					Err(Overflow) => {
						crash "integer ceiling division overflowed"
					}
				}

			## Divide the first [I64] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect I64.div_ceil_try(7, 2) == Ok(4)
			##
			## expect I64.div_ceil_try(1, 0) == Err(DivByZero)
			##
			## expect I64.div_ceil_try(I64.lowest, -1) == Err(Overflow)
			## ```
			div_ceil_try : I64, I64 -> Try(I64, [DivByZero, Overflow])
			div_ceil_try = |a, b| signed_div_ceil_try(I64.lowest, 0, 1, -1, a, b)

			## Divide the first [I64] by the second, rounding the result toward negative infinity.
			## ```roc
			## expect I64.div_floor_by(7, 2) == 3
			##
			## expect I64.div_floor_by(-7, 2) == -4
			##
			## expect I64.div_floor_by(7, -2) == -4
			##
			## expect I64.div_floor_by(-7, -2) == 3
			## ```
			div_floor_by : I64, I64 -> I64
			div_floor_by = |a, b| {
				quotient = I64.div_trunc_by(a, b)
				remainder = I64.rem_by(a, b)
				if remainder != 0 and ((a < 0 and b > 0) or (a > 0 and b < 0)) {
					quotient - 1
				} else {
					quotient
				}
			}

			## Divide the first [I64] by the second, truncating toward zero.
			## ```roc
			## expect I64.div_trunc_by(7, 2) == 3
			##
			## expect I64.div_trunc_by(-7, 2) == -3
			## ```
			div_trunc_by : I64, I64 -> I64

			## Return the remainder of dividing the first [I64] by the second. The
			## sign of the result matches the sign of the dividend.
			## ```roc
			## expect I64.rem_by(7, 3) == 1
			##
			## expect I64.rem_by(-7, 3) == -1
			## ```
			rem_by : I64, I64 -> I64

			## Return the modulus of the first [I64] by the second: the remainder left
			## after dividing with the quotient rounded toward negative infinity, as
			## [I64.div_floor_by] does. The result is `0` or has the sign of the
			## divisor, and its absolute value is less than the absolute value of the
			## divisor. Unlike [I64.rem_by], whose result has the sign of the dividend,
			## a negative divisor gives a result from just above the divisor up to `0`.
			## ```roc
			## expect I64.mod_by(7, 3) == 1
			##
			## expect I64.mod_by(-7, 3) == 2
			##
			## expect I64.mod_by(7, -3) == -2
			## ```
			mod_by : I64, I64 -> I64

			## Return the absolute difference between two [I64] values as a [U64].
			## The result is a [U64] because the difference between two [I64] values
			## can be as large as `18446744073709551615`, which does not fit in an [I64].
			## ```roc
			## expect I64.abs_diff(2, 5) == 3
			##
			## expect I64.abs_diff(-1, 5) == 6
			## ```
			abs_diff : I64, I64 -> U64

			## Shift the bits of an [I64] to the left by the given number of
			## positions. Bits shifted past the most significant bit are discarded,
			## and zeros are shifted in on the right.
			## The count is taken modulo 64, so shifting by 64 leaves the value unchanged and shifting by 65 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect I64.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect I64.shl_wrap(0b0000_0001, 64) == 0b0000_0001
			## ```
			shl_wrap : I64, U8 -> I64

			## Shift the bits of an [I64] to the right by the given number of
			## positions, preserving the sign ("arithmetic shift"). The sign bit
			## is shifted in on the left, so negative values remain negative. Each
			## right shift by one is equivalent to integer division by 2 (rounding
			## toward negative infinity).
			## The count is taken modulo 64, so shifting by 64 leaves the value unchanged and shifting by 65 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I64.shr_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -32 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1110_0000
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1000
			## expect I64.shr_wrap(-32, 2) == -8
			##
			## # 0b0010_0000 == 32
			## expect I64.shr_wrap(0b0010_0000, 64) == 0b0010_0000
			## ```
			shr_wrap : I64, U8 -> I64

			## Shift the bits of an [I64] to the right by the given number of
			## positions, filling the vacated high bits with zeros ("zero-fill").
			## The count is taken modulo 64, so shifting by 64 leaves the value unchanged and shifting by 65 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I64.shr_zf_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_1111 == 15
			## expect I64.shr_zf_wrap(-1, 60) == 0b0000_1111
			##
			## # 0b0010_0000 == 32
			## expect I64.shr_zf_wrap(0b0010_0000, 64) == 0b0010_0000
			## ```
			shr_zf_wrap : I64, U8 -> I64

			## Returns the bitwise AND of two [I64] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect I64.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			##
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1000
			## # 0b0001_1111 == 31
			## # 0b0001_1000 == 24
			## expect I64.bitwise_and(-8, 0b0001_1111) == 0b0001_1000
			## ```
			bitwise_and : I64, I64 -> I64

			## Returns the bitwise OR of two [I64] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect I64.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			##
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1000
			## # 0b0000_0101 == 5
			## # -3 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1101
			## expect I64.bitwise_or(-8, 0b0000_0101) == -3
			## ```
			bitwise_or : I64, I64 -> I64

			## Returns the bitwise XOR of two [I64] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect I64.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1010
			## expect I64.bitwise_xor(-1, 0b0000_0101) == -6
			## ```
			bitwise_xor : I64, I64 -> I64

			## Returns the bitwise NOT of an [I64] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`. For signed integers
			## this is equivalent to `-value - 1`.
			## ```roc
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1010
			## expect I64.bitwise_not(0b0000_0101) == -6
			## ```
			bitwise_not : I64 -> I64

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111
			## expect I64.count_leading_zero_bits(-1) == 0
			##
			## # 0b0000_0000 == 0
			## expect I64.count_leading_zero_bits(0b0000_0000) == 64
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : I64 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1000
			## expect I64.count_trailing_zero_bits(-8) == 3
			##
			## # 0b0000_0000 == 0
			## expect I64.count_trailing_zero_bits(0b0000_0000) == 64
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : I64 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111
			## expect I64.count_one_bits(-1) == 64
			##
			## # 0b0000_0000 == 0
			## expect I64.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : I64 -> U8

			## Read a little-endian [I64] from the eight bytes at the given byte
			## index. Returns `Err(OutOfBounds)` unless
			## `index + 8 <= List.len(bytes)`.
			## ```roc
			## expect I64.from_le_bytes([0, 0, 0, 0, 0, 0, 0, 0x80], 0) == Ok(I64.lowest)
			##
			## expect I64.from_le_bytes([0, 0, 0, 0, 0, 0, 0], 0) == Err(OutOfBounds)
			## ```
			from_le_bytes : List(U8), U64 -> Try(I64, [OutOfBounds])
			from_le_bytes = |bytes, index| {
				len = List.len(bytes)
				# 8 items starting at `index` fit when `index < len - 7`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(7) {
					Err(OutOfBounds)
				} else {
					Ok(i64_from_le_bytes_unchecked(bytes, index))
				}
			}

			## Iterator of integers beginning with this `I64` and ending with the other `I64`.
			## (Use [I64.until] instead to end with the other `I64` minus one.)
			## Returns an empty iterator if this `I64` is greater than the other.
			## ```roc
			## expect Iter.fold(I64.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(I64.to(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0, 1]
			##
			## expect Iter.fold(I64.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : I64, I64 -> Iter(I64)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						match start.abs_diff(end).plus_try(1) {
							Ok(len) => Ok(len)
							Err(Overflow) => Err(Unknown)
						}
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match I64.plus_try(start, 1) {
										Ok(next) => if next <= end {
											I64.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `I64` and ending with the other `I64` minus one.
			## (Use [I64.to] instead to end with the other `I64` exactly, instead of minus one.)
			## Returns an empty iterator if this `I64` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(I64.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(I64.until(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0]
			##
			## expect Iter.fold(I64.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : I64, I64 -> Iter(I64)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						Ok(start.abs_diff(end))
					},
					|current|
						if current < end {
							match I64.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Build an [I64] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in an
			## [I64] (`-9223372036854775808` to `9223372036854775807`), or if any
			## item is not a valid digit. The result is always non-negative; to
			## build a negative value, [I64.negate] the result.
			## ```roc
			## expect I64.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(I64, [OutOfRange])
			from_int_digits = |digits| i64_from_int_digits(digits)

			## Convert a numeric literal into an [I64]. This is the hook the
			## compiler uses when a literal is given type [I64]; most code should
			## parse user text with [I64.from_str] instead.
			from_numeral : Numeral -> Try(I64, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| i64_from_str(str))

			## Parse an [I64] from a [Str]. Returns `Err(BadNumStr)` if the string
			## is not a valid integer, or if the parsed value does not fit in an
			## [I64] (`-9223372036854775808` to `9223372036854775807`).
			## ```roc
			## expect I64.from_str("42") == Ok(42)
			##
			## expect I64.from_str("-1") == Ok(-1)
			## ```
			from_str : Str -> Try(I64, [BadNumStr])
			from_str = |str| i64_from_str(str)

			## Parse a [I64] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [I64.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [I64], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect I64.from_str_prefix("12,34") == Ok({ value: 12, rest: ",34" })
			##
			## expect I64.from_str_prefix("-7abc") == Ok({ value: -7, rest: "abc" })
			##
			## expect I64.from_str_prefix("0b12") == Ok({ value: 1, rest: "2" })
			##
			## expect I64.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : I64, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = i64_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [I64] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [I64.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect I64.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : I64, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = i64_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers

			## Convert an [I64] to an [I8], wrapping on overflow. Values from `-128`
			## to `127` are preserved; other values wrap by truncating to the low 8
			## bits and reinterpreting them in two's complement.
			## ```roc
			## expect I64.to_i8_wrap(42) == 42
			##
			## expect I64.to_i8_wrap(200) == -56
			## ```
			to_i8_wrap : I64 -> I8

			## Convert an [I64] to an [I8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-128` to `127` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I64.to_i8_try(42) == Ok(42)
			##
			## expect I64.to_i8_try(200) == Err(OutOfRange)
			## ```
			to_i8_try : I64 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range(i64_to_i8_try_raw(num))

			## Convert an [I64] to an [I16], wrapping on overflow. Values from
			## `-32768` to `32767` are preserved; other values wrap by truncating
			## to the low 16 bits and reinterpreting them in two's complement.
			## ```roc
			## expect I64.to_i16_wrap(42) == 42
			##
			## expect I64.to_i16_wrap(40000) == -25536
			## ```
			to_i16_wrap : I64 -> I16

			## Convert an [I64] to an [I16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-32768` to `32767` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I64.to_i16_try(42) == Ok(42)
			##
			## expect I64.to_i16_try(40000) == Err(OutOfRange)
			## ```
			to_i16_try : I64 -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range(i64_to_i16_try_raw(num))

			## Convert an [I64] to an [I32], wrapping on overflow. Values from
			## `-2147483648` to `2147483647` are preserved; other values wrap by
			## truncating to the low 32 bits and reinterpreting them in two's
			## complement.
			## ```roc
			## expect I64.to_i32_wrap(42) == 42
			##
			## expect I64.to_i32_wrap(3000000000) == -1294967296
			## ```
			to_i32_wrap : I64 -> I32

			## Convert an [I64] to an [I32], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-2147483648` to `2147483647` succeed; other
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect I64.to_i32_try(42) == Ok(42)
			##
			## expect I64.to_i32_try(3000000000) == Err(OutOfRange)
			## ```
			to_i32_try : I64 -> Try(I32, [OutOfRange])
			to_i32_try = |num| out_of_range(i64_to_i32_try_raw(num))

			## No-op: leave an [I64] unchanged as an [I64].
			to_i64 : I64 -> I64
			to_i64 = |self| self

			## Leave an [I64] unchanged as an [I64]. Always succeeds.
			to_i64_try : I64 -> Try(I64, _never_fails)
			to_i64_try = |self| Ok(self)

			## No-op: leave an [I64] unchanged as an [I64].
			to_i64_wrap : I64 -> I64
			to_i64_wrap = |self| self

			## Convert an [I64] to an [I128]. This widening conversion preserves
			## every [I64] value exactly.
			to_i128 : I64 -> I128

			# Conversions to unsigned integers (all lossy for negative values)

			## Convert an [I64] to a [U8], wrapping on overflow. Values from `0` to
			## `255` are preserved; other values wrap by truncating to the low 8
			## bits (two's complement reinterpretation of those bits).
			## ```roc
			## expect I64.to_u8_wrap(42) == 42
			##
			## expect I64.to_u8_wrap(-1) == 255
			## ```
			to_u8_wrap : I64 -> U8

			## Convert an [I64] to a [U8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `255` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I64.to_u8_try(42) == Ok(42)
			##
			## expect I64.to_u8_try(-1) == Err(OutOfRange)
			## ```
			to_u8_try : I64 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range(i64_to_u8_try_raw(num))

			## Convert an [I64] to a [U16], wrapping on overflow. Values from `0` to
			## `65535` are preserved; other values wrap by truncating to the low 16
			## bits (two's complement reinterpretation of those bits).
			## ```roc
			## expect I64.to_u16_wrap(42) == 42
			##
			## expect I64.to_u16_wrap(-1) == 65535
			## ```
			to_u16_wrap : I64 -> U16

			## Convert an [I64] to a [U16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `65535` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I64.to_u16_try(42) == Ok(42)
			##
			## expect I64.to_u16_try(-1) == Err(OutOfRange)
			## ```
			to_u16_try : I64 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range(i64_to_u16_try_raw(num))

			## Convert an [I64] to a [U32], wrapping on overflow. Values from `0` to
			## `4294967295` are preserved; other values wrap by truncating to the
			## low 32 bits (two's complement reinterpretation of those bits).
			## ```roc
			## expect I64.to_u32_wrap(42) == 42
			##
			## expect I64.to_u32_wrap(-1) == 4294967295
			## ```
			to_u32_wrap : I64 -> U32

			## Convert an [I64] to a [U32], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `4294967295` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I64.to_u32_try(42) == Ok(42)
			##
			## expect I64.to_u32_try(-1) == Err(OutOfRange)
			## ```
			to_u32_try : I64 -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range(i64_to_u32_try_raw(num))

			## Convert an [I64] to a [U64], wrapping on overflow. Non-negative
			## values are preserved; negative values wrap into the upper end of the
			## [U64] range (two's complement reinterpretation of the bits).
			## ```roc
			## expect I64.to_u64_wrap(42) == 42
			##
			## expect I64.to_u64_wrap(-1) == 18446744073709551615
			## ```
			to_u64_wrap : I64 -> U64

			## Convert an [I64] to a [U64], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I64.to_u64_try(42) == Ok(42)
			##
			## expect I64.to_u64_try(-1) == Err(OutOfRange)
			## ```
			to_u64_try : I64 -> Try(U64, [OutOfRange])
			to_u64_try = |num| out_of_range(i64_to_u64_try_raw(num))

			## Convert an [I64] to a [U128], sign-extending the bits on overflow.
			## Non-negative values are preserved; negative values wrap into the
			## upper end of the [U128] range (two's complement reinterpretation
			## of the sign-extended bits).
			## ```roc
			## expect I64.to_u128_wrap(42) == 42
			## ```
			to_u128_wrap : I64 -> U128

			## Convert an [I64] to a [U128], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I64.to_u128_try(42) == Ok(42)
			##
			## expect I64.to_u128_try(-1) == Err(OutOfRange)
			## ```
			to_u128_try : I64 -> Try(U128, [OutOfRange])
			to_u128_try = |num| out_of_range(i64_to_u128_try_raw(num))

			# Conversions to floating point (all safe)
			## Convert an [I64] to an [F32]. This conversion may round because
			## [F32] has fewer integer precision bits than [I64].
			to_f32 : I64 -> F32

			## Convert an [I64] to an [F64]. This conversion may round because
			## [F64] has fewer integer precision bits than [I64].
			to_f64 : I64 -> F64

			## Convert an [I64] to a [Dec]. Every [I64] value is exactly
			## representable as a [Dec].
			to_dec : I64 -> Dec

			# Encode an I64 using a format that provides encode_i64
			encode : I64, fmt -> Try(encoded, err)
				where [fmt.encode_i64 : fmt, I64 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_i64(self)
			}

			decode : src, fmt -> (Try(I64, err), src)
				where [fmt.decode_i64 : fmt, src -> (Try(I64, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_i64(format, source)
			}
		}

		U128 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [U128] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect U128.default() == 0
			## ```
			default : () -> U128
			default = || 0

			## The highest value representable by a [U128], which is
			## `340282366920938463463374607431768211455`.
			## ```roc
			## expect U128.highest == 340282366920938463463374607431768211455
			## ```
			highest : U128
			highest = 340282366920938463463374607431768211455

			## The lowest value representable by a [U128], which is `0`.
			## ```roc
			## expect U128.lowest == 0
			## ```
			lowest : U128
			lowest = 0

			## Convert a [U128] to its decimal string representation.
			## ```roc
			## expect U128.to_str(42) == "42"
			## ```
			to_str : U128 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect U128.is_zero(0)
			##
			## expect !U128.is_zero(7)
			## ```
			is_zero : U128 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect U128.is_eq(3, 3)
			##
			## expect !U128.is_eq(3, 4)
			## ```
			is_eq : U128, U128 -> Bool

			## Feed a [U128] into a [Hasher].
			to_hash : U128, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_u128(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect U128.is_gt(5, 3)
			##
			## expect !U128.is_gt(3, 3)
			## ```
			is_gt : U128, U128 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect U128.is_gte(3, 3)
			##
			## expect !U128.is_gte(2, 3)
			## ```
			is_gte : U128, U128 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect U128.is_lt(3, 5)
			##
			## expect !U128.is_lt(3, 3)
			## ```
			is_lt : U128, U128 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect U128.is_lte(3, 3)
			##
			## expect !U128.is_lte(5, 3)
			## ```
			is_lte : U128, U128 -> Bool

			## Compare two [U128] values and return their ordering.
			## ```roc
			## expect U128.order_relative_to(1, 2) == Before
			##
			## expect U128.order_relative_to(2, 2) == Same
			##
			## expect U128.order_relative_to(3, 2) == After
			## ```
			order_relative_to : U128, U128 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(u128_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect U128.is_even(4)
			##
			## expect !U128.is_even(5)
			## ```
			is_even : U128 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect U128.is_odd(5)
			##
			## expect !U128.is_odd(4)
			## ```
			is_odd : U128 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect U128.is_multiple_of(12, 3)
			##
			## expect U128.is_multiple_of(0, 0)
			##
			## expect !U128.is_multiple_of(5, 0)
			## ```
			is_multiple_of : U128, U128 -> Bool
			is_multiple_of = |value, divisor| unsigned_is_multiple_of(0, value, divisor)

			## Returns the greater of two [U128] values.
			## ```roc
			## expect U128.max(5, 3) == 5
			## ```
			max : U128, U128 -> U128
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [U128] values.
			## ```roc
			## expect U128.min(5, 3) == 3
			## ```
			min : U128, U128 -> U128
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Add two [U128] values.
			## ```roc
			## expect U128.plus(2, 3) == 5
			## ```
			plus : U128, U128 -> U128

			## Add two [U128] values, wrapping on overflow.
			## ```roc
			## expect U128.plus_wrap(U128.highest, 1) == 0
			## ```
			plus_wrap : U128, U128 -> U128

			## Return `Bool.True` if adding these values would overflow a [U128].
			plus_overflows : U128, U128 -> Bool

			## Add two [U128] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in a [U128].
			plus_try : U128, U128 -> Try(U128, [Overflow])
			plus_try = |a, b| unsigned_plus_try(a, b)

			range_len_if_known : U128, U128, U128, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step == 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u128(lower.abs_diff(upper), step, upper_bound)
				}

			range_iter : U128, U128, U128, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(U128)
			range_iter = range_iter_standard

			range_exclusive_to : U128, U128 -> Range(U128)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : U128, U128 -> Range(U128)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : U128, U128 -> Range(U128)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : U128, U128 -> Range(U128)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [U128] values, saturating at [U128.highest] on overflow rather than wrapping around.
			## ```roc
			## expect U128.plus_saturated(U128.highest, 1) == U128.highest
			##
			## expect U128.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : U128, U128 -> U128
			plus_saturated = |a, b| unsigned_plus_saturated(U128.highest, a, b)

			## Subtract the second [U128] from the first.
			## ```roc
			## expect U128.minus(5, 3) == 2
			## ```
			minus : U128, U128 -> U128

			## Subtract the second [U128] from the first, wrapping on overflow.
			## ```roc
			## expect U128.minus_wrap(0, 1) == U128.highest
			## ```
			minus_wrap : U128, U128 -> U128

			## Return `Bool.True` if subtracting these values would overflow a [U128].
			minus_overflows : U128, U128 -> Bool

			## Subtract the second [U128] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in a [U128].
			minus_try : U128, U128 -> Try(U128, [Overflow])
			minus_try = |a, b| unsigned_minus_try(a, b)

			## Subtract the second [U128] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect U128.minus_saturated(0, 1) == 0
			##
			## expect U128.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : U128, U128 -> U128
			minus_saturated = |a, b| unsigned_minus_saturated(0, a, b)

			## Multiply two [U128] values.
			## ```roc
			## expect U128.times(4, 3) == 12
			## ```
			times : U128, U128 -> U128

			## Multiply two [U128] values, wrapping on overflow.
			## ```roc
			## expect U128.times_wrap(U128.highest, 2) == U128.highest - 1
			## ```
			times_wrap : U128, U128 -> U128

			## Return `Bool.True` if multiplying these values would overflow a [U128].
			times_overflows : U128, U128 -> Bool

			## Multiply two [U128] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in a [U128].
			times_try : U128, U128 -> Try(U128, [Overflow])
			times_try = |a, b| unsigned_times_try(a, b)

			## Multiply two [U128] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect U128.times_saturated(U128.highest, 2) == U128.highest
			##
			## expect U128.times_saturated(4, 3) == 12
			## ```
			times_saturated : U128, U128 -> U128
			times_saturated = |a, b| unsigned_times_saturated(U128.highest, a, b)

			## Raise the first [U128] value to the power of the second.
			## Crashes if the exact result does not fit in [U128].
			## ```roc
			## expect U128.pow(2, 3) == 8
			##
			## expect U128.pow(5, 0) == 1
			## ```
			pow : U128, U128 -> U128
			pow = |base, exponent|
				match U128.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
				}

			## Raise the first [U128] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect U128.pow_try(2, 3) == Ok(8)
			##
			## expect U128.pow_try(U128.highest, 2) == Err(Overflow)
			## ```
			pow_try : U128, U128 -> Try(U128, [Overflow])
			pow_try = |base, exponent| unsigned_pow_try(U128.highest, 0, 1, 2, base, exponent)

			## Divide the first [U128] by the second, discarding any remainder. Crashes if the second [U128] is zero.
			## ```roc
			## expect U128.div_by(10, 2) == 5
			##
			## expect U128.div_by(11, 2) == 5
			## ```
			div_by : U128, U128 -> U128

			## Divide the first [U128] by the second, returning `Err(DivByZero)`
			## instead of crashing if the divisor is zero.
			div_try : U128, U128 -> Try(U128, [DivByZero])
			div_try = |a, b| unsigned_div_try(0, a, b)

			## Divide the first [U128] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [U128].
			## ```roc
			## expect U128.div_ceil_by(7, 2) == 4
			##
			## expect U128.div_ceil_by(8, 2) == 4
			## ```
			div_ceil_by : U128, U128 -> U128
			div_ceil_by = |a, b|
				match U128.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
				}

			## Divide the first [U128] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect U128.div_ceil_try(7, 2) == Ok(4)
			##
			## expect U128.div_ceil_try(1, 0) == Err(DivByZero)
			## ```
			div_ceil_try : U128, U128 -> Try(U128, [DivByZero])
			div_ceil_try = |a, b| unsigned_div_ceil_try(0, 1, a, b)

			## Divide the first [U128] by the second, rounding the result toward negative infinity.
			## For unsigned integers this behaves the same as [U128.div_by].
			## ```roc
			## expect U128.div_floor_by(7, 2) == 3
			## ```
			div_floor_by : U128, U128 -> U128
			div_floor_by = |a, b| U128.div_by(a, b)

			## Divide the first [U128] by the second, truncating down (toward zero). For unsigned
			## integers this behaves the same as [U128.div_by].
			## ```roc
			## expect U128.div_trunc_by(7, 2) == 3
			## ```
			div_trunc_by : U128, U128 -> U128

			## Return the remainder of dividing the first [U128] by the second.
			## ```roc
			## expect U128.rem_by(7, 3) == 1
			## ```
			rem_by : U128, U128 -> U128

			## Return the modulus of the first [U128] by the second. The modulus is the
			## remainder left after dividing one number by another, and is always in
			## the range `0` up to (but not including) the divisor. For unsigned
			## integers this behaves the same as [U128.rem_by].
			## ```roc
			## expect U128.mod_by(7, 3) == 1
			## ```
			mod_by : U128, U128 -> U128

			## Return the absolute difference between two [U128] values.
			## ```roc
			## expect U128.abs_diff(2, 5) == 3
			##
			## expect U128.abs_diff(5, 2) == 3
			## ```
			abs_diff : U128, U128 -> U128

			## Shift the bits of a [U128] to the left by the given number of positions.
			## Bits shifted past the most significant bit are discarded, and zeros
			## are shifted in on the right. Each left shift by one is equivalent to
			## multiplying by 2 (modulo 2^128).
			## The count is taken modulo 128, so shifting by 128 leaves the value unchanged and shifting by 129 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect U128.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect U128.shl_wrap(0b0000_0001, 128) == 0b0000_0001
			## ```
			shl_wrap : U128, U8 -> U128

			## Shift the bits of a [U128] to the right by the given number of positions.
			## Bits shifted past the least significant bit are discarded, and zeros
			## are shifted in on the left. Each right shift by one is equivalent to
			## integer division by 2. For unsigned integers this behaves the same as
			## [U128.shr_zf_wrap].
			## The count is taken modulo 128, so shifting by 128 leaves the value unchanged and shifting by 129 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U128.shr_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U128.shr_wrap(0b0010_0000, 128) == 0b0010_0000
			## ```
			shr_wrap : U128, U8 -> U128

			## Shift the bits of a [U128] to the right by the given number of positions,
			## filling the vacated high bits with zeros ("zero-fill"). For unsigned
			## integers this behaves the same as [U128.shr_wrap].
			## The count is taken modulo 128, so shifting by 128 leaves the value unchanged and shifting by 129 shifts by 1.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U128.shr_zf_wrap(0b1010_0000, 3) == 0b0001_0100
			##
			## # 0b0010_0000 == 32
			## expect U128.shr_zf_wrap(0b0010_0000, 128) == 0b0010_0000
			## ```
			shr_zf_wrap : U128, U8 -> U128

			## Returns the bitwise AND of two [U128] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect U128.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			## ```
			bitwise_and : U128, U128 -> U128

			## Returns the bitwise OR of two [U128] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect U128.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			## ```
			bitwise_or : U128, U128 -> U128

			## Returns the bitwise XOR of two [U128] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect U128.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			## ```
			bitwise_xor : U128, U128 -> U128

			## Returns the bitwise NOT of a [U128] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0xFFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFA == 0b1111_1111_…_1111_1010
			## expect U128.bitwise_not(0b0000_0101) == 0xFFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFA
			## ```
			bitwise_not : U128 -> U128

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # 0b0000_0001 == 1
			## expect U128.count_leading_zero_bits(0b0000_0001) == 127
			##
			## # 0b0000_0000 == 0
			## expect U128.count_leading_zero_bits(0b0000_0000) == 128
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : U128 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # 0b0000_1000 == 8
			## expect U128.count_trailing_zero_bits(0b0000_1000) == 3
			##
			## # 0b0000_0000 == 0
			## expect U128.count_trailing_zero_bits(0b0000_0000) == 128
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : U128 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # 0b0000_1011 == 11
			## expect U128.count_one_bits(0b0000_1011) == 3
			##
			## # 0b0000_0000 == 0
			## expect U128.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : U128 -> U8

			## Read a little-endian [U128] from the sixteen bytes at the given
			## byte index. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			## ```roc
			## expect U128.from_le_bytes(List.repeat(0.U8, 16), 0) == Ok(0)
			##
			## expect U128.from_le_bytes(List.repeat(0.U8, 15), 0) == Err(OutOfBounds)
			## ```
			from_le_bytes : List(U8), U64 -> Try(U128, [OutOfBounds])
			from_le_bytes = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(u128_from_le_bytes_unchecked(bytes, index))
				}
			}

			## Iterator of integers beginning with this `U128` and ending with the other `U128`.
			## (Use [U128.until] instead to end with the other `U128` minus one.)
			## Returns an empty iterator if this `U128` is greater than the other.
			## ```roc
			## expect Iter.fold(U128.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(U128.to(3, 3), [], |acc, item| acc.append(item)) == [3]
			##
			## expect Iter.fold(U128.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : U128, U128 -> Iter(U128)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						match U128.to_u64_try(end - start) {
							Ok(diff_u64) => match U64.plus_try(diff_u64, 1) {
								Ok(len) => Ok(len)
								Err(Overflow) => Err(Unknown)
							}
							Err(OutOfRange) => Err(Unknown)
						}
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match U128.plus_try(start, 1) {
										Ok(next) => if next <= end {
											U128.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `U128` and ending with the other `U128` minus one.
			## (Use [U128.to] instead to end with the other `U128` exactly, instead of minus one.)
			## Returns an empty iterator if this `U128` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(U128.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(U128.until(3, 3), [], |acc, item| acc.append(item)) == []
			##
			## expect Iter.fold(U128.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : U128, U128 -> Iter(U128)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						match U128.to_u64_try(end - start) {
							Ok(len) => Ok(len)
							Err(OutOfRange) => Err(Unknown)
						}
					},
					|current|
						if current < end {
							match U128.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Build a [U128] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in a
			## [U128] (`0` to `340282366920938463463374607431768211455`), or if any
			## item is not a valid digit.
			## ```roc
			## expect U128.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(U128, [OutOfRange])
			from_int_digits = |digits| u128_from_int_digits(digits)

			## Convert a numeric literal into a [U128]. This is the hook the
			## compiler uses when a literal is given type [U128]; most code should
			## parse user text with [U128.from_str] instead.
			from_numeral : Numeral -> Try(U128, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| u128_from_str(str))

			## Parse a [U128] from a [Str]. Returns `Err(BadNumStr)` if the string is
			## not a valid non-negative integer, or if the parsed value does not fit
			## in a [U128] (`0` to `340282366920938463463374607431768211455`).
			## ```roc
			## expect U128.from_str("42") == Ok(42)
			##
			## expect U128.from_str("-1") == Err(BadNumStr)
			## ```
			from_str : Str -> Try(U128, [BadNumStr])
			from_str = |str| u128_from_str(str)

			## Parse a [U128] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [U128.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [U128], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect U128.from_str_prefix("12,34") == Ok({ value: 12, rest: ",34" })
			##
			## expect U128.from_str_prefix("-5") == Err(OutOfRange)
			##
			## expect U128.from_str_prefix("0b12") == Ok({ value: 1, rest: "2" })
			##
			## expect U128.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : U128, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = u128_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [U128] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [U128.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect U128.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : U128, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = u128_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers

			## Convert a [U128] to an [I8], wrapping on overflow. Values from `0` to
			## `127` are preserved; larger values wrap by truncating to the low 8
			## bits and reinterpreting them in two's complement.
			## ```roc
			## expect U128.to_i8_wrap(42) == 42
			##
			## expect U128.to_i8_wrap(200) == -56
			## ```
			to_i8_wrap : U128 -> I8

			## Convert a [U128] to an [I8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `127` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U128.to_i8_try(42) == Ok(42)
			##
			## expect U128.to_i8_try(200) == Err(OutOfRange)
			## ```
			to_i8_try : U128 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range(u128_to_i8_try_raw(num))

			## Convert a [U128] to an [I16], wrapping on overflow. Values from `0`
			## to `32767` are preserved; larger values wrap by truncating to the
			## low 16 bits and reinterpreting them in two's complement.
			## ```roc
			## expect U128.to_i16_wrap(42) == 42
			##
			## expect U128.to_i16_wrap(40000) == -25536
			## ```
			to_i16_wrap : U128 -> I16

			## Convert a [U128] to an [I16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `32767` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U128.to_i16_try(42) == Ok(42)
			##
			## expect U128.to_i16_try(40000) == Err(OutOfRange)
			## ```
			to_i16_try : U128 -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range(u128_to_i16_try_raw(num))

			## Convert a [U128] to an [I32], wrapping on overflow. Values from `0`
			## to `2147483647` are preserved; larger values wrap by truncating to
			## the low 32 bits and reinterpreting them in two's complement.
			## ```roc
			## expect U128.to_i32_wrap(42) == 42
			##
			## expect U128.to_i32_wrap(3000000000) == -1294967296
			## ```
			to_i32_wrap : U128 -> I32

			## Convert a [U128] to an [I32], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `2147483647` succeed; larger values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect U128.to_i32_try(42) == Ok(42)
			##
			## expect U128.to_i32_try(3000000000) == Err(OutOfRange)
			## ```
			to_i32_try : U128 -> Try(I32, [OutOfRange])
			to_i32_try = |num| out_of_range(u128_to_i32_try_raw(num))

			## Convert a [U128] to an [I64], wrapping on overflow. Values from `0`
			## to `9223372036854775807` are preserved; larger values wrap by
			## truncating to the low 64 bits and reinterpreting them in two's
			## complement.
			## ```roc
			## expect U128.to_i64_wrap(42) == 42
			##
			## expect U128.to_i64_wrap(10000000000000000000) == -8446744073709551616
			## ```
			to_i64_wrap : U128 -> I64

			## Convert a [U128] to an [I64], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `9223372036854775807` succeed; larger
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect U128.to_i64_try(42) == Ok(42)
			##
			## expect U128.to_i64_try(10000000000000000000) == Err(OutOfRange)
			## ```
			to_i64_try : U128 -> Try(I64, [OutOfRange])
			to_i64_try = |num| out_of_range(u128_to_i64_try_raw(num))

			## Convert a [U128] to an [I128], wrapping on overflow. Values from `0`
			## to `170141183460469231731687303715884105727` are preserved; larger
			## values wrap into the negative range (two's complement reinterpretation
			## of the bits).
			## ```roc
			## expect U128.to_i128_wrap(42) == 42
			##
			## expect U128.to_i128_wrap(200000000000000000000000000000000000000) == -140282366920938463463374607431768211456
			## ```
			to_i128_wrap : U128 -> I128

			## Convert a [U128] to an [I128], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `170141183460469231731687303715884105727`
			## succeed; larger values return `Err(OutOfRange)`.
			## ```roc
			## expect U128.to_i128_try(42) == Ok(42)
			##
			## expect U128.to_i128_try(200000000000000000000000000000000000000) == Err(OutOfRange)
			## ```
			to_i128_try : U128 -> Try(I128, [OutOfRange])
			to_i128_try = |num| out_of_range(u128_to_i128_try_raw(num))

			# Conversions to unsigned integers

			## Convert a [U128] to a [U8], wrapping on overflow. Values from `0` to
			## `255` are preserved; larger values wrap by truncating to the low 8
			## bits.
			## ```roc
			## expect U128.to_u8_wrap(42) == 42
			##
			## expect U128.to_u8_wrap(300) == 44
			## ```
			to_u8_wrap : U128 -> U8

			## Convert a [U128] to a [U8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `255` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U128.to_u8_try(42) == Ok(42)
			##
			## expect U128.to_u8_try(300) == Err(OutOfRange)
			## ```
			to_u8_try : U128 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range(u128_to_u8_try_raw(num))

			## Convert a [U128] to a [U16], wrapping on overflow. Values from `0` to
			## `65535` are preserved; larger values wrap by truncating to the low 16
			## bits.
			## ```roc
			## expect U128.to_u16_wrap(42) == 42
			##
			## expect U128.to_u16_wrap(70000) == 4464
			## ```
			to_u16_wrap : U128 -> U16

			## Convert a [U128] to a [U16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `65535` succeed; larger values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect U128.to_u16_try(42) == Ok(42)
			##
			## expect U128.to_u16_try(70000) == Err(OutOfRange)
			## ```
			to_u16_try : U128 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range(u128_to_u16_try_raw(num))

			## Convert a [U128] to a [U32], wrapping on overflow. Values from `0` to
			## `4294967295` are preserved; larger values wrap by truncating to the
			## low 32 bits.
			## ```roc
			## expect U128.to_u32_wrap(42) == 42
			##
			## expect U128.to_u32_wrap(5000000000) == 705032704
			## ```
			to_u32_wrap : U128 -> U32

			## Convert a [U128] to a [U32], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `4294967295` succeed; larger values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect U128.to_u32_try(42) == Ok(42)
			##
			## expect U128.to_u32_try(5000000000) == Err(OutOfRange)
			## ```
			to_u32_try : U128 -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range(u128_to_u32_try_raw(num))

			## Convert a [U128] to a [U64], wrapping on overflow. Values from `0` to
			## `18446744073709551615` are preserved; larger values wrap by truncating
			## to the low 64 bits.
			## ```roc
			## expect U128.to_u64_wrap(42) == 42
			## ```
			to_u64_wrap : U128 -> U64

			## Convert a [U128] to a [U64], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `18446744073709551615` succeed;
			## larger values return `Err(OutOfRange)`.
			## ```roc
			## expect U128.to_u64_try(42) == Ok(42)
			## ```
			to_u64_try : U128 -> Try(U64, [OutOfRange])
			to_u64_try = |num| out_of_range(u128_to_u64_try_raw(num))

			## No-op: leave a [U128] unchanged as a [U128].
			to_u128 : U128 -> U128
			to_u128 = |self| self

			## Leave a [U128] unchanged as a [U128]. Always succeeds.
			to_u128_try : U128 -> Try(U128, _never_fails)
			to_u128_try = |self| Ok(self)

			## No-op: leave a [U128] unchanged as a [U128].
			to_u128_wrap : U128 -> U128
			to_u128_wrap = |self| self

			# Conversions to floating point (all safe)
			## Convert a [U128] to an [F32]. This conversion may round, and the
			## largest [U128] values may become `inf`.
			to_f32 : U128 -> F32

			## Convert a [U128] to an [F64]. This conversion may round because
			## [F64] has fewer integer precision bits than [U128].
			to_f64 : U128 -> F64

			# Conversion to Dec (can overflow)
			## Convert a [U128] to a [Dec], returning `Err(OutOfRange)` if the
			## integer value does not fit in [Dec]'s fixed-point range.
			to_dec_try : U128 -> Try(Dec, [OutOfRange])
			to_dec_try = |num| out_of_range_try(u128_to_dec_try_unsafe(num))

			# Encode a U128 using a format that provides encode_u128
			encode : U128, fmt -> Try(encoded, err)
				where [fmt.encode_u128 : fmt, U128 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_u128(self)
			}

			decode : src, fmt -> (Try(U128, err), src)
				where [fmt.decode_u128 : fmt, src -> (Try(U128, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_u128(format, source)
			}
		}

		I128 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [I128] value, which is `0`. Functions like [List.sum]
			## use this as the starting value when adding up a list of numbers.
			## ```roc
			## expect I128.default() == 0
			## ```
			default : () -> I128
			default = || 0

			## The highest value representable by an [I128], which is
			## `170141183460469231731687303715884105727`.
			## ```roc
			## expect I128.highest == 170141183460469231731687303715884105727
			## ```
			highest : I128
			highest = 170141183460469231731687303715884105727

			## The lowest value representable by an [I128], which is
			## `-170141183460469231731687303715884105728`.
			## ```roc
			## expect I128.lowest == -170141183460469231731687303715884105728
			## ```
			lowest : I128
			lowest = -170141183460469231731687303715884105728

			## Convert an [I128] to its decimal string representation.
			## ```roc
			## expect I128.to_str(42) == "42"
			##
			## expect I128.to_str(-42) == "-42"
			## ```
			to_str : I128 -> Str

			## Returns `Bool.True` if the value is `0`.
			## ```roc
			## expect I128.is_zero(0)
			##
			## expect !I128.is_zero(7)
			## ```
			is_zero : I128 -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the value is less than `0`.
			## ```roc
			## expect I128.is_negative(-3)
			##
			## expect !I128.is_negative(0)
			## ```
			is_negative : I128 -> Bool
			is_negative = |self| self < 0

			## Returns `Bool.True` if the value is greater than `0`.
			## ```roc
			## expect I128.is_positive(3)
			##
			## expect !I128.is_positive(0)
			## ```
			is_positive : I128 -> Bool
			is_positive = |self| self > 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect I128.is_eq(3, 3)
			##
			## expect !I128.is_eq(3, 4)
			## ```
			is_eq : I128, I128 -> Bool

			## Feed an [I128] into a [Hasher].
			to_hash : I128, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_i128(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect I128.is_gt(5, 3)
			##
			## expect !I128.is_gt(3, 3)
			## ```
			is_gt : I128, I128 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect I128.is_gte(3, 3)
			##
			## expect !I128.is_gte(2, 3)
			## ```
			is_gte : I128, I128 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect I128.is_lt(3, 5)
			##
			## expect !I128.is_lt(3, 3)
			## ```
			is_lt : I128, I128 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect I128.is_lte(3, 3)
			##
			## expect !I128.is_lte(5, 3)
			## ```
			is_lte : I128, I128 -> Bool

			## Compare two [I128] values and return their ordering.
			## ```roc
			## expect I128.order_relative_to(1, 2) == Before
			##
			## expect I128.order_relative_to(2, 2) == Same
			##
			## expect I128.order_relative_to(3, 2) == After
			## ```
			order_relative_to : I128, I128 -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(i128_order_raw(a, b))

			## Returns `Bool.True` if the value is evenly divisible by `2`.
			## ```roc
			## expect I128.is_even(4)
			##
			## expect !I128.is_even(5)
			## ```
			is_even : I128 -> Bool
			is_even = |value| integer_is_even(0, 2, value)

			## Returns `Bool.True` if the value is not evenly divisible by `2`.
			## ```roc
			## expect I128.is_odd(5)
			##
			## expect !I128.is_odd(4)
			## ```
			is_odd : I128 -> Bool
			is_odd = |value| integer_is_odd(0, 2, value)

			## Returns `Bool.True` if the first value is a multiple of the second.
			## A zero divisor returns `Bool.True` only when the first value is also zero.
			## ```roc
			## expect I128.is_multiple_of(12, 3)
			##
			## expect I128.is_multiple_of(0, 0)
			##
			## expect !I128.is_multiple_of(5, 0)
			##
			## expect I128.is_multiple_of(I128.lowest, -1)
			## ```
			is_multiple_of : I128, I128 -> Bool
			is_multiple_of = |value, divisor| signed_is_multiple_of(0, -1, value, divisor)

			## Returns the greater of two [I128] values.
			## ```roc
			## expect I128.max(5, 3) == 5
			##
			## expect I128.max(-3, -1) == -1
			## ```
			max : I128, I128 -> I128
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [I128] values.
			## ```roc
			## expect I128.min(5, 3) == 3
			##
			## expect I128.min(-3, -1) == -3
			## ```
			min : I128, I128 -> I128
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Negate an [I128]. Crashes on `-170141183460469231731687303715884105728`,
			## since `170141183460469231731687303715884105728` does not fit in an [I128].
			## ```roc
			## expect I128.negate(3) == -3
			##
			## expect I128.negate(-3) == 3
			## ```
			negate : I128 -> I128

			## Return the absolute value of an [I128]. Crashes on
			## `-170141183460469231731687303715884105728`, since
			## `170141183460469231731687303715884105728` does not fit in an [I128].
			## ```roc
			## expect I128.abs(3) == 3
			##
			## expect I128.abs(-3) == 3
			## ```
			abs : I128 -> I128

			## Add two [I128] values.
			## ```roc
			## expect I128.plus(2, 3) == 5
			## ```
			plus : I128, I128 -> I128

			## Add two [I128] values, wrapping on overflow.
			## ```roc
			## expect I128.plus_wrap(I128.highest, 1) == I128.lowest
			## ```
			plus_wrap : I128, I128 -> I128

			## Return `Bool.True` if adding these values would overflow an [I128].
			plus_overflows : I128, I128 -> Bool

			## Add two [I128] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result does not fit in an [I128].
			plus_try : I128, I128 -> Try(I128, [Overflow])
			plus_try = |a, b| signed_plus_try(a, b)

			range_len_if_known : I128, I128, I128, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if step <= 0 or lower > upper or (lower == upper and upper_bound == Exclusive) {
					Ok(0)
				} else {
					range_len_u128(lower.abs_diff(upper), step.abs_diff(0), upper_bound)
				}

			range_iter : I128, I128, I128, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(I128)
			range_iter = range_iter_standard

			range_exclusive_to : I128, I128 -> Range(I128)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : I128, I128 -> Range(I128)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : I128, I128 -> Range(I128)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : I128, I128 -> Range(I128)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [I128] values, saturating at [I128.highest] or [I128.lowest] on overflow rather than wrapping around.
			## ```roc
			## expect I128.plus_saturated(I128.highest, 1) == I128.highest
			##
			## expect I128.plus_saturated(I128.lowest, -1) == I128.lowest
			##
			## expect I128.plus_saturated(2, 3) == 5
			## ```
			plus_saturated : I128, I128 -> I128
			plus_saturated = |a, b|
				if (a.plus_overflows(b))
					if (b > 0)
						highest
					else
						lowest
				else
					a.plus_wrap(b)

			## Subtract the second [I128] from the first.
			## ```roc
			## expect I128.minus(5, 3) == 2
			## ```
			minus : I128, I128 -> I128

			## Subtract the second [I128] from the first, wrapping on overflow.
			## ```roc
			## expect I128.minus_wrap(I128.lowest, 1) == I128.highest
			## ```
			minus_wrap : I128, I128 -> I128

			## Return `Bool.True` if subtracting these values would overflow an [I128].
			minus_overflows : I128, I128 -> Bool

			## Subtract the second [I128] from the first, returning `Err(Overflow)`
			## instead of crashing or wrapping if the result does not fit in an [I128].
			minus_try : I128, I128 -> Try(I128, [Overflow])
			minus_try = |a, b| signed_minus_try(a, b)

			## Subtract the second [I128] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect I128.minus_saturated(I128.lowest, 1) == I128.lowest
			##
			## expect I128.minus_saturated(I128.highest, -1) == I128.highest
			##
			## expect I128.minus_saturated(5, 3) == 2
			## ```
			minus_saturated : I128, I128 -> I128
			minus_saturated = |a, b| signed_minus_saturated(I128.lowest, I128.highest, 0, a, b)

			## Multiply two [I128] values.
			## ```roc
			## expect I128.times(4, 3) == 12
			## ```
			times : I128, I128 -> I128

			## Multiply two [I128] values, wrapping on overflow.
			## ```roc
			## expect I128.times_wrap(I128.lowest, -1) == I128.lowest
			## ```
			times_wrap : I128, I128 -> I128

			## Return `Bool.True` if multiplying these values would overflow an [I128].
			times_overflows : I128, I128 -> Bool

			## Multiply two [I128] values, returning `Err(Overflow)` instead of
			## crashing or wrapping if the result does not fit in an [I128].
			times_try : I128, I128 -> Try(I128, [Overflow])
			times_try = |a, b| signed_times_try(a, b)

			## Multiply two [I128] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect I128.times_saturated(I128.highest, 2) == I128.highest
			##
			## expect I128.times_saturated(I128.lowest, 2) == I128.lowest
			##
			## expect I128.times_saturated(4, 3) == 12
			## ```
			times_saturated : I128, I128 -> I128
			times_saturated = |a, b| signed_times_saturated(I128.lowest, I128.highest, 0, a, b)

			## Raise the first [I128] value to the power of the second.
			## Crashes if the exact result does not fit in [I128].
			## ```roc
			## expect I128.pow(2, 3) == 8
			##
			## expect I128.pow(5, 0) == 1
			## ```
			pow : I128, I128 -> I128
			pow = |base, exponent|
				match I128.pow_try(base, exponent) {
					Ok(result) => result
					Err(Overflow) => {
						crash "Integer exponentiation overflowed"
					}
					Err(Underflow) => {
						crash "Integer exponentiation underflowed"
					}
				}

			## Raise the first [I128] value to the power of the second.
			## Returns an error instead of crashing when the exact result does not fit.
			## ```roc
			## expect I128.pow_try(2, 3) == Ok(8)
			##
			## expect I128.pow_try(I128.highest, 2) == Err(Overflow)
			##
			## expect I128.pow_try(2, -1) == Err(Underflow)
			##
			## expect I128.pow_try(-1, -3) == Ok(-1)
			## ```
			pow_try : I128, I128 -> Try(I128, [Overflow, Underflow])
			pow_try = |base, exponent| signed_pow_try(I128.lowest, I128.highest, 0, 1, 2, -1, base, exponent)

			## Divide the first [I128] by the second, discarding any remainder. Crashes if the second [I128] is zero.
			## ```roc
			## expect I128.div_by(10, 2) == 5
			##
			## expect I128.div_by(11, 2) == 5
			## ```
			div_by : I128, I128 -> I128

			## Divide the first [I128] by the second. Returns `Err(DivByZero)` if
			## the divisor is zero, or `Err(Overflow)` for `I128.lowest / -1`.
			div_try : I128, I128 -> Try(I128, [DivByZero, Overflow])
			div_try = |a, b| signed_div_try(I128.lowest, 0, -1, a, b)

			## Divide the first [I128] by the second, rounding the result toward positive infinity.
			## Crashes if the divisor is zero or the exact result does not fit in [I128].
			## ```roc
			## expect I128.div_ceil_by(7, 2) == 4
			##
			## expect I128.div_ceil_by(8, 2) == 4
			##
			## expect I128.div_ceil_by(-7, 2) == -3
			##
			## expect I128.div_ceil_by(-7, -2) == 4
			## ```
			div_ceil_by : I128, I128 -> I128
			div_ceil_by = |a, b|
				match I128.div_ceil_try(a, b) {
					Ok(result) => result
					Err(DivByZero) => {
						crash "integer ceiling division by zero"
					}
					Err(Overflow) => {
						crash "integer ceiling division overflowed"
					}
				}

			## Divide the first [I128] by the second, rounding the result toward positive infinity.
			## Returns an error instead of crashing when the divisor is zero or the exact result does not fit.
			## ```roc
			## expect I128.div_ceil_try(7, 2) == Ok(4)
			##
			## expect I128.div_ceil_try(1, 0) == Err(DivByZero)
			##
			## expect I128.div_ceil_try(I128.lowest, -1) == Err(Overflow)
			## ```
			div_ceil_try : I128, I128 -> Try(I128, [DivByZero, Overflow])
			div_ceil_try = |a, b| signed_div_ceil_try(I128.lowest, 0, 1, -1, a, b)

			## Divide the first [I128] by the second, rounding the result toward negative infinity.
			## ```roc
			## expect I128.div_floor_by(7, 2) == 3
			##
			## expect I128.div_floor_by(-7, 2) == -4
			##
			## expect I128.div_floor_by(7, -2) == -4
			##
			## expect I128.div_floor_by(-7, -2) == 3
			## ```
			div_floor_by : I128, I128 -> I128
			div_floor_by = |a, b| {
				quotient = I128.div_trunc_by(a, b)
				remainder = I128.rem_by(a, b)
				if remainder != 0 and ((a < 0 and b > 0) or (a > 0 and b < 0)) {
					quotient - 1
				} else {
					quotient
				}
			}

			## Divide the first [I128] by the second, truncating toward zero.
			## ```roc
			## expect I128.div_trunc_by(7, 2) == 3
			##
			## expect I128.div_trunc_by(-7, 2) == -3
			## ```
			div_trunc_by : I128, I128 -> I128

			## Return the remainder of dividing the first [I128] by the second. The
			## sign of the result matches the sign of the dividend.
			## ```roc
			## expect I128.rem_by(7, 3) == 1
			##
			## expect I128.rem_by(-7, 3) == -1
			## ```
			rem_by : I128, I128 -> I128

			## Return the modulus of the first [I128] by the second: the remainder left
			## after dividing with the quotient rounded toward negative infinity, as
			## [I128.div_floor_by] does. The result is `0` or has the sign of the
			## divisor, and its absolute value is less than the absolute value of the
			## divisor. Unlike [I128.rem_by], whose result has the sign of the dividend,
			## a negative divisor gives a result from just above the divisor up to `0`.
			## ```roc
			## expect I128.mod_by(7, 3) == 1
			##
			## expect I128.mod_by(-7, 3) == 2
			##
			## expect I128.mod_by(7, -3) == -2
			## ```
			mod_by : I128, I128 -> I128

			## Return the absolute difference between two [I128] values as a [U128].
			## The result is a [U128] because the difference between two [I128] values
			## can be as large as `340282366920938463463374607431768211455`, which does
			## not fit in an [I128].
			## ```roc
			## expect I128.abs_diff(2, 5) == 3
			##
			## expect I128.abs_diff(-1, 5) == 6
			## ```
			abs_diff : I128, I128 -> U128

			## Shift the bits of an [I128] to the left by the given number of
			## positions. Bits shifted past the most significant bit are discarded,
			## and zeros are shifted in on the right.
			## The count is taken modulo 128, so shifting by 128 leaves the value unchanged and shifting by 129 shifts by 1.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect I128.shl_wrap(0b0000_0101, 2) == 0b0001_0100
			##
			## # 0b0000_0001 == 1
			## expect I128.shl_wrap(0b0000_0001, 128) == 0b0000_0001
			## ```
			shl_wrap : I128, U8 -> I128

			## Shift the bits of an [I128] to the right by the given number of
			## positions, preserving the sign ("arithmetic shift"). The sign bit
			## is shifted in on the left, so negative values remain negative. Each
			## right shift by one is equivalent to integer division by 2 (rounding
			## toward negative infinity).
			## The count is taken modulo 128, so shifting by 128 leaves the value unchanged and shifting by 129 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I128.shr_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -32 == 0b1111_1111_…_1110_0000
			## # -8 == 0b1111_1111_…_1111_1000
			## expect I128.shr_wrap(-32, 2) == -8
			##
			## # 0b0010_0000 == 32
			## expect I128.shr_wrap(0b0010_0000, 128) == 0b0010_0000
			## ```
			shr_wrap : I128, U8 -> I128

			## Shift the bits of an [I128] to the right by the given number of
			## positions, filling the vacated high bits with zeros ("zero-fill").
			## The count is taken modulo 128, so shifting by 128 leaves the value unchanged and shifting by 129 shifts by 1.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I128.shr_zf_wrap(0b0101_0000, 3) == 0b0000_1010
			##
			## # -1 == 0b1111_1111_…_1111_1111
			## # 0b0000_1111 == 15
			## expect I128.shr_zf_wrap(-1, 124) == 0b0000_1111
			##
			## # 0b0010_0000 == 32
			## expect I128.shr_zf_wrap(0b0010_0000, 128) == 0b0010_0000
			## ```
			shr_zf_wrap : I128, U8 -> I128

			## Returns the bitwise AND of two [I128] values. Each bit in the result is
			## `1` only when the corresponding bit is `1` in both inputs.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect I128.bitwise_and(0b0000_1100, 0b0000_1010) == 0b0000_1000
			##
			## # -8 == 0b1111_1111_…_1111_1000
			## # 0b0001_1111 == 31
			## # 0b0001_1000 == 24
			## expect I128.bitwise_and(-8, 0b0001_1111) == 0b0001_1000
			## ```
			bitwise_and : I128, I128 -> I128

			## Returns the bitwise OR of two [I128] values. Each bit in the result is
			## `1` when the corresponding bit is `1` in either input.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect I128.bitwise_or(0b0000_1100, 0b0000_1010) == 0b0000_1110
			##
			## # -8 == 0b1111_1111_…_1111_1000
			## # 0b0000_0101 == 5
			## # -3 == 0b1111_1111_…_1111_1101
			## expect I128.bitwise_or(-8, 0b0000_0101) == -3
			## ```
			bitwise_or : I128, I128 -> I128

			## Returns the bitwise XOR of two [I128] values. Each bit in the result is
			## `1` only when the corresponding bits of the inputs differ.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect I128.bitwise_xor(0b0000_1100, 0b0000_1010) == 0b0000_0110
			##
			## # -1 == 0b1111_1111_…_1111_1111
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_…_1111_1010
			## expect I128.bitwise_xor(-1, 0b0000_0101) == -6
			## ```
			bitwise_xor : I128, I128 -> I128

			## Returns the bitwise NOT of an [I128] value, flipping every bit so that
			## each `0` becomes `1` and each `1` becomes `0`. For signed integers
			## this is equivalent to `-value - 1`.
			## ```roc
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_…_1111_1010
			## expect I128.bitwise_not(0b0000_0101) == -6
			## ```
			bitwise_not : I128 -> I128

			## Count the leading zeros: the zero bits before the first one bit, starting at the most significant bit.
			## ```roc
			## # -1 == 0b1111_1111_…_1111_1111
			## expect I128.count_leading_zero_bits(-1) == 0
			##
			## # 0b0000_0000 == 0
			## expect I128.count_leading_zero_bits(0b0000_0000) == 128
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_leading_zero_bits : I128 -> U8

			## Count the trailing zeros: the zero bits before the first one bit, starting at the least significant bit.
			## ```roc
			## # -8 == 0b1111_1111_…_1111_1000
			## expect I128.count_trailing_zero_bits(-8) == 3
			##
			## # 0b0000_0000 == 0
			## expect I128.count_trailing_zero_bits(0b0000_0000) == 128
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_trailing_zero_bits : I128 -> U8

			## Count the ones: the one bits in the value. This is also known as population count, or popcount.
			## ```roc
			## # -1 == 0b1111_1111_…_1111_1111
			## expect I128.count_one_bits(-1) == 128
			##
			## # 0b0000_0000 == 0
			## expect I128.count_one_bits(0b0000_0000) == 0
			## ```
			##
			## This counts the bits of the number's value, not its bytes in memory, so it gives the same answer on big-endian and little-endian systems.
			count_one_bits : I128 -> U8

			## Read a little-endian [I128] from the sixteen bytes at the given
			## byte index. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			## ```roc
			## expect I128.from_le_bytes(List.repeat(0.U8, 16), 0) == Ok(0)
			##
			## expect I128.from_le_bytes(List.repeat(0.U8, 15), 0) == Err(OutOfBounds)
			## ```
			from_le_bytes : List(U8), U64 -> Try(I128, [OutOfBounds])
			from_le_bytes = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(i128_from_le_bytes_unchecked(bytes, index))
				}
			}

			## Iterator of integers beginning with this `I128` and ending with the other `I128`.
			## (Use [I128.until] instead to end with the other `I128` minus one.)
			## Returns an empty iterator if this `I128` is greater than the other.
			## ```roc
			## expect Iter.fold(I128.to(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3, 4]
			##
			## expect Iter.fold(I128.to(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0, 1]
			##
			## expect Iter.fold(I128.to(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			to : I128, I128 -> Iter(I128)
			to = |start, end|
				Iter.{
					len_if_known: if start > end {
						Ok(0)
					} else {
						match start.abs_diff(end).to_u64_try() {
							Ok(diff) => match diff.plus_try(1) {
								Ok(len) => Ok(len)
								Err(Overflow) => Err(Unknown)
							}
							Err(OutOfRange) => Err(Unknown)
						}
					},
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match I128.plus_try(start, 1) {
										Ok(next) => if next <= end {
											I128.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of integers beginning with this `I128` and ending with the other `I128` minus one.
			## (Use [I128.to] instead to end with the other `I128` exactly, instead of minus one.)
			## Returns an empty iterator if this `I128` is greater than or equal to the other.
			## ```roc
			## expect Iter.fold(I128.until(1, 4), [], |acc, item| acc.append(item)) == [1, 2, 3]
			##
			## expect Iter.fold(I128.until(-2, 1), [], |acc, item| acc.append(item)) == [-2, -1, 0]
			##
			## expect Iter.fold(I128.until(5, 2), [], |acc, item| acc.append(item)) == []
			## ```
			until : I128, I128 -> Iter(I128)
			until = |start, end|
				Iter.custom(
					start,
					if start >= end {
						Ok(0)
					} else {
						match start.abs_diff(end).to_u64_try() {
							Ok(len) => Ok(len)
							Err(OutOfRange) => Err(Unknown)
						}
					},
					|current|
						if current < end {
							match I128.plus_try(current, 1) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Build an [I128] from a list of base-10 digits, most significant first.
			## Each item of the list must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in an
			## [I128] (`-170141183460469231731687303715884105728` to
			## `170141183460469231731687303715884105727`), or if any item is not
			## a valid digit. The result is always non-negative; to build a negative
			## value, [I128.negate] the result.
			## ```roc
			## expect I128.from_int_digits([1, 2, 3]) == Ok(123)
			## ```
			from_int_digits : List(U8) -> Try(I128, [OutOfRange])
			from_int_digits = |digits| i128_from_int_digits(digits)

			## Convert a numeric literal into an [I128]. This is the hook the
			## compiler uses when a literal is given type [I128]; most code should
			## parse user text with [I128.from_str] instead.
			from_numeral : Numeral -> Try(I128, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| i128_from_str(str))

			## Parse an [I128] from a [Str]. Returns `Err(BadNumStr)` if the string
			## is not a valid integer, or if the parsed value does not fit in an
			## [I128] (`-170141183460469231731687303715884105728` to
			## `170141183460469231731687303715884105727`).
			## ```roc
			## expect I128.from_str("42") == Ok(42)
			##
			## expect I128.from_str("-1") == Ok(-1)
			## ```
			from_str : Str -> Try(I128, [BadNumStr])
			from_str = |str| i128_from_str(str)

			## Parse a [I128] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [I128.from_str]
			## accepts: an optional sign, then `0x`, `0o` or `0b` followed by radix digits, or
			## decimal digits with an optional exponent (`2e5`, `2e-1`). Digits may be
			## separated by single underscores. A `.` is never part of an integer, so
			## `"1.2.3"` parses `1` and leaves `".2.3"`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [I128], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect I128.from_str_prefix("12,34") == Ok({ value: 12, rest: ",34" })
			##
			## expect I128.from_str_prefix("-7abc") == Ok({ value: -7, rest: "abc" })
			##
			## expect I128.from_str_prefix("0b12") == Ok({ value: 1, rest: "2" })
			##
			## expect I128.from_str_prefix("abc") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : I128, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = i128_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [I128] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [I128.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect I128.from_utf8_prefix([0x35, 0x0D, 0xFF]) == Ok({ value: 5, rest: [0x0D, 0xFF] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : I128, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = i128_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers

			## Convert an [I128] to an [I8], wrapping on overflow. Values from
			## `-128` to `127` are preserved; other values wrap by truncating to the
			## low 8 bits and reinterpreting them in two's complement.
			## ```roc
			## expect I128.to_i8_wrap(42) == 42
			##
			## expect I128.to_i8_wrap(200) == -56
			## ```
			to_i8_wrap : I128 -> I8

			## Convert an [I128] to an [I8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-128` to `127` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I128.to_i8_try(42) == Ok(42)
			##
			## expect I128.to_i8_try(200) == Err(OutOfRange)
			## ```
			to_i8_try : I128 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range(i128_to_i8_try_raw(num))

			## Convert an [I128] to an [I16], wrapping on overflow. Values from
			## `-32768` to `32767` are preserved; other values wrap by truncating
			## to the low 16 bits and reinterpreting them in two's complement.
			## ```roc
			## expect I128.to_i16_wrap(42) == 42
			##
			## expect I128.to_i16_wrap(40000) == -25536
			## ```
			to_i16_wrap : I128 -> I16

			## Convert an [I128] to an [I16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-32768` to `32767` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I128.to_i16_try(42) == Ok(42)
			##
			## expect I128.to_i16_try(40000) == Err(OutOfRange)
			## ```
			to_i16_try : I128 -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range(i128_to_i16_try_raw(num))

			## Convert an [I128] to an [I32], wrapping on overflow. Values from
			## `-2147483648` to `2147483647` are preserved; other values wrap by
			## truncating to the low 32 bits and reinterpreting them in two's
			## complement.
			## ```roc
			## expect I128.to_i32_wrap(42) == 42
			##
			## expect I128.to_i32_wrap(3000000000) == -1294967296
			## ```
			to_i32_wrap : I128 -> I32

			## Convert an [I128] to an [I32], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-2147483648` to `2147483647` succeed; other
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect I128.to_i32_try(42) == Ok(42)
			##
			## expect I128.to_i32_try(3000000000) == Err(OutOfRange)
			## ```
			to_i32_try : I128 -> Try(I32, [OutOfRange])
			to_i32_try = |num| out_of_range(i128_to_i32_try_raw(num))

			## Convert an [I128] to an [I64], wrapping on overflow. Values from
			## `-9223372036854775808` to `9223372036854775807` are preserved; other
			## values wrap by truncating to the low 64 bits and reinterpreting them
			## in two's complement.
			## ```roc
			## expect I128.to_i64_wrap(42) == 42
			## ```
			to_i64_wrap : I128 -> I64

			## Convert an [I128] to an [I64], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `-9223372036854775808` to `9223372036854775807`
			## succeed; other values return `Err(OutOfRange)`.
			## ```roc
			## expect I128.to_i64_try(42) == Ok(42)
			## ```
			to_i64_try : I128 -> Try(I64, [OutOfRange])
			to_i64_try = |num| out_of_range(i128_to_i64_try_raw(num))

			## No-op: leave an [I128] unchanged as an [I128].
			to_i128 : I128 -> I128
			to_i128 = |self| self

			## Leave an [I128] unchanged as an [I128]. Always succeeds.
			to_i128_try : I128 -> Try(I128, _never_fails)
			to_i128_try = |self| Ok(self)

			## No-op: leave an [I128] unchanged as an [I128].
			to_i128_wrap : I128 -> I128
			to_i128_wrap = |self| self

			# Conversions to unsigned integers (all lossy for negative values)

			## Convert an [I128] to a [U8], wrapping on overflow. Values from `0` to
			## `255` are preserved; other values wrap by truncating to the low 8
			## bits (two's complement reinterpretation of those bits).
			## ```roc
			## expect I128.to_u8_wrap(42) == 42
			##
			## expect I128.to_u8_wrap(-1) == 255
			## ```
			to_u8_wrap : I128 -> U8

			## Convert an [I128] to a [U8], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `255` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I128.to_u8_try(42) == Ok(42)
			##
			## expect I128.to_u8_try(-1) == Err(OutOfRange)
			## ```
			to_u8_try : I128 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range(i128_to_u8_try_raw(num))

			## Convert an [I128] to a [U16], wrapping on overflow. Values from `0`
			## to `65535` are preserved; other values wrap by truncating to the low
			## 16 bits (two's complement reinterpretation of those bits).
			## ```roc
			## expect I128.to_u16_wrap(42) == 42
			##
			## expect I128.to_u16_wrap(-1) == 65535
			## ```
			to_u16_wrap : I128 -> U16

			## Convert an [I128] to a [U16], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `65535` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect I128.to_u16_try(42) == Ok(42)
			##
			## expect I128.to_u16_try(-1) == Err(OutOfRange)
			## ```
			to_u16_try : I128 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range(i128_to_u16_try_raw(num))

			## Convert an [I128] to a [U32], wrapping on overflow. Values from `0`
			## to `4294967295` are preserved; other values wrap by truncating to
			## the low 32 bits (two's complement reinterpretation of those bits).
			## ```roc
			## expect I128.to_u32_wrap(42) == 42
			##
			## expect I128.to_u32_wrap(-1) == 4294967295
			## ```
			to_u32_wrap : I128 -> U32

			## Convert an [I128] to a [U32], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `4294967295` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I128.to_u32_try(42) == Ok(42)
			##
			## expect I128.to_u32_try(-1) == Err(OutOfRange)
			## ```
			to_u32_try : I128 -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range(i128_to_u32_try_raw(num))

			## Convert an [I128] to a [U64], wrapping on overflow. Values from `0`
			## to `18446744073709551615` are preserved; other values wrap by
			## truncating to the low 64 bits (two's complement reinterpretation of
			## those bits).
			## ```roc
			## expect I128.to_u64_wrap(42) == 42
			##
			## expect I128.to_u64_wrap(-1) == 18446744073709551615
			## ```
			to_u64_wrap : I128 -> U64

			## Convert an [I128] to a [U64], returning `Err(OutOfRange)` if the value
			## does not fit. Values from `0` to `18446744073709551615` succeed; other
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect I128.to_u64_try(42) == Ok(42)
			##
			## expect I128.to_u64_try(-1) == Err(OutOfRange)
			## ```
			to_u64_try : I128 -> Try(U64, [OutOfRange])
			to_u64_try = |num| out_of_range(i128_to_u64_try_raw(num))

			## Convert an [I128] to a [U128], wrapping on overflow. Non-negative
			## values are preserved; negative values wrap into the upper end of
			## the [U128] range (two's complement reinterpretation of the bits).
			## ```roc
			## expect I128.to_u128_wrap(42) == 42
			##
			## expect I128.to_u128_wrap(-1) == 340282366920938463463374607431768211455
			## ```
			to_u128_wrap : I128 -> U128

			## Convert an [I128] to a [U128], returning `Err(OutOfRange)` if the
			## value is negative. Non-negative values succeed; negative values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect I128.to_u128_try(42) == Ok(42)
			##
			## expect I128.to_u128_try(-1) == Err(OutOfRange)
			## ```
			to_u128_try : I128 -> Try(U128, [OutOfRange])
			to_u128_try = |num| out_of_range(i128_to_u128_try_raw(num))

			# Conversions to floating point (all safe)
			## Convert an [I128] to an [F32]. This conversion may round because
			## [F32] has fewer integer precision bits than [I128].
			to_f32 : I128 -> F32

			## Convert an [I128] to an [F64]. This conversion may round because
			## [F64] has fewer integer precision bits than [I128].
			to_f64 : I128 -> F64

			## Convert an [I128] to a [Dec], returning `Err(OutOfRange)` if the
			## integer value does not fit in [Dec]'s fixed-point range. See
			## [Dec.from_attos] to read an [I128] already scaled by 10^18, matching
			## [Dec]'s internal representation.
			to_dec_try : I128 -> Try(Dec, [OutOfRange])
			to_dec_try = |num| out_of_range_try(i128_to_dec_try_unsafe(num))

			## Encode an I128 using a format that provides encode_i128
			encode : I128, fmt -> Try(encoded, err)
				where [fmt.encode_i128 : fmt, I128 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_i128(self)
			}

			## Decode an I128 using a format that provides decode_i128
			decode : src, fmt -> (Try(I128, err), src)
				where [fmt.decode_i128 : fmt, src -> (Try(I128, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_i128(format, source)
			}
		}

		Dec :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [Dec] value, which is `0.0`. Functions like
			## [List.sum] use this as the starting value when adding up a list of
			## numbers.
			## ```roc
			## expect Dec.default() == 0.0
			## ```
			default : () -> Dec
			default = || 0.0

			## The highest value representable by a [Dec]. Dec values have 18
			## fixed fractional decimal places, so this is
			## `170141183460469231731.687303715884105727`.
			## ```roc
			## expect Dec.highest == 170141183460469231731.687303715884105727
			## ```
			highest : Dec
			highest = 170141183460469231731.687303715884105727

			## The lowest value representable by a [Dec]. Dec values have 18
			## fixed fractional decimal places, so this is
			## `-170141183460469231731.687303715884105728`.
			## ```roc
			## expect Dec.lowest == -170141183460469231731.687303715884105728
			## ```
			lowest : Dec
			lowest = -170141183460469231731.687303715884105728

			## Euler's number as a [Dec], truncated to 18 fractional decimal
			## places.
			e : Dec
			e = 2.718281828459045235

			## The circle constant pi as a [Dec], truncated to 18 fractional
			## decimal places.
			pi : Dec
			pi = 3.141592653589793238

			## The circle constant tau as a [Dec], truncated to 18 fractional
			## decimal places.
			tau : Dec
			tau = 6.283185307179586476

			## Convert a [Dec] to a count of attos (units of 10^-18). This operation is
			## trivial, because a Dec is just a wrapper for an [I128] representing its
			## value scaled by 10^18.
			## ```roc
			## expect Dec.to_attos(1.5) == 1500000000000000000
			##
			## expect Dec.to_attos(Dec.highest) == I128.highest
			## ```
			to_attos : Dec -> I128

			## Convert a count of attos (units of 10^-18) to a [Dec]. This operation is
			## trivial, because a Dec is just a wrapper for an [I128] representing its
			## value scaled by 10^18.
			## ```roc
			## expect Dec.from_attos(1500000000000000000) == 1.5
			##
			## expect Dec.from_attos(Dec.to_attos(-0.25)) == -0.25
			## ```
			from_attos : I128 -> Dec

			## Convert a [Dec] to its decimal string representation.
			## ```roc
			## expect Dec.to_str(42.5) == "42.5"
			##
			## expect Dec.to_str(-42.5) == "-42.5"
			## ```
			to_str : Dec -> Str

			## Returns `Bool.True` if the value is `0.0`.
			## ```roc
			## expect Dec.is_zero(0.0)
			##
			## expect !Dec.is_zero(0.1)
			## ```
			is_zero : Dec -> Bool
			is_zero = |self| self == 0

			## Returns `Bool.True` if the value is less than `0.0`.
			## ```roc
			## expect Dec.is_negative(-0.1)
			##
			## expect !Dec.is_negative(0.0)
			## ```
			is_negative : Dec -> Bool
			is_negative = |self| self < 0

			## Returns `Bool.True` if the value is greater than `0.0`.
			## ```roc
			## expect Dec.is_positive(0.1)
			##
			## expect !Dec.is_positive(0.0)
			## ```
			is_positive : Dec -> Bool
			is_positive = |self| self > 0

			## Returns `Bool.True` if the two values are equal.
			## ```roc
			## expect Dec.is_eq(3.5, 3.5)
			##
			## expect !Dec.is_eq(3.5, 4.0)
			## ```
			is_eq : Dec, Dec -> Bool

			## Feed a [Dec] into a [Hasher].
			to_hash : Dec, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_dec(hasher, num)

			## Returns `Bool.True` if the first value is greater than the second.
			## ```roc
			## expect Dec.is_gt(5.0, 3.0)
			##
			## expect !Dec.is_gt(3.0, 3.0)
			## ```
			is_gt : Dec, Dec -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to the second.
			## ```roc
			## expect Dec.is_gte(3.0, 3.0)
			##
			## expect !Dec.is_gte(2.0, 3.0)
			## ```
			is_gte : Dec, Dec -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## ```roc
			## expect Dec.is_lt(3.0, 5.0)
			##
			## expect !Dec.is_lt(3.0, 3.0)
			## ```
			is_lt : Dec, Dec -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the second.
			## ```roc
			## expect Dec.is_lte(3.0, 3.0)
			##
			## expect !Dec.is_lte(5.0, 3.0)
			## ```
			is_lte : Dec, Dec -> Bool

			## Compare two [Dec] values and return their ordering.
			## ```roc
			## expect Dec.order_relative_to(1.0, 2.0) == Before
			##
			## expect Dec.order_relative_to(2.0, 2.0) == Same
			##
			## expect Dec.order_relative_to(3.0, 2.0) == After
			## ```
			order_relative_to : Dec, Dec -> [Before, Same, After]
			order_relative_to = |a, b| order_from_raw(dec_order_raw(a, b))

			## Returns the greater of two [Dec] values.
			## ```roc
			## expect Dec.max(5, 3) == 5
			##
			## expect Dec.max(-3, -1) == -1
			## ```
			max : Dec, Dec -> Dec
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [Dec] values.
			## ```roc
			## expect Dec.min(5, 3) == 3
			##
			## expect Dec.min(-3, -1) == -3
			## ```
			min : Dec, Dec -> Dec
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Returns `True` if `a` and `b` are within the given tolerances of each
			## other: `|a - b| <= max(abs, rel * max(|a|, |b|))`.
			##
			## - `rel`: allowed difference as a fraction of the larger magnitude.
			## - `abs`: allowed difference regardless of magnitude.
			##
			## [Dec] addition and subtraction are exact, so `==` is usually what you
			## want; this helps with rounded results such as division or `sqrt`. It never
			## overflows: a difference too large for a [Dec] is never approximately equal.
			## This is not transitive, so do not use it as equality for `Dict`/`Set` keys.
			##
			## Crashes unless `0 <= rel <= 1` and `abs >= 0`.
			## ```roc
			## expect Dec.is_approx_eq(1.0, 1.01, { rel: 0.01, abs: 0.0 })
			##
			## expect Dec.is_approx_eq(100.0, 109.0, { rel: 0.0, abs: 10.0 })
			##
			## expect !Dec.is_approx_eq(100.0, 111.0, { rel: 0.0, abs: 10.0 })
			##
			## expect !Dec.is_approx_eq(Dec.highest, Dec.lowest, { rel: 1.0, abs: 0.0 })
			## ```
			is_approx_eq : Dec, Dec, { rel : Dec, abs : Dec } -> Bool
			is_approx_eq = |a, b, { rel, abs: abs_tolerance }| {
				if !(rel >= 0.0 and rel <= 1.0 and abs_tolerance >= 0.0) {
					crash "Dec.is_approx_eq: rel must be in [0, 1] and abs non-negative"
				}

				if a == b {
					True
				} else {
					diff_result = if (a > b) Dec.minus_try(a, b) else Dec.minus_try(b, a)
					match diff_result {
						Ok(diff) => {
							magnitude = if a == Dec.lowest or b == Dec.lowest {
								Dec.highest
							} else {
								Dec.max(Dec.abs(a), Dec.abs(b))
							}
							diff <= Dec.max(abs_tolerance, rel * magnitude)
						}
						Err(Overflow) => False
					}
				}
			}

			## Negate a [Dec]. Crashes on [Dec.lowest], since its positive magnitude
			## does not fit in a [Dec].
			## ```roc
			## expect Dec.negate(3.5) == -3.5
			##
			## expect Dec.negate(-3.5) == 3.5
			## ```
			negate : Dec -> Dec

			## Return the absolute value of a [Dec]. Crashes on [Dec.lowest], since
			## its positive magnitude does not fit in a [Dec].
			## ```roc
			## expect Dec.abs(3.5) == 3.5
			##
			## expect Dec.abs(-3.5) == 3.5
			## ```
			abs : Dec -> Dec

			## Add two [Dec] values.
			## ```roc
			## expect Dec.plus(1.5, 2.5) == 4.0
			## ```
			plus : Dec, Dec -> Dec

			## Add two [Dec] values, returning `Err(Overflow)` instead of crashing or wrapping
			## if the result is outside [Dec.lowest] through [Dec.highest].
			plus_try : Dec, Dec -> Try(Dec, [Overflow])
			plus_try = |a, b| {
				a_attos = Dec.to_attos(a)
				b_attos = Dec.to_attos(b)

				if a_attos.plus_overflows(b_attos) {
					Err(Overflow)
				} else {
					Ok(Dec.from_attos(a_attos.plus_wrap(b_attos)))
				}
			}

			# A Dec range has exactly the members of the I128 range of its attos,
			# so its length is counted there: the distance between the bounds always
			# fits in a U128 even when `upper - lower` overflows a Dec, and
			# dividing whole attos never truncates a fraction away.
			range_len_if_known : Dec, Dec, Dec, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				I128.range_len_if_known(Dec.to_attos(lower), Dec.to_attos(upper), Dec.to_attos(step), upper_bound)

			range_iter : Dec, Dec, Dec, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(Dec)
			range_iter = range_iter_standard

			range_exclusive_to : Dec, Dec -> Range(Dec)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : Dec, Dec -> Range(Dec)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			range_exclusive_from : Dec, Dec -> Range(Dec)
			range_exclusive_from = |upper, lower| range_with_step(lower, upper, 1, Exclusive, From)

			range_inclusive_from : Dec, Dec -> Range(Dec)
			range_inclusive_from = |upper, lower| range_with_step(lower, upper, 1, Inclusive, From)

			## Add two [Dec] values, saturating at [Dec.highest] or [Dec.lowest] on overflow rather than wrapping around.
			## ```roc
			## expect Dec.plus_saturated(Dec.highest, 1.0) == Dec.highest
			##
			## expect Dec.plus_saturated(Dec.lowest, -1.0) == Dec.lowest
			##
			## expect Dec.plus_saturated(1.5, 2.5) == 4.0
			## ```
			plus_saturated : Dec, Dec -> Dec
			plus_saturated = |a, b| {
				a_attos = Dec.to_attos(a)
				b_attos = Dec.to_attos(b)

				if a_attos.plus_overflows(b_attos) {
					if b_attos > 0 {
						Dec.highest
					} else {
						Dec.lowest
					}
				} else {
					Dec.from_attos(a_attos.plus_wrap(b_attos))
				}
			}

			## Subtract the second [Dec] from the first.
			## ```roc
			## expect Dec.minus(5.0, 3.5) == 1.5
			## ```
			minus : Dec, Dec -> Dec

			## Subtract the second [Dec] from the first, returning
			## `Err(Overflow)` instead of crashing or wrapping if the result is outside
			## [Dec.lowest] through [Dec.highest].
			minus_try : Dec, Dec -> Try(Dec, [Overflow])
			minus_try = |a, b| {
				a_attos = Dec.to_attos(a)
				b_attos = Dec.to_attos(b)

				if a_attos.minus_overflows(b_attos) {
					Err(Overflow)
				} else {
					Ok(Dec.from_attos(a_attos.minus_wrap(b_attos)))
				}
			}

			## Subtract the second [Dec] from the first, saturating at the nearest bound on overflow.
			## ```roc
			## expect Dec.minus_saturated(Dec.lowest, 1.0) == Dec.lowest
			##
			## expect Dec.minus_saturated(Dec.highest, -1.0) == Dec.highest
			##
			## expect Dec.minus_saturated(5.0, 3.5) == 1.5
			## ```
			minus_saturated : Dec, Dec -> Dec
			minus_saturated = |a, b| {
				a_attos = Dec.to_attos(a)
				b_attos = Dec.to_attos(b)

				if a_attos.minus_overflows(b_attos) {
					if b_attos > 0 {
						Dec.lowest
					} else {
						Dec.highest
					}
				} else {
					Dec.from_attos(a_attos.minus_wrap(b_attos))
				}
			}

			## Multiply two [Dec] values. The result is limited to [Dec]'s fixed
			## 18 fractional decimal places and crashes if it overflows.
			## ```roc
			## expect Dec.times(2.5, 4.0) == 10.0
			## ```
			times : Dec, Dec -> Dec

			## Multiply two [Dec] values, saturating at the nearest bound on overflow.
			## ```roc
			## expect Dec.times_saturated(Dec.highest, 2.0) == Dec.highest
			##
			## expect Dec.times_saturated(Dec.lowest, 2.0) == Dec.lowest
			##
			## expect Dec.times_saturated(2.5, 4.0) == 10.0
			##
			## expect Dec.times_saturated(1.0, 0.5) == 0.5
			## ```
			times_saturated : Dec, Dec -> Dec

			## Raise a [Dec] to a [Dec] power. Results are limited to [Dec]'s
			## fixed 18 fractional decimal places. Fractional exponents require a
			## positive base; non-positive bases with fractional exponents crash.
			## Negative integer exponents divide by the positive power and crash
			## when that division is undefined, such as `0.0` to a negative power.
			pow : Dec, Dec -> Dec
			pow = |base, exponent| dec_pow_unsafe(base, exponent)

			## Return the square root of a [Dec]. Crashes if the input is negative.
			## The result is truncated to [Dec]'s fixed 18 fractional decimal
			## places.
			sqrt : Dec -> Dec
			sqrt = |self|
				match Dec.sqrt_try(self) {
					Ok(value) => value
					Err(SqrtOfNegative) => {
						crash "Dec.sqrt of negative number"
					}
				}

			## Return the square root of a [Dec], or `Err(SqrtOfNegative)` if the
			## input is negative. The result is truncated to [Dec]'s fixed 18
			## fractional decimal places.
			sqrt_try : Dec -> Try(Dec, [SqrtOfNegative])
			sqrt_try = |self|
				if self < 0 {
					Err(SqrtOfNegative)
				} else {
					Ok(dec_sqrt_unsafe(self))
				}

			## Return the sine of a [Dec] angle in radians. This is a fixed-point
			## approximation limited to 18 fractional decimal places.
			sin : Dec -> Dec
			sin = |self| dec_sin_unsafe(self)

			## Return the cosine of a [Dec] angle in radians. This is a
			## fixed-point approximation limited to 18 fractional decimal places.
			cos : Dec -> Dec
			cos = |self| dec_cos_unsafe(self)

			## Return the tangent of a [Dec] angle in radians. This is computed as
			## sine divided by cosine, so it can crash if the fixed-point cosine
			## result is zero or the division overflows.
			tan : Dec -> Dec
			tan = |self| dec_tan_unsafe(self)

			## Return the arcsine of a [Dec] value in radians. Crashes if the
			## input is outside `-1.0` through `1.0`.
			asin : Dec -> Dec
			asin = |self| dec_asin_unsafe(self)

			## Return the arccosine of a [Dec] value in radians. Crashes if the
			## input is outside `-1.0` through `1.0`.
			acos : Dec -> Dec
			acos = |self| dec_acos_unsafe(self)

			## Return the arctangent of a [Dec] value in radians. This is a
			## fixed-point approximation limited to 18 fractional decimal places.
			atan : Dec -> Dec
			atan = |self| dec_atan_unsafe(self)

			## Return the angle of (x, y) in radians, between -pi and pi.
			## Fixed-point approximation with 18 fractional decimal places.
			## The origin returns zero; the negative x-axis returns positive pi.
			atan2 : { x : Dec, y : Dec } -> Dec
			atan2 = |{ x, y }| dec_atan2_unsafe(y, x)

			## Divide the first [Dec] by the second. Crashes if the second [Dec]
			## is zero or the result overflows. Results with more than 18
			## fractional decimal places are truncated to [Dec] precision.
			## ```roc
			## expect Dec.div_by(10.0, 4.0) == 2.5
			## ```
			div_by : Dec, Dec -> Dec

			## Divide the first [Dec] by the second, truncating toward zero to
			## produce a whole-number [Dec] result.
			## ```roc
			## expect Dec.div_trunc_by(7.5, 2.0) == 3.0
			##
			## expect Dec.div_trunc_by(-7.5, 2.0) == -3.0
			## ```
			div_trunc_by : Dec, Dec -> Dec

			## Divide the first [Dec] by the second, rounding the exact quotient toward
			## negative infinity to a whole number. Crashes if the second [Dec] is zero
			## or the result does not fit in a [Dec].
			## ```roc
			## expect Dec.div_floor_by(7.5, 2.0) == 3.0
			##
			## expect Dec.div_floor_by(-7.5, 2.0) == -4.0
			## ```
			div_floor_by : Dec, Dec -> Dec
			div_floor_by = |a, b| {
				a_attos = Dec.to_attos(a)
				b_attos = Dec.to_attos(b)
				if b_attos == 0 {
					crash "Decimal division by 0!"
				}
				# Both operands share the 10^18 scale, so a / b is exactly
				# a_attos / b_attos, and the floor of that integer ratio is the
				# answer. Flooring `Dec.div_by(a, b)` would instead floor a quotient
				# already truncated toward zero to 18 places, which loses a
				# negative fraction lying beyond the 18th place.
				if a_attos == I128.lowest and b_attos == -1 {
					crash "Decimal division overflow!"
				}
				match dec_attos_multiple_try(I128.div_floor_by(a_attos, b_attos), dec_attos_per_whole) {
					Ok(floored) => floored
					Err(Overflow) => {
						crash "Decimal division overflow!"
					}
				}
			}

			## Return the remainder of dividing the first [Dec] by the second.
			## The sign of the result matches the sign of the dividend.
			## ```roc
			## expect Dec.rem_by(7.5, 2.0) == 1.5
			##
			## expect Dec.rem_by(-7.5, 2.0) == -1.5
			## ```
			rem_by : Dec, Dec -> Dec

			## Return the absolute difference between two [Dec] values. Crashes if the
			## difference is greater than [Dec.highest], as in
			## `Dec.abs_diff(Dec.lowest, 0)`.
			## ```roc
			## expect Dec.abs_diff(2.5, 5.0) == 2.5
			##
			## expect Dec.abs_diff(-1.5, 5.0) == 6.5
			## ```
			abs_diff : Dec, Dec -> Dec

			## Round a [Dec] to the nearest whole number, keeping it a [Dec]. Halfway
			## values round away from zero, matching [Dec.round_to_i128].
			##
			## Crashes if the result does not fit in a [Dec], which only happens within
			## half of one of [Dec.highest] or [Dec.lowest]. Use [Dec.round_try] to
			## handle that case.
			## ```roc
			## expect Dec.round(2.5) == 3.0
			##
			## expect Dec.round(-2.5) == -3.0
			##
			## expect Dec.round(2.4999) == 2.0
			## ```
			round : Dec -> Dec
			round = |self|
				match Dec.round_try(self) {
					Ok(rounded) => rounded
					Err(Overflow) => {
						crash "Dec.round overflowed"
					}
				}

			## Like [Dec.round], but returns `Err(Overflow)` instead of crashing when
			## the rounded value does not fit in a [Dec].
			## ```roc
			## expect Dec.round_try(2.5) == Ok(3.0)
			##
			## expect Dec.round_try(Dec.highest) == Err(Overflow)
			## ```
			round_try : Dec -> Try(Dec, [Overflow])
			round_try = |self| dec_round_to_multiple_try(self, dec_attos_per_whole, AwayFromZero)

			## Round a [Dec] down to the nearest whole number, toward negative infinity.
			##
			## Crashes if the result does not fit in a [Dec], which only happens for
			## values below `Dec.lowest + 1`. Use [Dec.floor_try] to handle that case.
			## ```roc
			## expect Dec.floor(2.7) == 2.0
			##
			## expect Dec.floor(-2.1) == -3.0
			## ```
			floor : Dec -> Dec
			floor = |self|
				match Dec.floor_try(self) {
					Ok(floored) => floored
					Err(Overflow) => {
						crash "Dec.floor overflowed"
					}
				}

			## Like [Dec.floor], but returns `Err(Overflow)` instead of crashing when
			## the result does not fit in a [Dec].
			## ```roc
			## expect Dec.floor_try(-2.1) == Ok(-3.0)
			##
			## expect Dec.floor_try(Dec.lowest) == Err(Overflow)
			## ```
			floor_try : Dec -> Try(Dec, [Overflow])
			floor_try = |self| dec_attos_multiple_try(I128.div_floor_by(Dec.to_attos(self), dec_attos_per_whole), dec_attos_per_whole)

			## Round a [Dec] up to the nearest whole number, toward positive infinity.
			##
			## Crashes if the result does not fit in a [Dec], which only happens for
			## values above `Dec.highest - 1`. Use [Dec.ceiling_try] to handle that case.
			## ```roc
			## expect Dec.ceiling(2.1) == 3.0
			##
			## expect Dec.ceiling(-2.7) == -2.0
			## ```
			ceiling : Dec -> Dec
			ceiling = |self|
				match Dec.ceiling_try(self) {
					Ok(ceiled) => ceiled
					Err(Overflow) => {
						crash "Dec.ceiling overflowed"
					}
				}

			## Like [Dec.ceiling], but returns `Err(Overflow)` instead of crashing when
			## the result does not fit in a [Dec].
			## ```roc
			## expect Dec.ceiling_try(2.1) == Ok(3.0)
			##
			## expect Dec.ceiling_try(Dec.highest) == Err(Overflow)
			## ```
			ceiling_try : Dec -> Try(Dec, [Overflow])
			ceiling_try = |self| dec_attos_multiple_try(I128.div_ceil_by(Dec.to_attos(self), dec_attos_per_whole), dec_attos_per_whole)

			## Drop the fractional part of a [Dec], rounding toward zero. This never
			## overflows.
			## ```roc
			## expect Dec.trunc(2.7) == 2.0
			##
			## expect Dec.trunc(-2.7) == -2.0
			## ```
			trunc : Dec -> Dec
			trunc = |self| Dec.from_attos(I128.div_trunc_by(Dec.to_attos(self), dec_attos_per_whole) * dec_attos_per_whole)

			## Round a [Dec] to the nearest multiple of `step`: `0.01` for cents, `0.05`
			## for cash rounding, `1000` for thousands.
			##
			## `ties` chooses what happens to values exactly halfway between two
			## multiples: `AwayFromZero` rounds them away from zero, and `ToEven`
			## (banker's rounding) picks the even multiple, which avoids systematic drift
			## when many rounded values are summed.
			##
			## Crashes if `step` is not positive, or if the result does not fit in a
			## [Dec]. Use [Dec.round_to_try] to handle overflow.
			## ```roc
			## expect Dec.round_to(19.995, { step: 0.01, ties: AwayFromZero }) == 20.0
			##
			## expect Dec.round_to(2.345, { step: 0.01, ties: ToEven }) == 2.34
			##
			## expect Dec.round_to(7.23, { step: 0.05, ties: AwayFromZero }) == 7.25
			##
			## expect Dec.round_to(1500, { step: 1000, ties: ToEven }) == 2000
			## ```
			round_to : Dec, { step : Dec, ties : [AwayFromZero, ToEven] } -> Dec
			round_to = |self, options|
				match Dec.round_to_try(self, options) {
					Ok(rounded) => rounded
					Err(Overflow) => {
						crash "Dec.round_to overflowed"
					}
				}

			## Like [Dec.round_to], but returns `Err(Overflow)` instead of crashing when
			## the result does not fit in a [Dec]. Still crashes if `step` is not
			## positive.
			## ```roc
			## expect Dec.round_to_try(2.345, { step: 0.01, ties: AwayFromZero }) == Ok(2.35)
			##
			## expect Dec.round_to_try(Dec.highest, { step: 1000, ties: ToEven }) == Err(Overflow)
			## ```
			round_to_try : Dec, { step : Dec, ties : [AwayFromZero, ToEven] } -> Try(Dec, [Overflow])
			round_to_try = |self, { step, ties }| {
				step_attos = Dec.to_attos(step)
				if step_attos <= 0 {
					crash "Dec.round_to: step must be positive"
				}
				dec_round_to_multiple_try(self, step_attos, ties)
			}

			## Round a [Dec] to the nearest [I8]. Halfway values round away from zero. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.round_to_i8_try(3.4) == Ok(3)
			## ```
			round_to_i8_try : Dec -> Try(I8, [OutOfRange])
			round_to_i8_try = |self| I128.to_i8_try(dec_round_to_i128(self))

			## Round a [Dec] to the nearest [I16]. Halfway values round away from zero. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.round_to_i16_try(3.4) == Ok(3)
			## ```
			round_to_i16_try : Dec -> Try(I16, [OutOfRange])
			round_to_i16_try = |self| I128.to_i16_try(dec_round_to_i128(self))

			## Round a [Dec] to the nearest [I32]. Halfway values round away from zero. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.round_to_i32_try(-3.6) == Ok(-4)
			## ```
			round_to_i32_try : Dec -> Try(I32, [OutOfRange])
			round_to_i32_try = |self| I128.to_i32_try(dec_round_to_i128(self))

			## Round a [Dec] to the nearest [I64]. Halfway values round away from zero. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.round_to_i64_try(7.2) == Ok(7)
			## ```
			round_to_i64_try : Dec -> Try(I64, [OutOfRange])
			round_to_i64_try = |self| I128.to_i64_try(dec_round_to_i128(self))

			## Round a [Dec] to the nearest [I128]. Halfway values round away from zero. Every [Dec] rounds to a value an [I128] can hold, so this never fails.
			## ```roc
			## expect Dec.round_to_i128(7.2) == 7
			## ```
			round_to_i128 : Dec -> I128
			round_to_i128 = |self| dec_round_to_i128(self)

			## Round a [Dec] to the nearest [U8]. Halfway values round away from zero. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.round_to_u8_try(3.4) == Ok(3)
			## ```
			round_to_u8_try : Dec -> Try(U8, [OutOfRange])
			round_to_u8_try = |self| I128.to_u8_try(dec_round_to_i128(self))

			## Round a [Dec] to the nearest [U16]. Halfway values round away from zero. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.round_to_u16_try(3.4) == Ok(3)
			## ```
			round_to_u16_try : Dec -> Try(U16, [OutOfRange])
			round_to_u16_try = |self| I128.to_u16_try(dec_round_to_i128(self))

			## Round a [Dec] to the nearest [U32]. Halfway values round away from zero. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.round_to_u32_try(7.2) == Ok(7)
			## ```
			round_to_u32_try : Dec -> Try(U32, [OutOfRange])
			round_to_u32_try = |self| I128.to_u32_try(dec_round_to_i128(self))

			## Round a [Dec] to the nearest [U64]. Halfway values round away from zero. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.round_to_u64_try(7.2) == Ok(7)
			## ```
			round_to_u64_try : Dec -> Try(U64, [OutOfRange])
			round_to_u64_try = |self| I128.to_u64_try(dec_round_to_i128(self))

			## Round a [Dec] to the nearest [U128]. Halfway values round away from zero. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.round_to_u128_try(7.2) == Ok(7)
			## ```
			round_to_u128_try : Dec -> Try(U128, [OutOfRange])
			round_to_u128_try = |self| I128.to_u128_try(dec_round_to_i128(self))

			## Round a [Dec] down to an [I8]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.floor_to_i8_try(-3.2) == Ok(-4)
			## ```
			floor_to_i8_try : Dec -> Try(I8, [OutOfRange])
			floor_to_i8_try = |self| I128.to_i8_try(dec_floor_to_i128(self))

			## Round a [Dec] down to an [I16]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.floor_to_i16_try(-3.2) == Ok(-4)
			## ```
			floor_to_i16_try : Dec -> Try(I16, [OutOfRange])
			floor_to_i16_try = |self| I128.to_i16_try(dec_floor_to_i128(self))

			## Round a [Dec] down to an [I32]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.floor_to_i32_try(3.8) == Ok(3)
			## ```
			floor_to_i32_try : Dec -> Try(I32, [OutOfRange])
			floor_to_i32_try = |self| I128.to_i32_try(dec_floor_to_i128(self))

			## Round a [Dec] down to an [I64]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.floor_to_i64_try(3.8) == Ok(3)
			## ```
			floor_to_i64_try : Dec -> Try(I64, [OutOfRange])
			floor_to_i64_try = |self| I128.to_i64_try(dec_floor_to_i128(self))

			## Round a [Dec] down to an [I128]. Every [Dec] rounds down to a value an [I128] can hold, so this never fails.
			## ```roc
			## expect Dec.floor_to_i128(3.8) == 3
			## ```
			floor_to_i128 : Dec -> I128
			floor_to_i128 = |self| dec_floor_to_i128(self)

			## Round a [Dec] down to a [U8]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.floor_to_u8_try(3.8) == Ok(3)
			## ```
			floor_to_u8_try : Dec -> Try(U8, [OutOfRange])
			floor_to_u8_try = |self| I128.to_u8_try(dec_floor_to_i128(self))

			## Round a [Dec] down to a [U16]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.floor_to_u16_try(3.8) == Ok(3)
			## ```
			floor_to_u16_try : Dec -> Try(U16, [OutOfRange])
			floor_to_u16_try = |self| I128.to_u16_try(dec_floor_to_i128(self))

			## Round a [Dec] down to a [U32]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.floor_to_u32_try(3.8) == Ok(3)
			## ```
			floor_to_u32_try : Dec -> Try(U32, [OutOfRange])
			floor_to_u32_try = |self| I128.to_u32_try(dec_floor_to_i128(self))

			## Round a [Dec] down to a [U64]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.floor_to_u64_try(3.8) == Ok(3)
			## ```
			floor_to_u64_try : Dec -> Try(U64, [OutOfRange])
			floor_to_u64_try = |self| I128.to_u64_try(dec_floor_to_i128(self))

			## Round a [Dec] down to a [U128]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.floor_to_u128_try(3.8) == Ok(3)
			## ```
			floor_to_u128_try : Dec -> Try(U128, [OutOfRange])
			floor_to_u128_try = |self| I128.to_u128_try(dec_floor_to_i128(self))

			## Round a [Dec] up to an [I8]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.ceiling_to_i8_try(-3.2) == Ok(-3)
			## ```
			ceiling_to_i8_try : Dec -> Try(I8, [OutOfRange])
			ceiling_to_i8_try = |self| I128.to_i8_try(dec_ceiling_to_i128(self))

			## Round a [Dec] up to an [I16]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.ceiling_to_i16_try(-3.2) == Ok(-3)
			## ```
			ceiling_to_i16_try : Dec -> Try(I16, [OutOfRange])
			ceiling_to_i16_try = |self| I128.to_i16_try(dec_ceiling_to_i128(self))

			## Round a [Dec] up to an [I32]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.ceiling_to_i32_try(3.2) == Ok(4)
			## ```
			ceiling_to_i32_try : Dec -> Try(I32, [OutOfRange])
			ceiling_to_i32_try = |self| I128.to_i32_try(dec_ceiling_to_i128(self))

			## Round a [Dec] up to an [I64]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.ceiling_to_i64_try(3.2) == Ok(4)
			## ```
			ceiling_to_i64_try : Dec -> Try(I64, [OutOfRange])
			ceiling_to_i64_try = |self| I128.to_i64_try(dec_ceiling_to_i128(self))

			## Round a [Dec] up to an [I128]. Every [Dec] rounds up to a value an [I128] can hold, so this never fails.
			## ```roc
			## expect Dec.ceiling_to_i128(3.2) == 4
			## ```
			ceiling_to_i128 : Dec -> I128
			ceiling_to_i128 = |self| dec_ceiling_to_i128(self)

			## Round a [Dec] up to a [U8]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.ceiling_to_u8_try(3.2) == Ok(4)
			## ```
			ceiling_to_u8_try : Dec -> Try(U8, [OutOfRange])
			ceiling_to_u8_try = |self| I128.to_u8_try(dec_ceiling_to_i128(self))

			## Round a [Dec] up to a [U16]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.ceiling_to_u16_try(3.2) == Ok(4)
			## ```
			ceiling_to_u16_try : Dec -> Try(U16, [OutOfRange])
			ceiling_to_u16_try = |self| I128.to_u16_try(dec_ceiling_to_i128(self))

			## Round a [Dec] up to a [U32]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.ceiling_to_u32_try(3.2) == Ok(4)
			## ```
			ceiling_to_u32_try : Dec -> Try(U32, [OutOfRange])
			ceiling_to_u32_try = |self| I128.to_u32_try(dec_ceiling_to_i128(self))

			## Round a [Dec] up to a [U64]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.ceiling_to_u64_try(3.2) == Ok(4)
			## ```
			ceiling_to_u64_try : Dec -> Try(U64, [OutOfRange])
			ceiling_to_u64_try = |self| I128.to_u64_try(dec_ceiling_to_i128(self))

			## Round a [Dec] up to a [U128]. Returns `Err(OutOfRange)` if the rounded value is out of range.
			## ```roc
			## expect Dec.ceiling_to_u128_try(3.2) == Ok(4)
			## ```
			ceiling_to_u128_try : Dec -> Try(U128, [OutOfRange])
			ceiling_to_u128_try = |self| I128.to_u128_try(dec_ceiling_to_i128(self))

			## Build a [Dec] from a list of base-10 digits, most significant
			## first. Each item of the list must be a digit in the range `0`
			## to `9`. Returns `Err(OutOfRange)` if the resulting value does not
			## fit in a [Dec], or if any item is not a valid digit. The result is always
			## non-negative; to build a negative value, [Dec.negate] the result.
			## ```roc
			## expect Dec.from_int_digits([1, 2, 3]) == Ok(123.0)
			## ```
			from_int_digits : List(U8) -> Try(Dec, [OutOfRange])
			from_int_digits = |digits| dec_from_int_digits(digits)

			## Build a [Dec] from a tuple of (integer digits, fractional digits),
			## each as a list of base-10 digits most significant first. Each
			## item of both lists must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in a
			## [Dec], or if any item is not a valid digit. The result is
			## always non-negative; to build a negative value, [Dec.negate] the
			## result.
			## ```roc
			## expect Dec.from_dec_digits(([1, 2], [5])) == Ok(12.5)
			## ```
			from_dec_digits : (List(U8), List(U8)) -> Try(Dec, [OutOfRange])
			from_dec_digits = |digits| dec_from_dec_digits(digits)

			## Convert a numeric literal into a [Dec]. This is the hook the
			## compiler uses when a literal is given type [Dec]; most code should
			## parse user text with [Dec.from_str] instead.
			from_numeral : Numeral -> Try(Dec, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| dec_from_str(str))

			## Parse a [Dec] from a [Str]. Returns `Err(BadNumStr)` if the
			## string is not a valid decimal number, or if the parsed value does
			## not fit in a [Dec].
			## ```roc
			## expect Dec.from_str("42.5") == Ok(42.5)
			##
			## expect Dec.from_str("-1.25") == Ok(-1.25)
			##
			## expect Dec.from_str("not a number") == Err(BadNumStr)
			## ```
			from_str : Str -> Try(Dec, [BadNumStr])
			from_str = |str| dec_from_str(str)

			## Parse a [Dec] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [Dec.from_str]
			## accepts: an optional sign, decimal digits (with single `_` between digits),
			## an optional fraction and an optional exponent. There is no hex, `inf`, or `nan`.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [Dec], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect Dec.from_str_prefix("1.5]") == Ok({ value: 1.5, rest: "]" })
			##
			## expect Dec.from_str_prefix("inf") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : Dec, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = dec_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [Dec] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [Dec.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect Dec.from_utf8_prefix([0x31, 0x2E, 0x35, 0x5D]) == Ok({ value: 1.5, rest: [0x5D] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : Dec, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = dec_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers (all lossy - truncates fractional part)

			## Convert a [Dec] to an [I8]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `-128` to `127` are preserved; other values wrap by
			## truncating to the low 8 bits and reinterpreting them in two's
			## complement.
			## ```roc
			## expect Dec.to_i8_wrap(42.7) == 42
			##
			## expect Dec.to_i8_wrap(200.0) == -56
			## ```
			to_i8_wrap : Dec -> I8

			## Convert a [Dec] to an [I8], returning `Err(OutOfRange)` if the
			## integer part does not fit. The fractional part is truncated toward
			## zero. Integer-part values from `-128` to `127` succeed; other
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect Dec.to_i8_try(42.7) == Ok(42)
			##
			## expect Dec.to_i8_try(200.0) == Err(OutOfRange)
			## ```
			to_i8_try : Dec -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range_try(dec_to_i8_try_unsafe(num))

			## Convert a [Dec] to an [I16]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `-32768` to `32767` are preserved; other values wrap
			## by truncating to the low 16 bits and reinterpreting them in two's
			## complement.
			## ```roc
			## expect Dec.to_i16_wrap(42.5) == 42
			##
			## expect Dec.to_i16_wrap(40000.0) == -25536
			## ```
			to_i16_wrap : Dec -> I16

			## Convert a [Dec] to an [I16], returning `Err(OutOfRange)` if the
			## integer part does not fit. The fractional part is truncated toward
			## zero. Integer-part values from `-32768` to `32767` succeed; other
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect Dec.to_i16_try(42.5) == Ok(42)
			##
			## expect Dec.to_i16_try(40000.0) == Err(OutOfRange)
			## ```
			to_i16_try : Dec -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range_try(dec_to_i16_try_unsafe(num))

			## Convert a [Dec] to an [I32]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `-2147483648` to `2147483647` are preserved; other
			## values wrap by truncating to the low 32 bits and reinterpreting
			## them in two's complement.
			## ```roc
			## expect Dec.to_i32_wrap(42.5) == 42
			##
			## expect Dec.to_i32_wrap(3000000000.0) == -1294967296
			## ```
			to_i32_wrap : Dec -> I32

			## Convert a [Dec] to an [I32], returning `Err(OutOfRange)` if the
			## integer part does not fit. The fractional part is truncated toward
			## zero. Integer-part values from `-2147483648` to `2147483647`
			## succeed; other values return `Err(OutOfRange)`.
			## ```roc
			## expect Dec.to_i32_try(42.5) == Ok(42)
			##
			## expect Dec.to_i32_try(3000000000.0) == Err(OutOfRange)
			## ```
			to_i32_try : Dec -> Try(I32, [OutOfRange])
			to_i32_try = |num| out_of_range_try(dec_to_i32_try_unsafe(num))

			## Convert a [Dec] to an [I64]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `-9223372036854775808` to `9223372036854775807` are
			## preserved; other values wrap by truncating to the low 64 bits and
			## reinterpreting them in two's complement.
			## ```roc
			## expect Dec.to_i64_wrap(42.5) == 42
			## ```
			to_i64_wrap : Dec -> I64

			## Convert a [Dec] to an [I64], returning `Err(OutOfRange)` if the
			## integer part does not fit. The fractional part is truncated toward
			## zero.
			## ```roc
			## expect Dec.to_i64_try(42.5) == Ok(42)
			## ```
			to_i64_try : Dec -> Try(I64, [OutOfRange])
			to_i64_try = |num| out_of_range_try(dec_to_i64_try_unsafe(num))

			## Convert a [Dec] to an [I128]. The fractional part is truncated
			## toward zero. The entire integer part of any [Dec] fits in an
			## [I128], so this never fails. See [Dec.to_attos] to get the exact
			## value (scaled by 10^18) instead.
			## ```roc
			## expect Dec.to_i128(42.5) == 42
			## ```
			to_i128 : Dec -> I128

			# Conversions to unsigned integers (all lossy - truncates fractional part)

			## Convert a [Dec] to a [U8]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `0` to `255` are preserved; other values wrap by
			## truncating to the low 8 bits (two's complement reinterpretation
			## of those bits).
			## ```roc
			## expect Dec.to_u8_wrap(42.7) == 42
			##
			## expect Dec.to_u8_wrap(-1.0) == 255
			## ```
			to_u8_wrap : Dec -> U8

			## Convert a [Dec] to a [U8], returning `Err(OutOfRange)` if the
			## integer part does not fit. The fractional part is truncated toward
			## zero. Integer-part values from `0` to `255` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect Dec.to_u8_try(42.7) == Ok(42)
			##
			## expect Dec.to_u8_try(-1.0) == Err(OutOfRange)
			## ```
			to_u8_try : Dec -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range_try(dec_to_u8_try_unsafe(num))

			## Convert a [Dec] to a [U16]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `0` to `65535` are preserved; other values wrap by
			## truncating to the low 16 bits (two's complement reinterpretation
			## of those bits).
			## ```roc
			## expect Dec.to_u16_wrap(42.5) == 42
			##
			## expect Dec.to_u16_wrap(-1.0) == 65535
			## ```
			to_u16_wrap : Dec -> U16

			## Convert a [Dec] to a [U16], returning `Err(OutOfRange)` if the
			## integer part does not fit. The fractional part is truncated toward
			## zero. Integer-part values from `0` to `65535` succeed; other
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect Dec.to_u16_try(42.5) == Ok(42)
			##
			## expect Dec.to_u16_try(-1.0) == Err(OutOfRange)
			## ```
			to_u16_try : Dec -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range_try(dec_to_u16_try_unsafe(num))

			## Convert a [Dec] to a [U32]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `0` to `4294967295` are preserved; other values wrap
			## by truncating to the low 32 bits (two's complement
			## reinterpretation of those bits).
			## ```roc
			## expect Dec.to_u32_wrap(42.5) == 42
			##
			## expect Dec.to_u32_wrap(-1.0) == 4294967295
			## ```
			to_u32_wrap : Dec -> U32

			## Convert a [Dec] to a [U32], returning `Err(OutOfRange)` if the
			## integer part does not fit. The fractional part is truncated toward
			## zero. Integer-part values from `0` to `4294967295` succeed; other
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect Dec.to_u32_try(42.5) == Ok(42)
			##
			## expect Dec.to_u32_try(-1.0) == Err(OutOfRange)
			## ```
			to_u32_try : Dec -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range_try(dec_to_u32_try_unsafe(num))

			## Convert a [Dec] to a [U64]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `0` to `18446744073709551615` are preserved; other
			## values wrap by truncating to the low 64 bits (two's complement
			## reinterpretation of those bits).
			## ```roc
			## expect Dec.to_u64_wrap(42.5) == 42
			##
			## expect Dec.to_u64_wrap(-1.0) == 18446744073709551615
			## ```
			to_u64_wrap : Dec -> U64

			## Convert a [Dec] to a [U64], returning `Err(OutOfRange)` if the
			## integer part does not fit. The fractional part is truncated toward
			## zero.
			## ```roc
			## expect Dec.to_u64_try(42.5) == Ok(42)
			##
			## expect Dec.to_u64_try(-1.0) == Err(OutOfRange)
			## ```
			to_u64_try : Dec -> Try(U64, [OutOfRange])
			to_u64_try = |num| out_of_range_try(dec_to_u64_try_unsafe(num))

			## Convert a [Dec] to a [U128]. The fractional part is truncated
			## toward zero. Non-negative integer parts are preserved; negative
			## values wrap into the upper end of the [U128] range (two's
			## complement reinterpretation of the bits).
			## ```roc
			## expect Dec.to_u128_wrap(42.5) == 42
			## ```
			to_u128_wrap : Dec -> U128

			## Convert a [Dec] to a [U128], returning `Err(OutOfRange)` if the
			## integer part is negative. The fractional part is truncated toward
			## zero before the range check, so a value between `-1` and `0` has
			## integer part `0` and succeeds.
			## ```roc
			## expect Dec.to_u128_try(42.5) == Ok(42)
			##
			## expect Dec.to_u128_try(-0.5) == Ok(0)
			##
			## expect Dec.to_u128_try(-1.0) == Err(OutOfRange)
			## ```
			to_u128_try : Dec -> Try(U128, [OutOfRange])
			to_u128_try = |num| out_of_range_try(dec_to_u128_try_unsafe(num))

			# Conversions to floating point (lossy - Dec has more precision)

			## Convert a [Dec] to an [F32]. This conversion is lossy because
			## [Dec] has more decimal precision than [F32].
			to_f32_wrap : Dec -> F32

			## Convert a [Dec] to an [F32], returning `Err(OutOfRange)` if the
			## value does not fit in the finite [F32] range. All current [Dec]
			## values fit in that range, though precision may still be lost.
			to_f32_try : Dec -> Try(F32, [OutOfRange])
			to_f32_try = |num| out_of_range_try(dec_to_f32_try_unsafe(num))

			## Convert a [Dec] to an [F64]. This conversion is lossy because
			## [Dec] can have more decimal fractional precision than [F64] can
			## represent exactly.
			to_f64 : Dec -> F64

			## No-op: leave a [Dec] unchanged as a [Dec].
			to_dec : Dec -> Dec
			to_dec = |self| self

			## Leave a [Dec] unchanged as a [Dec]. Always succeeds.
			to_dec_try : Dec -> Try(Dec, _never_fails)
			to_dec_try = |self| Ok(self)

			## Iterator of decimals beginning with this `Dec` and ending with the
			## other `Dec`, stepping by `1.0`. (Use [Dec.until] instead to end with
			## the other `Dec` minus one.) Returns an empty iterator if this `Dec`
			## is greater than the other.
			## ```roc
			## expect Iter.fold(Dec.to(1.0, 4.0), [], |acc, item| acc.append(item)) == [1.0, 2.0, 3.0, 4.0]
			##
			## expect Iter.fold(Dec.to(-2.0, 1.0), [], |acc, item| acc.append(item)) == [-2.0, -1.0, 0.0, 1.0]
			##
			## expect Iter.fold(Dec.to(5.0, 2.0), [], |acc, item| acc.append(item)) == []
			## ```
			to : Dec, Dec -> Iter(Dec)
			to = |start, end|
				Iter.{
					len_if_known: Err(Unknown),
					step: {
						||
							if start <= end {
								One({
									item: start,
									rest: match Dec.plus_try(start, 1.0) {
										Ok(next) => if next <= end {
											Dec.to(next, end)
										} else {
											Iter.empty()
										}
										Err(Overflow) => Iter.empty()
									},
								})
							} else {
								Done
							}
					},
				}

			## Iterator of decimals beginning with this `Dec` and ending with the
			## other `Dec` minus one, stepping by `1.0`. (Use [Dec.to] instead to
			## end with the other `Dec` exactly, instead of minus one.) Returns
			## an empty iterator if this `Dec` is greater than or equal to the
			## other.
			## ```roc
			## expect Iter.fold(Dec.until(1.0, 4.0), [], |acc, item| acc.append(item)) == [1.0, 2.0, 3.0]
			##
			## expect Iter.fold(Dec.until(-2.0, 1.0), [], |acc, item| acc.append(item)) == [-2.0, -1.0, 0.0]
			##
			## expect Iter.fold(Dec.until(5.0, 2.0), [], |acc, item| acc.append(item)) == []
			## ```
			until : Dec, Dec -> Iter(Dec)
			until = |start, end|
				Iter.custom(
					start,
					Err(Unknown),
					|current|
						if current < end {
							match Dec.plus_try(current, 1.0) {
								Ok(next) => Ok((current, next))
								Err(Overflow) => Ok((current, end))
							}
						} else {
							Err(NoMore)
						},
				)

			## Encode a Dec using a format that provides encode_dec
			encode : Dec, fmt -> Try(encoded, err)
				where [fmt.encode_dec : fmt, Dec -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_dec(self)
			}

			## Decode a Dec using a format that provides decode_dec
			decode : src, fmt -> (Try(Dec, err), src)
				where [fmt.decode_dec : fmt, src -> (Try(Dec, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_dec(format, source)
			}
		}

		F32 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [F32] value, which is `0.0`. Functions like
			## [List.sum] use this as the starting value when adding up a list of
			## numbers.
			## ```roc
			## expect F32.is_zero(F32.default())
			## ```
			default : () -> F32
			default = || 0.0

			## The highest finite value representable by an [F32], which is
			## `3.40282347e38`.
			## ```roc
			## expect F32.to_bits(F32.highest) == 2139095039
			## ```
			highest : F32
			highest = 3.40282347e38

			## The lowest finite value representable by an [F32], which is
			## `-3.40282347e38`.
			## ```roc
			## expect F32.to_bits(F32.lowest) == 4286578687
			## ```
			lowest : F32
			lowest = -3.40282347e38

			## A quiet NaN [F32] value.
			## ```roc
			## expect F32.is_nan(F32.nan)
			## ```
			nan : F32
			nan = F32.from_bits(2143289344)

			## Positive infinity as an [F32].
			## ```roc
			## expect F32.is_infinite(F32.infinity)
			##
			## expect F32.infinity > F32.highest
			## ```
			infinity : F32
			infinity = F32.from_bits(2139095040)

			## Euler's number as an [F32].
			## ```roc
			## expect F32.to_bits(F32.e) == 1076754516
			## ```
			e : F32
			e = F32.from_bits(1076754516)

			## The circle constant pi as an [F32].
			## ```roc
			## expect F32.to_bits(F32.pi) == 1078530011
			## ```
			pi : F32
			pi = F32.from_bits(1078530011)

			## The circle constant tau as an [F32].
			## ```roc
			## expect F32.to_bits(F32.tau) == 1086918619
			## ```
			tau : F32
			tau = F32.from_bits(1086918619)

			## Convert an [F32] to its decimal string representation. Every NaN
			## representation, including negative NaNs, becomes `"nan"`.
			## ```roc
			## expect F32.to_str(42.5) == "42.5"
			##
			## expect F32.to_str(-42.5) == "-42.5"
			## ```
			to_str : F32 -> Str

			## Return the IEEE 754 bit pattern of an [F32]. All `NaN` values return
			## the canonical quiet-NaN bits `2143289344`; every non-NaN value
			## returns its exact bits.
			## ```roc
			## expect F32.to_bits(F32.from_bits(1069547520)) == 1069547520
			##
			## expect F32.from_bits(F32.to_bits(1.5)).to_str() == "1.5"
			## ```
			to_bits : F32 -> U32

			## Build an [F32] from a raw IEEE 754 bit pattern. Any NaN payload or
			## sign can be supplied, but [F32.to_bits] and hashing intentionally
			## collapse all NaN representations.
			## ```roc
			## expect F32.from_bits(F32.to_bits(-0.0)).to_bits() == F32.to_bits(-0.0)
			##
			## expect F32.from_bits(0).to_bits() == 0
			## ```
			from_bits : U32 -> F32

			## Returns `Bool.True` if the value is `NaN`.
			## ```roc
			## expect F32.is_nan(F32.nan)
			##
			## expect !F32.is_nan(1.0)
			## ```
			is_nan : F32 -> Bool
			is_nan = |self| !F32.is_float_eq(self, self)

			## Returns `Bool.True` if the value is positive or negative infinity.
			## ```roc
			## expect F32.is_infinite(F32.infinity)
			##
			## expect F32.is_infinite(F32.negate(F32.infinity))
			##
			## expect !F32.is_infinite(1.0)
			## ```
			is_infinite : F32 -> Bool
			is_infinite = |self|
				if F32.is_float_eq(self, F32.infinity) {
					True
				} else {
					F32.is_float_eq(self, F32.negate(F32.infinity))
				}

			## Returns `Bool.True` if the value is neither `NaN` nor infinity.
			## ```roc
			## expect F32.is_finite(1.0)
			##
			## expect !F32.is_finite(F32.infinity)
			##
			## expect !F32.is_finite(F32.nan)
			## ```
			is_finite : F32 -> Bool
			is_finite = |self|
				if F32.is_nan(self) {
					False
				} else {
					!F32.is_infinite(self)
				}

			## Returns `Bool.True` if the value is `0.0`. Both positive and
			## negative zero return `Bool.True`.
			## ```roc
			## expect F32.is_zero(0.0)
			##
			## expect !F32.is_zero(0.5)
			## ```
			is_zero : F32 -> Bool
			is_zero = |self| if self >= 0 {
				self <= 0
			} else {
				False
			}

			## Returns `Bool.True` if two [F32] values compare equal using the
			## IEEE 754 `==` operation. `NaN` does not compare equal to itself.
			## ```roc
			## expect F32.is_float_eq(1.5, 1.5)
			##
			## expect !F32.is_float_eq(F32.nan, F32.nan)
			## ```
			is_float_eq : F32, F32 -> Bool

			## Returns `True` if `a` and `b` are equal within the given tolerances:
			## exactly equal (including `+0.0`/`-0.0` and same-sign infinities), or both
			## finite with `|a - b| <= max(abs, rel * max(|a|, |b|))`.
			##
			## - `rel`: allowed difference as a fraction of the larger magnitude.
			## - `abs`: allowed difference regardless of magnitude; needed near zero.
			##
			## `NaN` is never approximately equal to anything, including itself. An
			## infinity is only equal to the same infinity. This is not transitive, so do
			## not use it as equality for `Dict`/`Set` keys.
			##
			## Crashes unless `0 <= rel <= 1` and `abs` is finite and `>= 0`.
			## ```roc
			## expect F32.is_approx_eq(0.1 + 0.2, 0.3, { rel: 1e-6, abs: 0.0 })
			##
			## expect F32.is_approx_eq(1e-20, 0.0, { rel: 1e-9, abs: 1e-12 })
			##
			## expect !F32.is_approx_eq(1e-20, 0.0, { rel: 1e-9, abs: 0.0 })
			##
			## expect !F32.is_approx_eq(F32.nan, F32.nan, { rel: 1.0, abs: 1.0 })
			## ```
			is_approx_eq : F32, F32, { rel : F32, abs : F32 } -> Bool
			is_approx_eq = |a, b, { rel, abs: abs_tolerance }| {
				if !(rel >= 0.0 and rel <= 1.0 and abs_tolerance >= 0.0 and F32.is_finite(abs_tolerance)) {
					crash "F32.is_approx_eq: rel must be in [0, 1] and abs finite and non-negative"
				}

				if F32.is_float_eq(a, b) {
					True
				} else if F32.is_finite(a) and F32.is_finite(b) {
					F32.abs(a - b) <= F32.max(abs_tolerance, rel * F32.max(F32.abs(a), F32.abs(b)))
				} else {
					False
				}
			}

			is_eq : _

			## Feed an [F32] into a [Hasher].
			to_hash : F32, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_f32(hasher, num)

			## Returns `Bool.True` if the value is less than `0.0`.
			## ```roc
			## expect F32.is_negative(-0.5)
			##
			## expect !F32.is_negative(0.0)
			## ```
			is_negative : F32 -> Bool
			is_negative = |self| self < 0

			## Returns `Bool.True` if the value is greater than `0.0`.
			## ```roc
			## expect F32.is_positive(0.5)
			##
			## expect !F32.is_positive(0.0)
			## ```
			is_positive : F32 -> Bool
			is_positive = |self| self > 0

			## Returns `Bool.True` if the first value is greater than the second.
			## Comparisons involving `NaN` always return `Bool.False`.
			## ```roc
			## expect F32.is_gt(5.0, 3.0)
			##
			## expect !F32.is_gt(3.0, 3.0)
			## ```
			is_gt : F32, F32 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to
			## the second. Comparisons involving `NaN` always return `Bool.False`.
			## ```roc
			## expect F32.is_gte(3.0, 3.0)
			##
			## expect !F32.is_gte(2.0, 3.0)
			## ```
			is_gte : F32, F32 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## Comparisons involving `NaN` always return `Bool.False`.
			## ```roc
			## expect F32.is_lt(3.0, 5.0)
			##
			## expect !F32.is_lt(3.0, 3.0)
			## ```
			is_lt : F32, F32 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the
			## second. Comparisons involving `NaN` always return `Bool.False`.
			## ```roc
			## expect F32.is_lte(3.0, 3.0)
			##
			## expect !F32.is_lte(5.0, 3.0)
			## ```
			is_lte : F32, F32 -> Bool

			## Returns the greater of two [F32] values.
			## ```roc
			## expect F32.is_float_eq(F32.max(5, 3), 5)
			##
			## expect F32.is_float_eq(F32.max(-3, -1), -1)
			## ```
			max : F32, F32 -> F32
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [F32] values.
			## ```roc
			## expect F32.is_float_eq(F32.min(5, 3), 3)
			##
			## expect F32.is_float_eq(F32.min(-3, -1), -3)
			## ```
			min : F32, F32 -> F32
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Negate an [F32]. Flips the sign bit, so negating `0.0` produces
			## `-0.0` and negating `NaN` produces `NaN`.
			## ```roc
			## expect F32.negate(3.5).to_str() == "-3.5"
			##
			## expect F32.negate(-3.5).to_str() == "3.5"
			## ```
			negate : F32 -> F32

			## Return the absolute value of an [F32]. The result of `abs(NaN)` is
			## `NaN`.
			## ```roc
			## expect F32.abs(3.5).to_str() == "3.5"
			##
			## expect F32.abs(-3.5).to_str() == "3.5"
			## ```
			abs : F32 -> F32

			## Return the square root of an [F32]. Crashes if the input is
			## negative. `NaN` and positive infinity follow IEEE 754 behavior:
			## `NaN` returns `NaN`, and positive infinity returns positive
			## infinity.
			## ```roc
			## expect F32.to_str(F32.sqrt(9.0)) == "3"
			##
			## expect F32.to_str(F32.sqrt(2.25)) == "1.5"
			## ```
			sqrt : F32 -> F32
			sqrt = |self|
				match F32.sqrt_try(self) {
					Ok(value) => value
					Err(SqrtOfNegative) => {
						crash "F32.sqrt of negative number"
					}
				}

			## Return the square root of an [F32], or `Err(SqrtOfNegative)` if
			## the input is negative. `NaN` and positive infinity return `Ok`
			## with the IEEE 754 result.
			## ```roc
			## expect F32.is_float_eq(F32.sqrt_try(9.0).ok_or(0.0), 3.0)
			##
			## expect F32.sqrt_try(-1.0) == Err(SqrtOfNegative)
			## ```
			sqrt_try : F32 -> Try(F32, [SqrtOfNegative])
			sqrt_try = |self|
				if self < 0 {
					Err(SqrtOfNegative)
				} else {
					Ok(f32_sqrt_unsafe(self))
				}

			## Raise an [F32] to an [F32] power. The result follows IEEE 754
			## behavior and may be `inf`, `-inf`, or `NaN`, such as when a
			## negative base has a non-integer exponent.
			## ```roc
			## expect F32.pow(2.0, 3.0).to_str() == "8"
			##
			## expect F32.pow(9.0, 0.5).to_str() == "3"
			## ```
			pow : F32, F32 -> F32
			pow = |base, exponent| f32_pow_unsafe(base, exponent)

			## Return the sine of an [F32] angle in radians. `NaN` and infinite
			## inputs follow IEEE 754 behavior and return `NaN`.
			## ```roc
			## expect F32.sin(0.0).to_str() == "0"
			## ```
			sin : F32 -> F32
			sin = |self| f32_sin_unsafe(self)

			## Return the cosine of an [F32] angle in radians. `NaN` and infinite
			## inputs follow IEEE 754 behavior and return `NaN`.
			## ```roc
			## expect F32.cos(0.0).to_str() == "1"
			## ```
			cos : F32 -> F32
			cos = |self| f32_cos_unsafe(self)

			## Return the tangent of an [F32] angle in radians. The result follows
			## IEEE 754 behavior and may be `inf`, `-inf`, or `NaN`; `NaN` and
			## infinite inputs return `NaN`.
			## ```roc
			## expect F32.tan(0.0).to_str() == "0"
			## ```
			tan : F32 -> F32
			tan = |self| f32_tan_unsafe(self)

			## Return the arcsine of an [F32] value in radians. Inputs outside
			## `-1.0` through `1.0`, `NaN`, and infinities return `NaN`.
			## ```roc
			## expect F32.asin(0.0).to_str() == "0"
			## ```
			asin : F32 -> F32
			asin = |self| f32_asin_unsafe(self)

			## Return the arccosine of an [F32] value in radians. Inputs outside
			## `-1.0` through `1.0`, `NaN`, and infinities return `NaN`.
			## ```roc
			## expect F32.acos(1.0).to_str() == "0"
			## ```
			acos : F32 -> F32
			acos = |self| f32_acos_unsafe(self)

			## Return the arctangent of an [F32] value in radians. `NaN` returns
			## `NaN`; infinities follow IEEE 754 behavior.
			## ```roc
			## expect F32.atan(0.0).to_str() == "0"
			## ```
			atan : F32 -> F32
			atan = |self| f32_atan_unsafe(self)

			## Return the angle of (x, y) in radians, between -pi and pi.
			## Finite results are approximations in the original float width.
			## Signed zeros and infinities follow IEEE 754; either NaN input returns NaN.
			## For y = +/-0, negative x (including -0) returns +/-pi;
			## positive x (including +0) returns +/-0, with the sign of y.
			atan2 : { x : F32, y : F32 } -> F32
			atan2 = |{ x, y }| f32_atan2_unsafe(y, x)

			## Add two [F32] values. Addition is subject to IEEE 754 rounding; the
			## result may be `inf`, `-inf`, or `NaN`.
			## ```roc
			## expect F32.plus(1.5, 2.5).to_str() == "4"
			## ```
			plus : F32, F32 -> F32

			## Subtract the second [F32] from the first. Subtraction is subject to
			## IEEE 754 rounding; the result may be `inf`, `-inf`, or `NaN`.
			## ```roc
			## expect F32.minus(5.0, 3.5).to_str() == "1.5"
			## ```
			minus : F32, F32 -> F32

			## Multiply two [F32] values. Multiplication is subject to IEEE 754
			## rounding; the result may be `inf`, `-inf`, or `NaN`.
			## ```roc
			## expect F32.times(2.5, 4.0).to_str() == "10"
			## ```
			times : F32, F32 -> F32

			## Divide the first [F32] by the second. Unlike integer division,
			## division by zero does not crash: it produces `inf`, `-inf`, or
			## `NaN` as specified by IEEE 754.
			## ```roc
			## expect F32.div_by(10.0, 4.0).to_str() == "2.5"
			## ```
			div_by : F32, F32 -> F32

			## Divide the first [F32] by the second, truncating toward zero to
			## produce a whole-number [F32] result.
			## ```roc
			## expect F32.div_trunc_by(7.5, 2.0).to_str() == "3"
			##
			## expect F32.div_trunc_by(-7.5, 2.0).to_str() == "-3"
			## ```
			div_trunc_by : F32, F32 -> F32

			## Divide the first [F32] by the second, rounding the result toward negative infinity.
			## ```roc
			## expect F32.div_floor_by(7.5, 2.0).to_str() == "3"
			##
			## expect F32.div_floor_by(-7.5, 2.0).to_str() == "-4"
			## ```
			div_floor_by : F32, F32 -> F32
			div_floor_by = |a, b| f32_floor_unsafe(F32.div_by(a, b))

			## Return the remainder of dividing the first [F32] by the second.
			## The sign of the result matches the sign of the dividend.
			## ```roc
			## expect F32.rem_by(7.5, 2.0).to_str() == "1.5"
			##
			## expect F32.rem_by(-7.5, 2.0).to_str() == "-1.5"
			## ```
			rem_by : F32, F32 -> F32

			## Return the absolute difference between two [F32] values.
			## ```roc
			## expect F32.abs_diff(2.5, 5.0).to_str() == "2.5"
			##
			## expect F32.abs_diff(-1.5, 5.0).to_str() == "6.5"
			## ```
			abs_diff : F32, F32 -> F32

			## Round an [F32] to the nearest [I8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_i8_try(3.4) == Ok(3)
			## ```
			round_to_i8_try : F32 -> Try(I8, [OutOfRange])
			round_to_i8_try = |self| F32.to_i8_try(f32_round_to_whole(self))

			## Round an [F32] to the nearest [I16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_i16_try(3.4) == Ok(3)
			## ```
			round_to_i16_try : F32 -> Try(I16, [OutOfRange])
			round_to_i16_try = |self| F32.to_i16_try(f32_round_to_whole(self))

			## Round an [F32] to the nearest [I32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_i32_try(-3.6) == Ok(-4)
			## ```
			round_to_i32_try : F32 -> Try(I32, [OutOfRange])
			round_to_i32_try = |self| F32.to_i32_try(f32_round_to_whole(self))

			## Round an [F32] to the nearest [I64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_i64_try(7.2) == Ok(7)
			## ```
			round_to_i64_try : F32 -> Try(I64, [OutOfRange])
			round_to_i64_try = |self| F32.to_i64_try(f32_round_to_whole(self))

			## Round an [F32] to the nearest [I128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_i128_try(7.2) == Ok(7)
			## ```
			round_to_i128_try : F32 -> Try(I128, [OutOfRange])
			round_to_i128_try = |self| F32.to_i128_try(f32_round_to_whole(self))

			## Round an [F32] to the nearest [U8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_u8_try(3.4) == Ok(3)
			## ```
			round_to_u8_try : F32 -> Try(U8, [OutOfRange])
			round_to_u8_try = |self| F32.to_u8_try(f32_round_to_whole(self))

			## Round an [F32] to the nearest [U16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_u16_try(3.4) == Ok(3)
			## ```
			round_to_u16_try : F32 -> Try(U16, [OutOfRange])
			round_to_u16_try = |self| F32.to_u16_try(f32_round_to_whole(self))

			## Round an [F32] to the nearest [U32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_u32_try(7.2) == Ok(7)
			## ```
			round_to_u32_try : F32 -> Try(U32, [OutOfRange])
			round_to_u32_try = |self| F32.to_u32_try(f32_round_to_whole(self))

			## Round an [F32] to the nearest [U64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_u64_try(7.2) == Ok(7)
			## ```
			round_to_u64_try : F32 -> Try(U64, [OutOfRange])
			round_to_u64_try = |self| F32.to_u64_try(f32_round_to_whole(self))

			## Round an [F32] to the nearest [U128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.round_to_u128_try(7.2) == Ok(7)
			## ```
			round_to_u128_try : F32 -> Try(U128, [OutOfRange])
			round_to_u128_try = |self| F32.to_u128_try(f32_round_to_whole(self))

			## Round an [F32] down to an [I8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_i8_try(-3.2) == Ok(-4)
			## ```
			floor_to_i8_try : F32 -> Try(I8, [OutOfRange])
			floor_to_i8_try = |self| F32.to_i8_try(f32_floor_unsafe(self))

			## Round an [F32] down to an [I16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_i16_try(-3.2) == Ok(-4)
			## ```
			floor_to_i16_try : F32 -> Try(I16, [OutOfRange])
			floor_to_i16_try = |self| F32.to_i16_try(f32_floor_unsafe(self))

			## Round an [F32] down to an [I32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_i32_try(3.8) == Ok(3)
			## ```
			floor_to_i32_try : F32 -> Try(I32, [OutOfRange])
			floor_to_i32_try = |self| F32.to_i32_try(f32_floor_unsafe(self))

			## Round an [F32] down to an [I64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_i64_try(3.8) == Ok(3)
			## ```
			floor_to_i64_try : F32 -> Try(I64, [OutOfRange])
			floor_to_i64_try = |self| F32.to_i64_try(f32_floor_unsafe(self))

			## Round an [F32] down to an [I128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_i128_try(3.8) == Ok(3)
			## ```
			floor_to_i128_try : F32 -> Try(I128, [OutOfRange])
			floor_to_i128_try = |self| F32.to_i128_try(f32_floor_unsafe(self))

			## Round an [F32] down to a [U8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_u8_try(3.8) == Ok(3)
			## ```
			floor_to_u8_try : F32 -> Try(U8, [OutOfRange])
			floor_to_u8_try = |self| F32.to_u8_try(f32_floor_unsafe(self))

			## Round an [F32] down to a [U16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_u16_try(3.8) == Ok(3)
			## ```
			floor_to_u16_try : F32 -> Try(U16, [OutOfRange])
			floor_to_u16_try = |self| F32.to_u16_try(f32_floor_unsafe(self))

			## Round an [F32] down to a [U32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_u32_try(3.8) == Ok(3)
			## ```
			floor_to_u32_try : F32 -> Try(U32, [OutOfRange])
			floor_to_u32_try = |self| F32.to_u32_try(f32_floor_unsafe(self))

			## Round an [F32] down to a [U64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_u64_try(3.8) == Ok(3)
			## ```
			floor_to_u64_try : F32 -> Try(U64, [OutOfRange])
			floor_to_u64_try = |self| F32.to_u64_try(f32_floor_unsafe(self))

			## Round an [F32] down to a [U128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.floor_to_u128_try(3.8) == Ok(3)
			## ```
			floor_to_u128_try : F32 -> Try(U128, [OutOfRange])
			floor_to_u128_try = |self| F32.to_u128_try(f32_floor_unsafe(self))

			## Round an [F32] up to an [I8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_i8_try(-3.2) == Ok(-3)
			## ```
			ceiling_to_i8_try : F32 -> Try(I8, [OutOfRange])
			ceiling_to_i8_try = |self| F32.to_i8_try(f32_ceiling_unsafe(self))

			## Round an [F32] up to an [I16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_i16_try(-3.2) == Ok(-3)
			## ```
			ceiling_to_i16_try : F32 -> Try(I16, [OutOfRange])
			ceiling_to_i16_try = |self| F32.to_i16_try(f32_ceiling_unsafe(self))

			## Round an [F32] up to an [I32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_i32_try(3.2) == Ok(4)
			## ```
			ceiling_to_i32_try : F32 -> Try(I32, [OutOfRange])
			ceiling_to_i32_try = |self| F32.to_i32_try(f32_ceiling_unsafe(self))

			## Round an [F32] up to an [I64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_i64_try(3.2) == Ok(4)
			## ```
			ceiling_to_i64_try : F32 -> Try(I64, [OutOfRange])
			ceiling_to_i64_try = |self| F32.to_i64_try(f32_ceiling_unsafe(self))

			## Round an [F32] up to an [I128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_i128_try(3.2) == Ok(4)
			## ```
			ceiling_to_i128_try : F32 -> Try(I128, [OutOfRange])
			ceiling_to_i128_try = |self| F32.to_i128_try(f32_ceiling_unsafe(self))

			## Round an [F32] up to a [U8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_u8_try(3.2) == Ok(4)
			## ```
			ceiling_to_u8_try : F32 -> Try(U8, [OutOfRange])
			ceiling_to_u8_try = |self| F32.to_u8_try(f32_ceiling_unsafe(self))

			## Round an [F32] up to a [U16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_u16_try(3.2) == Ok(4)
			## ```
			ceiling_to_u16_try : F32 -> Try(U16, [OutOfRange])
			ceiling_to_u16_try = |self| F32.to_u16_try(f32_ceiling_unsafe(self))

			## Round an [F32] up to a [U32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_u32_try(3.2) == Ok(4)
			## ```
			ceiling_to_u32_try : F32 -> Try(U32, [OutOfRange])
			ceiling_to_u32_try = |self| F32.to_u32_try(f32_ceiling_unsafe(self))

			## Round an [F32] up to a [U64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_u64_try(3.2) == Ok(4)
			## ```
			ceiling_to_u64_try : F32 -> Try(U64, [OutOfRange])
			ceiling_to_u64_try = |self| F32.to_u64_try(f32_ceiling_unsafe(self))

			## Round an [F32] up to a [U128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F32.ceiling_to_u128_try(3.2) == Ok(4)
			## ```
			ceiling_to_u128_try : F32 -> Try(U128, [OutOfRange])
			ceiling_to_u128_try = |self| F32.to_u128_try(f32_ceiling_unsafe(self))

			## Build an [F32] from a list of base-10 digits, most significant
			## first. Each item of the list must be a digit in the range `0`
			## to `9`. Returns `Err(OutOfRange)` if the resulting value does not
			## fit in an [F32], or if any item is not a valid digit. The
			## result is always non-negative; to build a negative value, [F32.negate]
			## the result.
			## ```roc
			## expect F32.to_str(F32.from_int_digits([1, 2, 3]).ok_or(0.0)) == "123"
			## ```
			from_int_digits : List(U8) -> Try(F32, [OutOfRange])
			from_int_digits = |digits| f32_from_int_digits(digits)

			## Build an [F32] from a tuple of (integer digits, fractional digits),
			## each as a list of base-10 digits most significant first. Each
			## item of both lists must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in an
			## [F32], or if any item is not a valid digit. The result is
			## always non-negative; to build a negative value, [F32.negate] the
			## result.
			## ```roc
			## expect F32.to_str(F32.from_dec_digits(([1, 2], [5])).ok_or(0.0)) == "12.5"
			## ```
			from_dec_digits : (List(U8), List(U8)) -> Try(F32, [OutOfRange])
			from_dec_digits = |digits| f32_from_dec_digits(digits)

			## Convert a numeric literal into an [F32]. This is the hook the
			## compiler uses when a literal is given type [F32]; most code should
			## parse user text with [F32.from_str] instead.
			from_numeral : Numeral -> Try(F32, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| f32_from_str(str))

			range_len_if_known : F32, F32, F32, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if (step <= 0 or lower > upper or (lower == upper and upper_bound == Exclusive)) Ok(0) else Err(Unknown)

			range_iter : F32, F32, F32, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(F32)
			range_iter = range_iter_float

			range_exclusive_to : F32, F32 -> Range(F32)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : F32, F32 -> Range(F32)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			## Parse an [F32] from a [Str]. Returns `Err(BadNumStr)` if the
			## string is not a valid decimal number, or if the parsed value does
			## not fit in an [F32].
			## ```roc
			## expect F32.to_str(F32.from_str("42.5").ok_or(0.0)) == "42.5"
			##
			## expect F32.to_str(F32.from_str("-1.25").ok_or(0.0)) == "-1.25"
			##
			## expect Try.is_err(F32.from_str("not a number"))
			## ```
			from_str : Str -> Try(F32, [BadNumStr])
			from_str = |str| f32_from_str(str)

			## Parse a [F32] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [F32.from_str]
			## accepts: an optional sign, then `inf`, `infinity` or `nan` (any case), a decimal
			## mantissa with an optional exponent, or a `0x` hex float with an optional `p` exponent.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [F32], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect F32.from_str_prefix("1.5e3]") == Ok({ value: 1500.0, rest: "]" })
			##
			## expect F32.from_str_prefix("x1") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : F32, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = f32_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [F32] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [F32.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect F32.from_utf8_prefix([0x32, 0x2E, 0x35, 0x2C]) == Ok({ value: 2.5, rest: [0x2C] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : F32, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = f32_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers (all lossy - truncation + range check)

			## Convert an [F32] to an [I8]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `-128` to `127` are preserved; other values wrap by
			## truncating to the low 8 bits and reinterpreting them in two's
			## complement. `NaN`, `inf`, and `-inf` all return `0`.
			## ```roc
			## expect F32.to_i8_wrap(42.7) == 42
			## ```
			to_i8_wrap : F32 -> I8

			## Convert an [F32] to an [I8], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## Integer-part values from `-128` to `127` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect F32.to_i8_try(42.7) == Ok(42)
			##
			## expect F32.to_i8_try(200.0) == Err(OutOfRange)
			## ```
			to_i8_try : F32 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range_try(f32_to_i8_try_unsafe(num))

			## Convert an [F32] to an [I16]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `-32768` to `32767` are preserved; other values wrap
			## by truncating to the low 16 bits and reinterpreting them in two's
			## complement. `NaN`, `inf`, and `-inf` all return `0`.
			## ```roc
			## expect F32.to_i16_wrap(42.5) == 42
			## ```
			to_i16_wrap : F32 -> I16

			## Convert an [F32] to an [I16], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## Integer-part values from `-32768` to `32767` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect F32.to_i16_try(42.5) == Ok(42)
			##
			## expect F32.to_i16_try(40000.0) == Err(OutOfRange)
			## ```
			to_i16_try : F32 -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range_try(f32_to_i16_try_unsafe(num))

			## Convert an [F32] to an [I32]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F32.to_i32_wrap(42.5) == 42
			## ```
			to_i32_wrap : F32 -> I32

			## Convert an [F32] to an [I32], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## ```roc
			## expect F32.to_i32_try(42.5) == Ok(42)
			## ```
			to_i32_try : F32 -> Try(I32, [OutOfRange])
			to_i32_try = |num| out_of_range_try(f32_to_i32_try_unsafe(num))

			## Convert an [F32] to an [I64]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F32.to_i64_wrap(42.5) == 42
			## ```
			to_i64_wrap : F32 -> I64

			## Convert an [F32] to an [I64], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## ```roc
			## expect F32.to_i64_try(42.5) == Ok(42)
			## ```
			to_i64_try : F32 -> Try(I64, [OutOfRange])
			to_i64_try = |num| out_of_range_try(f32_to_i64_try_unsafe(num))

			## Convert an [F32] to an [I128]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^128 and is interpreted
			## using two's complement. `NaN`, `inf`, and `-inf` all return `0`.
			## ```roc
			## expect F32.to_i128_wrap(42.5) == 42
			## ```
			to_i128_wrap : F32 -> I128

			## Convert an [F32] to an [I128], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## ```roc
			## expect F32.to_i128_try(42.5) == Ok(42)
			## ```
			to_i128_try : F32 -> Try(I128, [OutOfRange])
			to_i128_try = |num| out_of_range_try(f32_to_i128_try_unsafe(num))

			# Conversions to unsigned integers (all lossy - truncation + range check)

			## Convert an [F32] to a [U8]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^8. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F32.to_u8_wrap(42.7) == 42
			## ```
			to_u8_wrap : F32 -> U8

			## Convert an [F32] to a [U8], returning `Err(OutOfRange)` if the integer
			## part does not fit, or if the value is `NaN`, `inf`, or `-inf`. The
			## fractional part is truncated toward zero before the range check, so a
			## value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to `255` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect F32.to_u8_try(42.7) == Ok(42)
			##
			## expect F32.to_u8_try(-0.5) == Ok(0)
			##
			## expect F32.to_u8_try(-1.0) == Err(OutOfRange)
			## ```
			to_u8_try : F32 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range_try(f32_to_u8_try_unsafe(num))

			## Convert an [F32] to a [U16]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^16. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F32.to_u16_wrap(42.5) == 42
			## ```
			to_u16_wrap : F32 -> U16

			## Convert an [F32] to a [U16], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or `-inf`.
			## The fractional part is truncated toward zero before the range check,
			## so a value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to `65535` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect F32.to_u16_try(42.5) == Ok(42)
			##
			## expect F32.to_u16_try(-0.5) == Ok(0)
			##
			## expect F32.to_u16_try(-1.0) == Err(OutOfRange)
			## ```
			to_u16_try : F32 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range_try(f32_to_u16_try_unsafe(num))

			## Convert an [F32] to a [U32]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^32. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F32.to_u32_wrap(42.5) == 42
			## ```
			to_u32_wrap : F32 -> U32

			## Convert an [F32] to a [U32], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or `-inf`.
			## The fractional part is truncated toward zero before the range check,
			## so a value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to `4294967295` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect F32.to_u32_try(42.5) == Ok(42)
			##
			## expect F32.to_u32_try(-0.5) == Ok(0)
			##
			## expect F32.to_u32_try(-1.0) == Err(OutOfRange)
			## ```
			to_u32_try : F32 -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range_try(f32_to_u32_try_unsafe(num))

			## Convert an [F32] to a [U64]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^64. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F32.to_u64_wrap(42.5) == 42
			## ```
			to_u64_wrap : F32 -> U64

			## Convert an [F32] to a [U64], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or `-inf`.
			## The fractional part is truncated toward zero before the range check,
			## so a value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to `18446744073709551615` succeed; other
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect F32.to_u64_try(42.5) == Ok(42)
			##
			## expect F32.to_u64_try(-0.5) == Ok(0)
			##
			## expect F32.to_u64_try(-1.0) == Err(OutOfRange)
			## ```
			to_u64_try : F32 -> Try(U64, [OutOfRange])
			to_u64_try = |num| out_of_range_try(f32_to_u64_try_unsafe(num))

			## Convert an [F32] to a [U128]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^128. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F32.to_u128_wrap(42.5) == 42
			## ```
			to_u128_wrap : F32 -> U128

			## Convert an [F32] to a [U128], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or `-inf`.
			## The fractional part is truncated toward zero before the range check,
			## so a value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to
			## `340282366920938463463374607431768211455` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect F32.to_u128_try(42.5) == Ok(42)
			##
			## expect F32.to_u128_try(-0.5) == Ok(0)
			##
			## expect F32.to_u128_try(-1.0) == Err(OutOfRange)
			## ```
			to_u128_try : F32 -> Try(U128, [OutOfRange])
			to_u128_try = |num| out_of_range_try(f32_to_u128_try_unsafe(num))

			## No-op: leave an [F32] unchanged as an [F32].
			to_f32 : F32 -> F32
			to_f32 = |self| self

			## No-op: leave an [F32] unchanged as an [F32].
			to_f32_wrap : F32 -> F32
			to_f32_wrap = |self| self

			## Leave an [F32] unchanged as an [F32]. Always succeeds.
			to_f32_try : F32 -> Try(F32, _never_fails)
			to_f32_try = |self| Ok(self)

			## Convert an [F32] to an [F64]. This is a safe widening conversion:
			## every [F32] value is exactly representable as an [F64], including
			## `NaN`, `inf`, and `-inf`.
			## ```roc
			## expect F64.to_str(F32.to_f64(1.5)) == "1.5"
			## ```
			to_f64 : F32 -> F64

			## Encode an F32 using a format that provides encode_f32
			encode : F32, fmt -> Try(encoded, err)
				where [fmt.encode_f32 : fmt, F32 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_f32(self)
			}

			## Decode an F32 using a format that provides decode_f32
			decode : src, fmt -> (Try(F32, err), src)
				where [fmt.decode_f32 : fmt, src -> (Try(F32, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_f32(format, source)
			}
		}

		F64 :: [ProvidedByCompiler].{
			parser_for : _
			encoder_for : _

			## Returns the default [F64] value, which is `0.0`. Functions like
			## [List.sum] use this as the starting value when adding up a list of
			## numbers.
			## ```roc
			## expect F64.is_zero(F64.default())
			## ```
			default : () -> F64
			default = || 0.0

			## The highest finite value representable by an [F64], which is
			## `1.7976931348623157e308`.
			## ```roc
			## expect F64.to_bits(F64.highest) == 9218868437227405311
			## ```
			highest : F64
			highest = 1.7976931348623157e308

			## The lowest finite value representable by an [F64], which is
			## `-1.7976931348623157e308`.
			## ```roc
			## expect F64.to_bits(F64.lowest) == 18442240474082181119
			## ```
			lowest : F64
			lowest = -1.7976931348623157e308

			## A quiet NaN [F64] value.
			## ```roc
			## expect F64.is_nan(F64.nan)
			## ```
			nan : F64
			nan = F64.from_bits(9221120237041090560)

			## Positive infinity as an [F64].
			## ```roc
			## expect F64.is_infinite(F64.infinity)
			##
			## expect F64.infinity > F64.highest
			## ```
			infinity : F64
			infinity = F64.from_bits(9218868437227405312)

			## Euler's number as an [F64].
			## ```roc
			## expect F64.to_bits(F64.e) == 4613303445314885481
			## ```
			e : F64
			e = F64.from_bits(4613303445314885481)

			## The circle constant pi as an [F64].
			## ```roc
			## expect F64.to_bits(F64.pi) == 4614256656552045848
			## ```
			pi : F64
			pi = F64.from_bits(4614256656552045848)

			## The circle constant tau as an [F64].
			## ```roc
			## expect F64.to_bits(F64.tau) == 4618760256179416344
			## ```
			tau : F64
			tau = F64.from_bits(4618760256179416344)

			## Convert an [F64] to its decimal string representation. Every NaN
			## representation, including negative NaNs, becomes `"nan"`.
			## ```roc
			## expect F64.to_str(42.5) == "42.5"
			##
			## expect F64.to_str(-42.5) == "-42.5"
			## ```
			to_str : F64 -> Str

			## Return the IEEE 754 bit pattern of an [F64]. All `NaN` values return
			## the canonical quiet-NaN bits `9221120237041090560`; every non-NaN
			## value returns its exact bits.
			## ```roc
			## expect F64.to_bits(F64.from_bits(4609434218613702656)) == 4609434218613702656
			##
			## expect F64.from_bits(F64.to_bits(1.5)).to_str() == "1.5"
			## ```
			to_bits : F64 -> U64

			## Build an [F64] from a raw IEEE 754 bit pattern. Any NaN payload or
			## sign can be supplied, but [F64.to_bits] and hashing intentionally
			## collapse all NaN representations.
			## ```roc
			## expect F64.from_bits(F64.to_bits(-0.0)).to_bits() == F64.to_bits(-0.0)
			##
			## expect F64.from_bits(0).to_bits() == 0
			## ```
			from_bits : U64 -> F64

			## Returns `Bool.True` if the value is `NaN`.
			## ```roc
			## expect F64.is_nan(F64.nan)
			##
			## expect !F64.is_nan(1.0)
			## ```
			is_nan : F64 -> Bool
			is_nan = |self| !F64.is_float_eq(self, self)

			## Returns `Bool.True` if the value is positive or negative infinity.
			## ```roc
			## expect F64.is_infinite(F64.infinity)
			##
			## expect F64.is_infinite(F64.negate(F64.infinity))
			##
			## expect !F64.is_infinite(1.0)
			## ```
			is_infinite : F64 -> Bool
			is_infinite = |self|
				if F64.is_float_eq(self, F64.infinity) {
					True
				} else {
					F64.is_float_eq(self, F64.negate(F64.infinity))
				}

			## Returns `Bool.True` if the value is neither `NaN` nor infinity.
			## ```roc
			## expect F64.is_finite(1.0)
			##
			## expect !F64.is_finite(F64.infinity)
			##
			## expect !F64.is_finite(F64.nan)
			## ```
			is_finite : F64 -> Bool
			is_finite = |self|
				if F64.is_nan(self) {
					False
				} else {
					!F64.is_infinite(self)
				}

			## Returns `Bool.True` if the value is `0.0`. Both positive and
			## negative zero return `Bool.True`.
			## ```roc
			## expect F64.is_zero(0.0)
			##
			## expect !F64.is_zero(0.5)
			## ```
			is_zero : F64 -> Bool
			is_zero = |self| if self >= 0 {
				self <= 0
			} else {
				False
			}

			## Returns `Bool.True` if two [F64] values compare equal using the
			## IEEE 754 `==` operation. `NaN` does not compare equal to itself.
			## ```roc
			## expect F64.is_float_eq(1.5, 1.5)
			##
			## expect !F64.is_float_eq(F64.nan, F64.nan)
			## ```
			is_float_eq : F64, F64 -> Bool

			## Returns `True` if `a` and `b` are equal within the given tolerances:
			## exactly equal (including `+0.0`/`-0.0` and same-sign infinities), or both
			## finite with `|a - b| <= max(abs, rel * max(|a|, |b|))`.
			##
			## - `rel`: allowed difference as a fraction of the larger magnitude.
			## - `abs`: allowed difference regardless of magnitude; needed near zero.
			##
			## `NaN` is never approximately equal to anything, including itself. An
			## infinity is only equal to the same infinity. This is not transitive, so do
			## not use it as equality for `Dict`/`Set` keys.
			##
			## Crashes unless `0 <= rel <= 1` and `abs` is finite and `>= 0`.
			## ```roc
			## expect F64.is_approx_eq(0.1 + 0.2, 0.3, { rel: 1e-12, abs: 0.0 })
			##
			## expect F64.is_approx_eq(1e-20, 0.0, { rel: 1e-9, abs: 1e-12 })
			##
			## expect !F64.is_approx_eq(1e-20, 0.0, { rel: 1e-9, abs: 0.0 })
			##
			## expect !F64.is_approx_eq(F64.nan, F64.nan, { rel: 1.0, abs: 1.0 })
			## ```
			is_approx_eq : F64, F64, { rel : F64, abs : F64 } -> Bool
			is_approx_eq = |a, b, { rel, abs: abs_tolerance }| {
				if !(rel >= 0.0 and rel <= 1.0 and abs_tolerance >= 0.0 and F64.is_finite(abs_tolerance)) {
					crash "F64.is_approx_eq: rel must be in [0, 1] and abs finite and non-negative"
				}

				if F64.is_float_eq(a, b) {
					True
				} else if F64.is_finite(a) and F64.is_finite(b) {
					F64.abs(a - b) <= F64.max(abs_tolerance, rel * F64.max(F64.abs(a), F64.abs(b)))
				} else {
					False
				}
			}

			is_eq : _

			## Feed an [F64] into a [Hasher].
			to_hash : F64, Hasher -> Hasher
			to_hash = |num, hasher| Hasher.write_f64(hasher, num)

			## Returns `Bool.True` if the value is less than `0.0`.
			## ```roc
			## expect F64.is_negative(-0.5)
			##
			## expect !F64.is_negative(0.0)
			## ```
			is_negative : F64 -> Bool
			is_negative = |self| self < 0

			## Returns `Bool.True` if the value is greater than `0.0`.
			## ```roc
			## expect F64.is_positive(0.5)
			##
			## expect !F64.is_positive(0.0)
			## ```
			is_positive : F64 -> Bool
			is_positive = |self| self > 0

			## Returns `Bool.True` if the first value is greater than the second.
			## Comparisons involving `NaN` always return `Bool.False`.
			## ```roc
			## expect F64.is_gt(5.0, 3.0)
			##
			## expect !F64.is_gt(3.0, 3.0)
			## ```
			is_gt : F64, F64 -> Bool

			## Returns `Bool.True` if the first value is greater than or equal to
			## the second. Comparisons involving `NaN` always return `Bool.False`.
			## ```roc
			## expect F64.is_gte(3.0, 3.0)
			##
			## expect !F64.is_gte(2.0, 3.0)
			## ```
			is_gte : F64, F64 -> Bool

			## Returns `Bool.True` if the first value is less than the second.
			## Comparisons involving `NaN` always return `Bool.False`.
			## ```roc
			## expect F64.is_lt(3.0, 5.0)
			##
			## expect !F64.is_lt(3.0, 3.0)
			## ```
			is_lt : F64, F64 -> Bool

			## Returns `Bool.True` if the first value is less than or equal to the
			## second. Comparisons involving `NaN` always return `Bool.False`.
			## ```roc
			## expect F64.is_lte(3.0, 3.0)
			##
			## expect !F64.is_lte(5.0, 3.0)
			## ```
			is_lte : F64, F64 -> Bool

			## Returns the greater of two [F64] values.
			## ```roc
			## expect F64.is_float_eq(F64.max(5, 3), 5)
			##
			## expect F64.is_float_eq(F64.max(-3, -1), -1)
			## ```
			max : F64, F64 -> F64
			max = |a, b|
				if (a > b)
					a
				else
					b

			## Returns the smaller of two [F64] values.
			## ```roc
			## expect F64.is_float_eq(F64.min(5, 3), 3)
			##
			## expect F64.is_float_eq(F64.min(-3, -1), -3)
			## ```
			min : F64, F64 -> F64
			min = |a, b|
				if (a < b)
					a
				else
					b

			## Negate an [F64]. Flips the sign bit, so negating `0.0` produces
			## `-0.0` and negating `NaN` produces `NaN`.
			## ```roc
			## expect F64.negate(3.5).to_str() == "-3.5"
			##
			## expect F64.negate(-3.5).to_str() == "3.5"
			## ```
			negate : F64 -> F64

			## Return the absolute value of an [F64]. The result of `abs(NaN)` is
			## `NaN`.
			## ```roc
			## expect F64.abs(3.5).to_str() == "3.5"
			##
			## expect F64.abs(-3.5).to_str() == "3.5"
			## ```
			abs : F64 -> F64

			## Return the square root of an [F64]. Crashes if the input is
			## negative. `NaN` and positive infinity follow IEEE 754 behavior:
			## `NaN` returns `NaN`, and positive infinity returns positive
			## infinity.
			## ```roc
			## expect F64.to_str(F64.sqrt(9.0)) == "3"
			##
			## expect F64.to_str(F64.sqrt(2.25)) == "1.5"
			## ```
			sqrt : F64 -> F64
			sqrt = |self|
				match F64.sqrt_try(self) {
					Ok(value) => value
					Err(SqrtOfNegative) => {
						crash "F64.sqrt of negative number"
					}
				}

			## Return the square root of an [F64], or `Err(SqrtOfNegative)` if
			## the input is negative. `NaN` and positive infinity return `Ok`
			## with the IEEE 754 result.
			## ```roc
			## expect F64.is_float_eq(F64.sqrt_try(9.0).ok_or(0.0), 3.0)
			##
			## expect F64.sqrt_try(-1.0) == Err(SqrtOfNegative)
			## ```
			sqrt_try : F64 -> Try(F64, [SqrtOfNegative])
			sqrt_try = |self|
				if self < 0 {
					Err(SqrtOfNegative)
				} else {
					Ok(f64_sqrt_unsafe(self))
				}

			## Raise an [F64] to an [F64] power. The result follows IEEE 754
			## behavior and may be `inf`, `-inf`, or `NaN`, such as when a
			## negative base has a non-integer exponent.
			## ```roc
			## expect F64.pow(2.0, 3.0).to_str() == "8"
			##
			## expect F64.pow(9.0, 0.5).to_str() == "3"
			## ```
			pow : F64, F64 -> F64
			pow = |base, exponent| f64_pow_unsafe(base, exponent)

			## Return the sine of an [F64] angle in radians. `NaN` and infinite
			## inputs follow IEEE 754 behavior and return `NaN`.
			## ```roc
			## expect F64.sin(0.0).to_str() == "0"
			## ```
			sin : F64 -> F64
			sin = |self| f64_sin_unsafe(self)

			## Return the cosine of an [F64] angle in radians. `NaN` and infinite
			## inputs follow IEEE 754 behavior and return `NaN`.
			## ```roc
			## expect F64.cos(0.0).to_str() == "1"
			## ```
			cos : F64 -> F64
			cos = |self| f64_cos_unsafe(self)

			## Return the tangent of an [F64] angle in radians. The result follows
			## IEEE 754 behavior and may be `inf`, `-inf`, or `NaN`; `NaN` and
			## infinite inputs return `NaN`.
			## ```roc
			## expect F64.tan(0.0).to_str() == "0"
			## ```
			tan : F64 -> F64
			tan = |self| f64_tan_unsafe(self)

			## Return the arcsine of an [F64] value in radians. Inputs outside
			## `-1.0` through `1.0`, `NaN`, and infinities return `NaN`.
			## ```roc
			## expect F64.asin(0.0).to_str() == "0"
			## ```
			asin : F64 -> F64
			asin = |self| f64_asin_unsafe(self)

			## Return the arccosine of an [F64] value in radians. Inputs outside
			## `-1.0` through `1.0`, `NaN`, and infinities return `NaN`.
			## ```roc
			## expect F64.acos(1.0).to_str() == "0"
			## ```
			acos : F64 -> F64
			acos = |self| f64_acos_unsafe(self)

			## Return the arctangent of an [F64] value in radians. `NaN` returns
			## `NaN`; infinities follow IEEE 754 behavior.
			## ```roc
			## expect F64.atan(0.0).to_str() == "0"
			## ```
			atan : F64 -> F64
			atan = |self| f64_atan_unsafe(self)

			## Return the angle of (x, y) in radians, between -pi and pi.
			## Finite results are approximations in the original float width.
			## Signed zeros and infinities follow IEEE 754; either NaN input returns NaN.
			## For y = +/-0, negative x (including -0) returns +/-pi;
			## positive x (including +0) returns +/-0, with the sign of y.
			atan2 : { x : F64, y : F64 } -> F64
			atan2 = |{ x, y }| f64_atan2_unsafe(y, x)

			## Add two [F64] values. Addition is subject to IEEE 754 rounding; the
			## result may be `inf`, `-inf`, or `NaN`.
			## ```roc
			## expect F64.plus(1.5, 2.5).to_str() == "4"
			## ```
			plus : F64, F64 -> F64

			## Subtract the second [F64] from the first. Subtraction is subject to
			## IEEE 754 rounding; the result may be `inf`, `-inf`, or `NaN`.
			## ```roc
			## expect F64.minus(5.0, 3.5).to_str() == "1.5"
			## ```
			minus : F64, F64 -> F64

			## Multiply two [F64] values. Multiplication is subject to IEEE 754
			## rounding; the result may be `inf`, `-inf`, or `NaN`.
			## ```roc
			## expect F64.times(2.5, 4.0).to_str() == "10"
			## ```
			times : F64, F64 -> F64

			## Divide the first [F64] by the second. Unlike integer division,
			## division by zero does not crash: it produces `inf`, `-inf`, or
			## `NaN` as specified by IEEE 754.
			## ```roc
			## expect F64.div_by(10.0, 4.0).to_str() == "2.5"
			## ```
			div_by : F64, F64 -> F64

			## Divide the first [F64] by the second, truncating toward zero to
			## produce a whole-number [F64] result.
			## ```roc
			## expect F64.div_trunc_by(7.5, 2.0).to_str() == "3"
			##
			## expect F64.div_trunc_by(-7.5, 2.0).to_str() == "-3"
			## ```
			div_trunc_by : F64, F64 -> F64

			## Divide the first [F64] by the second, rounding the result toward negative infinity.
			## ```roc
			## expect F64.div_floor_by(7.5, 2.0).to_str() == "3"
			##
			## expect F64.div_floor_by(-7.5, 2.0).to_str() == "-4"
			## ```
			div_floor_by : F64, F64 -> F64
			div_floor_by = |a, b| f64_floor_unsafe(F64.div_by(a, b))

			## Return the remainder of dividing the first [F64] by the second.
			## The sign of the result matches the sign of the dividend.
			## ```roc
			## expect F64.rem_by(7.5, 2.0).to_str() == "1.5"
			##
			## expect F64.rem_by(-7.5, 2.0).to_str() == "-1.5"
			## ```
			rem_by : F64, F64 -> F64

			## Return the absolute difference between two [F64] values.
			## ```roc
			## expect F64.abs_diff(2.5, 5.0).to_str() == "2.5"
			##
			## expect F64.abs_diff(-1.5, 5.0).to_str() == "6.5"
			## ```
			abs_diff : F64, F64 -> F64

			## Round an [F64] to the nearest [I8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_i8_try(3.4) == Ok(3)
			## ```
			round_to_i8_try : F64 -> Try(I8, [OutOfRange])
			round_to_i8_try = |self| F64.to_i8_try(f64_round_to_whole(self))

			## Round an [F64] to the nearest [I16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_i16_try(3.4) == Ok(3)
			## ```
			round_to_i16_try : F64 -> Try(I16, [OutOfRange])
			round_to_i16_try = |self| F64.to_i16_try(f64_round_to_whole(self))

			## Round an [F64] to the nearest [I32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_i32_try(-3.6) == Ok(-4)
			## ```
			round_to_i32_try : F64 -> Try(I32, [OutOfRange])
			round_to_i32_try = |self| F64.to_i32_try(f64_round_to_whole(self))

			## Round an [F64] to the nearest [I64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_i64_try(7.2) == Ok(7)
			## ```
			round_to_i64_try : F64 -> Try(I64, [OutOfRange])
			round_to_i64_try = |self| F64.to_i64_try(f64_round_to_whole(self))

			## Round an [F64] to the nearest [I128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_i128_try(7.2) == Ok(7)
			## ```
			round_to_i128_try : F64 -> Try(I128, [OutOfRange])
			round_to_i128_try = |self| F64.to_i128_try(f64_round_to_whole(self))

			## Round an [F64] to the nearest [U8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_u8_try(3.4) == Ok(3)
			## ```
			round_to_u8_try : F64 -> Try(U8, [OutOfRange])
			round_to_u8_try = |self| F64.to_u8_try(f64_round_to_whole(self))

			## Round an [F64] to the nearest [U16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_u16_try(3.4) == Ok(3)
			## ```
			round_to_u16_try : F64 -> Try(U16, [OutOfRange])
			round_to_u16_try = |self| F64.to_u16_try(f64_round_to_whole(self))

			## Round an [F64] to the nearest [U32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_u32_try(7.2) == Ok(7)
			## ```
			round_to_u32_try : F64 -> Try(U32, [OutOfRange])
			round_to_u32_try = |self| F64.to_u32_try(f64_round_to_whole(self))

			## Round an [F64] to the nearest [U64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_u64_try(7.2) == Ok(7)
			## ```
			round_to_u64_try : F64 -> Try(U64, [OutOfRange])
			round_to_u64_try = |self| F64.to_u64_try(f64_round_to_whole(self))

			## Round an [F64] to the nearest [U128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.round_to_u128_try(7.2) == Ok(7)
			## ```
			round_to_u128_try : F64 -> Try(U128, [OutOfRange])
			round_to_u128_try = |self| F64.to_u128_try(f64_round_to_whole(self))

			## Round an [F64] down to an [I8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_i8_try(-3.2) == Ok(-4)
			## ```
			floor_to_i8_try : F64 -> Try(I8, [OutOfRange])
			floor_to_i8_try = |self| F64.to_i8_try(f64_floor_unsafe(self))

			## Round an [F64] down to an [I16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_i16_try(-3.2) == Ok(-4)
			## ```
			floor_to_i16_try : F64 -> Try(I16, [OutOfRange])
			floor_to_i16_try = |self| F64.to_i16_try(f64_floor_unsafe(self))

			## Round an [F64] down to an [I32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_i32_try(3.8) == Ok(3)
			## ```
			floor_to_i32_try : F64 -> Try(I32, [OutOfRange])
			floor_to_i32_try = |self| F64.to_i32_try(f64_floor_unsafe(self))

			## Round an [F64] down to an [I64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_i64_try(3.8) == Ok(3)
			## ```
			floor_to_i64_try : F64 -> Try(I64, [OutOfRange])
			floor_to_i64_try = |self| F64.to_i64_try(f64_floor_unsafe(self))

			## Round an [F64] down to an [I128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_i128_try(3.8) == Ok(3)
			## ```
			floor_to_i128_try : F64 -> Try(I128, [OutOfRange])
			floor_to_i128_try = |self| F64.to_i128_try(f64_floor_unsafe(self))

			## Round an [F64] down to a [U8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_u8_try(3.8) == Ok(3)
			## ```
			floor_to_u8_try : F64 -> Try(U8, [OutOfRange])
			floor_to_u8_try = |self| F64.to_u8_try(f64_floor_unsafe(self))

			## Round an [F64] down to a [U16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_u16_try(3.8) == Ok(3)
			## ```
			floor_to_u16_try : F64 -> Try(U16, [OutOfRange])
			floor_to_u16_try = |self| F64.to_u16_try(f64_floor_unsafe(self))

			## Round an [F64] down to a [U32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_u32_try(3.8) == Ok(3)
			## ```
			floor_to_u32_try : F64 -> Try(U32, [OutOfRange])
			floor_to_u32_try = |self| F64.to_u32_try(f64_floor_unsafe(self))

			## Round an [F64] down to a [U64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_u64_try(3.8) == Ok(3)
			## ```
			floor_to_u64_try : F64 -> Try(U64, [OutOfRange])
			floor_to_u64_try = |self| F64.to_u64_try(f64_floor_unsafe(self))

			## Round an [F64] down to a [U128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.floor_to_u128_try(3.8) == Ok(3)
			## ```
			floor_to_u128_try : F64 -> Try(U128, [OutOfRange])
			floor_to_u128_try = |self| F64.to_u128_try(f64_floor_unsafe(self))

			## Round an [F64] up to an [I8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_i8_try(-3.2) == Ok(-3)
			## ```
			ceiling_to_i8_try : F64 -> Try(I8, [OutOfRange])
			ceiling_to_i8_try = |self| F64.to_i8_try(f64_ceiling_unsafe(self))

			## Round an [F64] up to an [I16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_i16_try(-3.2) == Ok(-3)
			## ```
			ceiling_to_i16_try : F64 -> Try(I16, [OutOfRange])
			ceiling_to_i16_try = |self| F64.to_i16_try(f64_ceiling_unsafe(self))

			## Round an [F64] up to an [I32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_i32_try(3.2) == Ok(4)
			## ```
			ceiling_to_i32_try : F64 -> Try(I32, [OutOfRange])
			ceiling_to_i32_try = |self| F64.to_i32_try(f64_ceiling_unsafe(self))

			## Round an [F64] up to an [I64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_i64_try(3.2) == Ok(4)
			## ```
			ceiling_to_i64_try : F64 -> Try(I64, [OutOfRange])
			ceiling_to_i64_try = |self| F64.to_i64_try(f64_ceiling_unsafe(self))

			## Round an [F64] up to an [I128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_i128_try(3.2) == Ok(4)
			## ```
			ceiling_to_i128_try : F64 -> Try(I128, [OutOfRange])
			ceiling_to_i128_try = |self| F64.to_i128_try(f64_ceiling_unsafe(self))

			## Round an [F64] up to a [U8]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_u8_try(3.2) == Ok(4)
			## ```
			ceiling_to_u8_try : F64 -> Try(U8, [OutOfRange])
			ceiling_to_u8_try = |self| F64.to_u8_try(f64_ceiling_unsafe(self))

			## Round an [F64] up to a [U16]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_u16_try(3.2) == Ok(4)
			## ```
			ceiling_to_u16_try : F64 -> Try(U16, [OutOfRange])
			ceiling_to_u16_try = |self| F64.to_u16_try(f64_ceiling_unsafe(self))

			## Round an [F64] up to a [U32]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_u32_try(3.2) == Ok(4)
			## ```
			ceiling_to_u32_try : F64 -> Try(U32, [OutOfRange])
			ceiling_to_u32_try = |self| F64.to_u32_try(f64_ceiling_unsafe(self))

			## Round an [F64] up to a [U64]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_u64_try(3.2) == Ok(4)
			## ```
			ceiling_to_u64_try : F64 -> Try(U64, [OutOfRange])
			ceiling_to_u64_try = |self| F64.to_u64_try(f64_ceiling_unsafe(self))

			## Round an [F64] up to a [U128]. Returns `Err(OutOfRange)` if the rounded value is out of range, `NaN`, or infinite.
			## ```roc
			## expect F64.ceiling_to_u128_try(3.2) == Ok(4)
			## ```
			ceiling_to_u128_try : F64 -> Try(U128, [OutOfRange])
			ceiling_to_u128_try = |self| F64.to_u128_try(f64_ceiling_unsafe(self))

			## Build an [F64] from a list of base-10 digits, most significant
			## first. Each item of the list must be a digit in the range `0`
			## to `9`. Returns `Err(OutOfRange)` if the resulting value does not
			## fit in an [F64], or if any item is not a valid digit. The
			## result is always non-negative; to build a negative value, [F64.negate]
			## the result.
			## ```roc
			## expect F64.to_str(F64.from_int_digits([1, 2, 3]).ok_or(0.0)) == "123"
			## ```
			from_int_digits : List(U8) -> Try(F64, [OutOfRange])
			from_int_digits = |digits| f64_from_int_digits(digits)

			## Build an [F64] from a tuple of (integer digits, fractional digits),
			## each as a list of base-10 digits most significant first. Each
			## item of both lists must be a digit in the range `0` to `9`.
			## Returns `Err(OutOfRange)` if the resulting value does not fit in an
			## [F64], or if any item is not a valid digit. The result is
			## always non-negative; to build a negative value, [F64.negate] the
			## result.
			## ```roc
			## expect F64.to_str(F64.from_dec_digits(([1, 2], [5])).ok_or(0.0)) == "12.5"
			## ```
			from_dec_digits : (List(U8), List(U8)) -> Try(F64, [OutOfRange])
			from_dec_digits = |digits| f64_from_dec_digits(digits)

			## Convert a numeric literal into an [F64]. This is the hook the
			## compiler uses when a literal is given type [F64]; most code should
			## parse user text with [F64.from_str] instead.
			from_numeral : Numeral -> Try(F64, [InvalidNumeral(Str)])
			from_numeral = |numeral| from_numeral_with(numeral, |str| f64_from_str(str))

			range_len_if_known : F64, F64, F64, [Exclusive, Inclusive] -> Try(U64, [Unknown])
			range_len_if_known = |lower, upper, step, upper_bound|
				if (step <= 0 or lower > upper or (lower == upper and upper_bound == Exclusive)) Ok(0) else Err(Unknown)

			range_iter : F64, F64, F64, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(F64)
			range_iter = range_iter_float

			range_exclusive_to : F64, F64 -> Range(F64)
			range_exclusive_to = |lower, upper| range_with_step(lower, upper, 1, Exclusive, To)

			range_inclusive_to : F64, F64 -> Range(F64)
			range_inclusive_to = |lower, upper| range_with_step(lower, upper, 1, Inclusive, To)

			## Parse an [F64] from a [Str]. Returns `Err(BadNumStr)` if the
			## string is not a valid decimal number, or if the parsed value does
			## not fit in an [F64].
			## ```roc
			## expect F64.to_str(F64.from_str("42.5").ok_or(0.0)) == "42.5"
			##
			## expect F64.to_str(F64.from_str("-1.25").ok_or(0.0)) == "-1.25"
			##
			## expect Try.is_err(F64.from_str("not a number"))
			## ```
			from_str : Str -> Try(F64, [BadNumStr])
			from_str = |str| f64_from_str(str)

			## Parse a [F64] from the start of a [Str], returning the parsed value
			## and the rest of the string after it.
			##
			## The number is the longest prefix that matches the grammar [F64.from_str]
			## accepts: an optional sign, then `inf`, `infinity` or `nan` (any case), a decimal
			## mantissa with an optional exponent, or a `0x` hex float with an optional `p` exponent.
			##
			## There is no backtracking: if the longest match does not fit in a
			## [F64], the result is `Err(OutOfRange)` even when a shorter prefix would.
			## If no number starts the input, the result is `Err(NotANumber)`.
			## No leading whitespace is skipped.
			##
			## The returned `rest` is a slice of the original string.
			## ```roc
			## expect F64.from_str_prefix("1.5e3]") == Ok({ value: 1500.0, rest: "]" })
			##
			## expect F64.from_str_prefix("x1") == Err(NotANumber)
			## ```
			from_str_prefix : Str -> Try({ value : F64, rest : Str }, [OutOfRange, NotANumber])
			from_str_prefix = |str| {
				parsed = f64_from_str_prefix_raw(str)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			## Parse a [F64] from the start of a list of UTF-8 bytes, returning the
			## parsed value and the bytes after it. The bytes after the number do not
			## need to be valid UTF-8, so this works on mixed binary/text formats.
			##
			## The grammar is the same as [F64.from_str_prefix].
			##
			## The returned `rest` is a slice of the original list.
			## ```roc
			## expect F64.from_utf8_prefix([0x32, 0x2E, 0x35, 0x2C]) == Ok({ value: 2.5, rest: [0x2C] })
			## ```
			from_utf8_prefix : List(U8) -> Try({ value : F64, rest : List(U8) }, [OutOfRange, NotANumber])
			from_utf8_prefix = |bytes| {
				parsed = f64_from_utf8_prefix_raw(bytes)

				if parsed.err == 0 {
					Ok({ value: parsed.value, rest: parsed.rest })
				} else if parsed.err == 1 {
					Err(NotANumber)
				} else {
					Err(OutOfRange)
				}
			}

			# Conversions to signed integers (all lossy - truncation + range check)

			## Convert an [F64] to an [I8]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `-128` to `127` are preserved; other values wrap by
			## truncating to the low 8 bits and reinterpreting them in two's
			## complement. `NaN`, `inf`, and `-inf` all return `0`.
			## ```roc
			## expect F64.to_i8_wrap(42.7) == 42
			## ```
			to_i8_wrap : F64 -> I8

			## Convert an [F64] to an [I8], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## Integer-part values from `-128` to `127` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect F64.to_i8_try(42.7) == Ok(42)
			##
			## expect F64.to_i8_try(200.0) == Err(OutOfRange)
			## ```
			to_i8_try : F64 -> Try(I8, [OutOfRange])
			to_i8_try = |num| out_of_range_try(f64_to_i8_try_unsafe(num))

			## Convert an [F64] to an [I16]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. Integer-part
			## values from `-32768` to `32767` are preserved; other values wrap
			## by truncating to the low 16 bits and reinterpreting them in two's
			## complement. `NaN`, `inf`, and `-inf` all return `0`.
			## ```roc
			## expect F64.to_i16_wrap(42.5) == 42
			## ```
			to_i16_wrap : F64 -> I16

			## Convert an [F64] to an [I16], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## Integer-part values from `-32768` to `32767` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect F64.to_i16_try(42.5) == Ok(42)
			##
			## expect F64.to_i16_try(40000.0) == Err(OutOfRange)
			## ```
			to_i16_try : F64 -> Try(I16, [OutOfRange])
			to_i16_try = |num| out_of_range_try(f64_to_i16_try_unsafe(num))

			## Convert an [F64] to an [I32]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F64.to_i32_wrap(42.5) == 42
			## ```
			to_i32_wrap : F64 -> I32

			## Convert an [F64] to an [I32], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## ```roc
			## expect F64.to_i32_try(42.5) == Ok(42)
			## ```
			to_i32_try : F64 -> Try(I32, [OutOfRange])
			to_i32_try = |num| out_of_range_try(f64_to_i32_try_unsafe(num))

			## Convert an [F64] to an [I64]. The fractional part is truncated
			## toward zero; the integer part wraps on overflow. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F64.to_i64_wrap(42.5) == 42
			## ```
			to_i64_wrap : F64 -> I64

			## Convert an [F64] to an [I64], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## ```roc
			## expect F64.to_i64_try(42.5) == Ok(42)
			## ```
			to_i64_try : F64 -> Try(I64, [OutOfRange])
			to_i64_try = |num| out_of_range_try(f64_to_i64_try_unsafe(num))

			## Convert an [F64] to an [I128]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^128 and is interpreted
			## using two's complement. `NaN`, `inf`, and `-inf` all return `0`.
			## ```roc
			## expect F64.to_i128_wrap(42.5) == 42
			## ```
			to_i128_wrap : F64 -> I128

			## Convert an [F64] to an [I128], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or
			## `-inf`. The fractional part is truncated toward zero.
			## ```roc
			## expect F64.to_i128_try(42.5) == Ok(42)
			## ```
			to_i128_try : F64 -> Try(I128, [OutOfRange])
			to_i128_try = |num| out_of_range_try(f64_to_i128_try_unsafe(num))

			# Conversions to unsigned integers (all lossy - truncation + range check)

			## Convert an [F64] to a [U8]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^8. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F64.to_u8_wrap(42.7) == 42
			## ```
			to_u8_wrap : F64 -> U8

			## Convert an [F64] to a [U8], returning `Err(OutOfRange)` if the integer
			## part does not fit, or if the value is `NaN`, `inf`, or `-inf`. The
			## fractional part is truncated toward zero before the range check, so a
			## value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to `255` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect F64.to_u8_try(42.7) == Ok(42)
			##
			## expect F64.to_u8_try(-0.5) == Ok(0)
			##
			## expect F64.to_u8_try(-1.0) == Err(OutOfRange)
			## ```
			to_u8_try : F64 -> Try(U8, [OutOfRange])
			to_u8_try = |num| out_of_range_try(f64_to_u8_try_unsafe(num))

			## Convert an [F64] to a [U16]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^16. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F64.to_u16_wrap(42.5) == 42
			## ```
			to_u16_wrap : F64 -> U16

			## Convert an [F64] to a [U16], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or `-inf`.
			## The fractional part is truncated toward zero before the range check,
			## so a value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to `65535` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect F64.to_u16_try(42.5) == Ok(42)
			##
			## expect F64.to_u16_try(-0.5) == Ok(0)
			##
			## expect F64.to_u16_try(-1.0) == Err(OutOfRange)
			## ```
			to_u16_try : F64 -> Try(U16, [OutOfRange])
			to_u16_try = |num| out_of_range_try(f64_to_u16_try_unsafe(num))

			## Convert an [F64] to a [U32]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^32. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F64.to_u32_wrap(42.5) == 42
			## ```
			to_u32_wrap : F64 -> U32

			## Convert an [F64] to a [U32], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or `-inf`.
			## The fractional part is truncated toward zero before the range check,
			## so a value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to `4294967295` succeed; other values
			## return `Err(OutOfRange)`.
			## ```roc
			## expect F64.to_u32_try(42.5) == Ok(42)
			##
			## expect F64.to_u32_try(-0.5) == Ok(0)
			##
			## expect F64.to_u32_try(-1.0) == Err(OutOfRange)
			## ```
			to_u32_try : F64 -> Try(U32, [OutOfRange])
			to_u32_try = |num| out_of_range_try(f64_to_u32_try_unsafe(num))

			## Convert an [F64] to a [U64]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^64. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F64.to_u64_wrap(42.5) == 42
			## ```
			to_u64_wrap : F64 -> U64

			## Convert an [F64] to a [U64], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or `-inf`.
			## The fractional part is truncated toward zero before the range check,
			## so a value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to `18446744073709551615` succeed; other
			## values return `Err(OutOfRange)`.
			## ```roc
			## expect F64.to_u64_try(42.5) == Ok(42)
			##
			## expect F64.to_u64_try(-0.5) == Ok(0)
			##
			## expect F64.to_u64_try(-1.0) == Err(OutOfRange)
			## ```
			to_u64_try : F64 -> Try(U64, [OutOfRange])
			to_u64_try = |num| out_of_range_try(f64_to_u64_try_unsafe(num))

			## Convert an [F64] to a [U128]. The fractional part is truncated
			## toward zero; the integer part wraps modulo 2^128. `NaN`, `inf`, and
			## `-inf` all return `0`.
			## ```roc
			## expect F64.to_u128_wrap(42.5) == 42
			## ```
			to_u128_wrap : F64 -> U128

			## Convert an [F64] to a [U128], returning `Err(OutOfRange)` if the
			## integer part does not fit, or if the value is `NaN`, `inf`, or `-inf`.
			## The fractional part is truncated toward zero before the range check,
			## so a value between `-1` and `0` has integer part `0` and succeeds.
			## Integer-part values from `0` to
			## `340282366920938463463374607431768211455` succeed; other values return
			## `Err(OutOfRange)`.
			## ```roc
			## expect F64.to_u128_try(42.5) == Ok(42)
			##
			## expect F64.to_u128_try(-0.5) == Ok(0)
			##
			## expect F64.to_u128_try(-1.0) == Err(OutOfRange)
			## ```
			to_u128_try : F64 -> Try(U128, [OutOfRange])
			to_u128_try = |num| out_of_range_try(f64_to_u128_try_unsafe(num))

			## Convert an [F64] to an [F32], narrowing the value. [F64] has more
			## precision and a wider range than [F32], so this conversion may
			## lose precision, and values that exceed the [F32] range overflow
			## to `inf` or `-inf`. `NaN`, `inf`, and `-inf` are preserved.
			## ```roc
			## expect F32.to_str(F64.to_f32_wrap(1.5)) == "1.5"
			## ```
			to_f32_wrap : F64 -> F32

			## Convert an [F64] to an [F32], returning `Err(OutOfRange)` if the
			## value's magnitude exceeds the [F32] range (which would otherwise
			## overflow to `inf` or `-inf`), or if the value is `NaN`. Values
			## that fit in an [F32] succeed, though precision may still be lost
			## due to [F32]'s smaller mantissa.
			## ```roc
			## expect F32.to_str(F64.to_f32_try(1.5).ok_or(0.0)) == "1.5"
			## ```
			to_f32_try : F64 -> Try(F32, [OutOfRange])
			to_f32_try = |num| out_of_range_try(f64_to_f32_try_unsafe(num))

			## No-op: leave an [F64] unchanged as an [F64].
			to_f64 : F64 -> F64
			to_f64 = |self| self

			## No-op: leave an [F64] unchanged as an [F64].
			to_f64_wrap : F64 -> F64
			to_f64_wrap = |self| self

			## Leave an [F64] unchanged as an [F64]. Always succeeds.
			to_f64_try : F64 -> Try(F64, _never_fails)
			to_f64_try = |self| Ok(self)

			## Encode an F64 using a format that provides encode_f64
			encode : F64, fmt -> Try(encoded, err)
				where [fmt.encode_f64 : fmt, F64 -> Try(encoded, err)]
			encode = |self, format| {
				format.encode_f64(self)
			}

			## Decode an F64 using a format that provides decode_f64
			decode : src, fmt -> (Try(F64, err), src)
				where [fmt.decode_f64 : fmt, src -> (Try(F64, err), src)]
			decode = |source, format| {
				Fmt : fmt
				Fmt.decode_f64(format, source)
			}
		}

		## A 128-bit SIMD vector of 16 unsigned 8-bit lanes.
		##
		## Lane `i` occupies bits `[i * 8, (i + 1) * 8)` of the vector, and the
		## byte-serialized form (used by [U8x16.load], [U8x16.store], and
		## [U8x16.to_list]) is little-endian with lane 0 first. Every operation
		## has one pinned meaning that is bit-identical on every target; the
		## compiler lowers each operation to the best instruction sequence for
		## the target CPU (SSE/AVX on x86-64, NEON on AArch64, simd128 on wasm).
		U8x16 :: [ProvidedByCompiler].{

			## Returns the [U8x16] with every lane `0`.
			## ```roc
			## expect U8x16.default() == U8x16.splat(0)
			## ```
			default : () -> U8x16
			default = || U8x16.splat(0)

			## Returns a [U8x16] with every lane set to the given [U8].
			##
			## Lowers to `vpbroadcastb` on x86-64, `dup` on AArch64 NEON, and
			## `i8x16.splat` on wasm.
			## ```roc
			## expect U8x16.splat(7).get_lane(15) == 7
			## ```
			splat : U8 -> U8x16

			## Build a [U8x16] from exactly 16 lane values, lane 0 first.
			## Returns `Err(WrongLength)` if the list's length is not 16.
			from_list : List(U8) -> Try(U8x16, [WrongLength])
			from_list = |lanes|
				if List.len(lanes) != 16 {
					Err(WrongLength)
				} else {
					var $vector = U8x16.default()
					var $i = 0.U64
					while $i < 16 {
						$vector = U8x16.with_lane($vector, $i, u8_list_get_unsafe(lanes, $i))
						$i = $i + 1
					}
					Ok($vector)
				}

			## The 16 lane values as a list, lane 0 first.
			## ```roc
			## expect U8x16.splat(9).to_list() == List.repeat(9.U8, 16)
			## ```
			to_list : U8x16 -> List(U8)
			to_list = |vector| {
				var $out = List.with_capacity(16)
				var $i = 0.U64
				while $i < 16 {
					$out = u8_list_append_unsafe($out, U8x16.get_lane(vector, $i))
					$i = $i + 1
				}
				$out
			}

			## Returns `Bool.True` if all 128 bits of the two vectors are equal.
			## (For a per-lane comparison producing a mask, see [U8x16.eq_lanes].)
			##
			## Lowers to `pxor` + `ptest` on x86-64, `cmeq` + `uminv` on AArch64
			## NEON, and `v128.xor` + `v128.any_true` on wasm.
			is_eq : U8x16, U8x16 -> Bool
			is_eq = |a, b| a.to_u128_bits() == b.to_u128_bits()

			## Feed a [U8x16] into a [Hasher].
			to_hash : U8x16, Hasher -> Hasher
			to_hash = |vector, hasher| Hasher.write_u128(hasher, vector.to_u128_bits())

			## Render the lanes for debugging, e.g. `U8x16(1, 2, 3, ...)`.
			to_inspect : U8x16 -> Str
			to_inspect = |vector| {
				var $out = "U8x16(".reserve(79)
				$out = Str.concat($out, U8.to_str(U8x16.get_lane(vector, 0)))
				var $i = 1.U64
				while $i < 16 {
					$out = Str.concat($out, ", ")
					$out = Str.concat($out, U8.to_str(U8x16.get_lane(vector, $i)))
					$i = $i + 1
				}
				Str.concat($out, ")")
			}

			## The vector's 128 bits as a [U128]. Lane `i` occupies bits
			## `[i * 8, (i + 1) * 8)`. Free at runtime—no instructions.
			to_u128_bits : U8x16 -> U128

			## Build a [U8x16] from 128 raw bits. Free at runtime—no
			## instructions.
			from_u128_bits : U128 -> U8x16

			## Reinterpret the same 128 bits as an [I8x16]. Free at runtime.
			to_i8x16_bits : U8x16 -> I8x16
			to_i8x16_bits = |vector| I8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U16x8]. Free at runtime.
			to_u16x8_bits : U8x16 -> U16x8
			to_u16x8_bits = |vector| U16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I16x8]. Free at runtime.
			to_i16x8_bits : U8x16 -> I16x8
			to_i16x8_bits = |vector| I16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U32x4]. Free at runtime.
			to_u32x4_bits : U8x16 -> U32x4
			to_u32x4_bits = |vector| U32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I32x4]. Free at runtime.
			to_i32x4_bits : U8x16 -> I32x4
			to_i32x4_bits = |vector| I32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U64x2]. Free at runtime.
			to_u64x2_bits : U8x16 -> U64x2
			to_u64x2_bits = |vector| U64x2.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I64x2]. Free at runtime.
			to_i64x2_bits : U8x16 -> I64x2
			to_i64x2_bits = |vector| I64x2.from_u128_bits(vector.to_u128_bits())

			## Add lane-wise, each lane wrapping mod 256.
			##
			## Lowers to `paddb` on x86-64, `add` (16×8-bit) on AArch64 NEON,
			## and `i8x16.add` on wasm.
			## ```roc
			## expect U8x16.splat(200).plus_wrap(U8x16.splat(100)).get_lane(0) == 44
			## ```
			plus_wrap : U8x16, U8x16 -> U8x16

			## Subtract lane-wise, each lane wrapping mod 256.
			##
			## Lowers to `psubb` on x86-64, `sub` (16×8-bit) on AArch64 NEON,
			## and `i8x16.sub` on wasm.
			minus_wrap : U8x16, U8x16 -> U8x16

			## Add lane-wise, each lane saturating at 255 instead of wrapping.
			##
			## Lowers to `paddusb` on x86-64, `uqadd` on AArch64 NEON, and
			## `i8x16.add_sat_u` on wasm.
			## ```roc
			## expect U8x16.splat(200).plus_saturated(U8x16.splat(100)).get_lane(0) == 255
			## ```
			plus_saturated : U8x16, U8x16 -> U8x16

			## Subtract lane-wise, each lane saturating at 0 instead of wrapping.
			##
			## Lowers to `psubusb` on x86-64, `uqsub` on AArch64 NEON, and
			## `i8x16.sub_sat_u` on wasm.
			minus_saturated : U8x16, U8x16 -> U8x16

			## The smaller of each pair of lanes.
			##
			## Lowers to `pminub` on x86-64, `umin` on AArch64 NEON, and
			## `i8x16.min_u` on wasm.
			min : U8x16, U8x16 -> U8x16

			## The larger of each pair of lanes.
			##
			## Lowers to `pmaxub` on x86-64, `umax` on AArch64 NEON, and
			## `i8x16.max_u` on wasm.
			max : U8x16, U8x16 -> U8x16

			## The absolute difference of each pair of lanes: `max - min`.
			## A core building block of PNG's Paeth filter and video codec
			## loop filters.
			##
			## Lowers to `psubusb` twice + `por` on x86-64 (no single
			## instruction), `uabd` on AArch64 NEON, and `i8x16.max_u` +
			## `i8x16.min_u` + `i8x16.sub` on wasm.
			abs_diff : U8x16, U8x16 -> U8x16

			## The rounding average of each pair of lanes: `(a + b + 1) >> 1`.
			## Used by chroma upsampling and intra prediction in image codecs.
			##
			## Lowers to `pavgb` on x86-64, `urhadd` on AArch64 NEON, and
			## `i8x16.avgr_u` on wasm.
			## ```roc
			## expect U8x16.splat(1).avg_rounded(U8x16.splat(2)).get_lane(0) == 2
			## ```
			avg_rounded : U8x16, U8x16 -> U8x16

			## Returns the bitwise AND of the two vectors' 128 bits.
			##
			## Lowers to `pand` on x86-64, `and` on AArch64 NEON, and
			## `v128.and` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect U8x16.splat(0b0000_1100).bitwise_and(U8x16.splat(0b0000_1010)) == U8x16.splat(0b0000_1000)
			## ```
			bitwise_and : U8x16, U8x16 -> U8x16

			## Returns the bitwise OR of the two vectors' 128 bits.
			##
			## Lowers to `por` on x86-64, `orr` on AArch64 NEON, and `v128.or`
			## on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect U8x16.splat(0b0000_1100).bitwise_or(U8x16.splat(0b0000_1010)) == U8x16.splat(0b0000_1110)
			## ```
			bitwise_or : U8x16, U8x16 -> U8x16

			## Returns the bitwise XOR of the two vectors' 128 bits.
			##
			## Lowers to `pxor` on x86-64, `eor` on AArch64 NEON, and
			## `v128.xor` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect U8x16.splat(0b0000_1100).bitwise_xor(U8x16.splat(0b0000_1010)) == U8x16.splat(0b0000_0110)
			## ```
			bitwise_xor : U8x16, U8x16 -> U8x16

			## Flips every one of the vector's 128 bits.
			##
			## Lowers to `pxor` with all-ones on x86-64, `mvn` on AArch64 NEON,
			## and `v128.not` on wasm.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b1111_1010 == 250
			## expect U8x16.splat(0b0000_0101).bitwise_not() == U8x16.splat(0b1111_1010)
			## ```
			bitwise_not : U8x16 -> U8x16

			## Bitwise select: for each of the 128 bits, take the bit from
			## `if_set` where this mask vector has a 1, and from `if_clear`
			## where it has a 0. Combined with the `_lanes` comparisons, this
			## is the branchless lane-wise `if`.
			##
			## Lowers to `pand`/`pandn`/`por` on x86-64, `bsl` on AArch64 NEON,
			## and `v128.bitselect` on wasm.
			## ```roc
			## # 0b0011_1100 == 60
			## # 0b0101_0101 == 85
			## # 0b0110_0110 == 102
			## # 0b0101_0110 == 86
			## expect U8x16.splat(0b0011_1100).bit_select(U8x16.splat(0b0101_0101), U8x16.splat(0b0110_0110)) == U8x16.splat(0b0101_0110)
			## ```
			bit_select : U8x16, U8x16, U8x16 -> U8x16

			## Compare lane-wise for equality: each result lane is 255 where
			## the lanes are equal and 0 where they differ.
			##
			## Lowers to `pcmpeqb` on x86-64, `cmeq` on AArch64 NEON, and
			## `i8x16.eq` on wasm.
			eq_lanes : U8x16, U8x16 -> U8x16

			## Compare lane-wise: each result lane is 255 where a's lane is
			## greater than b's (unsigned), else 0.
			##
			## x86-64 has no unsigned byte compare, so this lowers to
			## `pmaxub` + `pcmpeqb` + inversion (or a sign-bias + `pcmpgtb`);
			## AArch64 NEON `cmhi`; wasm `i8x16.gt_u`.
			gt_lanes : U8x16, U8x16 -> U8x16

			## Compare lane-wise: each result lane is 255 where a's lane is
			## less than b's (unsigned), else 0. See [U8x16.gt_lanes] for the
			## per-target lowerings.
			lt_lanes : U8x16, U8x16 -> U8x16
			lt_lanes = |a, b| U8x16.gt_lanes(b, a)

			## Compare lane-wise: each result lane is 255 where a's lane is
			## greater than or equal to b's (unsigned), else 0.
			##
			## Lowers to `pmaxub` + `pcmpeqb` on x86-64, `cmhs` on AArch64
			## NEON, and `i8x16.ge_u` on wasm.
			gte_lanes : U8x16, U8x16 -> U8x16

			## Compare lane-wise: each result lane is 255 where a's lane is
			## less than or equal to b's (unsigned), else 0. See
			## [U8x16.gte_lanes] for the per-target lowerings.
			lte_lanes : U8x16, U8x16 -> U8x16
			lte_lanes = |a, b| U8x16.gte_lanes(b, a)

			## One bit per lane (lane 0 in bit 0): 1 where the lane's most
			## significant bit is set. On the all-0/all-1 masks produced by the
			## `_lanes` comparisons, this packs the comparison results into a
			## [U16] for scalar decision-making (find-first-match scans, etc.).
			##
			## Lowers to `pmovmskb` on x86-64, a short `ushr`/`usra` narrowing
			## sequence on AArch64 NEON (no single instruction), and
			## `i8x16.bitmask` on wasm.
			## ```roc
			## # 0b1000_0000 == 128
			## # 0b0000_0000_0000_0010 == 2
			## expect U8x16.splat(0).with_lane(1, 0b1000_0000).to_bitmask() == 0b0000_0000_0000_0010
			##
			## # 0b1000_0000 == 128
			## # 0b1111_1111_1111_1111 == 65535
			## expect U8x16.splat(0b1000_0000).to_bitmask() == 0b1111_1111_1111_1111
			## ```
			to_bitmask : U8x16 -> U16

			## Returns `Bool.True` if any lane's most significant bit is set.
			## On comparison masks: "did any lane match?"
			any_lanes_set : U8x16 -> Bool
			any_lanes_set = |vector| U8x16.to_bitmask(vector) != 0

			## Returns `Bool.True` if every lane's most significant bit is set.
			## On comparison masks: "did all lanes match?"
			all_lanes_set : U8x16 -> Bool
			all_lanes_set = |vector| U8x16.to_bitmask(vector) == 65535

			## Shift every lane's bits left by the same count. The count is
			## taken modulo 8: shifting by 8 leaves every lane unchanged and
			## shifting by 9 shifts by 1, matching [U8.shl_wrap].
			##
			## x86-64 has no 8-bit lane shift, so this lowers to a 16-bit
			## `psllw` + `pand` mask, with the count masked to the lane width
			## first; AArch64 NEON `shl` takes the pre-masked count; wasm
			## `i8x16.shl` masks the count natively.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect U8x16.splat(0b0000_0101).shl_wrap(2) == U8x16.splat(0b0001_0100)
			##
			## # 0b0000_0001 == 1
			## expect U8x16.splat(0b0000_0001).shl_wrap(8) == U8x16.splat(0b0000_0001)
			## ```
			shl_wrap : U8x16, U8 -> U8x16

			## Shift every lane's bits right by the same count, filling with
			## zeros. The count is taken modulo 8. For unsigned lanes this
			## behaves the same as [U8x16.shr_zf_wrap].
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U8x16.splat(0b1010_0000).shr_wrap(3) == U8x16.splat(0b0001_0100)
			##
			## # 0b0010_0000 == 32
			## expect U8x16.splat(0b0010_0000).shr_wrap(8) == U8x16.splat(0b0010_0000)
			## ```
			shr_wrap : U8x16, U8 -> U8x16

			## Shift every lane's bits right by the same count, filling the
			## vacated high bits with zeros. The count is taken modulo 8:
			## shifting by 8 leaves every lane unchanged and shifting by 9
			## shifts by 1, matching [U8.shr_zf_wrap].
			##
			## Lowers to `psrlw` + `pand` on x86-64 (no 8-bit lane shift), with
			## the count masked to the lane width first; `ushr` on AArch64 NEON
			## takes the pre-masked count; `i8x16.shr_u` on wasm masks the count
			## natively.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U8x16.splat(0b1010_0000).shr_zf_wrap(3) == U8x16.splat(0b0001_0100)
			##
			## # 0b0010_0000 == 32
			## expect U8x16.splat(0b0010_0000).shr_zf_wrap(8) == U8x16.splat(0b0010_0000)
			## ```
			shr_zf_wrap : U8x16, U8 -> U8x16

			## The value of the lane at the given index. Crashes if the index
			## is 16 or greater. (Lane indices are expected to be compile-time
			## constants in practice.)
			##
			## Lowers to `pextrb` on x86-64, `umov` on AArch64 NEON, and
			## `i8x16.extract_lane_u` on wasm.
			get_lane : U8x16, U64 -> U8
			get_lane = |vector, index|
				if index >= 16 {
					crash "U8x16.get_lane: lane index out of range"
				} else {
					simd_u8x16_get_lane_unchecked(vector, index)
				}

			## Returns the vector with the lane at the given index replaced by
			## the given value. Crashes if the index is 16 or greater.
			##
			## Lowers to `pinsrb` on x86-64, `ins` on AArch64 NEON, and
			## `i8x16.replace_lane` on wasm.
			with_lane : U8x16, U64, U8 -> U8x16
			with_lane = |vector, index, value|
				if index >= 16 {
					crash "U8x16.with_lane: lane index out of range"
				} else {
					simd_u8x16_with_lane_unchecked(vector, index, value)
				}

			## Returns a vector with every lane set to the lane of this vector
			## at the given index. Crashes if the index is 16 or greater.
			##
			## Lowers to `pshufb` with a constant pattern on x86-64, `dup`
			## (lane form) on AArch64 NEON, and a constant `i8x16.shuffle` on
			## wasm.
			broadcast_lane : U8x16, U64 -> U8x16
			broadcast_lane = |vector, index| U8x16.splat(U8x16.get_lane(vector, index))

			## Interleave the low 8 lanes of the two vectors: result lanes are
			## `a0, b0, a1, b1, ...` up through `a7, b7`. With
			## [U8x16.interleave_hi], this is the building block of matrix
			## transposes and of widening pixel data.
			##
			## Lowers to `punpcklbw` on x86-64, `zip1` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_lo : U8x16, U8x16 -> U8x16

			## Interleave the high 8 lanes of the two vectors: result lanes are
			## `a8, b8, a9, b9, ...` up through `a15, b15`.
			##
			## Lowers to `punpckhbw` on x86-64, `zip2` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_hi : U8x16, U8x16 -> U8x16

			## The even-indexed lanes of a followed by the even-indexed lanes
			## of b—the deinterleaving inverse of the interleave operations,
			## used to split interleaved channel data apart.
			##
			## Lowers to `pshufb`-based shuffles on x86-64, `uzp1` on AArch64
			## NEON, and a constant `i8x16.shuffle` on wasm.
			even_lanes : U8x16, U8x16 -> U8x16

			## The odd-indexed lanes of a followed by the odd-indexed lanes of
			## b.
			##
			## Lowers to `pshufb`-based shuffles on x86-64, `uzp2` on AArch64
			## NEON, and a constant `i8x16.shuffle` on wasm.
			odd_lanes : U8x16, U8x16 -> U8x16

			## Returns the vector with its 16 lanes in reverse order.
			##
			## Lowers to `pshufb` with a constant pattern on x86-64, `rev64` +
			## `ext` on AArch64 NEON, and a constant `i8x16.shuffle` on wasm.
			reverse_lanes : U8x16 -> U8x16

			## Treat `lo` and `hi` as one 32-byte sequence (lo's bytes first)
			## and return 16 consecutive bytes of it starting at byte `count`.
			## `count` 0 returns `lo`; 16 returns `hi`. Crashes if `count` is
			## greater than 16. This is the sliding-window operation behind
			## filter kernels and overlapped LZ77 copies.
			##
			## A compile-time-constant count lowers to immediate `palignr` on
			## x86-64, `ext` on AArch64 NEON, and `i8x16.shuffle` on wasm.
			## Those instructions cannot take a runtime count; a dynamic count
			## uses bit shifts and combines on native targets, and an equivalent
			## spill plus dynamic 16-byte load on wasm.
			concat_shift_bytes : U8x16, U8x16, U8 -> U8x16
			concat_shift_bytes = |lo, hi, count|
				if count > 16 {
					crash "U8x16.concat_shift_bytes: count out of range"
				} else {
					simd_u8x16_concat_shift_bytes_unchecked(lo, hi, count)
				}

			## For each lane of `indices`: the lane of `table` it names, or 0
			## if the index is 16 or greater. This dynamic byte shuffle powers
			## palette lookups, nibble-table tricks, and byte rearrangement
			## with runtime patterns. Other libraries call this operation a
			## swizzle, a shuffle, or a permute.
			##
			## Lowers to `pshufb` plus a one-instruction fixup on x86-64
			## (`pshufb` alone wraps indices 16-127), `tbl` on AArch64 NEON,
			## and `i8x16.swizzle` on wasm—the out-of-range-to-zero
			## semantics here matches `tbl` and `swizzle` exactly.
			## ```roc
			## expect U8x16.splat(42).table_lookup(U8x16.splat(20)).get_lane(0) == 0
			## ```
			table_lookup : U8x16, U8x16 -> U8x16

			## Zero-extend the low 8 lanes into the 8 16-bit lanes of a
			## [U16x8]. With [U8x16.to_u16x8_hi], this is the widening step of
			## the widen-compute-narrow pattern most codec kernels use.
			##
			## Lowers to `pmovzxbw` on x86-64, `uxtl` on AArch64 NEON, and
			## `i16x8.extend_low_i8x16_u` on wasm.
			to_u16x8_lo : U8x16 -> U16x8

			## Zero-extend the high 8 lanes into the 8 16-bit lanes of a
			## [U16x8].
			##
			## Lowers to `punpckhbw` with zero on x86-64, `uxtl2` on AArch64
			## NEON, and `i16x8.extend_high_i8x16_u` on wasm.
			to_u16x8_hi : U8x16 -> U16x8

			## Add adjacent pairs of lanes into the 8 16-bit lanes of a
			## [U16x8]: result lane i is `lane(2i) + lane(2i+1)`. Used by
			## checksum and histogram accumulation.
			##
			## Lowers to `pmaddubsw` with a ones vector on x86-64, `uaddlp` on
			## AArch64 NEON, and `i16x8.extadd_pairwise_i8x16_u` on wasm.
			pairwise_plus_to_u16x8 : U8x16 -> U16x8

			## Multiply the low 8 lanes of the two vectors pairwise into the 8
			## 16-bit lanes of a [U16x8] (no overflow is possible).
			##
			## Lowers to `punpcklbw` + `pmullw` on x86-64 (no single
			## instruction), `umull` on AArch64 NEON, and
			## `i16x8.extmul_low_i8x16_u` on wasm.
			times_wide_lo : U8x16, U8x16 -> U16x8

			## Multiply the high 8 lanes of the two vectors pairwise into the
			## 8 16-bit lanes of a [U16x8].
			##
			## Lowers to `punpckhbw` + `pmullw` on x86-64, `umull2` on AArch64
			## NEON, and `i16x8.extmul_high_i8x16_u` on wasm.
			times_wide_hi : U8x16, U8x16 -> U16x8

			## Multiply each unsigned lane of this vector with the signed lane
			## of the [I8x16] at the same index, then add adjacent product
			## pairs into the 8 16-bit lanes of an [I16x8], saturating on
			## overflow: result lane i is
			## `saturate(u(2i) * s(2i) + u(2i+1) * s(2i+1))`. This is the
			## 8-tap-filter workhorse of convolution and color conversion
			## kernels.
			##
			## Lowers to `pmaddubsw` on x86-64 with SSSE3 (whose saturation
			## semantics this operation pins). Elsewhere it multiplies the
			## bytes widened to 16 bits (every product fits) and adds each
			## even product to the odd one after it with a saturating add.
			dot_pairs_saturated : U8x16, I8x16 -> I16x8

			## Sums of absolute differences: result lane 0 of the [U64x2] is
			## the sum of `|a_i - b_i|` for lanes 0-7, and result lane 1 is
			## the same for lanes 8-15. This is the encoder-search workhorse
			## (SAD-based block matching, PNG filter selection).
			##
			## Lowers to `psadbw` on x86-64 (whose output layout this
			## operation pins), a `uabdl`/`uadalp` sequence on AArch64 NEON,
			## and an emulated sequence on wasm (no single instruction).
			## ```roc
			## expect U8x16.splat(9).sums_of_abs_diffs(U8x16.splat(6)).get_lane(0) == 24
			## ```
			sums_of_abs_diffs : U8x16, U8x16 -> U64x2

			## The sum of all 16 lanes (at most 4080, so it always fits).
			##
			## Lowers to `psadbw` against zero + extract on x86-64, `uaddlv`
			## on AArch64 NEON, and pairwise-add chains on wasm.
			sum_lanes : U8x16 -> U32

			## Read 16 bytes starting at the given byte index, as lanes in
			## little-endian order. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`. Any alignment is fine.
			##
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm.
			load : List(U8), U64 -> Try(U8x16, [OutOfBounds])
			load = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u8x16_load_16_unchecked(bytes, index))
				}
			}

			## Write these 16 bytes into the list starting at the given byte
			## index (in place when the list is unique), little-endian.
			## Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			##
			## Lowers to `movdqu` (store form) on x86-64, `str` (Q register)
			## on AArch64, and `v128.store` on wasm.
			store : U8x16, List(U8), U64 -> Try(List(U8), [OutOfBounds])
			store = |vector, bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u8x16_store_16_unchecked(vector, bytes, index))
				}
			}

			## Append these 16 bytes (little-endian) to the end of the list.
			append_to : U8x16, List(U8) -> List(U8)

			## Iterate the list 16 bytes at a time: `chunks` yields one
			## [U8x16] per full 16 bytes, and `tail` is the fewer-than-16
			## leftover bytes. This is the streaming driver for chunked byte
			## processing.
			iter_list : List(U8) -> { chunks : Iter(U8x16), tail : List(U8) }
			iter_list = |bytes| {
				len = List.len(bytes)
				chunk_count = len / 16
				chunks = Iter.custom(
					0.U64,
					Ok(chunk_count),
					|start| {
						# 16 items starting at `start` fit when `start < len - 15`. That
						# limit depends only on the list, so a loop that reads repeatedly hoists
						# it and keeps just the one comparison of `start` against it. The
						# subtraction saturates, so a list shorter than that has a limit of
						# zero, which no index is below.
						if start < len.minus_saturated(15) {
							Ok((simd_u8x16_load_16_unchecked(bytes, start), start + 16))
						} else {
							Err(NoMore)
						}
					},
				)
				{ chunks, tail: List.drop_first(bytes, chunk_count * 16) }
			}
		}

		## A 128-bit SIMD vector of 16 signed 8-bit lanes (two's complement).
		##
		## Lane `i` occupies bits `[i * 8, (i + 1) * 8)` of the vector, and the
		## byte-serialized form (used by [I8x16.load], [I8x16.store], and
		## [I8x16.to_list]) is little-endian with lane 0 first. Every operation
		## has one pinned meaning that is bit-identical on every target; the
		## compiler lowers each operation to the best instruction sequence for
		## the target CPU (SSE/AVX on x86-64, NEON on AArch64, simd128 on wasm).
		I8x16 :: [ProvidedByCompiler].{

			## Returns the [I8x16] with every lane `0`.
			## ```roc
			## expect I8x16.default() == I8x16.splat(0)
			## ```
			default : () -> I8x16
			default = || I8x16.splat(0)

			## Returns an [I8x16] with every lane set to the given [I8].
			##
			## Lowers to `vpbroadcastb` on x86-64, `dup` on AArch64 NEON, and
			## `i8x16.splat` on wasm.
			## ```roc
			## expect I8x16.splat(7).get_lane(15) == 7
			## ```
			splat : I8 -> I8x16

			## Build an [I8x16] from exactly 16 lane values, lane 0 first.
			## Returns `Err(WrongLength)` if the list's length is not 16.
			from_list : List(I8) -> Try(I8x16, [WrongLength])
			from_list = |lanes|
				if List.len(lanes) != 16 {
					Err(WrongLength)
				} else {
					var $vector = I8x16.default()
					var $i = 0.U64
					while $i < 16 {
						$vector = I8x16.with_lane($vector, $i, list_get_unsafe(lanes, $i))
						$i = $i + 1
					}
					Ok($vector)
				}

			## The 16 lane values as a list, lane 0 first.
			## ```roc
			## expect I8x16.splat(9).to_list() == List.repeat(9.I8, 16)
			## ```
			to_list : I8x16 -> List(I8)
			to_list = |vector| {
				var $out = List.with_capacity(16)
				var $i = 0.U64
				while $i < 16 {
					$out = list_append_unsafe($out, I8x16.get_lane(vector, $i))
					$i = $i + 1
				}
				$out
			}

			## Returns `Bool.True` if all 128 bits of the two vectors are equal.
			## (For a per-lane comparison producing a mask, see [I8x16.eq_lanes].)
			##
			## Lowers to `pxor` + `ptest` on x86-64, `cmeq` + `uminv` on AArch64
			## NEON, and `v128.xor` + `v128.any_true` on wasm.
			is_eq : I8x16, I8x16 -> Bool
			is_eq = |a, b| a.to_u128_bits() == b.to_u128_bits()

			## Feed an [I8x16] into a [Hasher].
			to_hash : I8x16, Hasher -> Hasher
			to_hash = |vector, hasher| Hasher.write_u128(hasher, vector.to_u128_bits())

			## Render the lanes for debugging, e.g. `I8x16(1, 2, 3, ...)`.
			to_inspect : I8x16 -> Str
			to_inspect = |vector| {
				var $out = "I8x16(".reserve(95)
				$out = Str.concat($out, I8.to_str(I8x16.get_lane(vector, 0)))
				var $i = 1.U64
				while $i < 16 {
					$out = Str.concat($out, ", ")
					$out = Str.concat($out, I8.to_str(I8x16.get_lane(vector, $i)))
					$i = $i + 1
				}
				Str.concat($out, ")")
			}

			## The vector's 128 bits as a [U128]. Lane `i` occupies bits
			## `[i * 8, (i + 1) * 8)`. Free at runtime—no instructions.
			to_u128_bits : I8x16 -> U128

			## Build an [I8x16] from 128 raw bits. Free at runtime—no
			## instructions.
			from_u128_bits : U128 -> I8x16

			## Reinterpret the same 128 bits as a [U8x16]. Free at runtime.
			to_u8x16_bits : I8x16 -> U8x16
			to_u8x16_bits = |vector| U8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U16x8]. Free at runtime.
			to_u16x8_bits : I8x16 -> U16x8
			to_u16x8_bits = |vector| U16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I16x8]. Free at runtime.
			to_i16x8_bits : I8x16 -> I16x8
			to_i16x8_bits = |vector| I16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U32x4]. Free at runtime.
			to_u32x4_bits : I8x16 -> U32x4
			to_u32x4_bits = |vector| U32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I32x4]. Free at runtime.
			to_i32x4_bits : I8x16 -> I32x4
			to_i32x4_bits = |vector| I32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U64x2]. Free at runtime.
			to_u64x2_bits : I8x16 -> U64x2
			to_u64x2_bits = |vector| U64x2.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I64x2]. Free at runtime.
			to_i64x2_bits : I8x16 -> I64x2
			to_i64x2_bits = |vector| I64x2.from_u128_bits(vector.to_u128_bits())

			## Add lane-wise, each lane wrapping mod 256 (two's complement).
			##
			## Lowers to `paddb` on x86-64, `add` (16×8-bit) on AArch64 NEON,
			## and `i8x16.add` on wasm.
			## ```roc
			## expect I8x16.splat(127).plus_wrap(I8x16.splat(1)).get_lane(0) == -128
			## ```
			plus_wrap : I8x16, I8x16 -> I8x16

			## Subtract lane-wise, each lane wrapping mod 256 (two's complement).
			##
			## Lowers to `psubb` on x86-64, `sub` (16×8-bit) on AArch64 NEON,
			## and `i8x16.sub` on wasm.
			minus_wrap : I8x16, I8x16 -> I8x16

			## Add lane-wise, each lane saturating within the signed range
			## -128 to 127 instead of wrapping.
			##
			## Lowers to `paddsb` on x86-64, `sqadd` on AArch64 NEON, and
			## `i8x16.add_sat_s` on wasm.
			## ```roc
			## expect I8x16.splat(100).plus_saturated(I8x16.splat(100)).get_lane(0) == 127
			## ```
			plus_saturated : I8x16, I8x16 -> I8x16

			## Subtract lane-wise, each lane saturating within the signed range
			## -128 to 127 instead of wrapping.
			##
			## Lowers to `psubsb` on x86-64, `sqsub` on AArch64 NEON, and
			## `i8x16.sub_sat_s` on wasm.
			minus_saturated : I8x16, I8x16 -> I8x16

			## Negate each lane, wrapping mod 256. The lane holding -128 negates
			## to itself (-128), since +128 is not representable.
			##
			## Lowers to `psubb` from zero on x86-64, `neg` on AArch64 NEON, and
			## `i8x16.neg` on wasm.
			## ```roc
			## expect I8x16.splat(5).negate_wrap().get_lane(0) == -5
			## ```
			negate_wrap : I8x16 -> I8x16

			## The absolute value of each lane. The lane holding -128 has no
			## representable positive absolute value, so it wraps back to -128.
			##
			## Lowers to `pabsb` on x86-64, `abs` on AArch64 NEON, and
			## `i8x16.abs` on wasm.
			## ```roc
			## expect I8x16.splat(-5).abs_wrap().get_lane(0) == 5
			## ```
			abs_wrap : I8x16 -> I8x16

			## The smaller of each pair of lanes (signed).
			##
			## Lowers to `pminsb` (SSE4.1) on x86-64, `smin` on AArch64 NEON,
			## and `i8x16.min_s` on wasm.
			## ```roc
			## expect I8x16.splat(-3).min(I8x16.splat(2)).get_lane(0) == -3
			## ```
			min : I8x16, I8x16 -> I8x16

			## The larger of each pair of lanes (signed).
			##
			## Lowers to `pmaxsb` (SSE4.1) on x86-64, `smax` on AArch64 NEON,
			## and `i8x16.max_s` on wasm.
			max : I8x16, I8x16 -> I8x16

			## Returns the bitwise AND of the two vectors' 128 bits.
			##
			## Lowers to `pand` on x86-64, `and` on AArch64 NEON, and
			## `v128.and` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect I8x16.splat(0b0000_1100).bitwise_and(I8x16.splat(0b0000_1010)) == I8x16.splat(0b0000_1000)
			##
			## # -8 == 0b1111_1000
			## # 0b0001_1111 == 31
			## # 0b0001_1000 == 24
			## expect I8x16.splat(-8).bitwise_and(I8x16.splat(0b0001_1111)) == I8x16.splat(0b0001_1000)
			## ```
			bitwise_and : I8x16, I8x16 -> I8x16

			## Returns the bitwise OR of the two vectors' 128 bits.
			##
			## Lowers to `por` on x86-64, `orr` on AArch64 NEON, and `v128.or`
			## on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect I8x16.splat(0b0000_1100).bitwise_or(I8x16.splat(0b0000_1010)) == I8x16.splat(0b0000_1110)
			##
			## # -8 == 0b1111_1000
			## # 0b0000_0101 == 5
			## # -3 == 0b1111_1101
			## expect I8x16.splat(-8).bitwise_or(I8x16.splat(0b0000_0101)) == I8x16.splat(-3)
			## ```
			bitwise_or : I8x16, I8x16 -> I8x16

			## Returns the bitwise XOR of the two vectors' 128 bits.
			##
			## Lowers to `pxor` on x86-64, `eor` on AArch64 NEON, and
			## `v128.xor` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect I8x16.splat(0b0000_1100).bitwise_xor(I8x16.splat(0b0000_1010)) == I8x16.splat(0b0000_0110)
			##
			## # -1 == 0b1111_1111
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1010
			## expect I8x16.splat(-1).bitwise_xor(I8x16.splat(0b0000_0101)) == I8x16.splat(-6)
			## ```
			bitwise_xor : I8x16, I8x16 -> I8x16

			## Flips every one of the vector's 128 bits.
			##
			## Lowers to `pxor` with all-ones on x86-64, `mvn` on AArch64 NEON,
			## and `v128.not` on wasm.
			## ```roc
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1010
			## expect I8x16.splat(0b0000_0101).bitwise_not() == I8x16.splat(-6)
			## ```
			bitwise_not : I8x16 -> I8x16

			## Bitwise select: for each of the 128 bits, take the bit from
			## `if_set` where this mask vector has a 1, and from `if_clear`
			## where it has a 0. Combined with the `_lanes` comparisons, this
			## is the branchless lane-wise `if`.
			##
			## Lowers to `pand`/`pandn`/`por` on x86-64, `bsl` on AArch64 NEON,
			## and `v128.bitselect` on wasm.
			## ```roc
			## # 0b0011_1100 == 60
			## # 0b0101_0101 == 85
			## # 0b0110_0110 == 102
			## # 0b0101_0110 == 86
			## expect I8x16.splat(0b0011_1100).bit_select(I8x16.splat(0b0101_0101), I8x16.splat(0b0110_0110)) == I8x16.splat(0b0101_0110)
			## ```
			bit_select : I8x16, I8x16, I8x16 -> I8x16

			## Compare lane-wise for equality: each result lane is -1 (all bits
			## set) where the lanes are equal and 0 where they differ.
			##
			## Lowers to `pcmpeqb` on x86-64, `cmeq` on AArch64 NEON, and
			## `i8x16.eq` on wasm.
			eq_lanes : I8x16, I8x16 -> I8x16

			## Compare lane-wise: each result lane is -1 (all bits set) where a's
			## lane is greater than b's (signed), else 0.
			##
			## Lowers to `pcmpgtb` on x86-64, `cmgt` on AArch64 NEON, and
			## `i8x16.gt_s` on wasm.
			## ```roc
			## expect I8x16.splat(1).gt_lanes(I8x16.splat(-1)).get_lane(0) == -1
			## ```
			gt_lanes : I8x16, I8x16 -> I8x16

			## Compare lane-wise: each result lane is -1 (all bits set) where a's
			## lane is less than b's (signed), else 0. See [I8x16.gt_lanes] for
			## the per-target lowerings.
			lt_lanes : I8x16, I8x16 -> I8x16
			lt_lanes = |a, b| I8x16.gt_lanes(b, a)

			## Compare lane-wise: each result lane is -1 (all bits set) where a's
			## lane is greater than or equal to b's (signed), else 0.
			##
			## Lowers to `pcmpgtb` + `pcmpeqb` + `por` on x86-64, `cmge` on
			## AArch64 NEON, and `i8x16.ge_s` on wasm.
			gte_lanes : I8x16, I8x16 -> I8x16

			## Compare lane-wise: each result lane is -1 (all bits set) where a's
			## lane is less than or equal to b's (signed), else 0. See
			## [I8x16.gte_lanes] for the per-target lowerings.
			lte_lanes : I8x16, I8x16 -> I8x16
			lte_lanes = |a, b| I8x16.gte_lanes(b, a)

			## One bit per lane (lane 0 in bit 0): 1 where the lane's most
			## significant bit is set. On the all-0/all-1 masks produced by the
			## `_lanes` comparisons, this packs the comparison results into a
			## [U16] for scalar decision-making (find-first-match scans, etc.).
			##
			## Lowers to `pmovmskb` on x86-64, a short `ushr`/`usra` narrowing
			## sequence on AArch64 NEON (no single instruction), and
			## `i8x16.bitmask` on wasm.
			## ```roc
			## # -1 == 0b1111_1111
			## # 0b0000_0000_0000_0010 == 2
			## expect I8x16.splat(0).with_lane(1, -1).to_bitmask() == 0b0000_0000_0000_0010
			##
			## # -1 == 0b1111_1111
			## # 0b1111_1111_1111_1111 == 65535
			## expect I8x16.splat(-1).to_bitmask() == 0b1111_1111_1111_1111
			## ```
			to_bitmask : I8x16 -> U16

			## Returns `Bool.True` if any lane's most significant bit is set.
			## On comparison masks: "did any lane match?"
			any_lanes_set : I8x16 -> Bool
			any_lanes_set = |vector| I8x16.to_bitmask(vector) != 0

			## Returns `Bool.True` if every lane's most significant bit is set.
			## On comparison masks: "did all lanes match?"
			all_lanes_set : I8x16 -> Bool
			all_lanes_set = |vector| I8x16.to_bitmask(vector) == 65535

			## Shift every lane's bits left by the same count. The count is
			## taken modulo 8: shifting by 8 leaves every lane unchanged and
			## shifting by 9 shifts by 1, matching [I8.shl_wrap].
			##
			## x86-64 has no 8-bit lane shift, so this lowers to a 16-bit
			## `psllw` + `pand` mask, with the count masked to the lane width
			## first; AArch64 NEON `shl` takes the pre-masked count; wasm
			## `i8x16.shl` masks the count natively.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect I8x16.splat(0b0000_0101).shl_wrap(2) == I8x16.splat(0b0001_0100)
			##
			## # 0b0000_0001 == 1
			## expect I8x16.splat(0b0000_0001).shl_wrap(8) == I8x16.splat(0b0000_0001)
			## ```
			shl_wrap : I8x16, U8 -> I8x16

			## Shift every lane's bits right by the same count, filling the
			## vacated high bits with zeros. The count is taken modulo 8:
			## shifting by 8 leaves every lane unchanged and shifting by 9
			## shifts by 1, matching [I8.shr_zf_wrap].
			##
			## Lowers to `psrlw` + `pand` on x86-64 (no 8-bit lane shift), with
			## the count masked to the lane width first; `ushr` on AArch64 NEON
			## takes the pre-masked count; `i8x16.shr_u` on wasm masks the count
			## natively.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I8x16.splat(0b0101_0000).shr_zf_wrap(3) == I8x16.splat(0b0000_1010)
			##
			## # -1 == 0b1111_1111
			## # 0b0000_1111 == 15
			## expect I8x16.splat(-1).shr_zf_wrap(4) == I8x16.splat(0b0000_1111)
			##
			## # 0b0010_0000 == 32
			## expect I8x16.splat(0b0010_0000).shr_zf_wrap(8) == I8x16.splat(0b0010_0000)
			## ```
			shr_zf_wrap : I8x16, U8 -> I8x16

			## Shift every lane's bits right by the same count, replicating the
			## sign bit into the vacated high bits. The count is taken modulo 8:
			## shifting by 8 leaves every lane unchanged and shifting by 9
			## shifts by 1, matching [I8.shr_wrap].
			##
			## Lowers to `psraw` + a mask sequence on x86-64 (no 8-bit lane
			## shift), with the count masked to the lane width first; `sshr` on
			## AArch64 NEON takes the pre-masked count; `i8x16.shr_s` on wasm
			## masks the count natively.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I8x16.splat(0b0101_0000).shr_wrap(3) == I8x16.splat(0b0000_1010)
			##
			## # -32 == 0b1110_0000
			## # -8 == 0b1111_1000
			## expect I8x16.splat(-32).shr_wrap(2) == I8x16.splat(-8)
			##
			## # 0b0010_0000 == 32
			## expect I8x16.splat(0b0010_0000).shr_wrap(8) == I8x16.splat(0b0010_0000)
			## ```
			shr_wrap : I8x16, U8 -> I8x16

			## The value of the lane at the given index. Crashes if the index
			## is 16 or greater. (Lane indices are expected to be compile-time
			## constants in practice.)
			##
			## Lowers to `pextrb` on x86-64, `smov` on AArch64 NEON, and
			## `i8x16.extract_lane_s` on wasm.
			get_lane : I8x16, U64 -> I8
			get_lane = |vector, index|
				if index >= 16 {
					crash "I8x16.get_lane: lane index out of range"
				} else {
					simd_i8x16_get_lane_unchecked(vector, index)
				}

			## Returns the vector with the lane at the given index replaced by
			## the given value. Crashes if the index is 16 or greater.
			##
			## Lowers to `pinsrb` on x86-64, `ins` on AArch64 NEON, and
			## `i8x16.replace_lane` on wasm.
			with_lane : I8x16, U64, I8 -> I8x16
			with_lane = |vector, index, value|
				if index >= 16 {
					crash "I8x16.with_lane: lane index out of range"
				} else {
					simd_i8x16_with_lane_unchecked(vector, index, value)
				}

			## Returns a vector with every lane set to the lane of this vector
			## at the given index. Crashes if the index is 16 or greater.
			##
			## Lowers to `pshufb` with a constant pattern on x86-64, `dup`
			## (lane form) on AArch64 NEON, and a constant `i8x16.shuffle` on
			## wasm.
			broadcast_lane : I8x16, U64 -> I8x16
			broadcast_lane = |vector, index| I8x16.splat(I8x16.get_lane(vector, index))

			## Interleave the low 8 lanes of the two vectors: result lanes are
			## `a0, b0, a1, b1, ...` up through `a7, b7`. With
			## [I8x16.interleave_hi], this is the building block of matrix
			## transposes and of widening pixel data.
			##
			## Lowers to `punpcklbw` on x86-64, `zip1` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_lo : I8x16, I8x16 -> I8x16

			## Interleave the high 8 lanes of the two vectors: result lanes are
			## `a8, b8, a9, b9, ...` up through `a15, b15`.
			##
			## Lowers to `punpckhbw` on x86-64, `zip2` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_hi : I8x16, I8x16 -> I8x16

			## The even-indexed lanes of a followed by the even-indexed lanes
			## of b—the deinterleaving inverse of the interleave operations,
			## used to split interleaved channel data apart.
			##
			## Lowers to `pshufb`-based shuffles on x86-64, `uzp1` on AArch64
			## NEON, and a constant `i8x16.shuffle` on wasm.
			even_lanes : I8x16, I8x16 -> I8x16

			## The odd-indexed lanes of a followed by the odd-indexed lanes of
			## b.
			##
			## Lowers to `pshufb`-based shuffles on x86-64, `uzp2` on AArch64
			## NEON, and a constant `i8x16.shuffle` on wasm.
			odd_lanes : I8x16, I8x16 -> I8x16

			## Returns the vector with its 16 lanes in reverse order.
			##
			## Lowers to `pshufb` with a constant pattern on x86-64, `rev64` +
			## `ext` on AArch64 NEON, and a constant `i8x16.shuffle` on wasm.
			reverse_lanes : I8x16 -> I8x16

			## Sign-extend the low 8 lanes into the 8 16-bit lanes of an
			## [I16x8]. With [I8x16.to_i16x8_hi], this is the widening step of
			## the widen-compute-narrow pattern most codec kernels use.
			##
			## Lowers to `pmovsxbw` (SSE4.1) on x86-64, `sxtl` on AArch64 NEON,
			## and `i16x8.extend_low_i8x16_s` on wasm.
			to_i16x8_lo : I8x16 -> I16x8

			## Sign-extend the high 8 lanes into the 8 16-bit lanes of an
			## [I16x8].
			##
			## Lowers to `pmovsxbw` of the high half on x86-64, `sxtl2` on
			## AArch64 NEON, and `i16x8.extend_high_i8x16_s` on wasm.
			to_i16x8_hi : I8x16 -> I16x8

			## Add adjacent pairs of lanes into the 8 16-bit lanes of an
			## [I16x8]: result lane i is `lane(2i) + lane(2i+1)` (signed, always
			## in range). Used by checksum and histogram accumulation.
			##
			## Lowers to an emulated sequence on x86-64 (no single instruction),
			## `saddlp` on AArch64 NEON, and `i16x8.extadd_pairwise_i8x16_s` on
			## wasm.
			pairwise_plus_to_i16x8 : I8x16 -> I16x8

			## Multiply the low 8 lanes of the two vectors pairwise (signed)
			## into the 8 16-bit lanes of an [I16x8] (no overflow is possible).
			##
			## Lowers to `pmovsxbw` + `pmullw` on x86-64 (no single
			## instruction), `smull` on AArch64 NEON, and
			## `i16x8.extmul_low_i8x16_s` on wasm.
			times_wide_lo : I8x16, I8x16 -> I16x8

			## Multiply the high 8 lanes of the two vectors pairwise (signed)
			## into the 8 16-bit lanes of an [I16x8].
			##
			## Lowers to `pmovsxbw` + `pmullw` on x86-64 (no single
			## instruction), `smull2` on AArch64 NEON, and
			## `i16x8.extmul_high_i8x16_s` on wasm.
			times_wide_hi : I8x16, I8x16 -> I16x8

			## The sum of all 16 lanes (signed, in the range -2048 to 2032, so
			## it always fits).
			##
			## Lowers to an emulated sequence on x86-64, `saddlv` on AArch64
			## NEON, and pairwise-add chains on wasm.
			## ```roc
			## expect I8x16.splat(1).sum_lanes() == 16
			## ```
			sum_lanes : I8x16 -> I32

			## Read 16 bytes starting at the given byte index, as lanes in
			## little-endian order. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`. Any alignment is fine.
			##
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm.
			load : List(U8), U64 -> Try(I8x16, [OutOfBounds])
			load = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_i8x16_load_16_unchecked(bytes, index))
				}
			}

			## Write these 16 bytes into the list starting at the given byte
			## index (in place when the list is unique), little-endian.
			## Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			##
			## Lowers to `movdqu` (store form) on x86-64, `str` (Q register)
			## on AArch64, and `v128.store` on wasm.
			store : I8x16, List(U8), U64 -> Try(List(U8), [OutOfBounds])
			store = |vector, bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_i8x16_store_16_unchecked(vector, bytes, index))
				}
			}

			## Append these 16 bytes (little-endian) to the end of the list.
			append_to : I8x16, List(U8) -> List(U8)

		}

		## A 128-bit SIMD vector of 8 unsigned 16-bit lanes.
		##
		## Lane `i` occupies bits `[i * 16, (i + 1) * 16)` of the vector, and
		## the byte-serialized form (used by [U16x8.load] and [U16x8.store]) is
		## little-endian: lane 0 first, each lane's two bytes least-significant
		## first. Every operation has one pinned meaning that is bit-identical
		## on every target; the compiler lowers each operation to the best
		## instruction sequence for the target CPU (SSE/AVX on x86-64, NEON on
		## AArch64, simd128 on wasm).
		U16x8 :: [ProvidedByCompiler].{

			## Returns the [U16x8] with every lane `0`.
			## ```roc
			## expect U16x8.default() == U16x8.splat(0)
			## ```
			default : () -> U16x8
			default = || U16x8.splat(0)

			## Returns a [U16x8] with every lane set to the given [U16].
			##
			## Lowers to `vpbroadcastw` on x86-64, `dup` on AArch64 NEON, and
			## `i16x8.splat` on wasm.
			## ```roc
			## expect U16x8.splat(7).get_lane(7) == 7
			## ```
			splat : U16 -> U16x8

			## Build a [U16x8] from exactly 8 lane values, lane 0 first.
			## Returns `Err(WrongLength)` if the list's length is not 8.
			from_list : List(U16) -> Try(U16x8, [WrongLength])
			from_list = |lanes|
				if List.len(lanes) != 8 {
					Err(WrongLength)
				} else {
					var $vector = U16x8.default()
					var $i = 0.U64
					while $i < 8 {
						$vector = U16x8.with_lane($vector, $i, list_get_unsafe(lanes, $i))
						$i = $i + 1
					}
					Ok($vector)
				}

			## The 8 lane values as a list, lane 0 first.
			## ```roc
			## expect U16x8.splat(9).to_list() == List.repeat(9.U16, 8)
			## ```
			to_list : U16x8 -> List(U16)
			to_list = |vector| {
				var $out = List.with_capacity(8)
				var $i = 0.U64
				while $i < 8 {
					$out = list_append_unsafe($out, U16x8.get_lane(vector, $i))
					$i = $i + 1
				}
				$out
			}

			## Returns `Bool.True` if all 128 bits of the two vectors are equal.
			## (For a per-lane comparison producing a mask, see [U16x8.eq_lanes].)
			##
			## Lowers to `pxor` + `ptest` on x86-64, `cmeq` + `uminv` on AArch64
			## NEON, and `v128.xor` + `v128.any_true` on wasm.
			is_eq : U16x8, U16x8 -> Bool
			is_eq = |a, b| a.to_u128_bits() == b.to_u128_bits()

			## Feed a [U16x8] into a [Hasher].
			to_hash : U16x8, Hasher -> Hasher
			to_hash = |vector, hasher| Hasher.write_u128(hasher, vector.to_u128_bits())

			## Render the lanes for debugging, e.g. `U16x8(1, 2, 3, ...)`.
			to_inspect : U16x8 -> Str
			to_inspect = |vector| {
				var $out = "U16x8(".reserve(55)
				$out = Str.concat($out, U16.to_str(U16x8.get_lane(vector, 0)))
				var $i = 1.U64
				while $i < 8 {
					$out = Str.concat($out, ", ")
					$out = Str.concat($out, U16.to_str(U16x8.get_lane(vector, $i)))
					$i = $i + 1
				}
				Str.concat($out, ")")
			}

			## The vector's 128 bits as a [U128]. Lane `i` occupies bits
			## `[i * 16, (i + 1) * 16)`. Free at runtime—no instructions.
			to_u128_bits : U16x8 -> U128

			## Build a [U16x8] from 128 raw bits. Free at runtime—no
			## instructions.
			from_u128_bits : U128 -> U16x8

			## Reinterpret the same 128 bits as a [U8x16]. Free at runtime.
			to_u8x16_bits : U16x8 -> U8x16
			to_u8x16_bits = |vector| U8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I8x16]. Free at runtime.
			to_i8x16_bits : U16x8 -> I8x16
			to_i8x16_bits = |vector| I8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I16x8]. Free at runtime.
			to_i16x8_bits : U16x8 -> I16x8
			to_i16x8_bits = |vector| I16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U32x4]. Free at runtime.
			to_u32x4_bits : U16x8 -> U32x4
			to_u32x4_bits = |vector| U32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I32x4]. Free at runtime.
			to_i32x4_bits : U16x8 -> I32x4
			to_i32x4_bits = |vector| I32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U64x2]. Free at runtime.
			to_u64x2_bits : U16x8 -> U64x2
			to_u64x2_bits = |vector| U64x2.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I64x2]. Free at runtime.
			to_i64x2_bits : U16x8 -> I64x2
			to_i64x2_bits = |vector| I64x2.from_u128_bits(vector.to_u128_bits())

			## Add lane-wise, each lane wrapping mod 65536.
			##
			## Lowers to `paddw` on x86-64, `add` (8×16-bit) on AArch64 NEON,
			## and `i16x8.add` on wasm.
			## ```roc
			## expect U16x8.splat(60000).plus_wrap(U16x8.splat(10000)).get_lane(0) == 4464
			## ```
			plus_wrap : U16x8, U16x8 -> U16x8

			## Subtract lane-wise, each lane wrapping mod 65536.
			##
			## Lowers to `psubw` on x86-64, `sub` (8×16-bit) on AArch64 NEON,
			## and `i16x8.sub` on wasm.
			minus_wrap : U16x8, U16x8 -> U16x8

			## Add lane-wise, each lane saturating at 65535 instead of wrapping.
			##
			## Lowers to `paddusw` on x86-64, `uqadd` on AArch64 NEON, and
			## `i16x8.add_sat_u` on wasm.
			## ```roc
			## expect U16x8.splat(60000).plus_saturated(U16x8.splat(10000)).get_lane(0) == 65535
			## ```
			plus_saturated : U16x8, U16x8 -> U16x8

			## Subtract lane-wise, each lane saturating at 0 instead of wrapping.
			##
			## Lowers to `psubusw` on x86-64, `uqsub` on AArch64 NEON, and
			## `i16x8.sub_sat_u` on wasm.
			minus_saturated : U16x8, U16x8 -> U16x8

			## The smaller of each pair of lanes.
			##
			## Lowers to `pminuw` (SSE4.1) on x86-64, `umin` on AArch64 NEON,
			## and `i16x8.min_u` on wasm.
			min : U16x8, U16x8 -> U16x8

			## The larger of each pair of lanes.
			##
			## Lowers to `pmaxuw` (SSE4.1) on x86-64, `umax` on AArch64 NEON,
			## and `i16x8.max_u` on wasm.
			max : U16x8, U16x8 -> U16x8

			## The absolute difference of each pair of lanes: `max - min`.
			##
			## Lowers to `psubusw` twice + `por` on x86-64 (no single
			## instruction), `uabd` on AArch64 NEON, and `i16x8.max_u` +
			## `i16x8.min_u` + `i16x8.sub` on wasm.
			abs_diff : U16x8, U16x8 -> U16x8

			## The rounding average of each pair of lanes: `(a + b + 1) >> 1`.
			##
			## Lowers to `pavgw` on x86-64, `urhadd` on AArch64 NEON, and
			## `i16x8.avgr_u` on wasm.
			## ```roc
			## expect U16x8.splat(10).avg_rounded(U16x8.splat(15)).get_lane(0) == 13
			## ```
			avg_rounded : U16x8, U16x8 -> U16x8

			## Multiply lane-wise, each lane wrapping mod 65536.
			##
			## Lowers to `pmullw` on x86-64, `mul` on AArch64 NEON, and
			## `i16x8.mul` on wasm.
			## ```roc
			## expect U16x8.splat(1000).times_wrap(U16x8.splat(1000)).get_lane(0) == 16960
			## ```
			times_wrap : U16x8, U16x8 -> U16x8

			## The high 16 bits of each lane-wise product: `(a * b) >> 16`.
			##
			## Lowers to `pmulhuw` on x86-64, a `umull` + `shrn` sequence on
			## AArch64 NEON (no single instruction), and an emulated sequence on
			## wasm (no single instruction).
			## ```roc
			## expect U16x8.splat(1000).times_high(U16x8.splat(1000)).get_lane(0) == 15
			## ```
			times_high : U16x8, U16x8 -> U16x8

			## Returns the bitwise AND of the two vectors' 128 bits.
			##
			## Lowers to `pand` on x86-64, `and` on AArch64 NEON, and
			## `v128.and` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect U16x8.splat(0b0000_1100).bitwise_and(U16x8.splat(0b0000_1010)) == U16x8.splat(0b0000_1000)
			## ```
			bitwise_and : U16x8, U16x8 -> U16x8

			## Returns the bitwise OR of the two vectors' 128 bits.
			##
			## Lowers to `por` on x86-64, `orr` on AArch64 NEON, and `v128.or`
			## on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect U16x8.splat(0b0000_1100).bitwise_or(U16x8.splat(0b0000_1010)) == U16x8.splat(0b0000_1110)
			## ```
			bitwise_or : U16x8, U16x8 -> U16x8

			## Returns the bitwise XOR of the two vectors' 128 bits.
			##
			## Lowers to `pxor` on x86-64, `eor` on AArch64 NEON, and
			## `v128.xor` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect U16x8.splat(0b0000_1100).bitwise_xor(U16x8.splat(0b0000_1010)) == U16x8.splat(0b0000_0110)
			## ```
			bitwise_xor : U16x8, U16x8 -> U16x8

			## Flips every one of the vector's 128 bits.
			##
			## Lowers to `pxor` with all-ones on x86-64, `mvn` on AArch64 NEON,
			## and `v128.not` on wasm.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b1111_1111_1111_1010 == 65530
			## expect U16x8.splat(0b0000_0101).bitwise_not() == U16x8.splat(0b1111_1111_1111_1010)
			## ```
			bitwise_not : U16x8 -> U16x8

			## Bitwise select: for each of the 128 bits, take the bit from
			## `if_set` where this mask vector has a 1, and from `if_clear`
			## where it has a 0. Combined with the `_lanes` comparisons, this
			## is the branchless lane-wise `if`.
			##
			## Lowers to `pand`/`pandn`/`por` on x86-64, `bsl` on AArch64 NEON,
			## and `v128.bitselect` on wasm.
			## ```roc
			## # 0b0011_1100 == 60
			## # 0b0101_0101 == 85
			## # 0b0110_0110 == 102
			## # 0b0101_0110 == 86
			## expect U16x8.splat(0b0011_1100).bit_select(U16x8.splat(0b0101_0101), U16x8.splat(0b0110_0110)) == U16x8.splat(0b0101_0110)
			## ```
			bit_select : U16x8, U16x8, U16x8 -> U16x8

			## Compare lane-wise for equality: each result lane is 65535 where
			## the lanes are equal and 0 where they differ.
			##
			## Lowers to `pcmpeqw` on x86-64, `cmeq` on AArch64 NEON, and
			## `i16x8.eq` on wasm.
			eq_lanes : U16x8, U16x8 -> U16x8

			## Compare lane-wise: each result lane is 65535 where a's lane is
			## greater than b's (unsigned), else 0.
			##
			## x86-64 has no unsigned 16-bit compare, so this lowers to
			## `pmaxuw` + `pcmpeqw` + inversion (or a sign-bias + `pcmpgtw`);
			## AArch64 NEON `cmhi`; wasm `i16x8.gt_u`.
			gt_lanes : U16x8, U16x8 -> U16x8

			## Compare lane-wise: each result lane is 65535 where a's lane is
			## less than b's (unsigned), else 0. See [U16x8.gt_lanes] for the
			## per-target lowerings.
			lt_lanes : U16x8, U16x8 -> U16x8
			lt_lanes = |a, b| U16x8.gt_lanes(b, a)

			## Compare lane-wise: each result lane is 65535 where a's lane is
			## greater than or equal to b's (unsigned), else 0.
			##
			## Lowers to `pmaxuw` + `pcmpeqw` on x86-64, `cmhs` on AArch64
			## NEON, and `i16x8.ge_u` on wasm.
			gte_lanes : U16x8, U16x8 -> U16x8

			## Compare lane-wise: each result lane is 65535 where a's lane is
			## less than or equal to b's (unsigned), else 0. See
			## [U16x8.gte_lanes] for the per-target lowerings.
			lte_lanes : U16x8, U16x8 -> U16x8
			lte_lanes = |a, b| U16x8.gte_lanes(b, a)

			## One bit per lane (lane 0 in bit 0): 1 where the lane's most
			## significant bit is set. On the all-0/all-1 masks produced by the
			## `_lanes` comparisons, this packs the comparison results into a
			## [U8] for scalar decision-making (find-first-match scans, etc.).
			##
			## Lowers to a `packsswb` + `pmovmskb` sequence on x86-64, a short
			## narrowing sequence on AArch64 NEON (no single instruction), and
			## `i16x8.bitmask` on wasm.
			## ```roc
			## # 0b1000_0000_0000_0000 == 32768
			## # 0b0000_0010 == 2
			## expect U16x8.splat(0).with_lane(1, 0b1000_0000_0000_0000).to_bitmask() == 0b0000_0010
			##
			## # 0b1000_0000_0000_0000 == 32768
			## # 0b1111_1111 == 255
			## expect U16x8.splat(0b1000_0000_0000_0000).to_bitmask() == 0b1111_1111
			## ```
			to_bitmask : U16x8 -> U8

			## Returns `Bool.True` if any lane's most significant bit is set.
			## On comparison masks: "did any lane match?"
			any_lanes_set : U16x8 -> Bool
			any_lanes_set = |vector| U16x8.to_bitmask(vector) != 0

			## Returns `Bool.True` if every lane's most significant bit is set.
			## On comparison masks: "did all lanes match?"
			all_lanes_set : U16x8 -> Bool
			all_lanes_set = |vector| U16x8.to_bitmask(vector) == 255

			## Shift every lane's bits left by the same count. The count is
			## taken modulo 16: shifting by 16 leaves every lane unchanged and
			## shifting by 17 shifts by 1, matching [U16.shl_wrap].
			##
			## Lowers to `psllw` on x86-64 with the count masked to the lane
			## width first, `shl` on AArch64 NEON taking the pre-masked count,
			## and `i16x8.shl` on wasm, which masks the count natively.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect U16x8.splat(0b0000_0101).shl_wrap(2) == U16x8.splat(0b0001_0100)
			##
			## # 0b0000_0001 == 1
			## expect U16x8.splat(0b0000_0001).shl_wrap(16) == U16x8.splat(0b0000_0001)
			## ```
			shl_wrap : U16x8, U8 -> U16x8

			## Shift every lane's bits right by the same count, filling with
			## zeros. The count is taken modulo 16. For unsigned lanes this
			## behaves the same as [U16x8.shr_zf_wrap].
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U16x8.splat(0b1010_0000).shr_wrap(3) == U16x8.splat(0b0001_0100)
			##
			## # 0b0010_0000 == 32
			## expect U16x8.splat(0b0010_0000).shr_wrap(16) == U16x8.splat(0b0010_0000)
			## ```
			shr_wrap : U16x8, U8 -> U16x8

			## Shift every lane's bits right by the same count, filling the
			## vacated high bits with zeros. The count is taken modulo 16:
			## shifting by 16 leaves every lane unchanged and shifting by 17
			## shifts by 1, matching [U16.shr_zf_wrap].
			##
			## Lowers to `psrlw` on x86-64 with the count masked to the lane
			## width first, `ushr` on AArch64 NEON taking the pre-masked count,
			## and `i16x8.shr_u` on wasm, which masks the count natively.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U16x8.splat(0b1010_0000).shr_zf_wrap(3) == U16x8.splat(0b0001_0100)
			##
			## # 0b0010_0000 == 32
			## expect U16x8.splat(0b0010_0000).shr_zf_wrap(16) == U16x8.splat(0b0010_0000)
			## ```
			shr_zf_wrap : U16x8, U8 -> U16x8

			## The value of the lane at the given index. Crashes if the index
			## is 8 or greater. (Lane indices are expected to be compile-time
			## constants in practice.)
			##
			## Lowers to `pextrw` on x86-64, `umov` on AArch64 NEON, and
			## `i16x8.extract_lane_u` on wasm.
			get_lane : U16x8, U64 -> U16
			get_lane = |vector, index|
				if index >= 8 {
					crash "U16x8.get_lane: lane index out of range"
				} else {
					simd_u16x8_get_lane_unchecked(vector, index)
				}

			## Returns the vector with the lane at the given index replaced by
			## the given value. Crashes if the index is 8 or greater.
			##
			## Lowers to `pinsrw` on x86-64, `ins` on AArch64 NEON, and
			## `i16x8.replace_lane` on wasm.
			with_lane : U16x8, U64, U16 -> U16x8
			with_lane = |vector, index, value|
				if index >= 8 {
					crash "U16x8.with_lane: lane index out of range"
				} else {
					simd_u16x8_with_lane_unchecked(vector, index, value)
				}

			## Returns a vector with every lane set to the lane of this vector
			## at the given index. Crashes if the index is 8 or greater.
			##
			## Lowers to `pshufb` with a constant pattern on x86-64, `dup`
			## (lane form) on AArch64 NEON, and a constant `i8x16.shuffle` on
			## wasm.
			broadcast_lane : U16x8, U64 -> U16x8
			broadcast_lane = |vector, index| U16x8.splat(U16x8.get_lane(vector, index))

			## Interleave the low 4 lanes of the two vectors: result lanes are
			## `a0, b0, a1, b1, ...` up through `a3, b3`. With
			## [U16x8.interleave_hi], this is the building block of matrix
			## transposes and of widening lane data.
			##
			## Lowers to `punpcklwd` on x86-64, `zip1` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_lo : U16x8, U16x8 -> U16x8

			## Interleave the high 4 lanes of the two vectors: result lanes are
			## `a4, b4, a5, b5, ...` up through `a7, b7`.
			##
			## Lowers to `punpckhwd` on x86-64, `zip2` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_hi : U16x8, U16x8 -> U16x8

			## The even-indexed lanes of a followed by the even-indexed lanes
			## of b—the deinterleaving inverse of the interleave operations,
			## used to split interleaved channel data apart.
			##
			## Lowers to `pshufb`-based shuffles on x86-64, `uzp1` on AArch64
			## NEON, and a constant `i8x16.shuffle` on wasm.
			even_lanes : U16x8, U16x8 -> U16x8

			## The odd-indexed lanes of a followed by the odd-indexed lanes of
			## b.
			##
			## Lowers to `pshufb`-based shuffles on x86-64, `uzp2` on AArch64
			## NEON, and a constant `i8x16.shuffle` on wasm.
			odd_lanes : U16x8, U16x8 -> U16x8

			## Returns the vector with its 8 lanes in reverse order.
			##
			## Lowers to `pshufb` with a constant pattern on x86-64, `rev64` +
			## `ext` on AArch64 NEON, and a constant `i8x16.shuffle` on wasm.
			reverse_lanes : U16x8 -> U16x8

			## Zero-extend the low 4 lanes into the 4 32-bit lanes of a
			## [U32x4]. With [U16x8.to_u32x4_hi], this is the widening step of
			## the widen-compute-narrow pattern most codec kernels use.
			##
			## Lowers to `pmovzxwd` (SSE4.1) on x86-64, `uxtl` on AArch64 NEON,
			## and `i32x4.extend_low_i16x8_u` on wasm.
			to_u32x4_lo : U16x8 -> U32x4

			## Zero-extend the high 4 lanes into the 4 32-bit lanes of a
			## [U32x4].
			##
			## Lowers to `punpckhwd` with zero on x86-64, `uxtl2` on AArch64
			## NEON, and `i32x4.extend_high_i16x8_u` on wasm.
			to_u32x4_hi : U16x8 -> U32x4

			## Add adjacent pairs of lanes into the 4 32-bit lanes of a
			## [U32x4]: result lane i is `lane(2i) + lane(2i+1)`. Used by
			## checksum and histogram accumulation.
			##
			## Lowers to an emulated sequence on x86-64 (no unsigned
			## pairwise-add instruction), `uaddlp` on AArch64 NEON, and
			## `i32x4.extadd_pairwise_i16x8_u` on wasm.
			pairwise_plus_to_u32x4 : U16x8 -> U32x4

			## Multiply the low 4 lanes of the two vectors pairwise into the 4
			## 32-bit lanes of a [U32x4] (no overflow is possible).
			##
			## Lowers to a `pmullw` + `pmulhuw` + `punpcklwd` sequence on
			## x86-64 (no single instruction), `umull` on AArch64 NEON, and
			## `i32x4.extmul_low_i16x8_u` on wasm.
			times_wide_lo : U16x8, U16x8 -> U32x4

			## Multiply the high 4 lanes of the two vectors pairwise into the 4
			## 32-bit lanes of a [U32x4].
			##
			## Lowers to a `pmullw` + `pmulhuw` + `punpckhwd` sequence on
			## x86-64, `umull2` on AArch64 NEON, and `i32x4.extmul_high_i16x8_u`
			## on wasm.
			times_wide_hi : U16x8, U16x8 -> U32x4

			## Truncate each 16-bit lane of the two vectors to its low 8 bits
			## and pack them into a [U8x16]: result lanes 0-7 come from `a`,
			## lanes 8-15 from `b`.
			##
			## Lowers to a `pand` + `packuswb` sequence on x86-64, `xtn` +
			## `xtn2` on AArch64 NEON, and an emulated mask + narrow sequence on
			## wasm.
			narrow_to_u8x16_wrap : U16x8, U16x8 -> U8x16

			## Clamp each 16-bit lane of the two vectors to at most 255 and
			## pack the results into a [U8x16]: result lanes 0-7 come from `a`,
			## lanes 8-15 from `b`.
			##
			## Lowers to a `pminuw` + `packuswb` sequence on x86-64 (no direct
			## unsigned-source pack), `uqxtn` + `uqxtn2` on AArch64 NEON, and an
			## emulated sequence on wasm.
			narrow_to_u8x16_saturated : U16x8, U16x8 -> U8x16

			## The sum of all 8 lanes (at most 524280, so it always fits).
			##
			## Lowers to an emulated sequence on x86-64, `uaddlv` on AArch64
			## NEON, and pairwise-add chains on wasm.
			sum_lanes : U16x8 -> U32

			## Read 16 bytes starting at the given byte index as 8 little-endian
			## 16-bit lanes. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`. Any alignment is fine.
			##
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm.
			load : List(U8), U64 -> Try(U16x8, [OutOfBounds])
			load = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u16x8_load_16_unchecked(bytes, index))
				}
			}

			## Read 8 numeric U16 units starting at the given unit index.
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm. Each lane preserves its input unit value.
			load_units : List(U16), U64 -> Try(U16x8, [OutOfBounds])
			load_units = |units, index| {
				len = List.len(units)
				if index >= len.minus_saturated(7) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u16x8_load_units_unchecked(units, index))
				}
			}

			## Write these 8 lanes as 16 bytes into the list starting at the
			## given byte index (in place when the list is unique),
			## little-endian. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			##
			## Lowers to `movdqu` (store form) on x86-64, `str` (Q register)
			## on AArch64, and `v128.store` on wasm.
			store : U16x8, List(U8), U64 -> Try(List(U8), [OutOfBounds])
			store = |vector, bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u16x8_store_16_unchecked(vector, bytes, index))
				}
			}

			## Append these 8 lanes as 16 bytes (little-endian) to the end of
			## the list.
			append_to : U16x8, List(U8) -> List(U8)

		}

		## A 128-bit SIMD vector of 8 signed 16-bit lanes (two's complement).
		##
		## Lane `i` occupies bits `[i * 16, (i + 1) * 16)` of the vector, and
		## the byte-serialized form (used by [I16x8.load] and [I16x8.store]) is
		## little-endian: lane 0 first, each lane's two bytes least-significant
		## first. Every operation has one pinned meaning that is bit-identical
		## on every target; the compiler lowers each operation to the best
		## instruction sequence for the target CPU (SSE/AVX on x86-64, NEON on
		## AArch64, simd128 on wasm).
		I16x8 :: [ProvidedByCompiler].{

			## Returns the [I16x8] with every lane `0`.
			## ```roc
			## expect I16x8.default() == I16x8.splat(0)
			## ```
			default : () -> I16x8
			default = || I16x8.splat(0)

			## Returns an [I16x8] with every lane set to the given [I16].
			##
			## Lowers to `vpbroadcastw` on x86-64, `dup` on AArch64 NEON, and
			## `i16x8.splat` on wasm.
			## ```roc
			## expect I16x8.splat(-7).get_lane(7) == -7
			## ```
			splat : I16 -> I16x8

			## Build an [I16x8] from exactly 8 lane values, lane 0 first.
			## Returns `Err(WrongLength)` if the list's length is not 8.
			from_list : List(I16) -> Try(I16x8, [WrongLength])
			from_list = |lanes|
				if List.len(lanes) != 8 {
					Err(WrongLength)
				} else {
					var $vector = I16x8.default()
					var $i = 0.U64
					while $i < 8 {
						$vector = I16x8.with_lane($vector, $i, list_get_unsafe(lanes, $i))
						$i = $i + 1
					}
					Ok($vector)
				}

			## The 8 lane values as a list, lane 0 first.
			## ```roc
			## expect I16x8.splat(9).to_list() == List.repeat(9.I16, 8)
			## ```
			to_list : I16x8 -> List(I16)
			to_list = |vector| {
				var $out = List.with_capacity(8)
				var $i = 0.U64
				while $i < 8 {
					$out = list_append_unsafe($out, I16x8.get_lane(vector, $i))
					$i = $i + 1
				}
				$out
			}

			## Returns `Bool.True` if all 128 bits of the two vectors are equal.
			## (For a per-lane comparison producing a mask, see [I16x8.eq_lanes].)
			##
			## Lowers to `pxor` + `ptest` on x86-64, `cmeq` + `uminv` on AArch64
			## NEON, and `v128.xor` + `v128.any_true` on wasm.
			is_eq : I16x8, I16x8 -> Bool
			is_eq = |a, b| a.to_u128_bits() == b.to_u128_bits()

			## Feed an [I16x8] into a [Hasher].
			to_hash : I16x8, Hasher -> Hasher
			to_hash = |vector, hasher| Hasher.write_u128(hasher, vector.to_u128_bits())

			## Render the lanes for debugging, e.g. `I16x8(1, 2, 3, ...)`.
			to_inspect : I16x8 -> Str
			to_inspect = |vector| {
				var $out = "I16x8(".reserve(63)
				$out = Str.concat($out, I16.to_str(I16x8.get_lane(vector, 0)))
				var $i = 1.U64
				while $i < 8 {
					$out = Str.concat($out, ", ")
					$out = Str.concat($out, I16.to_str(I16x8.get_lane(vector, $i)))
					$i = $i + 1
				}
				Str.concat($out, ")")
			}

			## The vector's 128 bits as a [U128]. Lane `i` occupies bits
			## `[i * 16, (i + 1) * 16)`. Free at runtime—no instructions.
			to_u128_bits : I16x8 -> U128

			## Build an [I16x8] from 128 raw bits. Free at runtime—no
			## instructions.
			from_u128_bits : U128 -> I16x8

			## Reinterpret the same 128 bits as a [U8x16]. Free at runtime.
			to_u8x16_bits : I16x8 -> U8x16
			to_u8x16_bits = |vector| U8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I8x16]. Free at runtime.
			to_i8x16_bits : I16x8 -> I8x16
			to_i8x16_bits = |vector| I8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U16x8]. Free at runtime.
			to_u16x8_bits : I16x8 -> U16x8
			to_u16x8_bits = |vector| U16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U32x4]. Free at runtime.
			to_u32x4_bits : I16x8 -> U32x4
			to_u32x4_bits = |vector| U32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I32x4]. Free at runtime.
			to_i32x4_bits : I16x8 -> I32x4
			to_i32x4_bits = |vector| I32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U64x2]. Free at runtime.
			to_u64x2_bits : I16x8 -> U64x2
			to_u64x2_bits = |vector| U64x2.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I64x2]. Free at runtime.
			to_i64x2_bits : I16x8 -> I64x2
			to_i64x2_bits = |vector| I64x2.from_u128_bits(vector.to_u128_bits())

			## Add lane-wise, each lane wrapping around mod 65536 (two's
			## complement).
			##
			## Lowers to `paddw` on x86-64, `add` (8×16-bit) on AArch64 NEON,
			## and `i16x8.add` on wasm.
			plus_wrap : I16x8, I16x8 -> I16x8

			## Subtract lane-wise, each lane wrapping around mod 65536 (two's
			## complement).
			##
			## Lowers to `psubw` on x86-64, `sub` (8×16-bit) on AArch64 NEON,
			## and `i16x8.sub` on wasm.
			minus_wrap : I16x8, I16x8 -> I16x8

			## Add lane-wise, each lane saturating at 32767 or -32768 instead
			## of wrapping.
			##
			## Lowers to `paddsw` on x86-64, `sqadd` on AArch64 NEON, and
			## `i16x8.add_sat_s` on wasm.
			## ```roc
			## expect I16x8.splat(30000).plus_saturated(I16x8.splat(30000)).get_lane(0) == 32767
			## ```
			plus_saturated : I16x8, I16x8 -> I16x8

			## Subtract lane-wise, each lane saturating at 32767 or -32768
			## instead of wrapping.
			##
			## Lowers to `psubsw` on x86-64, `sqsub` on AArch64 NEON, and
			## `i16x8.sub_sat_s` on wasm.
			minus_saturated : I16x8, I16x8 -> I16x8

			## Negate each lane, wrapping around mod 65536. `-32768` negates to
			## itself, since `32768` does not fit in a signed 16-bit lane.
			##
			## Lowers to `psubw` from zero on x86-64, `neg` on AArch64 NEON,
			## and `i16x8.neg` on wasm.
			## ```roc
			## expect I16x8.splat(5).negate_wrap().get_lane(0) == -5
			## ```
			negate_wrap : I16x8 -> I16x8

			## The absolute value of each lane, wrapping around mod 65536.
			## `-32768` maps to itself, since `32768` does not fit in a signed
			## 16-bit lane.
			##
			## Lowers to `pabsw` on x86-64, `abs` on AArch64 NEON, and
			## `i16x8.abs` on wasm.
			## ```roc
			## expect I16x8.splat(-5).abs_wrap().get_lane(0) == 5
			## ```
			abs_wrap : I16x8 -> I16x8

			## The smaller of each pair of lanes (signed).
			##
			## Lowers to `pminsw` on x86-64, `smin` on AArch64 NEON, and
			## `i16x8.min_s` on wasm.
			min : I16x8, I16x8 -> I16x8

			## The larger of each pair of lanes (signed).
			##
			## Lowers to `pmaxsw` on x86-64, `smax` on AArch64 NEON, and
			## `i16x8.max_s` on wasm.
			max : I16x8, I16x8 -> I16x8

			## Multiply lane-wise, each lane wrapping around mod 65536 (the low
			## 16 bits of the product are the same whether the lanes are read as
			## signed or unsigned).
			##
			## Lowers to `pmullw` on x86-64, `mul` on AArch64 NEON, and
			## `i16x8.mul` on wasm.
			times_wrap : I16x8, I16x8 -> I16x8

			## The high 16 bits of each lane-wise signed product:
			## `(a * b) >> 16` with a sign-preserving (arithmetic) shift.
			##
			## Lowers to `pmulhw` on x86-64, a `smull` + `shrn` sequence on
			## AArch64 NEON (no single instruction), and an emulated sequence on
			## wasm (no single instruction).
			times_high : I16x8, I16x8 -> I16x8

			## Fixed-point Q15 multiply with rounding and saturation: each lane
			## is `saturate((2 * a * b + 32768) >> 16)`, treating the lanes as
			## signed Q15 fractions. `(-32768, -32768)` saturates to `32767`,
			## since its exact product `+1.0` is not representable. This is the
			## fixed-point workhorse of color conversion and DCT kernels.
			##
			## Lowers to `pmulhrsw` plus a fixup for the `(-32768, -32768)`
			## input on x86-64, `sqrdmulh` on AArch64 NEON, and
			## `i16x8.q15mulr_sat_s` on wasm.
			## ```roc
			## expect I16x8.splat(-32768).times_fixed_q15_saturated(I16x8.splat(-32768)).get_lane(0) == 32767
			## ```
			times_fixed_q15_saturated : I16x8, I16x8 -> I16x8

			## Multiply lanes pairwise and sum adjacent products into the 4
			## 32-bit lanes of an [I32x4]: result lane i is
			## `a(2i) * b(2i) + a(2i+1) * b(2i+1)`. The only input that wraps
			## the 32-bit result is all four lanes `-32768`, matching the
			## hardware. This is the DCT/IDCT/FIR workhorse—multiply-accumulate
			## over signed 16-bit taps.
			##
			## Lowers to `pmaddwd` on x86-64, a `smull` + `smull2` +
			## pairwise-add sequence on AArch64 NEON, and `i32x4.dot_i16x8_s`
			## on wasm.
			dot_pairs : I16x8, I16x8 -> I32x4

			## Returns the bitwise AND of the two vectors' 128 bits.
			##
			## Lowers to `pand` on x86-64, `and` on AArch64 NEON, and
			## `v128.and` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect I16x8.splat(0b0000_1100).bitwise_and(I16x8.splat(0b0000_1010)) == I16x8.splat(0b0000_1000)
			##
			## # -8 == 0b1111_1111_1111_1000
			## # 0b0001_1111 == 31
			## # 0b0001_1000 == 24
			## expect I16x8.splat(-8).bitwise_and(I16x8.splat(0b0001_1111)) == I16x8.splat(0b0001_1000)
			## ```
			bitwise_and : I16x8, I16x8 -> I16x8

			## Returns the bitwise OR of the two vectors' 128 bits.
			##
			## Lowers to `por` on x86-64, `orr` on AArch64 NEON, and `v128.or`
			## on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect I16x8.splat(0b0000_1100).bitwise_or(I16x8.splat(0b0000_1010)) == I16x8.splat(0b0000_1110)
			##
			## # -8 == 0b1111_1111_1111_1000
			## # 0b0000_0101 == 5
			## # -3 == 0b1111_1111_1111_1101
			## expect I16x8.splat(-8).bitwise_or(I16x8.splat(0b0000_0101)) == I16x8.splat(-3)
			## ```
			bitwise_or : I16x8, I16x8 -> I16x8

			## Returns the bitwise XOR of the two vectors' 128 bits.
			##
			## Lowers to `pxor` on x86-64, `eor` on AArch64 NEON, and
			## `v128.xor` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect I16x8.splat(0b0000_1100).bitwise_xor(I16x8.splat(0b0000_1010)) == I16x8.splat(0b0000_0110)
			##
			## # -1 == 0b1111_1111_1111_1111
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1010
			## expect I16x8.splat(-1).bitwise_xor(I16x8.splat(0b0000_0101)) == I16x8.splat(-6)
			## ```
			bitwise_xor : I16x8, I16x8 -> I16x8

			## Flips every one of the vector's 128 bits.
			##
			## Lowers to `pxor` with all-ones on x86-64, `mvn` on AArch64 NEON,
			## and `v128.not` on wasm.
			## ```roc
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1010
			## expect I16x8.splat(0b0000_0101).bitwise_not() == I16x8.splat(-6)
			## ```
			bitwise_not : I16x8 -> I16x8

			## Bitwise select: for each of the 128 bits, take the bit from
			## `if_set` where this mask vector has a 1, and from `if_clear`
			## where it has a 0. Combined with the `_lanes` comparisons, this
			## is the branchless lane-wise `if`.
			##
			## Lowers to `pand`/`pandn`/`por` on x86-64, `bsl` on AArch64 NEON,
			## and `v128.bitselect` on wasm.
			## ```roc
			## # 0b0011_1100 == 60
			## # 0b0101_0101 == 85
			## # 0b0110_0110 == 102
			## # 0b0101_0110 == 86
			## expect I16x8.splat(0b0011_1100).bit_select(I16x8.splat(0b0101_0101), I16x8.splat(0b0110_0110)) == I16x8.splat(0b0101_0110)
			## ```
			bit_select : I16x8, I16x8, I16x8 -> I16x8

			## Compare lane-wise for equality: each result lane is all-ones
			## (`-1`) where the lanes are equal and 0 where they differ.
			##
			## Lowers to `pcmpeqw` on x86-64, `cmeq` on AArch64 NEON, and
			## `i16x8.eq` on wasm.
			eq_lanes : I16x8, I16x8 -> I16x8

			## Compare lane-wise: each result lane is all-ones (`-1`) where a's
			## lane is greater than b's (signed), else 0.
			##
			## Lowers to `pcmpgtw` on x86-64, `cmgt` on AArch64 NEON, and
			## `i16x8.gt_s` on wasm.
			gt_lanes : I16x8, I16x8 -> I16x8

			## Compare lane-wise: each result lane is all-ones (`-1`) where a's
			## lane is less than b's (signed), else 0. See [I16x8.gt_lanes] for
			## the per-target lowerings.
			lt_lanes : I16x8, I16x8 -> I16x8
			lt_lanes = |a, b| I16x8.gt_lanes(b, a)

			## Compare lane-wise: each result lane is all-ones (`-1`) where a's
			## lane is greater than or equal to b's (signed), else 0.
			##
			## Lowers to `pcmpgtw` + `pcmpeqw` + `por` on x86-64, `cmge` on
			## AArch64 NEON, and `i16x8.ge_s` on wasm.
			gte_lanes : I16x8, I16x8 -> I16x8

			## Compare lane-wise: each result lane is all-ones (`-1`) where a's
			## lane is less than or equal to b's (signed), else 0. See
			## [I16x8.gte_lanes] for the per-target lowerings.
			lte_lanes : I16x8, I16x8 -> I16x8
			lte_lanes = |a, b| I16x8.gte_lanes(b, a)

			## One bit per lane (lane 0 in bit 0): 1 where the lane's most
			## significant (sign) bit is set. On the all-0/all-1 masks produced
			## by the `_lanes` comparisons, this packs the comparison results
			## into a [U8] for scalar decision-making (find-first-match scans,
			## etc.).
			##
			## Lowers to a `packsswb` + `pmovmskb` sequence on x86-64, a short
			## narrowing sequence on AArch64 NEON (no single instruction), and
			## `i16x8.bitmask` on wasm.
			## ```roc
			## # -1 == 0b1111_1111_1111_1111
			## # 0b0000_0010 == 2
			## expect I16x8.splat(0).with_lane(1, -1).to_bitmask() == 0b0000_0010
			##
			## # -1 == 0b1111_1111_1111_1111
			## # 0b1111_1111 == 255
			## expect I16x8.splat(-1).to_bitmask() == 0b1111_1111
			## ```
			to_bitmask : I16x8 -> U8

			## Returns `Bool.True` if any lane's sign bit is set (any lane is
			## negative). On comparison masks: "did any lane match?"
			any_lanes_set : I16x8 -> Bool
			any_lanes_set = |vector| I16x8.to_bitmask(vector) != 0

			## Returns `Bool.True` if every lane's sign bit is set (every lane
			## is negative). On comparison masks: "did all lanes match?"
			all_lanes_set : I16x8 -> Bool
			all_lanes_set = |vector| I16x8.to_bitmask(vector) == 255

			## Shift every lane's bits left by the same count. The count is
			## taken modulo 16: shifting by 16 leaves every lane unchanged and
			## shifting by 17 shifts by 1, matching [I16.shl_wrap].
			##
			## Lowers to `psllw` on x86-64 with the count masked to the lane
			## width first, `shl` on AArch64 NEON taking the pre-masked count,
			## and `i16x8.shl` on wasm, which masks the count natively.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect I16x8.splat(0b0000_0101).shl_wrap(2) == I16x8.splat(0b0001_0100)
			##
			## # 0b0000_0001 == 1
			## expect I16x8.splat(0b0000_0001).shl_wrap(16) == I16x8.splat(0b0000_0001)
			## ```
			shl_wrap : I16x8, U8 -> I16x8

			## Shift every lane's bits right by the same count, preserving the
			## sign ("arithmetic shift"). The count is taken modulo 16: shifting
			## by 16 leaves every lane unchanged and shifting by 17 shifts by 1,
			## matching [I16.shr_wrap].
			##
			## Lowers to `psraw` on x86-64 with the count masked to the lane
			## width first, `sshr` on AArch64 NEON taking the pre-masked count,
			## and `i16x8.shr_s` on wasm, which masks the count natively.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I16x8.splat(0b0101_0000).shr_wrap(3) == I16x8.splat(0b0000_1010)
			##
			## # -32 == 0b1111_1111_1110_0000
			## # -8 == 0b1111_1111_1111_1000
			## expect I16x8.splat(-32).shr_wrap(2) == I16x8.splat(-8)
			##
			## # 0b0010_0000 == 32
			## expect I16x8.splat(0b0010_0000).shr_wrap(16) == I16x8.splat(0b0010_0000)
			## ```
			shr_wrap : I16x8, U8 -> I16x8

			## Shift every lane's bits right by the same count, filling the
			## vacated high bits with zeros ("zero-fill"). The count is taken
			## modulo 16: shifting by 16 leaves every lane unchanged and shifting
			## by 17 shifts by 1, matching [I16.shr_zf_wrap].
			##
			## Lowers to `psrlw` on x86-64 with the count masked to the lane
			## width first, `ushr` on AArch64 NEON taking the pre-masked count,
			## and `i16x8.shr_u` on wasm, which masks the count natively.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I16x8.splat(0b0101_0000).shr_zf_wrap(3) == I16x8.splat(0b0000_1010)
			##
			## # -1 == 0b1111_1111_1111_1111
			## # 0b0000_1111 == 15
			## expect I16x8.splat(-1).shr_zf_wrap(12) == I16x8.splat(0b0000_1111)
			##
			## # 0b0010_0000 == 32
			## expect I16x8.splat(0b0010_0000).shr_zf_wrap(16) == I16x8.splat(0b0010_0000)
			## ```
			shr_zf_wrap : I16x8, U8 -> I16x8

			## Shift every lane right by the same count, rounding to nearest
			## (round half up): each lane becomes
			## `(a + (1 << (count - 1))) >> count` with a sign-preserving shift.
			## A count of 0 returns the vector unchanged; counts of 16 or more
			## produce 0 in every lane. This is the rounding-shift idiom of
			## every transform stage.
			##
			## Lowers to a `paddw` + `psraw` sequence on x86-64 (no single
			## instruction), `srshr` on AArch64 NEON, and an emulated sequence
			## on wasm (no single instruction).
			## ```roc
			## expect I16x8.splat(5).shift_right_rounded_by(1).get_lane(0) == 3
			## ```
			shift_right_rounded_by : I16x8, U8 -> I16x8

			## Clamp each 16-bit lane of the two vectors to the signed 8-bit
			## range `-128` to `127` and pack the results into an [I8x16]:
			## result lanes 0-7 come from `a`, lanes 8-15 from `b`.
			##
			## Lowers to `packsswb` on x86-64, `sqxtn` + `sqxtn2` on AArch64
			## NEON, and `i8x16.narrow_i16x8_s` on wasm.
			narrow_to_i8x16_saturated : I16x8, I16x8 -> I8x16

			## Clamp each 16-bit lane of the two vectors to the unsigned 8-bit
			## range `0` to `255` and pack the results into a [U8x16]: result
			## lanes 0-7 come from `a`, lanes 8-15 from `b`. This is the final
			## clamp-to-pixel step of image reconstruction.
			##
			## Lowers to `packuswb` on x86-64, `sqxtun` + `sqxtun2` on AArch64
			## NEON, and `i8x16.narrow_i16x8_u` on wasm.
			narrow_to_u8x16_saturated : I16x8, I16x8 -> U8x16

			## Sign-extend the low 4 lanes into the 4 32-bit lanes of an
			## [I32x4]. With [I16x8.to_i32x4_hi], this is the widening step of
			## the widen-compute-narrow pattern most codec kernels use.
			##
			## Lowers to `pmovsxwd` on x86-64, `sxtl` on AArch64 NEON, and
			## `i32x4.extend_low_i16x8_s` on wasm.
			to_i32x4_lo : I16x8 -> I32x4

			## Sign-extend the high 4 lanes into the 4 32-bit lanes of an
			## [I32x4].
			##
			## Lowers to a `psrldq` + `pmovsxwd` sequence on x86-64, `sxtl2` on
			## AArch64 NEON, and `i32x4.extend_high_i16x8_s` on wasm.
			to_i32x4_hi : I16x8 -> I32x4

			## Add adjacent pairs of lanes into the 4 32-bit lanes of an
			## [I32x4]: result lane i is `a(2i) + a(2i+1)` (signed). Used by
			## transform column sums and histogram accumulation.
			##
			## Lowers to `pmaddwd` with a ones vector on x86-64, `saddlp` on
			## AArch64 NEON, and `i32x4.extadd_pairwise_i16x8_s` on wasm.
			pairwise_plus_to_i32x4 : I16x8 -> I32x4

			## Multiply the low 4 lanes of the two vectors pairwise into the 4
			## 32-bit lanes of an [I32x4] (no overflow is possible).
			##
			## Lowers to a `pmullw` + `pmulhw` + `punpcklwd` sequence on x86-64
			## (no single instruction), `smull` on AArch64 NEON, and
			## `i32x4.extmul_low_i16x8_s` on wasm.
			times_wide_lo : I16x8, I16x8 -> I32x4

			## Multiply the high 4 lanes of the two vectors pairwise into the 4
			## 32-bit lanes of an [I32x4].
			##
			## Lowers to a `pmullw` + `pmulhw` + `punpckhwd` sequence on
			## x86-64, `smull2` on AArch64 NEON, and `i32x4.extmul_high_i16x8_s`
			## on wasm.
			times_wide_hi : I16x8, I16x8 -> I32x4

			## The sum of all 8 lanes (signed; ranges from -262144 to 262136,
			## so it always fits in an [I32]).
			##
			## Lowers to an emulated sequence on x86-64, `saddlv` on AArch64
			## NEON, and pairwise-add chains on wasm.
			sum_lanes : I16x8 -> I32

			## The value of the lane at the given index. Crashes if the index
			## is 8 or greater. (Lane indices are expected to be compile-time
			## constants in practice.)
			##
			## Lowers to `pextrw` on x86-64, `smov` on AArch64 NEON, and
			## `i16x8.extract_lane_s` on wasm.
			get_lane : I16x8, U64 -> I16
			get_lane = |vector, index|
				if index >= 8 {
					crash "I16x8.get_lane: lane index out of range"
				} else {
					simd_i16x8_get_lane_unchecked(vector, index)
				}

			## Returns the vector with the lane at the given index replaced by
			## the given value. Crashes if the index is 8 or greater.
			##
			## Lowers to `pinsrw` on x86-64, `ins` on AArch64 NEON, and
			## `i16x8.replace_lane` on wasm.
			with_lane : I16x8, U64, I16 -> I16x8
			with_lane = |vector, index, value|
				if index >= 8 {
					crash "I16x8.with_lane: lane index out of range"
				} else {
					simd_i16x8_with_lane_unchecked(vector, index, value)
				}

			## Returns a vector with every lane set to the lane of this vector
			## at the given index. Crashes if the index is 8 or greater.
			##
			## Lowers to `pshufb` with a constant pattern on x86-64, `dup`
			## (lane form) on AArch64 NEON, and a constant `i8x16.shuffle` on
			## wasm.
			broadcast_lane : I16x8, U64 -> I16x8
			broadcast_lane = |vector, index| I16x8.splat(I16x8.get_lane(vector, index))

			## Interleave the low 4 lanes of the two vectors: result lanes are
			## `a0, b0, a1, b1, ...` up through `a3, b3`. With
			## [I16x8.interleave_hi], this is the building block of matrix
			## transposes and of widening lane data.
			##
			## Lowers to `punpcklwd` on x86-64, `zip1` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_lo : I16x8, I16x8 -> I16x8

			## Interleave the high 4 lanes of the two vectors: result lanes are
			## `a4, b4, a5, b5, ...` up through `a7, b7`.
			##
			## Lowers to `punpckhwd` on x86-64, `zip2` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_hi : I16x8, I16x8 -> I16x8

			## The even-indexed lanes of a followed by the even-indexed lanes
			## of b—the deinterleaving inverse of the interleave operations,
			## used to split interleaved channel data apart.
			##
			## Lowers to `pshufb`-based shuffles on x86-64, `uzp1` on AArch64
			## NEON, and a constant `i8x16.shuffle` on wasm.
			even_lanes : I16x8, I16x8 -> I16x8

			## The odd-indexed lanes of a followed by the odd-indexed lanes of
			## b.
			##
			## Lowers to `pshufb`-based shuffles on x86-64, `uzp2` on AArch64
			## NEON, and a constant `i8x16.shuffle` on wasm.
			odd_lanes : I16x8, I16x8 -> I16x8

			## Returns the vector with its 8 lanes in reverse order.
			##
			## Lowers to `pshufb` with a constant pattern on x86-64, `rev64` +
			## `ext` on AArch64 NEON, and a constant `i8x16.shuffle` on wasm.
			reverse_lanes : I16x8 -> I16x8

			## Read 16 bytes starting at the given byte index as 8 little-endian
			## 16-bit lanes. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`. Any alignment is fine.
			##
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm.
			load : List(U8), U64 -> Try(I16x8, [OutOfBounds])
			load = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_i16x8_load_16_unchecked(bytes, index))
				}
			}

			## Write these 8 lanes as 16 bytes into the list starting at the
			## given byte index (in place when the list is unique),
			## little-endian. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			##
			## Lowers to `movdqu` (store form) on x86-64, `str` (Q register)
			## on AArch64, and `v128.store` on wasm.
			store : I16x8, List(U8), U64 -> Try(List(U8), [OutOfBounds])
			store = |vector, bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_i16x8_store_16_unchecked(vector, bytes, index))
				}
			}

			## Append these 8 lanes as 16 bytes (little-endian) to the end of
			## the list.
			append_to : I16x8, List(U8) -> List(U8)

		}

		## A 128-bit SIMD vector of 4 unsigned 32-bit lanes.
		##
		## Lane `i` occupies bits `[i * 32, (i + 1) * 32)` of the vector, and the
		## byte-serialized form (used by [U32x4.load], [U32x4.store], and
		## [U32x4.to_list]) is little-endian with lane 0 first. Every operation
		## has one pinned meaning that is bit-identical on every target; the
		## compiler lowers each operation to the best instruction sequence for
		## the target CPU (SSE/AVX on x86-64, NEON on AArch64, simd128 on wasm).
		U32x4 :: [ProvidedByCompiler].{

			## Returns the [U32x4] with every lane `0`.
			## ```roc
			## expect U32x4.default() == U32x4.splat(0)
			## ```
			default : () -> U32x4
			default = || U32x4.splat(0)

			## Returns a [U32x4] with every lane set to the given [U32].
			##
			## Lowers to a scalar-register move + `pshufd` on x86-64, `dup` on
			## AArch64 NEON, and `i32x4.splat` on wasm.
			## ```roc
			## expect U32x4.splat(7).get_lane(3) == 7
			## ```
			splat : U32 -> U32x4

			## Build a [U32x4] from exactly 4 lane values, lane 0 first.
			## Returns `Err(WrongLength)` if the list's length is not 4.
			from_list : List(U32) -> Try(U32x4, [WrongLength])
			from_list = |lanes|
				if List.len(lanes) != 4 {
					Err(WrongLength)
				} else {
					var $vector = U32x4.default()
					var $i = 0.U64
					while $i < 4 {
						$vector = U32x4.with_lane($vector, $i, list_get_unsafe(lanes, $i))
						$i = $i + 1
					}
					Ok($vector)
				}

			## The 4 lane values as a list, lane 0 first.
			## ```roc
			## expect U32x4.splat(9).to_list() == List.repeat(9.U32, 4)
			## ```
			to_list : U32x4 -> List(U32)
			to_list = |vector| {
				var $out = List.with_capacity(4)
				var $i = 0.U64
				while $i < 4 {
					$out = list_append_unsafe($out, U32x4.get_lane(vector, $i))
					$i = $i + 1
				}
				$out
			}

			## Returns `Bool.True` if all 128 bits of the two vectors are equal.
			## (For a per-lane comparison producing a mask, see [U32x4.eq_lanes].)
			##
			## Lowers to `pxor` + `ptest` on x86-64, `cmeq` + `uminv` on AArch64
			## NEON, and `v128.xor` + `v128.any_true` on wasm.
			is_eq : U32x4, U32x4 -> Bool
			is_eq = |a, b| a.to_u128_bits() == b.to_u128_bits()

			## Feed a [U32x4] into a [Hasher].
			to_hash : U32x4, Hasher -> Hasher
			to_hash = |vector, hasher| Hasher.write_u128(hasher, vector.to_u128_bits())

			## Render the lanes for debugging, e.g. `U32x4(1, 2, 3, 4)`.
			to_inspect : U32x4 -> Str
			to_inspect = |vector| {
				lane0 = U32.to_str(U32x4.get_lane(vector, 0))
				lane1 = U32.to_str(U32x4.get_lane(vector, 1))
				lane2 = U32.to_str(U32x4.get_lane(vector, 2))
				lane3 = U32.to_str(U32x4.get_lane(vector, 3))
				spare = lane0.count_utf8_bytes() + lane1.count_utf8_bytes() + lane2.count_utf8_bytes() + lane3.count_utf8_bytes() + 7
				"U32x4(".reserve(spare)
					.concat(lane0)
					.concat(", ")
					.concat(lane1)
					.concat(", ")
					.concat(lane2)
					.concat(", ")
					.concat(lane3)
					.concat(")")
			}

			## The vector's 128 bits as a [U128]. Lane `i` occupies bits
			## `[i * 32, (i + 1) * 32)`. Free at runtime—no instructions.
			to_u128_bits : U32x4 -> U128

			## Build a [U32x4] from 128 raw bits. Free at runtime—no
			## instructions.
			from_u128_bits : U128 -> U32x4

			## Reinterpret the same 128 bits as a [U8x16]. Free at runtime.
			to_u8x16_bits : U32x4 -> U8x16
			to_u8x16_bits = |vector| U8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I8x16]. Free at runtime.
			to_i8x16_bits : U32x4 -> I8x16
			to_i8x16_bits = |vector| I8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U16x8]. Free at runtime.
			to_u16x8_bits : U32x4 -> U16x8
			to_u16x8_bits = |vector| U16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I16x8]. Free at runtime.
			to_i16x8_bits : U32x4 -> I16x8
			to_i16x8_bits = |vector| I16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I32x4]. Free at runtime.
			to_i32x4_bits : U32x4 -> I32x4
			to_i32x4_bits = |vector| I32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U64x2]. Free at runtime.
			to_u64x2_bits : U32x4 -> U64x2
			to_u64x2_bits = |vector| U64x2.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I64x2]. Free at runtime.
			to_i64x2_bits : U32x4 -> I64x2
			to_i64x2_bits = |vector| I64x2.from_u128_bits(vector.to_u128_bits())

			## Add lane-wise, each lane wrapping mod 4294967296.
			##
			## Lowers to `paddd` on x86-64, `add` (4×32-bit) on AArch64 NEON,
			## and `i32x4.add` on wasm.
			## ```roc
			## expect U32x4.splat(4294967295).plus_wrap(U32x4.splat(1)).get_lane(0) == 0
			## ```
			plus_wrap : U32x4, U32x4 -> U32x4

			## Subtract lane-wise, each lane wrapping mod 4294967296.
			##
			## Lowers to `psubd` on x86-64, `sub` (4×32-bit) on AArch64 NEON,
			## and `i32x4.sub` on wasm.
			## ```roc
			## expect U32x4.splat(0).minus_wrap(U32x4.splat(1)).get_lane(0) == 4294967295
			## ```
			minus_wrap : U32x4, U32x4 -> U32x4

			## The smaller of each pair of lanes (unsigned).
			##
			## Lowers to `pminud` (SSE4.1) on x86-64, `umin` on AArch64 NEON,
			## and `i32x4.min_u` on wasm.
			min : U32x4, U32x4 -> U32x4

			## The larger of each pair of lanes (unsigned).
			##
			## Lowers to `pmaxud` (SSE4.1) on x86-64, `umax` on AArch64 NEON,
			## and `i32x4.max_u` on wasm.
			max : U32x4, U32x4 -> U32x4

			## Multiply lane-wise, each lane wrapping mod 4294967296.
			##
			## Lowers to `pmulld` (SSE4.1) on x86-64, `mul` (4×32-bit) on
			## AArch64 NEON, and `i32x4.mul` on wasm.
			## ```roc
			## expect U32x4.splat(65536).times_wrap(U32x4.splat(65536)).get_lane(0) == 0
			## ```
			times_wrap : U32x4, U32x4 -> U32x4

			## Multiply lanes 0 and 1 of the two vectors pairwise into the two
			## 64-bit lanes of a [U64x2] (no overflow is possible).
			##
			## Lowers to a `pmuludq`-based sequence on x86-64, `umull` on AArch64
			## NEON, and `i64x2.extmul_low_i32x4_u` on wasm.
			times_wide_lo : U32x4, U32x4 -> U64x2

			## Multiply lanes 2 and 3 of the two vectors pairwise into the two
			## 64-bit lanes of a [U64x2] (no overflow is possible).
			##
			## Lowers to a `pmuludq`-based sequence on x86-64, `umull2` on
			## AArch64 NEON, and `i64x2.extmul_high_i32x4_u` on wasm.
			times_wide_hi : U32x4, U32x4 -> U64x2

			## Returns the bitwise AND of the two vectors' 128 bits.
			##
			## Lowers to `pand` on x86-64, `and` on AArch64 NEON, and
			## `v128.and` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect U32x4.splat(0b0000_1100).bitwise_and(U32x4.splat(0b0000_1010)) == U32x4.splat(0b0000_1000)
			## ```
			bitwise_and : U32x4, U32x4 -> U32x4

			## Returns the bitwise OR of the two vectors' 128 bits.
			##
			## Lowers to `por` on x86-64, `orr` on AArch64 NEON, and `v128.or`
			## on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect U32x4.splat(0b0000_1100).bitwise_or(U32x4.splat(0b0000_1010)) == U32x4.splat(0b0000_1110)
			## ```
			bitwise_or : U32x4, U32x4 -> U32x4

			## Returns the bitwise XOR of the two vectors' 128 bits.
			##
			## Lowers to `pxor` on x86-64, `eor` on AArch64 NEON, and
			## `v128.xor` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect U32x4.splat(0b0000_1100).bitwise_xor(U32x4.splat(0b0000_1010)) == U32x4.splat(0b0000_0110)
			## ```
			bitwise_xor : U32x4, U32x4 -> U32x4

			## Flips every one of the vector's 128 bits.
			##
			## Lowers to `pxor` with all-ones on x86-64, `mvn` on AArch64 NEON,
			## and `v128.not` on wasm.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b1111_1111_1111_1111_1111_1111_1111_1010 == 4294967290
			## expect U32x4.splat(0b0000_0101).bitwise_not() == U32x4.splat(0b1111_1111_1111_1111_1111_1111_1111_1010)
			## ```
			bitwise_not : U32x4 -> U32x4

			## Bitwise select: for each of the 128 bits, take the bit from
			## `if_set` where this mask vector has a 1, and from `if_clear`
			## where it has a 0. Combined with the `_lanes` comparisons, this
			## is the branchless lane-wise `if`.
			##
			## Lowers to `pand`/`pandn`/`por` on x86-64, `bsl` on AArch64 NEON,
			## and `v128.bitselect` on wasm.
			## ```roc
			## # 0b0011_1100 == 60
			## # 0b0101_0101 == 85
			## # 0b0110_0110 == 102
			## # 0b0101_0110 == 86
			## expect U32x4.splat(0b0011_1100).bit_select(U32x4.splat(0b0101_0101), U32x4.splat(0b0110_0110)) == U32x4.splat(0b0101_0110)
			## ```
			bit_select : U32x4, U32x4, U32x4 -> U32x4

			## Compare lane-wise for equality: each result lane is all-ones
			## (4294967295) where the lanes are equal and 0 where they differ.
			##
			## Lowers to `pcmpeqd` on x86-64, `cmeq` on AArch64 NEON, and
			## `i32x4.eq` on wasm.
			eq_lanes : U32x4, U32x4 -> U32x4

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## greater than b's (unsigned), else 0.
			##
			## x86-64 has no unsigned dword compare, so this lowers to a
			## sign-bias + `pcmpgtd`; AArch64 NEON `cmhi`; wasm `i32x4.gt_u`.
			gt_lanes : U32x4, U32x4 -> U32x4

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## less than b's (unsigned), else 0. See [U32x4.gt_lanes] for the
			## per-target lowerings.
			lt_lanes : U32x4, U32x4 -> U32x4
			lt_lanes = |a, b| U32x4.gt_lanes(b, a)

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## greater than or equal to b's (unsigned), else 0.
			##
			## x86-64 has no unsigned dword compare, so this lowers to a
			## sign-bias + `pcmpgtd` + inversion; AArch64 NEON `cmhs`; wasm
			## `i32x4.ge_u`.
			gte_lanes : U32x4, U32x4 -> U32x4

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## less than or equal to b's (unsigned), else 0. See
			## [U32x4.gte_lanes] for the per-target lowerings.
			lte_lanes : U32x4, U32x4 -> U32x4
			lte_lanes = |a, b| U32x4.gte_lanes(b, a)

			## One bit per lane (lane 0 in bit 0): 1 where the lane's most
			## significant bit is set. On the all-0/all-1 masks produced by the
			## `_lanes` comparisons, this packs the comparison results into a
			## [U8] for scalar decision-making.
			##
			## Lowers to `movmskps` on x86-64, a short emulated narrowing
			## sequence on AArch64 NEON (no single instruction), and
			## `i32x4.bitmask` on wasm.
			## ```roc
			## # 0b1000_0000_0000_0000_0000_0000_0000_0000 == 2147483648
			## # 0b0000_0010 == 2
			## expect U32x4.splat(0).with_lane(1, 0b1000_0000_0000_0000_0000_0000_0000_0000).to_bitmask() == 0b0000_0010
			##
			## # 0b1000_0000_0000_0000_0000_0000_0000_0000 == 2147483648
			## # 0b0000_1111 == 15
			## expect U32x4.splat(0b1000_0000_0000_0000_0000_0000_0000_0000).to_bitmask() == 0b0000_1111
			## ```
			to_bitmask : U32x4 -> U8

			## Returns `Bool.True` if any lane's most significant bit is set.
			## On comparison masks: "did any lane match?"
			any_lanes_set : U32x4 -> Bool
			any_lanes_set = |vector| U32x4.to_bitmask(vector) != 0

			## Returns `Bool.True` if every lane's most significant bit is set.
			## On comparison masks: "did all lanes match?"
			all_lanes_set : U32x4 -> Bool
			all_lanes_set = |vector| U32x4.to_bitmask(vector) == 15

			## Shift every lane's bits left by the same count. The count is
			## taken modulo 32: shifting by 32 leaves every lane unchanged and
			## shifting by 33 shifts by 1, matching [U32.shl_wrap].
			##
			## Lowers to `pslld` on x86-64 with the count masked to the lane
			## width first, `shl` on AArch64 NEON taking the pre-masked count,
			## and `i32x4.shl` on wasm, which masks the count natively.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect U32x4.splat(0b0000_0101).shl_wrap(2) == U32x4.splat(0b0001_0100)
			##
			## # 0b0000_0001 == 1
			## expect U32x4.splat(0b0000_0001).shl_wrap(32) == U32x4.splat(0b0000_0001)
			## ```
			shl_wrap : U32x4, U8 -> U32x4

			## Shift every lane's bits right by the same count, filling with
			## zeros. The count is taken modulo 32. For unsigned lanes this
			## behaves the same as [U32x4.shr_zf_wrap].
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U32x4.splat(0b1010_0000).shr_wrap(3) == U32x4.splat(0b0001_0100)
			##
			## # 0b0010_0000 == 32
			## expect U32x4.splat(0b0010_0000).shr_wrap(32) == U32x4.splat(0b0010_0000)
			## ```
			shr_wrap : U32x4, U8 -> U32x4

			## Shift every lane's bits right by the same count, filling the
			## vacated high bits with zeros. The count is taken modulo 32:
			## shifting by 32 leaves every lane unchanged and shifting by 33
			## shifts by 1, matching [U32.shr_zf_wrap].
			##
			## Lowers to `psrld` on x86-64 with the count masked to the lane
			## width first, `ushr` on AArch64 NEON taking the pre-masked count,
			## and `i32x4.shr_u` on wasm, which masks the count natively.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U32x4.splat(0b1010_0000).shr_zf_wrap(3) == U32x4.splat(0b0001_0100)
			##
			## # 0b0010_0000 == 32
			## expect U32x4.splat(0b0010_0000).shr_zf_wrap(32) == U32x4.splat(0b0010_0000)
			## ```
			shr_zf_wrap : U32x4, U8 -> U32x4

			## The value of the lane at the given index. Crashes if the index
			## is 4 or greater. (Lane indices are expected to be compile-time
			## constants in practice.)
			##
			## Lowers to `pextrd` (SSE4.1) on x86-64, `umov` on AArch64 NEON,
			## and `i32x4.extract_lane` on wasm.
			get_lane : U32x4, U64 -> U32
			get_lane = |vector, index|
				if index >= 4 {
					crash "U32x4.get_lane: lane index out of range"
				} else {
					simd_u32x4_get_lane_unchecked(vector, index)
				}

			## Returns the vector with the lane at the given index replaced by
			## the given value. Crashes if the index is 4 or greater.
			##
			## Lowers to `pinsrd` (SSE4.1) on x86-64, `ins` on AArch64 NEON, and
			## `i32x4.replace_lane` on wasm.
			with_lane : U32x4, U64, U32 -> U32x4
			with_lane = |vector, index, value|
				if index >= 4 {
					crash "U32x4.with_lane: lane index out of range"
				} else {
					simd_u32x4_with_lane_unchecked(vector, index, value)
				}

			## Returns a vector with every lane set to the lane of this vector
			## at the given index. Crashes if the index is 4 or greater.
			##
			## Lowers to `pshufd` with a constant pattern on x86-64, `dup`
			## (lane form) on AArch64 NEON, and a constant `i32x4.shuffle` on
			## wasm.
			broadcast_lane : U32x4, U64 -> U32x4
			broadcast_lane = |vector, index| U32x4.splat(U32x4.get_lane(vector, index))

			## Interleave the low 2 lanes of the two vectors: result lanes are
			## `a0, b0, a1, b1`. With [U32x4.interleave_hi], this is the building
			## block of matrix transposes and of widening data.
			##
			## Lowers to `punpckldq` on x86-64, `zip1` on AArch64 NEON, and a
			## constant `i32x4.shuffle` on wasm.
			interleave_lo : U32x4, U32x4 -> U32x4

			## Interleave the high 2 lanes of the two vectors: result lanes are
			## `a2, b2, a3, b3`.
			##
			## Lowers to `punpckhdq` on x86-64, `zip2` on AArch64 NEON, and a
			## constant `i32x4.shuffle` on wasm.
			interleave_hi : U32x4, U32x4 -> U32x4

			## The even-indexed lanes of a followed by the even-indexed lanes
			## of b—the deinterleaving inverse of the interleave operations,
			## used to split interleaved channel data apart.
			##
			## Lowers to `shufps`-class shuffles on x86-64, `uzp1` on AArch64
			## NEON, and a constant `i32x4.shuffle` on wasm.
			even_lanes : U32x4, U32x4 -> U32x4

			## The odd-indexed lanes of a followed by the odd-indexed lanes of
			## b.
			##
			## Lowers to `shufps`-class shuffles on x86-64, `uzp2` on AArch64
			## NEON, and a constant `i32x4.shuffle` on wasm.
			odd_lanes : U32x4, U32x4 -> U32x4

			## Returns the vector with its 4 lanes in reverse order.
			##
			## Lowers to `pshufd` with a constant pattern on x86-64, `rev64` +
			## `ext` on AArch64 NEON, and a constant `i32x4.shuffle` on wasm.
			reverse_lanes : U32x4 -> U32x4

			## Zero-extend lanes 0 and 1 into the two 64-bit lanes of a [U64x2].
			## With [U32x4.to_u64x2_hi], this is the widening step of the
			## widen-compute-narrow pattern.
			##
			## Lowers to `pmovzxdq` (SSE4.1) on x86-64, `uxtl` on AArch64 NEON,
			## and `i64x2.extend_low_i32x4_u` on wasm.
			to_u64x2_lo : U32x4 -> U64x2

			## Zero-extend lanes 2 and 3 into the two 64-bit lanes of a [U64x2].
			##
			## Lowers to `punpckhdq` with zero on x86-64, `uxtl2` on AArch64
			## NEON, and `i64x2.extend_high_i32x4_u` on wasm.
			to_u64x2_hi : U32x4 -> U64x2

			## Truncate each lane to its low 16 bits and pack into a [U16x8]:
			## result lanes 0-3 come from `a`, lanes 4-7 from `b`.
			##
			## Lowers to a `pand` + `packusdw` sequence on x86-64, `xtn` + `xtn2`
			## on AArch64 NEON, and an emulated sequence on wasm.
			narrow_to_u16x8_wrap : U32x4, U32x4 -> U16x8

			## Clamp each lane to `65535` and pack into a [U16x8]: result lanes
			## 0-3 come from `a`, lanes 4-7 from `b`.
			##
			## Lowers to `pminud` + `packusdw` (SSE4.1) on x86-64, `uqxtn` +
			## `uqxtn2` on AArch64 NEON, and an emulated sequence on wasm.
			narrow_to_u16x8_saturated : U32x4, U32x4 -> U16x8

			## The sum of all 4 lanes (at most 17179869180, so it always fits a
			## [U64]).
			##
			## Lowers to a `phaddd`-style shuffle-add sequence on x86-64,
			## `uaddlv` on AArch64 NEON, and a pairwise-add chain on wasm.
			sum_lanes : U32x4 -> U64

			## Read 16 bytes starting at the given byte index, as lanes in
			## little-endian order. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`. Any alignment is fine.
			##
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm.
			load : List(U8), U64 -> Try(U32x4, [OutOfBounds])
			load = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u32x4_load_16_unchecked(bytes, index))
				}
			}

			## Read 4 numeric U32 units starting at the given unit index.
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm. Each lane preserves its input unit value.
			load_units : List(U32), U64 -> Try(U32x4, [OutOfBounds])
			load_units = |units, index| {
				len = List.len(units)
				if index >= len.minus_saturated(3) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u32x4_load_units_unchecked(units, index))
				}
			}

			## Write these 16 bytes into the list starting at the given byte
			## index (in place when the list is unique), little-endian.
			## Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			##
			## Lowers to `movdqu` (store form) on x86-64, `str` (Q register)
			## on AArch64, and `v128.store` on wasm.
			store : U32x4, List(U8), U64 -> Try(List(U8), [OutOfBounds])
			store = |vector, bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u32x4_store_16_unchecked(vector, bytes, index))
				}
			}

			## Append these 16 bytes (little-endian) to the end of the list.
			append_to : U32x4, List(U8) -> List(U8)

		}

		## A 128-bit SIMD vector of 4 signed 32-bit lanes.
		##
		## Lane `i` occupies bits `[i * 32, (i + 1) * 32)` of the vector (two's
		## complement), and the byte-serialized form (used by [I32x4.load],
		## [I32x4.store], and [I32x4.to_list]) is little-endian with lane 0
		## first. Every operation has one pinned meaning that is bit-identical
		## on every target; the compiler lowers each operation to the best
		## instruction sequence for the target CPU (SSE/AVX on x86-64, NEON on
		## AArch64, simd128 on wasm).
		I32x4 :: [ProvidedByCompiler].{

			## Returns the [I32x4] with every lane `0`.
			## ```roc
			## expect I32x4.default() == I32x4.splat(0)
			## ```
			default : () -> I32x4
			default = || I32x4.splat(0)

			## Returns an [I32x4] with every lane set to the given [I32].
			##
			## Lowers to a scalar-register move + `pshufd` on x86-64, `dup` on
			## AArch64 NEON, and `i32x4.splat` on wasm.
			## ```roc
			## expect I32x4.splat(-5).get_lane(2) == -5
			## ```
			splat : I32 -> I32x4

			## Build an [I32x4] from exactly 4 lane values, lane 0 first.
			## Returns `Err(WrongLength)` if the list's length is not 4.
			from_list : List(I32) -> Try(I32x4, [WrongLength])
			from_list = |lanes|
				if List.len(lanes) != 4 {
					Err(WrongLength)
				} else {
					var $vector = I32x4.default()
					var $i = 0.U64
					while $i < 4 {
						$vector = I32x4.with_lane($vector, $i, list_get_unsafe(lanes, $i))
						$i = $i + 1
					}
					Ok($vector)
				}

			## The 4 lane values as a list, lane 0 first.
			## ```roc
			## expect I32x4.splat(9).to_list() == List.repeat(9.I32, 4)
			## ```
			to_list : I32x4 -> List(I32)
			to_list = |vector| {
				var $out = List.with_capacity(4)
				var $i = 0.U64
				while $i < 4 {
					$out = list_append_unsafe($out, I32x4.get_lane(vector, $i))
					$i = $i + 1
				}
				$out
			}

			## Returns `Bool.True` if all 128 bits of the two vectors are equal.
			## (For a per-lane comparison producing a mask, see [I32x4.eq_lanes].)
			##
			## Lowers to `pxor` + `ptest` on x86-64, `cmeq` + `uminv` on AArch64
			## NEON, and `v128.xor` + `v128.any_true` on wasm.
			is_eq : I32x4, I32x4 -> Bool
			is_eq = |a, b| a.to_u128_bits() == b.to_u128_bits()

			## Feed an [I32x4] into a [Hasher].
			to_hash : I32x4, Hasher -> Hasher
			to_hash = |vector, hasher| Hasher.write_u128(hasher, vector.to_u128_bits())

			## Render the lanes for debugging, e.g. `I32x4(-1, 2, -3, 4)`.
			to_inspect : I32x4 -> Str
			to_inspect = |vector| {
				lane0 = I32.to_str(I32x4.get_lane(vector, 0))
				lane1 = I32.to_str(I32x4.get_lane(vector, 1))
				lane2 = I32.to_str(I32x4.get_lane(vector, 2))
				lane3 = I32.to_str(I32x4.get_lane(vector, 3))
				spare = lane0.count_utf8_bytes() + lane1.count_utf8_bytes() + lane2.count_utf8_bytes() + lane3.count_utf8_bytes() + 7
				"I32x4(".reserve(spare)
					.concat(lane0)
					.concat(", ")
					.concat(lane1)
					.concat(", ")
					.concat(lane2)
					.concat(", ")
					.concat(lane3)
					.concat(")")
			}

			## The vector's 128 bits as a [U128]. Lane `i` occupies bits
			## `[i * 32, (i + 1) * 32)`. Free at runtime—no instructions.
			to_u128_bits : I32x4 -> U128

			## Build an [I32x4] from 128 raw bits. Free at runtime—no
			## instructions.
			from_u128_bits : U128 -> I32x4

			## Reinterpret the same 128 bits as a [U8x16]. Free at runtime.
			to_u8x16_bits : I32x4 -> U8x16
			to_u8x16_bits = |vector| U8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I8x16]. Free at runtime.
			to_i8x16_bits : I32x4 -> I8x16
			to_i8x16_bits = |vector| I8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U16x8]. Free at runtime.
			to_u16x8_bits : I32x4 -> U16x8
			to_u16x8_bits = |vector| U16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I16x8]. Free at runtime.
			to_i16x8_bits : I32x4 -> I16x8
			to_i16x8_bits = |vector| I16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U32x4]. Free at runtime.
			to_u32x4_bits : I32x4 -> U32x4
			to_u32x4_bits = |vector| U32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U64x2]. Free at runtime.
			to_u64x2_bits : I32x4 -> U64x2
			to_u64x2_bits = |vector| U64x2.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I64x2]. Free at runtime.
			to_i64x2_bits : I32x4 -> I64x2
			to_i64x2_bits = |vector| I64x2.from_u128_bits(vector.to_u128_bits())

			## Add lane-wise, each lane wrapping mod 4294967296.
			##
			## Lowers to `paddd` on x86-64, `add` (4×32-bit) on AArch64 NEON,
			## and `i32x4.add` on wasm.
			plus_wrap : I32x4, I32x4 -> I32x4

			## Subtract lane-wise, each lane wrapping mod 4294967296.
			##
			## Lowers to `psubd` on x86-64, `sub` (4×32-bit) on AArch64 NEON,
			## and `i32x4.sub` on wasm.
			minus_wrap : I32x4, I32x4 -> I32x4

			## Negate each lane, wrapping mod 4294967296. The most negative lane
			## (-2147483648) negates to itself.
			##
			## Lowers to `psubd` from zero on x86-64, `neg` on AArch64 NEON, and
			## `i32x4.neg` on wasm.
			## ```roc
			## expect I32x4.splat(5).negate_wrap().get_lane(0) == -5
			## ```
			negate_wrap : I32x4 -> I32x4

			## The absolute value of each lane, wrapping mod 4294967296. The most
			## negative lane (-2147483648) has no positive counterpart and stays
			## -2147483648.
			##
			## Lowers to `pabsd` (SSSE3) on x86-64, `abs` on AArch64 NEON, and
			## `i32x4.abs` on wasm.
			## ```roc
			## expect I32x4.splat(-5).abs_wrap().get_lane(0) == 5
			## ```
			abs_wrap : I32x4 -> I32x4

			## The smaller of each pair of lanes (signed).
			##
			## Lowers to `pminsd` (SSE4.1) on x86-64, `smin` on AArch64 NEON,
			## and `i32x4.min_s` on wasm.
			## ```roc
			## expect I32x4.splat(-5).min(I32x4.splat(3)).get_lane(0) == -5
			## ```
			min : I32x4, I32x4 -> I32x4

			## The larger of each pair of lanes (signed).
			##
			## Lowers to `pmaxsd` (SSE4.1) on x86-64, `smax` on AArch64 NEON,
			## and `i32x4.max_s` on wasm.
			max : I32x4, I32x4 -> I32x4

			## Multiply lane-wise, each lane wrapping mod 4294967296.
			##
			## Lowers to `pmulld` (SSE4.1) on x86-64, `mul` (4×32-bit) on
			## AArch64 NEON, and `i32x4.mul` on wasm.
			times_wrap : I32x4, I32x4 -> I32x4

			## Multiply lanes 0 and 1 of the two vectors pairwise (signed) into
			## the two 64-bit lanes of an [I64x2] (no overflow is possible).
			##
			## Lowers to `pmuldq` (SSE4.1) on x86-64, `smull` on AArch64 NEON,
			## and `i64x2.extmul_low_i32x4_s` on wasm.
			times_wide_lo : I32x4, I32x4 -> I64x2

			## Multiply lanes 2 and 3 of the two vectors pairwise (signed) into
			## the two 64-bit lanes of an [I64x2] (no overflow is possible).
			##
			## Lowers to `pmuldq` (SSE4.1) on x86-64, `smull2` on AArch64 NEON,
			## and `i64x2.extmul_high_i32x4_s` on wasm.
			times_wide_hi : I32x4, I32x4 -> I64x2

			## Returns the bitwise AND of the two vectors' 128 bits.
			##
			## Lowers to `pand` on x86-64, `and` on AArch64 NEON, and
			## `v128.and` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect I32x4.splat(0b0000_1100).bitwise_and(I32x4.splat(0b0000_1010)) == I32x4.splat(0b0000_1000)
			##
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1000
			## # 0b0001_1111 == 31
			## # 0b0001_1000 == 24
			## expect I32x4.splat(-8).bitwise_and(I32x4.splat(0b0001_1111)) == I32x4.splat(0b0001_1000)
			## ```
			bitwise_and : I32x4, I32x4 -> I32x4

			## Returns the bitwise OR of the two vectors' 128 bits.
			##
			## Lowers to `por` on x86-64, `orr` on AArch64 NEON, and `v128.or`
			## on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect I32x4.splat(0b0000_1100).bitwise_or(I32x4.splat(0b0000_1010)) == I32x4.splat(0b0000_1110)
			##
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1000
			## # 0b0000_0101 == 5
			## # -3 == 0b1111_1111_1111_1111_1111_1111_1111_1101
			## expect I32x4.splat(-8).bitwise_or(I32x4.splat(0b0000_0101)) == I32x4.splat(-3)
			## ```
			bitwise_or : I32x4, I32x4 -> I32x4

			## Returns the bitwise XOR of the two vectors' 128 bits.
			##
			## Lowers to `pxor` on x86-64, `eor` on AArch64 NEON, and
			## `v128.xor` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect I32x4.splat(0b0000_1100).bitwise_xor(I32x4.splat(0b0000_1010)) == I32x4.splat(0b0000_0110)
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1111_1111_1111_1111_1010
			## expect I32x4.splat(-1).bitwise_xor(I32x4.splat(0b0000_0101)) == I32x4.splat(-6)
			## ```
			bitwise_xor : I32x4, I32x4 -> I32x4

			## Flips every one of the vector's 128 bits.
			##
			## Lowers to `pxor` with all-ones on x86-64, `mvn` on AArch64 NEON,
			## and `v128.not` on wasm.
			## ```roc
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1111_1111_1111_1111_1010
			## expect I32x4.splat(0b0000_0101).bitwise_not() == I32x4.splat(-6)
			## ```
			bitwise_not : I32x4 -> I32x4

			## Bitwise select: for each of the 128 bits, take the bit from
			## `if_set` where this mask vector has a 1, and from `if_clear`
			## where it has a 0. Combined with the `_lanes` comparisons, this
			## is the branchless lane-wise `if`.
			##
			## Lowers to `pand`/`pandn`/`por` on x86-64, `bsl` on AArch64 NEON,
			## and `v128.bitselect` on wasm.
			## ```roc
			## # 0b0011_1100 == 60
			## # 0b0101_0101 == 85
			## # 0b0110_0110 == 102
			## # 0b0101_0110 == 86
			## expect I32x4.splat(0b0011_1100).bit_select(I32x4.splat(0b0101_0101), I32x4.splat(0b0110_0110)) == I32x4.splat(0b0101_0110)
			## ```
			bit_select : I32x4, I32x4, I32x4 -> I32x4

			## Compare lane-wise for equality: each result lane is all-ones
			## where the lanes are equal and 0 where they differ.
			##
			## Lowers to `pcmpeqd` on x86-64, `cmeq` on AArch64 NEON, and
			## `i32x4.eq` on wasm.
			eq_lanes : I32x4, I32x4 -> I32x4

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## greater than b's (signed), else 0.
			##
			## Lowers to `pcmpgtd` on x86-64, `cmgt` on AArch64 NEON, and
			## `i32x4.gt_s` on wasm.
			gt_lanes : I32x4, I32x4 -> I32x4

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## less than b's (signed), else 0. See [I32x4.gt_lanes] for the
			## per-target lowerings.
			lt_lanes : I32x4, I32x4 -> I32x4
			lt_lanes = |a, b| I32x4.gt_lanes(b, a)

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## greater than or equal to b's (signed), else 0.
			##
			## Lowers to `pcmpgtd` + `pcmpeqd` + `por` on x86-64, `cmge` on
			## AArch64 NEON, and `i32x4.ge_s` on wasm.
			gte_lanes : I32x4, I32x4 -> I32x4

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## less than or equal to b's (signed), else 0. See [I32x4.gte_lanes]
			## for the per-target lowerings.
			lte_lanes : I32x4, I32x4 -> I32x4
			lte_lanes = |a, b| I32x4.gte_lanes(b, a)

			## One bit per lane (lane 0 in bit 0): 1 where the lane's most
			## significant (sign) bit is set. On the all-0/all-1 masks produced
			## by the `_lanes` comparisons, this packs the comparison results
			## into a [U8] for scalar decision-making.
			##
			## Lowers to `movmskps` on x86-64, a short emulated narrowing
			## sequence on AArch64 NEON (no single instruction), and
			## `i32x4.bitmask` on wasm.
			## ```roc
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_0010 == 2
			## expect I32x4.splat(0).with_lane(1, -1).to_bitmask() == 0b0000_0010
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_1111 == 15
			## expect I32x4.splat(-1).to_bitmask() == 0b0000_1111
			## ```
			to_bitmask : I32x4 -> U8

			## Returns `Bool.True` if any lane's sign bit is set (any lane is
			## negative, or on a comparison mask, "did any lane match?").
			any_lanes_set : I32x4 -> Bool
			any_lanes_set = |vector| I32x4.to_bitmask(vector) != 0

			## Returns `Bool.True` if every lane's sign bit is set (every lane
			## is negative, or on a comparison mask, "did all lanes match?").
			all_lanes_set : I32x4 -> Bool
			all_lanes_set = |vector| I32x4.to_bitmask(vector) == 15

			## Shift every lane's bits left by the same count. The count is
			## taken modulo 32: shifting by 32 leaves every lane unchanged and
			## shifting by 33 shifts by 1, matching [I32.shl_wrap].
			##
			## Lowers to `pslld` on x86-64 with the count masked to the lane
			## width first, `shl` on AArch64 NEON taking the pre-masked count,
			## and `i32x4.shl` on wasm, which masks the count natively.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect I32x4.splat(0b0000_0101).shl_wrap(2) == I32x4.splat(0b0001_0100)
			##
			## # 0b0000_0001 == 1
			## expect I32x4.splat(0b0000_0001).shl_wrap(32) == I32x4.splat(0b0000_0001)
			## ```
			shl_wrap : I32x4, U8 -> I32x4

			## Shift every lane's bits right by the same count, replicating the
			## sign bit into the vacated high bits (arithmetic shift). The count
			## is taken modulo 32: shifting by 32 leaves every lane unchanged and
			## shifting by 33 shifts by 1, matching [I32.shr_wrap].
			##
			## Lowers to `psrad` on x86-64 with the count masked to the lane
			## width first, `sshr` on AArch64 NEON taking the pre-masked count,
			## and `i32x4.shr_s` on wasm, which masks the count natively.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I32x4.splat(0b0101_0000).shr_wrap(3) == I32x4.splat(0b0000_1010)
			##
			## # -32 == 0b1111_1111_1111_1111_1111_1111_1110_0000
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1000
			## expect I32x4.splat(-32).shr_wrap(2) == I32x4.splat(-8)
			##
			## # 0b0010_0000 == 32
			## expect I32x4.splat(0b0010_0000).shr_wrap(32) == I32x4.splat(0b0010_0000)
			## ```
			shr_wrap : I32x4, U8 -> I32x4

			## Shift every lane's bits right by the same count, filling the
			## vacated high bits with zeros. The count is taken modulo 32:
			## shifting by 32 leaves every lane unchanged and shifting by 33
			## shifts by 1, matching [I32.shr_zf_wrap].
			##
			## Lowers to `psrld` on x86-64 with the count masked to the lane
			## width first, `ushr` on AArch64 NEON taking the pre-masked count,
			## and `i32x4.shr_u` on wasm, which masks the count natively.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I32x4.splat(0b0101_0000).shr_zf_wrap(3) == I32x4.splat(0b0000_1010)
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_1111 == 15
			## expect I32x4.splat(-1).shr_zf_wrap(28) == I32x4.splat(0b0000_1111)
			##
			## # 0b0010_0000 == 32
			## expect I32x4.splat(0b0010_0000).shr_zf_wrap(32) == I32x4.splat(0b0010_0000)
			## ```
			shr_zf_wrap : I32x4, U8 -> I32x4

			## Arithmetic right shift that rounds to nearest by adding a
			## half-ULP bias first: each lane becomes
			## `(lane + 2^(count-1)) >> count`, so halves round toward positive
			## infinity. A count of `0` leaves the lane unchanged; counts of 32
			## or more produce 0. This is the rounding step of fixed-point
			## transform kernels.
			##
			## Lowers to a `paddd` + `psrad` sequence on x86-64, `srshr` on
			## AArch64 NEON, and an emulated sequence on wasm.
			shift_right_rounded_by : I32x4, U8 -> I32x4

			## Clamp each signed lane to the [I16] range and pack into an
			## [I16x8]: result lanes 0-3 come from `a`, lanes 4-7 from `b`.
			##
			## Lowers to `packssdw` on x86-64, `sqxtn` + `sqxtn2` on AArch64
			## NEON, and `i16x8.narrow_i32x4_s` on wasm.
			narrow_to_i16x8_saturated : I32x4, I32x4 -> I16x8

			## Clamp each signed lane to the [U16] range (negatives become 0)
			## and pack into a [U16x8]: result lanes 0-3 come from `a`, lanes
			## 4-7 from `b`.
			##
			## Lowers to `packusdw` (SSE4.1) on x86-64, `sqxtun` + `sqxtun2` on
			## AArch64 NEON, and `i16x8.narrow_i32x4_u` on wasm.
			narrow_to_u16x8_saturated : I32x4, I32x4 -> U16x8

			## Sign-extend lanes 0 and 1 into the two 64-bit lanes of an [I64x2].
			## With [I32x4.to_i64x2_hi], this is the widening step of the
			## widen-compute-narrow pattern.
			##
			## Lowers to `pmovsxdq` (SSE4.1) on x86-64, `sxtl` on AArch64 NEON,
			## and `i64x2.extend_low_i32x4_s` on wasm.
			to_i64x2_lo : I32x4 -> I64x2

			## Sign-extend lanes 2 and 3 into the two 64-bit lanes of an [I64x2].
			##
			## Lowers to `pmovsxdq` (SSE4.1) on the high two lanes on x86-64,
			## `sxtl2` on AArch64 NEON, and `i64x2.extend_high_i32x4_s` on wasm.
			to_i64x2_hi : I32x4 -> I64x2

			## The sum of all 4 lanes (signed), as an [I64] (the sum always
			## fits).
			##
			## Lowers to a `phaddd`-style shuffle-add sequence on x86-64,
			## `saddlv` on AArch64 NEON, and a pairwise-add chain on wasm.
			sum_lanes : I32x4 -> I64

			## The value of the lane at the given index. Crashes if the index
			## is 4 or greater. (Lane indices are expected to be compile-time
			## constants in practice.)
			##
			## Lowers to `pextrd` (SSE4.1) on x86-64, `smov` on AArch64 NEON,
			## and `i32x4.extract_lane` on wasm.
			get_lane : I32x4, U64 -> I32
			get_lane = |vector, index|
				if index >= 4 {
					crash "I32x4.get_lane: lane index out of range"
				} else {
					simd_i32x4_get_lane_unchecked(vector, index)
				}

			## Returns the vector with the lane at the given index replaced by
			## the given value. Crashes if the index is 4 or greater.
			##
			## Lowers to `pinsrd` (SSE4.1) on x86-64, `ins` on AArch64 NEON, and
			## `i32x4.replace_lane` on wasm.
			with_lane : I32x4, U64, I32 -> I32x4
			with_lane = |vector, index, value|
				if index >= 4 {
					crash "I32x4.with_lane: lane index out of range"
				} else {
					simd_i32x4_with_lane_unchecked(vector, index, value)
				}

			## Returns a vector with every lane set to the lane of this vector
			## at the given index. Crashes if the index is 4 or greater.
			##
			## Lowers to `pshufd` with a constant pattern on x86-64, `dup`
			## (lane form) on AArch64 NEON, and a constant `i32x4.shuffle` on
			## wasm.
			broadcast_lane : I32x4, U64 -> I32x4
			broadcast_lane = |vector, index| I32x4.splat(I32x4.get_lane(vector, index))

			## Interleave the low 2 lanes of the two vectors: result lanes are
			## `a0, b0, a1, b1`. With [I32x4.interleave_hi], this is the building
			## block of matrix transposes and of widening data.
			##
			## Lowers to `punpckldq` on x86-64, `zip1` on AArch64 NEON, and a
			## constant `i32x4.shuffle` on wasm.
			interleave_lo : I32x4, I32x4 -> I32x4

			## Interleave the high 2 lanes of the two vectors: result lanes are
			## `a2, b2, a3, b3`.
			##
			## Lowers to `punpckhdq` on x86-64, `zip2` on AArch64 NEON, and a
			## constant `i32x4.shuffle` on wasm.
			interleave_hi : I32x4, I32x4 -> I32x4

			## The even-indexed lanes of a followed by the even-indexed lanes
			## of b—the deinterleaving inverse of the interleave operations,
			## used to split interleaved channel data apart.
			##
			## Lowers to `shufps`-class shuffles on x86-64, `uzp1` on AArch64
			## NEON, and a constant `i32x4.shuffle` on wasm.
			even_lanes : I32x4, I32x4 -> I32x4

			## The odd-indexed lanes of a followed by the odd-indexed lanes of
			## b.
			##
			## Lowers to `shufps`-class shuffles on x86-64, `uzp2` on AArch64
			## NEON, and a constant `i32x4.shuffle` on wasm.
			odd_lanes : I32x4, I32x4 -> I32x4

			## Returns the vector with its 4 lanes in reverse order.
			##
			## Lowers to `pshufd` with a constant pattern on x86-64, `rev64` +
			## `ext` on AArch64 NEON, and a constant `i32x4.shuffle` on wasm.
			reverse_lanes : I32x4 -> I32x4

			## Read 16 bytes starting at the given byte index, as lanes in
			## little-endian order. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`. Any alignment is fine.
			##
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm.
			load : List(U8), U64 -> Try(I32x4, [OutOfBounds])
			load = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_i32x4_load_16_unchecked(bytes, index))
				}
			}

			## Write these 16 bytes into the list starting at the given byte
			## index (in place when the list is unique), little-endian.
			## Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			##
			## Lowers to `movdqu` (store form) on x86-64, `str` (Q register)
			## on AArch64, and `v128.store` on wasm.
			store : I32x4, List(U8), U64 -> Try(List(U8), [OutOfBounds])
			store = |vector, bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_i32x4_store_16_unchecked(vector, bytes, index))
				}
			}

			## Append these 16 bytes (little-endian) to the end of the list.
			append_to : I32x4, List(U8) -> List(U8)

		}

		## A 128-bit SIMD vector of 2 unsigned 64-bit lanes.
		##
		## Lane `i` occupies bits `[i * 64, (i + 1) * 64)` of the vector, and
		## the byte-serialized form (used by [U64x2.load], [U64x2.store], and
		## [U64x2.append_to]) is little-endian with lane 0 first. Every operation
		## has one pinned meaning that is bit-identical on every target; the
		## compiler lowers each operation to the best instruction sequence for
		## the target CPU (SSE/AVX on x86-64, NEON on AArch64, simd128 on wasm).
		U64x2 :: [ProvidedByCompiler].{

			## Returns the [U64x2] with every lane `0`.
			## ```roc
			## expect U64x2.default() == U64x2.splat(0)
			## ```
			default : () -> U64x2
			default = || U64x2.splat(0)

			## Returns a [U64x2] with every lane set to the given [U64].
			##
			## Lowers to `pshufd` or `movddup` on x86-64, `dup` on AArch64 NEON,
			## and `i64x2.splat` on wasm.
			## ```roc
			## expect U64x2.splat(7).get_lane(1) == 7
			## ```
			splat : U64 -> U64x2

			## Build a [U64x2] from exactly 2 lane values, lane 0 first.
			## Returns `Err(WrongLength)` if the list's length is not 2.
			from_list : List(U64) -> Try(U64x2, [WrongLength])
			from_list = |lanes|
				if List.len(lanes) != 2 {
					Err(WrongLength)
				} else {
					var $vector = U64x2.default()
					var $i = 0.U64
					while $i < 2 {
						$vector = U64x2.with_lane($vector, $i, list_get_unsafe(lanes, $i))
						$i = $i + 1
					}
					Ok($vector)
				}

			## The 2 lane values as a list, lane 0 first.
			## ```roc
			## expect U64x2.splat(9).to_list() == List.repeat(9.U64, 2)
			## ```
			to_list : U64x2 -> List(U64)
			to_list = |vector| {
				var $out = List.with_capacity(2)
				var $i = 0.U64
				while $i < 2 {
					$out = list_append_unsafe($out, U64x2.get_lane(vector, $i))
					$i = $i + 1
				}
				$out
			}

			## Returns `Bool.True` if all 128 bits of the two vectors are equal.
			## (For a per-lane comparison producing a mask, see [U64x2.eq_lanes].)
			##
			## Lowers to `pxor` + `ptest` on x86-64, `cmeq` + `uminv` on AArch64
			## NEON, and `v128.xor` + `v128.any_true` on wasm.
			is_eq : U64x2, U64x2 -> Bool
			is_eq = |a, b| a.to_u128_bits() == b.to_u128_bits()

			## Feed a [U64x2] into a [Hasher].
			to_hash : U64x2, Hasher -> Hasher
			to_hash = |vector, hasher| Hasher.write_u128(hasher, vector.to_u128_bits())

			## Render the lanes for debugging, e.g. `U64x2(1, 2)`.
			to_inspect : U64x2 -> Str
			to_inspect = |vector| {
				lane0 = U64.to_str(U64x2.get_lane(vector, 0))
				lane1 = U64.to_str(U64x2.get_lane(vector, 1))
				spare = lane0.count_utf8_bytes() + lane1.count_utf8_bytes() + 3
				"U64x2(".reserve(spare)
					.concat(lane0)
					.concat(", ")
					.concat(lane1)
					.concat(")")
			}

			## The vector's 128 bits as a [U128]. Lane `i` occupies bits
			## `[i * 64, (i + 1) * 64)`. Free at runtime—no instructions.
			to_u128_bits : U64x2 -> U128

			## Build a [U64x2] from 128 raw bits. Free at runtime—no
			## instructions.
			from_u128_bits : U128 -> U64x2

			## Reinterpret the same 128 bits as a [U8x16]. Free at runtime.
			to_u8x16_bits : U64x2 -> U8x16
			to_u8x16_bits = |vector| U8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I8x16]. Free at runtime.
			to_i8x16_bits : U64x2 -> I8x16
			to_i8x16_bits = |vector| I8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U16x8]. Free at runtime.
			to_u16x8_bits : U64x2 -> U16x8
			to_u16x8_bits = |vector| U16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I16x8]. Free at runtime.
			to_i16x8_bits : U64x2 -> I16x8
			to_i16x8_bits = |vector| I16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U32x4]. Free at runtime.
			to_u32x4_bits : U64x2 -> U32x4
			to_u32x4_bits = |vector| U32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I32x4]. Free at runtime.
			to_i32x4_bits : U64x2 -> I32x4
			to_i32x4_bits = |vector| I32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I64x2]. Free at runtime.
			to_i64x2_bits : U64x2 -> I64x2
			to_i64x2_bits = |vector| I64x2.from_u128_bits(vector.to_u128_bits())

			## Add lane-wise, each lane wrapping mod 2^64. Each lane widens to a
			## [U128] for the add so the intermediate cannot overflow, then wraps
			## back to 64 bits.
			##
			## Lowers to `paddq` on x86-64, `add` (2×64-bit) on AArch64 NEON, and
			## `i64x2.add` on wasm.
			## ```roc
			## expect U64x2.splat(1).plus_wrap(U64x2.splat(2)).get_lane(0) == 3
			## ```
			plus_wrap : U64x2, U64x2 -> U64x2

			## Subtract lane-wise, each lane wrapping mod 2^64. Each lane widens to
			## a [U128] and borrows 2^64 before subtracting so the intermediate
			## stays non-negative, then wraps back to 64 bits.
			##
			## Lowers to `psubq` on x86-64, `sub` (2×64-bit) on AArch64 NEON, and
			## `i64x2.sub` on wasm.
			minus_wrap : U64x2, U64x2 -> U64x2

			## Returns the bitwise AND of the two vectors' 128 bits.
			##
			## Lowers to `pand` on x86-64, `and` on AArch64 NEON, and
			## `v128.and` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect U64x2.splat(0b0000_1100).bitwise_and(U64x2.splat(0b0000_1010)) == U64x2.splat(0b0000_1000)
			## ```
			bitwise_and : U64x2, U64x2 -> U64x2

			## Returns the bitwise OR of the two vectors' 128 bits.
			##
			## Lowers to `por` on x86-64, `orr` on AArch64 NEON, and `v128.or`
			## on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect U64x2.splat(0b0000_1100).bitwise_or(U64x2.splat(0b0000_1010)) == U64x2.splat(0b0000_1110)
			## ```
			bitwise_or : U64x2, U64x2 -> U64x2

			## Returns the bitwise XOR of the two vectors' 128 bits.
			##
			## Lowers to `pxor` on x86-64, `eor` on AArch64 NEON, and
			## `v128.xor` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect U64x2.splat(0b0000_1100).bitwise_xor(U64x2.splat(0b0000_1010)) == U64x2.splat(0b0000_0110)
			## ```
			bitwise_xor : U64x2, U64x2 -> U64x2

			## Flips every one of the vector's 128 bits.
			##
			## Lowers to `pxor` with all-ones on x86-64, `mvn` on AArch64 NEON,
			## and `v128.not` on wasm.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1010 == 18446744073709551610
			## expect U64x2.splat(0b0000_0101).bitwise_not() == U64x2.splat(0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1010)
			## ```
			bitwise_not : U64x2 -> U64x2

			## Bitwise select: for each of the 128 bits, take the bit from
			## `if_set` where this mask vector has a 1, and from `if_clear`
			## where it has a 0. Combined with the `_lanes` comparisons, this
			## is the branchless lane-wise `if`.
			##
			## Lowers to `pand`/`pandn`/`por` on x86-64, `bsl` on AArch64 NEON,
			## and `v128.bitselect` on wasm.
			## ```roc
			## # 0b0011_1100 == 60
			## # 0b0101_0101 == 85
			## # 0b0110_0110 == 102
			## # 0b0101_0110 == 86
			## expect U64x2.splat(0b0011_1100).bit_select(U64x2.splat(0b0101_0101), U64x2.splat(0b0110_0110)) == U64x2.splat(0b0101_0110)
			## ```
			bit_select : U64x2, U64x2, U64x2 -> U64x2

			## Compare lane-wise for equality: each result lane is all-ones where
			## the lanes are equal and 0 where they differ.
			##
			## Lowers to `pcmpeqq` (SSE4.1) on x86-64, `cmeq` on AArch64 NEON, and
			## `i64x2.eq` on wasm.
			eq_lanes : U64x2, U64x2 -> U64x2

			## One bit per lane (lane 0 in bit 0): 1 where the lane's most
			## significant bit is set. On the all-0/all-1 masks produced by
			## [U64x2.eq_lanes], this packs the comparison results into a [U8] for
			## scalar decision-making.
			##
			## Lowers to `movmskpd` on x86-64, a short emulated sequence on AArch64
			## NEON (no single instruction), and `i64x2.bitmask` on wasm.
			## ```roc
			## # 0b1000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000 == 9223372036854775808
			## # 0b0000_0010 == 2
			## expect U64x2.splat(0).with_lane(1, 0b1000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000).to_bitmask() == 0b0000_0010
			##
			## # 0b1000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000 == 9223372036854775808
			## # 0b0000_0011 == 3
			## expect U64x2.splat(0b1000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000_0000).to_bitmask() == 0b0000_0011
			## ```
			to_bitmask : U64x2 -> U8

			## Returns `Bool.True` if any lane's most significant bit is set.
			## On comparison masks: "did any lane match?"
			any_lanes_set : U64x2 -> Bool
			any_lanes_set = |vector| U64x2.to_bitmask(vector) != 0

			## Returns `Bool.True` if every lane's most significant bit is set.
			## On comparison masks: "did all lanes match?"
			all_lanes_set : U64x2 -> Bool
			all_lanes_set = |vector| U64x2.to_bitmask(vector) == 3

			## Shift every lane's bits left by the same count. The count is
			## taken modulo 64: shifting by 64 leaves every lane unchanged and
			## shifting by 65 shifts by 1, matching [U64.shl_wrap].
			##
			## Lowers to `psllq` on x86-64 with the count masked to the lane
			## width first, `shl` on AArch64 NEON taking the pre-masked count,
			## and `i64x2.shl` on wasm, which masks the count natively.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect U64x2.splat(0b0000_0101).shl_wrap(2) == U64x2.splat(0b0001_0100)
			##
			## # 0b0000_0001 == 1
			## expect U64x2.splat(0b0000_0001).shl_wrap(64) == U64x2.splat(0b0000_0001)
			## ```
			shl_wrap : U64x2, U8 -> U64x2

			## Shift every lane's bits right by the same count, filling with
			## zeros. The count is taken modulo 64. For unsigned lanes this
			## behaves the same as [U64x2.shr_zf_wrap].
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U64x2.splat(0b1010_0000).shr_wrap(3) == U64x2.splat(0b0001_0100)
			##
			## # 0b0010_0000 == 32
			## expect U64x2.splat(0b0010_0000).shr_wrap(64) == U64x2.splat(0b0010_0000)
			## ```
			shr_wrap : U64x2, U8 -> U64x2

			## Shift every lane's bits right by the same count, filling the
			## vacated high bits with zeros. The count is taken modulo 64:
			## shifting by 64 leaves every lane unchanged and shifting by 65
			## shifts by 1, matching [U64.shr_zf_wrap].
			##
			## Lowers to `psrlq` on x86-64 with the count masked to the lane
			## width first, `ushr` on AArch64 NEON taking the pre-masked count,
			## and `i64x2.shr_u` on wasm, which masks the count natively.
			## ```roc
			## # 0b1010_0000 == 160
			## # 0b0001_0100 == 20
			## expect U64x2.splat(0b1010_0000).shr_zf_wrap(3) == U64x2.splat(0b0001_0100)
			##
			## # 0b0010_0000 == 32
			## expect U64x2.splat(0b0010_0000).shr_zf_wrap(64) == U64x2.splat(0b0010_0000)
			## ```
			shr_zf_wrap : U64x2, U8 -> U64x2

			## The value of the lane at the given index. Crashes if the index
			## is 2 or greater. (Lane indices are expected to be compile-time
			## constants in practice.)
			##
			## Lowers to `pextrq` (SSE4.1) on x86-64, `umov` on AArch64 NEON, and
			## `i64x2.extract_lane` on wasm.
			get_lane : U64x2, U64 -> U64
			get_lane = |vector, index|
				if index >= 2 {
					crash "U64x2.get_lane: lane index out of range"
				} else {
					simd_u64x2_get_lane_unchecked(vector, index)
				}

			## Returns the vector with the lane at the given index replaced by
			## the given value. Crashes if the index is 2 or greater.
			##
			## Lowers to `pinsrq` (SSE4.1) on x86-64, `ins` on AArch64 NEON, and
			## `i64x2.replace_lane` on wasm.
			with_lane : U64x2, U64, U64 -> U64x2
			with_lane = |vector, index, value|
				if index >= 2 {
					crash "U64x2.with_lane: lane index out of range"
				} else {
					simd_u64x2_with_lane_unchecked(vector, index, value)
				}

			## Returns a vector with every lane set to the lane of this vector
			## at the given index. Crashes if the index is 2 or greater.
			##
			## Lowers to `pshufd` with a constant pattern on x86-64, `dup` (lane
			## form) on AArch64 NEON, and a constant `i8x16.shuffle` on wasm.
			broadcast_lane : U64x2, U64 -> U64x2
			broadcast_lane = |vector, index| U64x2.splat(U64x2.get_lane(vector, index))

			## Interleave the low lanes of the two vectors: result lanes are
			## `a0, b0`. With [U64x2.interleave_hi], this is the building block of
			## matrix transposes and of widening data.
			##
			## Lowers to `punpcklqdq` on x86-64, `zip1` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_lo : U64x2, U64x2 -> U64x2

			## Interleave the high lanes of the two vectors: result lanes are
			## `a1, b1`.
			##
			## Lowers to `punpckhqdq` on x86-64, `zip2` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_hi : U64x2, U64x2 -> U64x2

			## Returns the vector with its 2 lanes in reverse order.
			##
			## Lowers to `pshufd` with a constant pattern on x86-64, `ext` on
			## AArch64 NEON, and a constant `i8x16.shuffle` on wasm.
			reverse_lanes : U64x2 -> U64x2

			## Truncate each 64-bit lane of both vectors to its low 32 bits,
			## packing the four results into the 4 lanes of a [U32x4]: result
			## lanes are `a0, a1, b0, b1`.
			##
			## Lowers to a `shufps`-class shuffle on x86-64, `xtn` + `xtn2` on
			## AArch64 NEON, and an emulated shuffle on wasm.
			narrow_to_u32x4_wrap : U64x2, U64x2 -> U32x4

			## The wrapping sum of both lanes (mod 2^64). Both lanes widen to a
			## [U128] for the add so the intermediate cannot overflow, then wrap
			## back to 64 bits.
			##
			## Lowers to `paddq` + a shuffle on x86-64, `addp` (scalar `d`-form)
			## on AArch64 NEON, and an emulated sequence on wasm.
			## ```roc
			## expect U64x2.splat(10).sum_lanes_wrap() == 20
			## ```
			sum_lanes_wrap : U64x2 -> U64

			## The carryless (XOR-accumulate, no carries) 128-bit product of lane
			## 0 of each input. The result vector's 128 bits are that product:
			## result lane 0 is its low 64 bits and result lane 1 its high 64
			## bits. This is the engine of CRC-32/CRC-64 folding and GHASH.
			##
			## Lowers to `pclmulqdq` (immediate `0x00`) on x86-64, `pmull`
			## (polynomial, crypto extension) on AArch64 NEON, and a software
			## sequence on wasm (no instruction).
			## ```roc
			## # 0b0000_0011 == 3
			## # 0b0000_0101 == 5
			## expect U64x2.splat(0b0000_0011).carryless_times_lo(U64x2.splat(0b0000_0011)).get_lane(0) == 0b0000_0101
			## ```
			carryless_times_lo : U64x2, U64x2 -> U64x2

			## The carryless (XOR-accumulate, no carries) 128-bit product of lane
			## 1 of each input. The result vector's 128 bits are that product:
			## result lane 0 is its low 64 bits and result lane 1 its high 64
			## bits. This is the engine of CRC-32/CRC-64 folding and GHASH.
			##
			## Lowers to `pclmulqdq` (immediate `0x11`) on x86-64, `pmull2`
			## (polynomial, crypto extension) on AArch64 NEON, and a software
			## sequence on wasm (no instruction).
			## ```roc
			## # 0b0000_0011 == 3
			## # 0b0000_0101 == 5
			## expect U64x2.splat(0b0000_0011).carryless_times_hi(U64x2.splat(0b0000_0011)).get_lane(0) == 0b0000_0101
			## ```
			carryless_times_hi : U64x2, U64x2 -> U64x2

			## Read 16 bytes starting at the given byte index, as lanes in
			## little-endian order. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`. Any alignment is fine.
			##
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm.
			load : List(U8), U64 -> Try(U64x2, [OutOfBounds])
			load = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u64x2_load_16_unchecked(bytes, index))
				}
			}

			## Write these 16 bytes into the list starting at the given byte
			## index (in place when the list is unique), little-endian.
			## Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			##
			## Lowers to `movdqu` (store form) on x86-64, `str` (Q register)
			## on AArch64, and `v128.store` on wasm.
			store : U64x2, List(U8), U64 -> Try(List(U8), [OutOfBounds])
			store = |vector, bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_u64x2_store_16_unchecked(vector, bytes, index))
				}
			}

			## Append these 16 bytes (little-endian) to the end of the list.
			append_to : U64x2, List(U8) -> List(U8)

		}

		## A 128-bit SIMD vector of 2 signed 64-bit lanes.
		##
		## Lane `i` occupies bits `[i * 64, (i + 1) * 64)` of the vector, and
		## the byte-serialized form (used by [I64x2.load], [I64x2.store], and
		## [I64x2.append_to]) is little-endian with lane 0 first. Every operation
		## has one pinned meaning that is bit-identical on every target; the
		## compiler lowers each operation to the best instruction sequence for
		## the target CPU (SSE/AVX on x86-64, NEON on AArch64, simd128 on wasm).
		I64x2 :: [ProvidedByCompiler].{

			## Returns the [I64x2] with every lane `0`.
			## ```roc
			## expect I64x2.default() == I64x2.splat(0)
			## ```
			default : () -> I64x2
			default = || I64x2.splat(0)

			## Returns an [I64x2] with every lane set to the given [I64].
			##
			## Lowers to `pshufd` or `movddup` on x86-64, `dup` on AArch64 NEON,
			## and `i64x2.splat` on wasm.
			## ```roc
			## expect I64x2.splat(-1).get_lane(0) == -1
			## ```
			splat : I64 -> I64x2

			## Build an [I64x2] from exactly 2 lane values, lane 0 first.
			## Returns `Err(WrongLength)` if the list's length is not 2.
			from_list : List(I64) -> Try(I64x2, [WrongLength])
			from_list = |lanes|
				if List.len(lanes) != 2 {
					Err(WrongLength)
				} else {
					var $vector = I64x2.default()
					var $i = 0.U64
					while $i < 2 {
						$vector = I64x2.with_lane($vector, $i, list_get_unsafe(lanes, $i))
						$i = $i + 1
					}
					Ok($vector)
				}

			## The 2 lane values as a list, lane 0 first.
			## ```roc
			## expect I64x2.splat(7).to_list() == List.repeat(7.I64, 2)
			## ```
			to_list : I64x2 -> List(I64)
			to_list = |vector| {
				var $out = List.with_capacity(2)
				var $i = 0.U64
				while $i < 2 {
					$out = list_append_unsafe($out, I64x2.get_lane(vector, $i))
					$i = $i + 1
				}
				$out
			}

			## Returns `Bool.True` if all 128 bits of the two vectors are equal.
			## (For a per-lane comparison producing a mask, see [I64x2.eq_lanes].)
			##
			## Lowers to `pxor` + `ptest` on x86-64, `cmeq` + `uminv` on AArch64
			## NEON, and `v128.xor` + `v128.any_true` on wasm.
			is_eq : I64x2, I64x2 -> Bool
			is_eq = |a, b| a.to_u128_bits() == b.to_u128_bits()

			## Feed an [I64x2] into a [Hasher].
			to_hash : I64x2, Hasher -> Hasher
			to_hash = |vector, hasher| Hasher.write_u128(hasher, vector.to_u128_bits())

			## Render the lanes for debugging, e.g. `I64x2(-1, 2)`.
			to_inspect : I64x2 -> Str
			to_inspect = |vector| {
				lane0 = I64.to_str(I64x2.get_lane(vector, 0))
				lane1 = I64.to_str(I64x2.get_lane(vector, 1))
				spare = lane0.count_utf8_bytes() + lane1.count_utf8_bytes() + 3
				"I64x2(".reserve(spare)
					.concat(lane0)
					.concat(", ")
					.concat(lane1)
					.concat(")")
			}

			## The vector's 128 bits as a [U128]. Lane `i` occupies bits
			## `[i * 64, (i + 1) * 64)`. Free at runtime—no instructions.
			to_u128_bits : I64x2 -> U128

			## Build an [I64x2] from 128 raw bits. Free at runtime—no
			## instructions.
			from_u128_bits : U128 -> I64x2

			## Reinterpret the same 128 bits as a [U8x16]. Free at runtime.
			to_u8x16_bits : I64x2 -> U8x16
			to_u8x16_bits = |vector| U8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I8x16]. Free at runtime.
			to_i8x16_bits : I64x2 -> I8x16
			to_i8x16_bits = |vector| I8x16.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U16x8]. Free at runtime.
			to_u16x8_bits : I64x2 -> U16x8
			to_u16x8_bits = |vector| U16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I16x8]. Free at runtime.
			to_i16x8_bits : I64x2 -> I16x8
			to_i16x8_bits = |vector| I16x8.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U32x4]. Free at runtime.
			to_u32x4_bits : I64x2 -> U32x4
			to_u32x4_bits = |vector| U32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as an [I32x4]. Free at runtime.
			to_i32x4_bits : I64x2 -> I32x4
			to_i32x4_bits = |vector| I32x4.from_u128_bits(vector.to_u128_bits())

			## Reinterpret the same 128 bits as a [U64x2]. Free at runtime.
			to_u64x2_bits : I64x2 -> U64x2
			to_u64x2_bits = |vector| U64x2.from_u128_bits(vector.to_u128_bits())

			## Add lane-wise, each lane wrapping mod 2^64 (two's complement). Each
			## lane widens to a [U128] for the add so the intermediate cannot
			## overflow, then wraps back to 64 bits.
			##
			## Lowers to `paddq` on x86-64, `add` (2×64-bit) on AArch64 NEON, and
			## `i64x2.add` on wasm.
			plus_wrap : I64x2, I64x2 -> I64x2

			## Subtract lane-wise, each lane wrapping mod 2^64 (two's complement).
			## Each lane widens to a [U128] and borrows 2^64 before subtracting so
			## the intermediate stays non-negative, then wraps back to 64 bits.
			##
			## Lowers to `psubq` on x86-64, `sub` (2×64-bit) on AArch64 NEON, and
			## `i64x2.sub` on wasm.
			minus_wrap : I64x2, I64x2 -> I64x2

			## Negate each lane, wrapping mod 2^64 (two's complement). Negating 0
			## yields 0, and negating [I64.lowest] yields itself (its magnitude is
			## not representable), matching the scalar wrapping negation.
			##
			## Lowers to `psubq` from a zero register on x86-64, `neg` on AArch64
			## NEON, and `i64x2.neg` on wasm.
			## ```roc
			## expect I64x2.splat(5).negate_wrap().get_lane(0) == -5
			## ```
			negate_wrap : I64x2 -> I64x2

			## Returns the bitwise AND of the two vectors' 128 bits.
			##
			## Lowers to `pand` on x86-64, `and` on AArch64 NEON, and
			## `v128.and` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1000 == 8
			## expect I64x2.splat(0b0000_1100).bitwise_and(I64x2.splat(0b0000_1010)) == I64x2.splat(0b0000_1000)
			##
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1000
			## # 0b0001_1111 == 31
			## # 0b0001_1000 == 24
			## expect I64x2.splat(-8).bitwise_and(I64x2.splat(0b0001_1111)) == I64x2.splat(0b0001_1000)
			## ```
			bitwise_and : I64x2, I64x2 -> I64x2

			## Returns the bitwise OR of the two vectors' 128 bits.
			##
			## Lowers to `por` on x86-64, `orr` on AArch64 NEON, and `v128.or`
			## on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_1110 == 14
			## expect I64x2.splat(0b0000_1100).bitwise_or(I64x2.splat(0b0000_1010)) == I64x2.splat(0b0000_1110)
			##
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1000
			## # 0b0000_0101 == 5
			## # -3 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1101
			## expect I64x2.splat(-8).bitwise_or(I64x2.splat(0b0000_0101)) == I64x2.splat(-3)
			## ```
			bitwise_or : I64x2, I64x2 -> I64x2

			## Returns the bitwise XOR of the two vectors' 128 bits.
			##
			## Lowers to `pxor` on x86-64, `eor` on AArch64 NEON, and
			## `v128.xor` on wasm.
			## ```roc
			## # 0b0000_1100 == 12
			## # 0b0000_1010 == 10
			## # 0b0000_0110 == 6
			## expect I64x2.splat(0b0000_1100).bitwise_xor(I64x2.splat(0b0000_1010)) == I64x2.splat(0b0000_0110)
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1010
			## expect I64x2.splat(-1).bitwise_xor(I64x2.splat(0b0000_0101)) == I64x2.splat(-6)
			## ```
			bitwise_xor : I64x2, I64x2 -> I64x2

			## Flips every one of the vector's 128 bits.
			##
			## Lowers to `pxor` with all-ones on x86-64, `mvn` on AArch64 NEON,
			## and `v128.not` on wasm.
			## ```roc
			## # 0b0000_0101 == 5
			## # -6 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1010
			## expect I64x2.splat(0b0000_0101).bitwise_not() == I64x2.splat(-6)
			## ```
			bitwise_not : I64x2 -> I64x2

			## Bitwise select: for each of the 128 bits, take the bit from
			## `if_set` where this mask vector has a 1, and from `if_clear`
			## where it has a 0. Combined with the `_lanes` comparisons, this
			## is the branchless lane-wise `if`.
			##
			## Lowers to `pand`/`pandn`/`por` on x86-64, `bsl` on AArch64 NEON,
			## and `v128.bitselect` on wasm.
			## ```roc
			## # 0b0011_1100 == 60
			## # 0b0101_0101 == 85
			## # 0b0110_0110 == 102
			## # 0b0101_0110 == 86
			## expect I64x2.splat(0b0011_1100).bit_select(I64x2.splat(0b0101_0101), I64x2.splat(0b0110_0110)) == I64x2.splat(0b0101_0110)
			## ```
			bit_select : I64x2, I64x2, I64x2 -> I64x2

			## Compare lane-wise for equality: each result lane is all-ones where
			## the lanes are equal and 0 where they differ.
			##
			## Lowers to `pcmpeqq` (SSE4.1) on x86-64, `cmeq` on AArch64 NEON, and
			## `i64x2.eq` on wasm.
			eq_lanes : I64x2, I64x2 -> I64x2

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## greater than b's (signed), else 0.
			##
			## Lowers to `pcmpgtq` (SSE4.2) on x86-64, `cmgt` on AArch64 NEON, and
			## `i64x2.gt_s` on wasm.
			gt_lanes : I64x2, I64x2 -> I64x2

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## less than b's (signed), else 0. See [I64x2.gt_lanes] for the
			## per-target lowerings.
			lt_lanes : I64x2, I64x2 -> I64x2
			lt_lanes = |a, b| I64x2.gt_lanes(b, a)

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## greater than or equal to b's (signed), else 0.
			##
			## Lowers to `pcmpgtq` + `pcmpeqq` + `por` on x86-64, `cmge` on AArch64
			## NEON, and `i64x2.ge_s` on wasm.
			gte_lanes : I64x2, I64x2 -> I64x2

			## Compare lane-wise: each result lane is all-ones where a's lane is
			## less than or equal to b's (signed), else 0. See [I64x2.gte_lanes]
			## for the per-target lowerings.
			lte_lanes : I64x2, I64x2 -> I64x2
			lte_lanes = |a, b| I64x2.gte_lanes(b, a)

			## One bit per lane (lane 0 in bit 0): 1 where the lane's most
			## significant (sign) bit is set. On the all-0/all-1 masks produced
			## by the `_lanes` comparisons, this packs the results into a [U8] for
			## scalar decision-making.
			##
			## Lowers to `movmskpd` on x86-64, a short emulated sequence on AArch64
			## NEON (no single instruction), and `i64x2.bitmask` on wasm.
			## ```roc
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_0010 == 2
			## expect I64x2.splat(0).with_lane(1, -1).to_bitmask() == 0b0000_0010
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_0011 == 3
			## expect I64x2.splat(-1).to_bitmask() == 0b0000_0011
			## ```
			to_bitmask : I64x2 -> U8

			## Returns `Bool.True` if any lane's most significant bit is set.
			## On comparison masks: "did any lane match?"
			any_lanes_set : I64x2 -> Bool
			any_lanes_set = |vector| I64x2.to_bitmask(vector) != 0

			## Returns `Bool.True` if every lane's most significant bit is set.
			## On comparison masks: "did all lanes match?"
			all_lanes_set : I64x2 -> Bool
			all_lanes_set = |vector| I64x2.to_bitmask(vector) == 3

			## Shift every lane's bits left by the same count. The count is
			## taken modulo 64: shifting by 64 leaves every lane unchanged and
			## shifting by 65 shifts by 1, matching [I64.shl_wrap].
			##
			## Lowers to `psllq` on x86-64 with the count masked to the lane
			## width first, `shl` on AArch64 NEON taking the pre-masked count,
			## and `i64x2.shl` on wasm, which masks the count natively.
			## ```roc
			## # 0b0000_0101 == 5
			## # 0b0001_0100 == 20
			## expect I64x2.splat(0b0000_0101).shl_wrap(2) == I64x2.splat(0b0001_0100)
			##
			## # 0b0000_0001 == 1
			## expect I64x2.splat(0b0000_0001).shl_wrap(64) == I64x2.splat(0b0000_0001)
			## ```
			shl_wrap : I64x2, U8 -> I64x2

			## Shift every lane's bits right by the same count, replicating the
			## sign bit into the vacated high bits (arithmetic shift). The count
			## is taken modulo 64: shifting by 64 leaves every lane unchanged and
			## shifting by 65 shifts by 1, matching [I64.shr_wrap].
			##
			## x86-64 has no signed 64-bit lane shift below AVX-512, so this lowers
			## to a `psrlq` + sign-fixup sequence, with the count masked to the
			## lane width first; AArch64 NEON `sshr` takes the pre-masked count;
			## wasm `i64x2.shr_s` masks the count natively.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I64x2.splat(0b0101_0000).shr_wrap(3) == I64x2.splat(0b0000_1010)
			##
			## # -32 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1110_0000
			## # -8 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1000
			## expect I64x2.splat(-32).shr_wrap(2) == I64x2.splat(-8)
			##
			## # 0b0010_0000 == 32
			## expect I64x2.splat(0b0010_0000).shr_wrap(64) == I64x2.splat(0b0010_0000)
			## ```
			shr_wrap : I64x2, U8 -> I64x2

			## Shift every lane's bits right by the same count, filling the
			## vacated high bits with zeros. The count is taken modulo 64:
			## shifting by 64 leaves every lane unchanged and shifting by 65
			## shifts by 1, matching [I64.shr_zf_wrap].
			##
			## Lowers to `psrlq` on x86-64 with the count masked to the lane
			## width first, `ushr` on AArch64 NEON taking the pre-masked count,
			## and `i64x2.shr_u` on wasm, which masks the count natively.
			## ```roc
			## # 0b0101_0000 == 80
			## # 0b0000_1010 == 10
			## expect I64x2.splat(0b0101_0000).shr_zf_wrap(3) == I64x2.splat(0b0000_1010)
			##
			## # -1 == 0b1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111_1111
			## # 0b0000_1111 == 15
			## expect I64x2.splat(-1).shr_zf_wrap(60) == I64x2.splat(0b0000_1111)
			##
			## # 0b0010_0000 == 32
			## expect I64x2.splat(0b0010_0000).shr_zf_wrap(64) == I64x2.splat(0b0010_0000)
			## ```
			shr_zf_wrap : I64x2, U8 -> I64x2

			## The value of the lane at the given index. Crashes if the index
			## is 2 or greater. (Lane indices are expected to be compile-time
			## constants in practice.)
			##
			## Lowers to `pextrq` (SSE4.1) on x86-64, `smov` on AArch64 NEON, and
			## `i64x2.extract_lane` on wasm.
			get_lane : I64x2, U64 -> I64
			get_lane = |vector, index|
				if index >= 2 {
					crash "I64x2.get_lane: lane index out of range"
				} else {
					simd_i64x2_get_lane_unchecked(vector, index)
				}

			## Returns the vector with the lane at the given index replaced by
			## the given value. Crashes if the index is 2 or greater.
			##
			## Lowers to `pinsrq` (SSE4.1) on x86-64, `ins` on AArch64 NEON, and
			## `i64x2.replace_lane` on wasm.
			with_lane : I64x2, U64, I64 -> I64x2
			with_lane = |vector, index, value|
				if index >= 2 {
					crash "I64x2.with_lane: lane index out of range"
				} else {
					simd_i64x2_with_lane_unchecked(vector, index, value)
				}

			## Returns a vector with every lane set to the lane of this vector
			## at the given index. Crashes if the index is 2 or greater.
			##
			## Lowers to `pshufd` with a constant pattern on x86-64, `dup` (lane
			## form) on AArch64 NEON, and a constant `i8x16.shuffle` on wasm.
			broadcast_lane : I64x2, U64 -> I64x2
			broadcast_lane = |vector, index| I64x2.splat(I64x2.get_lane(vector, index))

			## Interleave the low lanes of the two vectors: result lanes are
			## `a0, b0`. With [I64x2.interleave_hi], this is the building block of
			## matrix transposes and of widening data.
			##
			## Lowers to `punpcklqdq` on x86-64, `zip1` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_lo : I64x2, I64x2 -> I64x2

			## Interleave the high lanes of the two vectors: result lanes are
			## `a1, b1`.
			##
			## Lowers to `punpckhqdq` on x86-64, `zip2` on AArch64 NEON, and a
			## constant `i8x16.shuffle` on wasm.
			interleave_hi : I64x2, I64x2 -> I64x2

			## Returns the vector with its 2 lanes in reverse order.
			##
			## Lowers to `pshufd` with a constant pattern on x86-64, `ext` on
			## AArch64 NEON, and a constant `i8x16.shuffle` on wasm.
			reverse_lanes : I64x2 -> I64x2

			## The wrapping sum of both lanes (mod 2^64, two's complement). Both
			## lanes widen to a [U128] for the add so the intermediate cannot
			## overflow, then wrap back to 64 signed bits.
			##
			## Lowers to `paddq` + a shuffle on x86-64, `addp` (scalar `d`-form)
			## on AArch64 NEON, and an emulated sequence on wasm.
			## ```roc
			## expect I64x2.splat(-3).sum_lanes_wrap() == -6
			## ```
			sum_lanes_wrap : I64x2 -> I64

			## Read 16 bytes starting at the given byte index, as lanes in
			## little-endian order. Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`. Any alignment is fine.
			##
			## Lowers to `movdqu` on x86-64, `ldr` (Q register) on AArch64,
			## and `v128.load` on wasm.
			load : List(U8), U64 -> Try(I64x2, [OutOfBounds])
			load = |bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_i64x2_load_16_unchecked(bytes, index))
				}
			}

			## Write these 16 bytes into the list starting at the given byte
			## index (in place when the list is unique), little-endian.
			## Returns `Err(OutOfBounds)` unless
			## `index + 16 <= List.len(bytes)`.
			##
			## Lowers to `movdqu` (store form) on x86-64, `str` (Q register)
			## on AArch64, and `v128.store` on wasm.
			store : I64x2, List(U8), U64 -> Try(List(U8), [OutOfBounds])
			store = |vector, bytes, index| {
				len = List.len(bytes)
				# 16 items starting at `index` fit when `index < len - 15`. That
				# limit depends only on the list, so a loop that reads repeatedly hoists
				# it and keeps just the one comparison of `index` against it. The
				# subtraction saturates, so a list shorter than that has a limit of
				# zero, which no index is below.
				if index >= len.minus_saturated(15) {
					Err(OutOfBounds)
				} else {
					Ok(simd_i64x2_store_16_unchecked(vector, bytes, index))
				}
			}

			## Append these 16 bytes (little-endian) to the end of the list.
			append_to : I64x2, List(U8) -> List(U8)

		}
	}
}

StrUtf8Problem := [
	InvalidStartByte,
	UnexpectedEndOfSequence,
	ExpectedContinuation,
	OverlongEncoding,
	CodepointTooLarge,
	EncodesSurrogateHalf,
].{
	is_eq : Str.Utf8Problem, Str.Utf8Problem -> Bool
}

StrUtf16Problem := [UnpairedHighSurrogate, UnpairedLowSurrogate, UnexpectedEndOfSequence].{
	is_eq : Str.Utf16Problem, Str.Utf16Problem -> Bool
}

StrUtf32Problem := [CodePointTooLarge, SurrogateCodePoint, UnexpectedEndOfSequence].{
	is_eq : Str.Utf32Problem, Str.Utf32Problem -> Bool
}

hasher_start : U64 -> Hasher
hasher_start = |seed| { state: seed }

hasher_finish : Hasher -> U64

dict_pseudo_seed : () -> U64

crypto_sha256_hash_bytes : List(U8) -> List(U8)

crypto_sha256_hasher_empty : () -> List(U8)

crypto_sha256_hasher_write : List(U8), List(U8) -> List(U8)

crypto_sha256_hasher_finish : List(U8) -> List(U8)

crypto_blake3_hash_bytes : List(U8) -> List(U8)

crypto_blake3_hasher_empty : () -> List(U8)

crypto_blake3_hasher_write : List(U8), List(U8) -> List(U8)

crypto_blake3_hasher_finish : List(U8) -> List(U8)

crypto_digest_is_eq : List(U8), List(U8) -> Bool

dict_seed : () -> U64
dict_seed = || dict_pseudo_seed()

combine_unordered_hashes : U64, U64 -> U64
combine_unordered_hashes = |a, b| U64.bitwise_xor(a, b)

dict_empty_bucket : Dict.DictBucket
dict_empty_bucket = { dist_and_fingerprint: 0, entry_index: 0 }

dict_dist_inc : U32
dict_dist_inc = U32.shl_wrap(1, 8)

dict_fingerprint_mask : U32
dict_fingerprint_mask = dict_dist_inc - 1

dict_initial_shifts : U8
dict_initial_shifts = 61

dict_runtime_seed_bit : U8
dict_runtime_seed_bit = 128

dict_shifts_mask : U8
dict_shifts_mask = 127

dict_min_shifts : U8
dict_min_shifts = 32

dict_max_bucket_count : U64
dict_max_bucket_count = 4294967296

dict_max_entry_count : U64
dict_max_entry_count = 4294967296

dict_actual_shifts : U8 -> U8
dict_actual_shifts = |shifts| U8.bitwise_and(shifts, dict_shifts_mask)

dict_shifts_for_current_seed : U8 -> U8
dict_shifts_for_current_seed = |shifts| {
	actual = dict_actual_shifts(shifts)
	seed_high_byte = U64.to_u8_wrap(U64.shr_zf_wrap(dict_seed(), 56))
	runtime_bit = U8.bitwise_and(seed_high_byte, dict_runtime_seed_bit)
	U8.bitwise_or(actual, runtime_bit)
}

dict_seed_for_shifts : U8 -> U64
dict_seed_for_shifts = |shifts| {
	seed_mask_i8 = I8.shr_wrap(U8.to_i8_wrap(shifts), 7)
	seed_mask = I8.to_u64_wrap(seed_mask_i8)
	U64.bitwise_and(dict_seed(), seed_mask)
}

dict_bucket_count_for_shifts : U8 -> U64
dict_bucket_count_for_shifts = |shifts| U64.shl_wrap(1, 64 - dict_actual_shifts(shifts))

dict_max_entries_for_bucket_count : U64 -> U64
dict_max_entries_for_bucket_count = |bucket_count|
	if bucket_count == 0 {
		0
	} else if bucket_count == dict_max_bucket_count {
		dict_max_entry_count
	} else {
		(bucket_count * 4) / 5
	}

dict_shifts_for_capacity : U64 -> U8
dict_shifts_for_capacity = |requested| {
	if requested > dict_max_entry_count {
		crash "Dict capacity overflow"
	}

	var $shifts = dict_initial_shifts
	while $shifts > dict_min_shifts and dict_max_entries_for_bucket_count(dict_bucket_count_for_shifts($shifts)) < requested {
		$shifts = $shifts - 1
	}

	$shifts
}

dict_allocate_buckets_for_capacity : U64 -> Dict.DictMetadata
dict_allocate_buckets_for_capacity = |requested| {
	if requested == 0 {
		{ buckets: [], max_entries_before_grow: 0, shifts: dict_shifts_for_current_seed(dict_initial_shifts) }
	} else {
		shifts = dict_shifts_for_current_seed(dict_shifts_for_capacity(requested))
		bucket_count = dict_bucket_count_for_shifts(shifts)
		{
			buckets: List.repeat(dict_empty_bucket, bucket_count),
			max_entries_before_grow: dict_max_entries_for_bucket_count(bucket_count),
			shifts,
		}
	}
}

# Returns an empty bucket table to fill with `needed` entries. The given table is
# emptied in place when nothing else refers to it. Otherwise the result is a new
# table sized for those entries, so a shared table is never copied.
dict_empty_table : Dict.DictMetadata, U64 -> Dict.DictMetadata
dict_empty_table = |table, needed| {
	buckets = list_map_prepare_reuse(table.buckets)
	if list_owned_unique(buckets) == 1 {
		{
			buckets: dict_empty_owned_buckets(buckets),
			max_entries_before_grow: table.max_entries_before_grow,
			shifts: dict_shifts_for_current_seed(table.shifts),
		}
	} else {
		dict_allocate_buckets_for_capacity(needed)
	}
}

# Empties a bucket table as `List.clear` empties a list: in place when nothing
# else refers to it, into a new table when it was built at compile time, and
# otherwise to no table at all.
dict_clear_buckets : List(Dict.DictBucket) -> List(Dict.DictBucket)
dict_clear_buckets = |table| {
	buckets = list_map_prepare_reuse(table)
	if list_owned_unique(buckets) == 1 {
		dict_empty_owned_buckets(buckets)
	} else {
		bucket_count = List.len(buckets)
		var $cleared = List.clear(buckets)
		if List.capacity($cleared) > 0 {
			var $index = 0
			while $index < bucket_count {
				$cleared = list_append_unsafe($cleared, dict_empty_bucket)
				$index = $index + 1
			}
		}
		$cleared
	}
}

# Empties every bucket of a table nothing else refers to.
dict_empty_owned_buckets : List(Dict.DictBucket) -> List(Dict.DictBucket)
dict_empty_owned_buckets = |buckets| {
	bucket_count = List.len(buckets)
	var $emptied = buckets
	var $index = 0
	while $index < bucket_count {
		$emptied = list_move_in_unsafe($emptied, $index, dict_empty_bucket)
		$index = $index + 1
	}
	$emptied
}

dict_add_capacity : U64, U64 -> U64
dict_add_capacity = |a, b|
	if b > U64.highest - a {
		crash "Dict capacity overflow"
	} else {
		a + b
	}

dict_hash_key : k, U8 -> U64
	where [k.to_hash : k, Hasher -> Hasher]
dict_hash_key = |key, shifts| hasher_finish(key.to_hash(hasher_start(dict_seed_for_shifts(shifts))))

dict_entry_index_from_u64 : U64 -> U32
dict_entry_index_from_u64 = |index|
	if index > U32.to_u64(U32.highest) {
		crash "Dict entry index overflow"
	} else {
		U64.to_u32_wrap(index)
	}

dict_bucket_index_from_hash : U64, U8 -> U64
dict_bucket_index_from_hash = |hash, shifts| U64.shr_zf_wrap(hash, dict_actual_shifts(shifts))

dict_dist_and_fingerprint_from_hash : U64 -> U32
dict_dist_and_fingerprint_from_hash = |hash| {
	fingerprint = U32.bitwise_and(U64.to_u32_wrap(hash), dict_fingerprint_mask)
	U32.bitwise_or(fingerprint, dict_dist_inc)
}

dict_increment_dist : U32 -> U32
dict_increment_dist = |dist_and_fingerprint| dist_and_fingerprint + dict_dist_inc

dict_decrement_dist : U32 -> U32
dict_decrement_dist = |dist_and_fingerprint| dist_and_fingerprint - dict_dist_inc

dict_next_bucket_index : U64, U64 -> U64
dict_next_bucket_index = |bucket_index, bucket_count|
	if bucket_index + 1 == bucket_count {
		0
	} else {
		bucket_index + 1
	}

# The entry list and the bucket table are sized separately: the table rounds
# up to a power of two, so its growth threshold can exceed the room in the
# entry list, and an entry list can outgrow the threshold through appends.
# The dictionary holds new entries without growing only while both have room.
dict_data_capacity : Dict.DictData(k, v) -> U64
dict_data_capacity = |data| List.capacity(data.entries).min(data.max_entries_before_grow)

dict_ensure_capacity : Dict.DictData(k, v), U64 -> Dict.DictData(k, v)
	where [k.to_hash : k, Hasher -> Hasher]
dict_ensure_capacity = |data, desired| {
	if desired <= data.max_entries_before_grow {
		data
	} else {
		# `Dict.clear` can leave an entry list with room and no table. The next
		# table is sized for that room, so refilling it does not grow again.
		table_capacity = if List.is_empty(data.buckets) {
			desired.max(List.capacity(data.entries).min(dict_max_entry_count))
		} else {
			desired
		}
		metadata = dict_allocate_buckets_for_capacity(table_capacity)
		entries_len = List.len(data.entries)
		entries = List.reserve(data.entries, desired - entries_len)
		buckets = dict_fill_buckets_from_entries(metadata.buckets, entries, metadata.shifts)
		{ entries, buckets, max_entries_before_grow: metadata.max_entries_before_grow, shifts: metadata.shifts }
	}
}

# Report reseeding explicitly so the caller never has to retain the old data
# and compare its fields after ownership has moved into the prepared result.
dict_prepare_for_insert : Dict.DictData(k, v) -> { data : Dict.DictData(k, v), reseeded : Bool }
	where [k.to_hash : k, Hasher -> Hasher]
dict_prepare_for_insert = |data| {
	shifts = dict_shifts_for_current_seed(data.shifts)
	if shifts == data.shifts {
		{ data, reseeded: False }
	} else {
		empty_buckets = List.map(data.buckets, |_| dict_empty_bucket)
		buckets = dict_fill_buckets_from_entries(empty_buckets, data.entries, shifts)
		{
			data: { entries: data.entries, buckets, max_entries_before_grow: data.max_entries_before_grow, shifts },
			reseeded: True,
		}
	}
}

dict_insert_missing_data : Dict.DictData(k, v), { bucket_index : U64, dist_and_fingerprint : U32 }, k, v -> Dict.DictData(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
dict_insert_missing_data = |data, missing, key, value| {
	if List.len(data.entries) < data.max_entries_before_grow {
		dict_insert_new_data(data, missing.bucket_index, missing.dist_and_fingerprint, key, value)
	} else {
		prepared = dict_ensure_capacity(data, dict_add_capacity(List.len(data.entries), 1))
		match dict_find(prepared, key) {
			Found(_) => {
				crash "Dict invariant violated: found duplicate after growth"
			}
			Missing(grown_missing) => dict_insert_new_data(prepared, grown_missing.bucket_index, grown_missing.dist_and_fingerprint, key, value)
		}
	}
}

dict_insert_absent_data : Dict.DictData(k, v), { bucket_index : U64, dist_and_fingerprint : U32 }, k, v -> Dict.DictData(k, v)
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
dict_insert_absent_data = |data, missing, key, value| {
	prepared = dict_prepare_for_insert(data)
	if prepared.reseeded {
		match dict_find(prepared.data, key) {
			Found(_) => {
				crash "Dict invariant violated: found duplicate after seed change"
			}
			Missing(reseeded_missing) => dict_insert_missing_data(prepared.data, reseeded_missing, key, value)
		}
	} else {
		dict_insert_missing_data(prepared.data, missing, key, value)
	}
}

dict_find : Dict.DictData(k, v), k -> [Found({ bucket_index : U64, entry_index : U64, value : v }), Missing({ bucket_index : U64, dist_and_fingerprint : U32 })]
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
dict_find = |data, key| {
	if List.is_empty(data.entries) {
		if List.is_empty(data.buckets) {
			Missing({ bucket_index: 0, dist_and_fingerprint: 0 })
		} else {
			hash = dict_hash_key(key, data.shifts)
			Missing({
				bucket_index: dict_bucket_index_from_hash(hash, data.shifts),
				dist_and_fingerprint: dict_dist_and_fingerprint_from_hash(hash),
			})
		}
	} else if List.is_empty(data.buckets) {
		crash "Dict invariant violated: entries without buckets"
	} else {
		hash = dict_hash_key(key, data.shifts)
		dict_find_from(
			data.buckets,
			data.entries,
			dict_bucket_index_from_hash(hash, data.shifts),
			dict_dist_and_fingerprint_from_hash(hash),
			key,
		)
	}
}

# Keep the threaded data inside the selected outcome. Returning `(data,
# outcome)` would create parallel owners that remain live across the match.
dict_find_for_insert : Dict.DictData(k, v), k -> [Found({ data : Dict.DictData(k, v), bucket_index : U64, entry_index : U64 }), Missing({ data : Dict.DictData(k, v), bucket_index : U64, dist_and_fingerprint : U32 })]
	where [k.is_eq : k, k -> Bool, k.to_hash : k, Hasher -> Hasher]
dict_find_for_insert = |data, key| {
	insert_outcome = if List.is_empty(data.entries) {
		if List.is_empty(data.buckets) {
			Missing({ bucket_index: 0, dist_and_fingerprint: 0 })
		} else {
			hash = dict_hash_key(key, data.shifts)
			Missing({
				bucket_index: dict_bucket_index_from_hash(hash, data.shifts),
				dist_and_fingerprint: dict_dist_and_fingerprint_from_hash(hash),
			})
		}
	} else if List.is_empty(data.buckets) {
		crash "Dict invariant violated: entries without buckets"
	} else {
		hash = dict_hash_key(key, data.shifts)
		dict_find_for_insert_from(
			data.buckets,
			data.entries,
			dict_bucket_index_from_hash(hash, data.shifts),
			dict_dist_and_fingerprint_from_hash(hash),
			key,
		)
	}
	match insert_outcome {
		Found(found) => Found({ data, bucket_index: found.bucket_index, entry_index: found.entry_index })
		Missing(missing) => Missing({ data, bucket_index: missing.bucket_index, dist_and_fingerprint: missing.dist_and_fingerprint })
	}
}

dict_find_for_insert_from : List(Dict.DictBucket), List((k, v)), U64, U32, k -> [Found({ bucket_index : U64, entry_index : U64 }), Missing({ bucket_index : U64, dist_and_fingerprint : U32 })]
	where [k.is_eq : k, k -> Bool]
dict_find_for_insert_from = |buckets, entries, bucket_index, dist_and_fingerprint, key| {
	bucket = list_get_unsafe(buckets, bucket_index)
	if dist_and_fingerprint == bucket.dist_and_fingerprint {
		entry_index = U32.to_u64(bucket.entry_index)
		(found_key, _) = list_get_unsafe(entries, entry_index)
		if found_key == key {
			Found({ bucket_index, entry_index })
		} else {
			dict_find_for_insert_from(buckets, entries, dict_next_bucket_index(bucket_index, List.len(buckets)), dict_increment_dist(dist_and_fingerprint), key)
		}
	} else if dist_and_fingerprint > bucket.dist_and_fingerprint {
		Missing({ bucket_index, dist_and_fingerprint })
	} else {
		dict_find_for_insert_from(buckets, entries, dict_next_bucket_index(bucket_index, List.len(buckets)), dict_increment_dist(dist_and_fingerprint), key)
	}
}

dict_find_from : List(Dict.DictBucket), List((k, v)), U64, U32, k -> [Found({ bucket_index : U64, entry_index : U64, value : v }), Missing({ bucket_index : U64, dist_and_fingerprint : U32 })]
	where [k.is_eq : k, k -> Bool]
dict_find_from = |buckets, entries, bucket_index, dist_and_fingerprint, key| {
	bucket = list_get_unsafe(buckets, bucket_index)
	if dist_and_fingerprint == bucket.dist_and_fingerprint {
		entry_index = U32.to_u64(bucket.entry_index)
		(found_key, found_value) = list_get_unsafe(entries, entry_index)
		if found_key == key {
			Found({ bucket_index, entry_index, value: found_value })
		} else {
			dict_find_from(buckets, entries, dict_next_bucket_index(bucket_index, List.len(buckets)), dict_increment_dist(dist_and_fingerprint), key)
		}
	} else if dist_and_fingerprint > bucket.dist_and_fingerprint {
		Missing({ bucket_index, dist_and_fingerprint })
	} else {
		dict_find_from(buckets, entries, dict_next_bucket_index(bucket_index, List.len(buckets)), dict_increment_dist(dist_and_fingerprint), key)
	}
}

dict_insert_new_data : Dict.DictData(k, v), U64, U32, k, v -> Dict.DictData(k, v)
dict_insert_new_data = |data, bucket_index, dist_and_fingerprint, key, value| {
	if List.is_empty(data.buckets) {
		crash "Dict invariant violated: insert into empty bucket table"
	}

	entry_index = List.len(data.entries)
	entry_index_u32 = dict_entry_index_from_u64(entry_index)
	entries = List.append(data.entries, (key, value))
	buckets = dict_place_and_shift_up(data.buckets, { dist_and_fingerprint, entry_index: entry_index_u32 }, bucket_index)
	{ entries, buckets, max_entries_before_grow: data.max_entries_before_grow, shifts: data.shifts }
}

dict_remove_bucket_data : Dict.DictData(k, v), U64 -> Dict.DictData(k, v)
	where [k.to_hash : k, Hasher -> Hasher]
dict_remove_bucket_data = |data, bucket_index| {
	unlinked = dict_unlink_bucket(data.buckets, bucket_index)
	removed_entry_index_u64 = U32.to_u64(unlinked.entry_index)

	last_entry_index = List.len(data.entries) - 1
	if removed_entry_index_u64 == last_entry_index {
		{
			entries: List.drop_last(data.entries, 1),
			buckets: unlinked.buckets,
			max_entries_before_grow: data.max_entries_before_grow,
			shifts: data.shifts,
		}
	} else {
		entries_swapped = list_swap_unsafe(data.entries, removed_entry_index_u64, last_entry_index)
		(moved_key, _) = list_get_unsafe(entries_swapped, removed_entry_index_u64)
		buckets = dict_relink_moved_entry(unlinked.buckets, moved_key, data.shifts, last_entry_index, unlinked.entry_index)

		{
			entries: List.drop_last(entries_swapped, 1),
			buckets,
			max_entries_before_grow: data.max_entries_before_grow,
			shifts: data.shifts,
		}
	}
}

# Removes the entry that the bucket at `bucket_index` names, when the entries
# list is uniquely owned and that entry has already been moved out of its slot.
# The last entry moves into the vacated slot and the length is cut, so no entry
# is released here: the moved-out entry belongs to whoever moved it out.
dict_remove_vacated_bucket_data : Dict.DictData(k, v), U64 -> Dict.DictData(k, v)
	where [k.to_hash : k, Hasher -> Hasher]
dict_remove_vacated_bucket_data = |data, bucket_index| {
	unlinked = dict_unlink_bucket(data.buckets, bucket_index)
	removed_entry_index_u64 = U32.to_u64(unlinked.entry_index)

	vacated = data.entries
	last_entry_index = List.len(vacated) - 1
	if removed_entry_index_u64 == last_entry_index {
		{
			entries: list_set_len_unsafe(vacated, last_entry_index),
			buckets: unlinked.buckets,
			max_entries_before_grow: data.max_entries_before_grow,
			shifts: data.shifts,
		}
	} else {
		filled = list_move_in_unsafe(vacated, removed_entry_index_u64, list_move_out_unsafe(vacated, last_entry_index))
		entries = list_set_len_unsafe(filled, last_entry_index)
		(moved_key, _) = list_get_unsafe(entries, removed_entry_index_u64)
		buckets = dict_relink_moved_entry(unlinked.buckets, moved_key, data.shifts, last_entry_index, unlinked.entry_index)

		{
			entries,
			buckets,
			max_entries_before_grow: data.max_entries_before_grow,
			shifts: data.shifts,
		}
	}
}

# Takes the bucket at `bucket_index` out of its probe sequence, returning the
# bucket table without it and the index of the entry it named.
dict_unlink_bucket : List(Dict.DictBucket), U64 -> { buckets : List(Dict.DictBucket), entry_index : U32 }
dict_unlink_bucket = |buckets, bucket_index| {
	removed_bucket = list_get_unsafe(buckets, bucket_index)
	removed = dict_remove_bucket_from_probe(buckets, bucket_index)
	{
		buckets: list_set_unsafe(removed.buckets, removed.empty_bucket_index, dict_empty_bucket),
		entry_index: removed_bucket.entry_index,
	}
}

# Points the bucket that names the entry at `from_index`, whose key is
# `moved_key`, at `to_index` instead, after that entry moved there.
dict_relink_moved_entry : List(Dict.DictBucket), k, U8, U64, U32 -> List(Dict.DictBucket)
	where [k.to_hash : k, Hasher -> Hasher]
dict_relink_moved_entry = |buckets, moved_key, shifts, from_index, to_index| {
	moved_hash = dict_hash_key(moved_key, shifts)
	moved_base_bucket_index = dict_bucket_index_from_hash(moved_hash, shifts)
	moved_bucket_index = dict_scan_for_entry_index(buckets, moved_base_bucket_index, dict_entry_index_from_u64(from_index))
	moved_bucket = list_get_unsafe(buckets, moved_bucket_index)
	list_set_unsafe(
		buckets,
		moved_bucket_index,
		{ dist_and_fingerprint: moved_bucket.dist_and_fingerprint, entry_index: to_index },
	)
}

dict_remove_bucket_from_probe : List(Dict.DictBucket), U64 -> { buckets : List(Dict.DictBucket), empty_bucket_index : U64 }
dict_remove_bucket_from_probe = |buckets, bucket_index| {
	next_index = dict_next_bucket_index(bucket_index, List.len(buckets))
	next_bucket = list_get_unsafe(buckets, next_index)
	if next_bucket.dist_and_fingerprint >= dict_dist_inc + dict_dist_inc {
		shifted = {
			dist_and_fingerprint: dict_decrement_dist(next_bucket.dist_and_fingerprint),
			entry_index: next_bucket.entry_index,
		}
		dict_remove_bucket_from_probe(list_set_unsafe(buckets, bucket_index, shifted), next_index)
	} else {
		{ buckets, empty_bucket_index: bucket_index }
	}
}

dict_scan_for_entry_index : List(Dict.DictBucket), U64, U32 -> U64
dict_scan_for_entry_index = |buckets, bucket_index, entry_index| {
	bucket = list_get_unsafe(buckets, bucket_index)
	if bucket.dist_and_fingerprint == 0 {
		crash "Dict invariant violated: moved entry bucket not found"
	} else if bucket.entry_index == entry_index {
		bucket_index
	} else {
		dict_scan_for_entry_index(buckets, dict_next_bucket_index(bucket_index, List.len(buckets)), entry_index)
	}
}

dict_fill_buckets_from_entries : List(Dict.DictBucket), List((k, v)), U8 -> List(Dict.DictBucket)
	where [k.to_hash : k, Hasher -> Hasher]
dict_fill_buckets_from_entries = |buckets, entries, shifts| {
	var $buckets = buckets
	var $index = 0
	while $index < List.len(entries) {
		(key, _) = list_get_unsafe(entries, $index)
		(bucket_index, dist_and_fingerprint) = dict_next_while_less($buckets, key, shifts)
		$buckets = dict_place_and_shift_up($buckets, { dist_and_fingerprint, entry_index: dict_entry_index_from_u64($index) }, bucket_index)
		$index = $index + 1
	}
	$buckets
}

dict_next_while_less : List(Dict.DictBucket), k, U8 -> (U64, U32)
	where [k.to_hash : k, Hasher -> Hasher]
dict_next_while_less = |buckets, key, shifts| {
	hash = dict_hash_key(key, shifts)
	dict_next_while_less_from(buckets, dict_bucket_index_from_hash(hash, shifts), dict_dist_and_fingerprint_from_hash(hash))
}

dict_next_while_less_from : List(Dict.DictBucket), U64, U32 -> (U64, U32)
dict_next_while_less_from = |buckets, bucket_index, dist_and_fingerprint| {
	loaded = list_get_unsafe(buckets, bucket_index)
	if dist_and_fingerprint < loaded.dist_and_fingerprint {
		dict_next_while_less_from(buckets, dict_next_bucket_index(bucket_index, List.len(buckets)), dict_increment_dist(dist_and_fingerprint))
	} else {
		(bucket_index, dist_and_fingerprint)
	}
}

dict_place_and_shift_up : List(Dict.DictBucket), Dict.DictBucket, U64 -> List(Dict.DictBucket)
dict_place_and_shift_up = |buckets, bucket, bucket_index| {
	bucket_count = List.len(buckets)
	var $buckets = buckets
	var $bucket = bucket
	var $bucket_index = bucket_index
	var $done = False
	while $done == False {
		loaded = list_get_unsafe($buckets, $bucket_index)
		$buckets = list_set_unsafe($buckets, $bucket_index, $bucket)
		if loaded.dist_and_fingerprint == 0 {
			$done = True
		} else {
			$bucket = {
				dist_and_fingerprint: dict_increment_dist(loaded.dist_and_fingerprint),
				entry_index: loaded.entry_index,
			}
			$bucket_index = dict_next_bucket_index($bucket_index, bucket_count)
		}
	}
	$buckets
}

u8_from_str : Str -> Try(U8, [BadNumStr])
u8_from_str = |str| bad_num_str(u8_from_str_raw(str))

u8_from_str_raw : Str -> Try(U8, {})

i8_from_str : Str -> Try(I8, [BadNumStr])
i8_from_str = |str| bad_num_str(i8_from_str_raw(str))

i8_from_str_raw : Str -> Try(I8, {})

u16_from_str : Str -> Try(U16, [BadNumStr])
u16_from_str = |str| bad_num_str(u16_from_str_raw(str))

u16_from_str_raw : Str -> Try(U16, {})

i16_from_str : Str -> Try(I16, [BadNumStr])
i16_from_str = |str| bad_num_str(i16_from_str_raw(str))

i16_from_str_raw : Str -> Try(I16, {})

u32_from_str : Str -> Try(U32, [BadNumStr])
u32_from_str = |str| bad_num_str(u32_from_str_raw(str))

u32_from_str_raw : Str -> Try(U32, {})

i32_from_str : Str -> Try(I32, [BadNumStr])
i32_from_str = |str| bad_num_str(i32_from_str_raw(str))

i32_from_str_raw : Str -> Try(I32, {})

u64_from_str : Str -> Try(U64, [BadNumStr])
u64_from_str = |str| bad_num_str(u64_from_str_raw(str))

u64_from_str_raw : Str -> Try(U64, {})

i64_from_str : Str -> Try(I64, [BadNumStr])
i64_from_str = |str| bad_num_str(i64_from_str_raw(str))

i64_from_str_raw : Str -> Try(I64, {})

u128_from_str : Str -> Try(U128, [BadNumStr])
u128_from_str = |str| bad_num_str(u128_from_str_raw(str))

u128_from_str_raw : Str -> Try(U128, {})

i128_from_str : Str -> Try(I128, [BadNumStr])
i128_from_str = |str| bad_num_str(i128_from_str_raw(str))

i128_from_str_raw : Str -> Try(I128, {})

dec_from_str : Str -> Try(Dec, [BadNumStr])
dec_from_str = |str| bad_num_str(dec_from_str_raw(str))

dec_from_str_raw : Str -> Try(Dec, {})

f32_from_str : Str -> Try(F32, [BadNumStr])
f32_from_str = |str| bad_num_str(f32_from_str_raw(str))

f32_from_str_raw : Str -> Try(F32, {})

f64_from_str : Str -> Try(F64, [BadNumStr])
f64_from_str = |str| bad_num_str(f64_from_str_raw(str))

f64_from_str_raw : Str -> Try(F64, {})

u8_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : U8 }

u8_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : U8 }

i8_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : I8 }

i8_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : I8 }

u16_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : U16 }

u16_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : U16 }

i16_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : I16 }

i16_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : I16 }

u32_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : U32 }

u32_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : U32 }

i32_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : I32 }

i32_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : I32 }

u64_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : U64 }

u64_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : U64 }

i64_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : I64 }

i64_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : I64 }

u128_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : U128 }

u128_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : U128 }

i128_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : I128 }

i128_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : I128 }

dec_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : Dec }

dec_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : Dec }

f32_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : F32 }

f32_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : F32 }

f64_from_str_prefix_raw : Str -> { err : U8, rest : Str, value : F64 }

f64_from_utf8_prefix_raw : List(U8) -> { err : U8, rest : List(U8), value : F64 }

u8_from_int_digits : List(U8) -> Try(U8, [OutOfRange])
u8_from_int_digits = |digits| int_from_digits(digits, |str| u8_from_str(str))

i8_from_int_digits : List(U8) -> Try(I8, [OutOfRange])
i8_from_int_digits = |digits| int_from_digits(digits, |str| i8_from_str(str))

u16_from_int_digits : List(U8) -> Try(U16, [OutOfRange])
u16_from_int_digits = |digits| int_from_digits(digits, |str| u16_from_str(str))

i16_from_int_digits : List(U8) -> Try(I16, [OutOfRange])
i16_from_int_digits = |digits| int_from_digits(digits, |str| i16_from_str(str))

u32_from_int_digits : List(U8) -> Try(U32, [OutOfRange])
u32_from_int_digits = |digits| int_from_digits(digits, |str| u32_from_str(str))

i32_from_int_digits : List(U8) -> Try(I32, [OutOfRange])
i32_from_int_digits = |digits| int_from_digits(digits, |str| i32_from_str(str))

u64_from_int_digits : List(U8) -> Try(U64, [OutOfRange])
u64_from_int_digits = |digits| int_from_digits(digits, |str| u64_from_str(str))

i64_from_int_digits : List(U8) -> Try(I64, [OutOfRange])
i64_from_int_digits = |digits| int_from_digits(digits, |str| i64_from_str(str))

u128_from_int_digits : List(U8) -> Try(U128, [OutOfRange])
u128_from_int_digits = |digits| int_from_digits(digits, |str| u128_from_str(str))

i128_from_int_digits : List(U8) -> Try(I128, [OutOfRange])
i128_from_int_digits = |digits| int_from_digits(digits, |str| i128_from_str(str))

dec_from_int_digits : List(U8) -> Try(Dec, [OutOfRange])
dec_from_int_digits = |digits| int_from_digits(digits, |str| dec_from_str(str))

dec_from_dec_digits : (List(U8), List(U8)) -> Try(Dec, [OutOfRange])
dec_from_dec_digits = |digits| dec_from_digits(digits, |str| dec_from_str(str))

f32_from_int_digits : List(U8) -> Try(F32, [OutOfRange])
f32_from_int_digits = |digits| int_from_digits(digits, |str| f32_from_str(str))

f32_from_dec_digits : (List(U8), List(U8)) -> Try(F32, [OutOfRange])
f32_from_dec_digits = |digits| dec_from_digits(digits, |str| f32_from_str(str))

f64_from_int_digits : List(U8) -> Try(F64, [OutOfRange])
f64_from_int_digits = |digits| int_from_digits(digits, |str| f64_from_str(str))

f64_from_dec_digits : (List(U8), List(U8)) -> Try(F64, [OutOfRange])
f64_from_dec_digits = |digits| dec_from_digits(digits, |str| f64_from_str(str))

json_u8_to_str : U8 -> Str
json_u8_to_str = |value| U8.to_str(value)

json_i8_to_str : I8 -> Str
json_i8_to_str = |value| I8.to_str(value)

json_u16_to_str : U16 -> Str
json_u16_to_str = |value| U16.to_str(value)

json_i16_to_str : I16 -> Str
json_i16_to_str = |value| I16.to_str(value)

json_u32_to_str : U32 -> Str
json_u32_to_str = |value| U32.to_str(value)

json_i32_to_str : I32 -> Str
json_i32_to_str = |value| I32.to_str(value)

json_u64_to_str : U64 -> Str
json_u64_to_str = |value| U64.to_str(value)

json_i64_to_str : I64 -> Str
json_i64_to_str = |value| I64.to_str(value)

json_u128_to_str : U128 -> Str
json_u128_to_str = |value| U128.to_str(value)

json_i128_to_str : I128 -> Str
json_i128_to_str = |value| I128.to_str(value)

json_dec_to_str : Dec -> Str
json_dec_to_str = |value| Dec.to_str(value)

json_f32_to_str : F32 -> Str
json_f32_to_str = |value| F32.to_str(value)

json_f32_is_nan : F32 -> Bool
json_f32_is_nan = |value| F32.is_nan(value)

json_f32_is_infinite : F32 -> Bool
json_f32_is_infinite = |value| F32.is_infinite(value)

json_f32_is_negative : F32 -> Bool
json_f32_is_negative = |value| F32.is_negative(value)

json_f64_to_str : F64 -> Str
json_f64_to_str = |value| F64.to_str(value)

json_f64_is_nan : F64 -> Bool
json_f64_is_nan = |value| F64.is_nan(value)

json_f64_is_infinite : F64 -> Bool
json_f64_is_infinite = |value| F64.is_infinite(value)

json_f64_is_negative : F64 -> Bool
json_f64_is_negative = |value| F64.is_negative(value)

from_numeral_with : Num.Numeral, (Str -> Try(item, err)) -> Try(item, [InvalidNumeral(Str)])
from_numeral_with = |numeral, parse|
	match numeral_to_str(numeral) {
		Err(err) => Err(err)
		Ok(str) =>
			match parse(str) {
				Ok(num) => Ok(num)
				Err(_) => Err(InvalidNumeral("invalid numeric literal"))
			}
	}

numeral_to_str : Num.Numeral -> Try(Str, [InvalidNumeral(Str)])
numeral_to_str = |numeral|
	match numeral {
		Literal({ is_negative, digits_before_pt, digits_after_pt, digits_after_pt_count }) => {
			int_digits = base256_to_decimal_digits(digits_before_pt)
			int_bytes = decimal_digits_to_bytes(int_digits)

			frac_bytes = if digits_after_pt_count == 0 {
				u8_list_with_capacity(0)
			} else {
				frac_digits = base256_to_decimal_digits(digits_after_pt)
				frac_len = u8_list_len(frac_digits)
				padded_frac_digits = if frac_len < digits_after_pt_count {
					u8_concat(u8_repeat(0, digits_after_pt_count - frac_len), frac_digits)
				} else {
					frac_digits
				}

				u8_concat(u8_single(46), decimal_digits_to_bytes(padded_frac_digits))
			}

			sign_bytes = if is_negative {
				u8_single(45)
			} else {
				u8_list_with_capacity(0)
			}

			bytes = u8_concat(sign_bytes, u8_concat(int_bytes, frac_bytes))
			match bytes_to_str(bytes) {
				Ok(str) => Ok(str)
				Err(_) => Err(InvalidNumeral("invalid numeric literal"))
			}
		}
	}

base256_to_decimal_digits : List(U8) -> List(U8)
base256_to_decimal_digits = |base256_digits| {
	var $decimal_digits = u8_single(0)
	var $index = 0
	len = u8_list_len(base256_digits)

	while $index < len {
		$decimal_digits = decimal_digits_mul_add($decimal_digits, 256, U8.to_u16(u8_list_get_unsafe(base256_digits, $index)))
		$index = $index + 1
	}

	trim_leading_zero_digits($decimal_digits)
}

decimal_digits_mul_add : List(U8), U16, U16 -> List(U8)
decimal_digits_mul_add = |digits, multiplier, addend| {
	var $carry = addend
	var $reversed = u8_list_with_capacity(u8_list_len(digits) + 4)
	var $index = u8_list_len(digits)

	while $index > 0 {
		$index = $index - 1
		digit = u8_list_get_unsafe(digits, $index)
		total = U8.to_u16(digit) * multiplier + $carry
		$carry = total / 10
		$reversed = u8_append($reversed, U16.to_u8_wrap(total % 10))
	}

	u8_rev(decimal_append_carry_reversed($reversed, $carry))
}

decimal_append_carry_reversed : List(U8), U16 -> List(U8)
decimal_append_carry_reversed = |reversed, carry| {
	var $digits = reversed
	var $carry = carry

	while $carry > 0 {
		$digits = u8_append($digits, U16.to_u8_wrap($carry % 10))
		$carry = $carry / 10
	}

	$digits
}

trim_leading_zero_digits : List(U8) -> List(U8)
trim_leading_zero_digits = |digits| {
	len = u8_list_len(digits)
	var $index = 0

	while $index + 1 < len and u8_list_get_unsafe(digits, $index) == 0 {
		$index = $index + 1
	}

	u8_drop_first(digits, $index)
}

decimal_digits_to_bytes : List(U8) -> List(U8)
decimal_digits_to_bytes = |digits| {
	len = u8_list_len(digits)
	var $bytes = u8_list_with_capacity(len)
	var $index = 0

	while $index < len {
		$bytes = u8_append($bytes, u8_list_get_unsafe(digits, $index) + 48)
		$index = $index + 1
	}

	$bytes
}

u8_single : U8 -> List(U8)
u8_single = |byte| u8_append(u8_list_with_capacity(1), byte)

u8_repeat : U8, U64 -> List(U8)
u8_repeat = |byte, count| {
	var $list = u8_list_with_capacity(count)
	var $index = 0

	while $index < count {
		$list = u8_append($list, byte)
		$index = $index + 1
	}

	$list
}

u8_append : List(U8), U8 -> List(U8)
u8_append = |list, byte| u8_list_append_unsafe(u8_list_reserve_for_append(list, 1), byte)

u8_concat : List(U8), List(U8) -> List(U8)
u8_concat = |left, right| {
	len = u8_list_len(right)
	var $out = u8_list_reserve_for_append(left, len)
	var $index = 0

	while $index < len {
		$out = u8_list_append_unsafe($out, u8_list_get_unsafe(right, $index))
		$index = $index + 1
	}

	$out
}

u8_rev : List(U8) -> List(U8)
u8_rev = |list| {
	len = u8_list_len(list)
	var $out = u8_list_with_capacity(len)
	var $remaining = len

	while $remaining > 0 {
		$remaining = $remaining - 1
		$out = u8_append($out, u8_list_get_unsafe(list, $remaining))
	}

	$out
}

u8_drop_first : List(U8), U64 -> List(U8)
u8_drop_first = |list, count| {
	len = u8_list_len(list)
	var $out = u8_list_with_capacity(len - count)
	var $index = count

	while $index < len {
		$out = u8_append($out, u8_list_get_unsafe(list, $index))
		$index = $index + 1
	}

	$out
}

crypto_digest_byte_len : U64
crypto_digest_byte_len = 32

crypto_digest_hex_len : U64
crypto_digest_hex_len = 64

crypto_digest_from_bytes : List(U8) -> Try(List(U8), Crypto.DigestBytesErr)
crypto_digest_from_bytes = |bytes| {
	actual = u8_list_len(bytes)
	if actual == crypto_digest_byte_len {
		Ok(bytes)
	} else {
		Err(WrongLength({ expected: crypto_digest_byte_len, actual }))
	}
}

crypto_hex_digit : U8 -> U8
crypto_hex_digit = |nibble|
	if nibble < 10 {
		nibble + 48
	} else {
		nibble + 87
	}

crypto_digest_to_hex_bytes : List(U8) -> List(U8)
crypto_digest_to_hex_bytes = |bytes| {
	var $out = u8_list_with_capacity(crypto_digest_hex_len)
	var $index = 0

	while $index < crypto_digest_byte_len {
		byte = u8_list_get_unsafe(bytes, $index)
		$out = u8_append($out, crypto_hex_digit(U8.shr_zf_wrap(byte, 4)))
		$out = u8_append($out, crypto_hex_digit(U8.bitwise_and(byte, 15)))
		$index = $index + 1
	}

	$out
}

crypto_digest_to_hex : List(U8) -> Str
crypto_digest_to_hex = |bytes|
	match bytes_to_str(crypto_digest_to_hex_bytes(bytes)) {
		Ok(hex) => hex
		Err(_) => {
			crash "Crypto hex encoder invariant violated"
		}
	}

## The numeric value of an ASCII hex digit (either case).
hex_digit_value : U8 -> Try(U8, [NotHex])
hex_digit_value = |byte|
	if byte >= '0' and byte <= '9' {
		Ok(byte - '0')
	} else if byte >= 'a' and byte <= 'f' {
		Ok(byte - 'a' + 10)
	} else if byte >= 'A' and byte <= 'F' {
		Ok(byte - 'A' + 10)
	} else {
		Err(NotHex)
	}

crypto_hex_nibble : U8, U64 -> Try(U8, Crypto.DigestHexErr)
crypto_hex_nibble = |byte, index|
	hex_digit_value(byte).map_err(|_| InvalidHex({ index, byte }))

crypto_digest_from_hex : Str -> Try(List(U8), Crypto.DigestHexErr)
crypto_digest_from_hex = |hex| {
	bytes = Str.to_utf8(hex)
	actual = u8_list_len(bytes)
	if actual != crypto_digest_hex_len {
		return Err(WrongLength({ expected: crypto_digest_hex_len, actual }))
	}

	var $out = u8_list_with_capacity(crypto_digest_byte_len)
	var $index = 0

	while $index < crypto_digest_hex_len {
		high = crypto_hex_nibble(u8_list_get_unsafe(bytes, $index), $index)?
		low = crypto_hex_nibble(u8_list_get_unsafe(bytes, $index + 1), $index + 1)?
		$out = u8_append($out, U8.bitwise_or(U8.shl_wrap(high, 4), low))
		$index = $index + 2
	}

	Ok($out)
}

u8_list_len : List(U8) -> U64

u8_list_with_capacity : U64 -> List(U8)

u8_list_get_unsafe : List(U8), U64 -> U8

# Little-endian integer loads out of a byte list. Each requires the caller to
# have already proven that the full width is in range; the bounds check lives
# in the `from_le_bytes` wrapper on each numeric type.
u16_from_le_bytes_unchecked : List(U8), U64 -> U16

i16_from_le_bytes_unchecked : List(U8), U64 -> I16

u32_from_le_bytes_unchecked : List(U8), U64 -> U32

i32_from_le_bytes_unchecked : List(U8), U64 -> I32

u64_from_le_bytes_unchecked : List(U8), U64 -> U64

i64_from_le_bytes_unchecked : List(U8), U64 -> I64

u128_from_le_bytes_unchecked : List(U8), U64 -> U128

i128_from_le_bytes_unchecked : List(U8), U64 -> I128

u8_list_append_unsafe : List(U8), U8 -> List(U8)

u8_list_reserve : List(U8), U64 -> List(U8)

u8_list_reserve_for_append : List(U8), U64 -> List(U8)

dec_sqrt_unsafe : Dec -> Dec

dec_pow_unsafe : Dec, Dec -> Dec

dec_sin_unsafe : Dec -> Dec

dec_cos_unsafe : Dec -> Dec

dec_tan_unsafe : Dec -> Dec

dec_asin_unsafe : Dec -> Dec

dec_acos_unsafe : Dec -> Dec

dec_atan_unsafe : Dec -> Dec

dec_atan2_unsafe : Dec, Dec -> Dec

out_of_range_try : { success : U8, val_or_memory_garbage : item } -> Try(item, [OutOfRange])
out_of_range_try = |answer|
	if answer.success != 0 {
		Ok(answer.val_or_memory_garbage)
	} else {
		Err(OutOfRange)
	}

dec_attos_per_whole : I128
dec_attos_per_whole = 1000000000000000000

dec_round_to_i128 : Dec -> I128
dec_round_to_i128 = |self| {
	attos = Dec.to_attos(self)
	truncated = I128.div_trunc_by(attos, dec_attos_per_whole)
	remainder = I128.rem_by(attos, dec_attos_per_whole)
	if remainder >= 500000000000000000 {
		truncated + 1
	} else if remainder <= -500000000000000000 {
		truncated - 1
	} else {
		truncated
	}
}

dec_floor_to_i128 : Dec -> I128
dec_floor_to_i128 = |self| I128.div_floor_by(Dec.to_attos(self), dec_attos_per_whole)

dec_ceiling_to_i128 : Dec -> I128
dec_ceiling_to_i128 = |self| I128.div_ceil_by(Dec.to_attos(self), dec_attos_per_whole)

## `quotient * step` as a [Dec], or `Err(Overflow)` if it does not fit.
dec_attos_multiple_try : I128, I128 -> Try(Dec, [Overflow])
dec_attos_multiple_try = |quotient, step_attos|
	match I128.times_try(quotient, step_attos) {
		Ok(attos) => Ok(Dec.from_attos(attos))
		Err(Overflow) => Err(Overflow)
	}

## Round to the nearest multiple of a positive `step_attos`, entirely in
## integer attos. The halfway test compares `|remainder|` with
## `step - |remainder|` so that it cannot overflow.
dec_round_to_multiple_try : Dec, I128, [AwayFromZero, ToEven] -> Try(Dec, [Overflow])
dec_round_to_multiple_try = |self, step_attos, ties| {
	attos = Dec.to_attos(self)
	truncated = I128.div_trunc_by(attos, step_attos)
	remainder_magnitude = I128.abs(I128.rem_by(attos, step_attos))
	distance_to_next = step_attos - remainder_magnitude
	away = if remainder_magnitude > distance_to_next {
		True
	} else if remainder_magnitude < distance_to_next {
		False
	} else {
		match ties {
			AwayFromZero => True
			ToEven => I128.is_odd(truncated)
		}
	}
	quotient = if !away {
		truncated
	} else if attos < 0 {
		truncated - 1
	} else {
		truncated + 1
	}
	dec_attos_multiple_try(quotient, step_attos)
}

# Round to the nearest whole number, halfway values away from zero. The
# distance between a float and its floor or ceiling is exact (it holds only the
# value's fractional bits), so comparing it with one half decides the rounding
# exactly; adding one half first would round the sum itself, turning
# 0.49999997 into 1 and an odd integer above 2^23 into the next even one. The
# step to the next whole number is only taken when a fraction exists, where it
# is exact too. NaN and infinities stay NaN or infinite.
f32_round_to_whole : F32 -> F32
f32_round_to_whole = |self| {
	if self >= 0 {
		floored = f32_floor_unsafe(self)
		if self - floored >= 0.5 {
			floored + 1.0
		} else {
			floored
		}
	} else {
		ceiled = f32_ceiling_unsafe(self)
		if ceiled - self >= 0.5 {
			ceiled - 1.0
		} else {
			ceiled
		}
	}
}

# The F64 counterpart of `f32_round_to_whole`.
f64_round_to_whole : F64 -> F64
f64_round_to_whole = |self| {
	if self >= 0 {
		floored = f64_floor_unsafe(self)
		if self - floored >= 0.5 {
			floored + 1.0
		} else {
			floored
		}
	} else {
		ceiled = f64_ceiling_unsafe(self)
		if ceiled - self >= 0.5 {
			ceiled - 1.0
		} else {
			ceiled
		}
	}
}

digits_to_bytes : List(U8) -> Try(List(U8), [OutOfRange])
digits_to_bytes = |digits| {
	length = List.len(digits)
	var $bytes = []
	var $index = 0
	while $index < length {
		digit = list_get_unsafe(digits, $index)
		if digit > 9 {
			return Err(OutOfRange)
		}
		$bytes = List.append($bytes, digit + 48)
		$index = $index + 1
	}
	Ok($bytes)
}

int_from_digits : List(U8), (Str -> Try(item, err)) -> Try(item, [OutOfRange])
int_from_digits = |digits, parse|
	match digits_to_str(digits) {
		Ok(str) =>
			match parse(str) {
				Ok(num) => Ok(num)
				Err(_) => Err(OutOfRange)
			}
		Err(OutOfRange) => Err(OutOfRange)
	}

dec_from_digits : (List(U8), List(U8)), (Str -> Try(item, err)) -> Try(item, [OutOfRange])
dec_from_digits = |digits, parse| {
	(int_digits, frac_digits) = digits

	match digits_to_bytes(int_digits) {
		Err(OutOfRange) => Err(OutOfRange)
		Ok(int_bytes) =>
			match digits_to_bytes(frac_digits) {
				Err(OutOfRange) => Err(OutOfRange)
				Ok(frac_bytes) => {
					bytes = List.concat(List.concat(int_bytes, [46]), frac_bytes)
					match bytes_to_str(bytes) {
						Ok(str) =>
							match parse(str) {
								Ok(num) => Ok(num)
								Err(_) => Err(OutOfRange)
							}
						Err(OutOfRange) => Err(OutOfRange)
					}
				}
			}
	}
}

digits_to_str : List(U8) -> Try(Str, [OutOfRange])
digits_to_str = |digits|
	match digits_to_bytes(digits) {
		Err(OutOfRange) => Err(OutOfRange)
		Ok(bytes) => bytes_to_str(bytes)
	}

bytes_to_str : List(U8) -> Try(Str, [OutOfRange])
bytes_to_str = |bytes|
	match Str.from_utf8(bytes) {
		Ok(str) => Ok(str)
		Err(_) => Err(OutOfRange)
	}

reverse_order : [Before, Same, After] -> [Before, Same, After]
reverse_order = |order|
	match order {
		Before => After
		Same => Same
		After => Before
	}

# ---------------------------------------------------------------------------
# List sorting
#
# `sort_impl` is a stable merge sort over the runs already in the list, merged in
# powersort's order, which hands the stretches between long runs to a stable
# quicksort. This is the design of Rust's driftsort.
#
# Every pair of an item type and a comparator gets its own copy of all of this,
# with the comparator called directly so that the backend can inline it. The code
# is therefore kept small: the comparator is called from about a dozen places,
# and there is one merge and one partition. Neither branches on what the
# comparator answers, which is most of what makes them fast.
#
# The sort works on two lists. `items` is the list being sorted: it is unique
# (either `list_owned_unique` said so or `sort_impl` copied it), so it is
# rearranged in place. `scratch` is a list with capacity for every item that
# stays at length zero for the whole sort, so freeing it never releases an item.
# Items travel between slots of these two lists through `list_move_out_unsafe`
# and `list_move_in_unsafe`, which copy an item's bytes and do no refcount work.
# A slot an item was moved out of keeps its bytes until something overwrites it,
# and the algorithm decides which slot holds the live copy; every path through
# the sort ends with `items` holding exactly one copy of each item it started
# with, however the comparator answers, so the sort never duplicates or drops a
# refcounted item.
#
# Pivots are read with `list_get_unsafe`, so they own nothing. The loops compare
# items they read in place, rather than handing a list to a helper that compares
# two of its slots: a dev build passes every list owned, so such a helper would
# cost a retain and a release for each comparison.
#
# Index arithmetic in the per-item loops uses `plus_infallible` and
# `minus_infallible`, which carry no overflow check. Every such sum is a slot
# index or an item count that is at most the length of a list (the slot it names
# exists, or it counts items that exist), and every such difference is guarded by
# a comparison in the enclosing condition or by a count that the loop has not yet
# exhausted; a comment at each site that is not obvious from its guard names the
# bound. Arithmetic that runs once per merge, partition or pivot rather than once
# per item stays checked.
# ---------------------------------------------------------------------------

# Lists shorter than this are sorted in place with no scratch list.
sort_scratchless_len : U64
sort_scratchless_len = 32

# Ranges of at most this many items are insertion sorted instead of being split
# further.
sort_small_len : U64
sort_small_len = 16

# How many badly placed pivots quicksort puts up with on the way down to any
# one item.
sort_bad_pivots : U64
sort_bad_pivots = 6

sort_impl : List(item), (item, item -> [Before, Same, After]) -> List(item)
sort_impl = |list, compare_items| {
	len = List.len(list)
	if len < 2 {
		return list
	}
	prepared = list_map_prepare_reuse(list)
	items = match list_owned_unique(prepared) {
		1 => prepared
		_ => {
			prepared_len = List.len(prepared)
			var $copy = List.with_capacity(len)
			var $index = 0
			while $index < prepared_len {
				$copy = list_append_unsafe($copy, list_get_unsafe(prepared, $index))
				$index = $index + 1
			}
			$copy
		}
	}
	# Items wider than 96 bytes are sorted through a list of their indices, so
	# the sort moves indices instead of the items and moves each item once at
	# the end. The bound is a literal so that lowering can decide this match
	# from the item layout and keep only the arm it selects.
	match list_item_size_at_most(items, 96) {
		0 => sort_wide(items, compare_items)
		_ => sort_direct(items, compare_items)
	}
}

# Sorts a unique list of narrow items.
sort_direct : List(item), (item, item -> [Before, Same, After]) -> List(item)
sort_direct = |items, compare_items| {
	len = List.len(items)
	if len < sort_scratchless_len {
		sort_insertion(items, 0, len, compare_items)
	} else {
		ranges = sort_range(items, List.with_capacity(len), 0, len, sort_min_run(len), compare_items)
		(sorted, _) = sort_quick(ranges.items, ranges.scratch, 0, if (ranges.sorted) 0 else len, False, sort_bad_pivots, compare_items)
		sorted
	}
}

# Sorts a unique list of wide items by sorting their indices and then
# permuting the items once.
sort_wide : List(item), (item, item -> [Before, Same, After]) -> List(item)
sort_wide = |items, compare_items| {
	len = List.len(items)
	var $order = List.with_capacity(len)
	var $index = 0
	while $index < len {
		$order = list_append_unsafe($order, $index)
		$index = plus_infallible($index, 1)
	}
	sorted_order = sort_direct($order, |left, right| compare_items(list_get_unsafe(items, left), list_get_unsafe(items, right)))
	sort_apply_order(items, sorted_order)
}

# Rearranges `items` so that slot `k` holds the item that was at `order[k]`,
# following each cycle of the permutation and marking visited slots in `order`.
sort_apply_order : List(item), List(U64) -> List(item)
sort_apply_order = |items, order| {
	len = List.len(order)
	var $items = items
	var $order = order
	var $cycle_start = 0
	while $cycle_start < len {
		first_source = list_get_unsafe($order, $cycle_start)
		if first_source != $cycle_start {
			displaced = list_move_out_unsafe($items, $cycle_start)
			var $dest = $cycle_start
			var $source = first_source
			while $source != $cycle_start {
				$items = list_move_in_unsafe($items, $dest, list_move_out_unsafe($items, $source))
				$order = list_move_in_unsafe($order, $dest, $dest)
				$dest = $source
				$source = list_get_unsafe($order, $dest)
			}
			$items = list_move_in_unsafe($items, $dest, displaced)
			$order = list_move_in_unsafe($order, $dest, $dest)
		}
		$cycle_start = plus_infallible($cycle_start, 1)
	}
	$items
}

# Sorts `items[start..][..len]` in place with no scratch, by stable binary
# insertion.
sort_insertion : List(item), U64, U64, (item, item -> [Before, Same, After]) -> List(item)
sort_insertion = |items, start, len, compare_items| {
	end = plus_infallible(start, len)
	var $items = items
	var $index = plus_infallible(start, 1)
	while $index < end {
		item = list_move_out_unsafe($items, $index)
		# Find the first slot whose item orders after `item`, so that equal items
		# keep their order. Looking at the item just before it first makes one
		# comparison enough for an item that is already in place.
		var $low = start
		var $high = $index
		var $mid = minus_infallible($index, 1)
		while $low < $high {
			if compare_items(list_get_unsafe($items, $mid), item) == After {
				$high = $mid
			} else {
				$low = plus_infallible($mid, 1)
			}
			$mid = plus_infallible($low, minus_infallible($high, $low) // 2)
		}
		var $slot = $index
		while $slot > $low {
			before = minus_infallible($slot, 1)
			$items = sort_copy($items, $slot, before)
			$slot = before
		}
		$items = list_move_in_unsafe($items, $low, item)
		$index = plus_infallible($index, 1)
	}
	$items
}

# Copies the item at `from` into slot `to` of the same list.
sort_copy : List(item), U64, U64 -> List(item)
sort_copy = |list, to, from| list_move_in_unsafe(list, to, list_move_out_unsafe(list, from))

# Copies `count` items from `src[from..]` into `dest[to..]`. Both ranges lie
# within their lists, so every offset names an existing slot.
sort_copy_range : List(item), U64, List(item), U64, U64 -> List(item)
sort_copy_range = |dest, to, src, from, count| {
	var $dest = dest
	var $offset = 0
	while $offset < count {
		$dest = list_move_in_unsafe($dest, plus_infallible(to, $offset), list_move_out_unsafe(src, plus_infallible(from, $offset)))
		$offset = plus_infallible($offset, 1)
	}
	$dest
}

# Reverses `items[start..end]`.
sort_reverse : List(item), U64, U64 -> List(item)
sort_reverse = |items, start, end| {
	var $items = items
	var $low = start
	var $high = end
	# `$low` and `$high` close in on each other, so while they are apart the
	# slot before `$high` is in the range.
	while $low < $high {
		$high = minus_infallible($high, 1)
		low_item = list_move_out_unsafe($items, $low)
		$items = sort_copy($items, $low, $high)
		$items = list_move_in_unsafe($items, $high, low_item)
		$low = plus_infallible($low, 1)
	}
	$items
}

# ---- Runs ------------------------------------------------------------------

# Finds what is already in order in `items[start..][..len]`, at least two items,
# with `scratch[0..][..len]` as scratch. A range that is one run, or the reverse
# of one, is sorted. Any other is halved until its pieces are `min_run` items or
# fewer; two unsorted halves make an unsorted range, which quicksort gets whole,
# and otherwise both halves are sorted and merged. When `min_run` is
# `sort_small_len`, small pieces are sorted on the spot instead, which makes this
# a merge sort whose result is always sorted.
sort_range : List(item), List(item), U64, U64, U64, (item, item -> [Before, Same, After]) -> { items : List(item), scratch : List(item), sorted : Bool }
sort_range = |items, scratch, start, len, min_run, compare_items| {
	end = start + len
	# Only strictly reversed items are turned around, so equal items keep their
	# order.
	reversed = compare_items(list_get_unsafe(items, start), list_get_unsafe(items, start + 1)) == After
	var $run_end = start + 2
	while $run_end < end and (compare_items(list_get_unsafe(items, minus_infallible($run_end, 1)), list_get_unsafe(items, $run_end)) == After) == reversed {
		$run_end = plus_infallible($run_end, 1)
	}
	if $run_end == end {
		return { items: if (reversed) sort_reverse(items, start, end) else items, scratch, sorted: True }
	}
	if len <= min_run {
		if min_run == sort_small_len {
			return { items: sort_insertion(items, start, len, compare_items), scratch, sorted: True }
		}
		return { items, scratch, sorted: False }
	}
	half = len // 2
	mid = start + half
	left = sort_range(items, scratch, start, half, min_run, compare_items)
	right = sort_range(left.items, left.scratch, mid, len - half, min_run, compare_items)
	if !left.sorted and !right.sorted {
		return right
	}
	# Quicksort has nothing to do for a half that is sorted.
	(left_items, left_scratch) = sort_quick(right.items, right.scratch, start, if (left.sorted) 0 else half, False, sort_bad_pivots, compare_items)
	(both_items, both_scratch) = sort_quick(left_items, left_scratch, mid, if (right.sorted) 0 else len - half, False, sort_bad_pivots, compare_items)
	var $items = both_items
	var $scratch = both_scratch
	if compare_items(list_get_unsafe($items, mid - 1), list_get_unsafe($items, mid)) == After {
		$scratch = sort_copy_range($scratch, 0, $items, start, len)
		(merged, merged_scratch) = sort_merge($items, start, $scratch, 0, half, len, compare_items)
		$items = merged
		$scratch = merged_scratch
	}
	{ items: $items, scratch: $scratch, sorted: True }
}

# How long a run must be to be worth merging: about the square root of the length
# of a long list.
sort_min_run : U64 -> U64
sort_min_run = |len| {
	var $root = sort_small_len * 2
	while $root * $root < len {
		$root = $root * 2
	}
	$root
}

# ---- Quicksort -------------------------------------------------------------

# Sorts `len` items into `items[start..][..len]`. They are there to begin with, or
# in `scratch[0..][..len]` when `from_scratch` is set; whichever place they are
# not in is free to use. `bad_pivots` is how many more badly placed pivots to put
# up with before merge sorting instead, which keeps the worst case at `n log n`
# comparisons.
sort_quick : List(item), List(item), U64, U64, Bool, U64, (item, item -> [Before, Same, After]) -> (List(item), List(item))
sort_quick = |items, scratch, initial_start, initial_len, initial_from_scratch, initial_bad_pivots, compare_items| {
	var $items = items
	var $scratch = scratch
	var $start = initial_start
	var $len = initial_len
	var $from_scratch = initial_from_scratch
	var $bad_pivots = initial_bad_pivots
	var $take_same = False
	while $len > sort_small_len and $bad_pivots > 0 {
		eighth = $len // 8
		pivot = if $from_scratch {
			list_get_unsafe($scratch, sort_pivot($scratch, 0, eighth * 4, eighth * 7, eighth, compare_items))
		} else {
			list_get_unsafe($items, sort_pivot($items, $start, $start + eighth * 4, $start + eighth * 7, eighth, compare_items))
		}
		parts = sort_partition($items, $scratch, $start, $len, $from_scratch, pivot, $take_same, compare_items)
		$items = parts.items
		$scratch = parts.scratch
		before_len = parts.taken
		after_len = $len - before_len
		if before_len == 0 and !$take_same {
			# The pivot is among the least items. Go through the range once more,
			# which finds the same pivot, and take the items that are the same as
			# it; otherwise a range of equal items would never get shorter.
			$take_same = True
			$from_scratch = True
		} else {
			unsorted_len = if ($take_same or before_len < after_len) after_len else before_len
			if unsorted_len + 1 >= $len {
				# A comparator that never answers `Same` can put equal items all
				# on one side, and partitioning them again would do the same.
				$bad_pivots = 0
			} else if unsorted_len > $len - eighth {
				$bad_pivots = $bad_pivots - 1
			}
			if $take_same {
				# The least items are in place.
				$start = $start + before_len
				$len = after_len
				$take_same = False
			} else {
				# The second part goes first, since it takes up scratch that the
				# first part needs. It is no longer than seven eighths of the range
				# unless it uses up a bad pivot, which bounds the depth of the
				# recursion.
				(after_items, after_scratch) = sort_quick($items, $scratch, $start + before_len, after_len, True, $bad_pivots, compare_items)
				$items = after_items
				$scratch = after_scratch
				$len = before_len
				$from_scratch = False
			}
		}
	}
	if $from_scratch {
		$items = sort_copy_range($items, $start, $scratch, 0, $len)
	}
	if $len > sort_small_len {
		merged = sort_range($items, $scratch, $start, $len, sort_small_len, compare_items)
		(merged.items, merged.scratch)
	} else {
		(sort_insertion($items, $start, $len, compare_items), $scratch)
	}
}

# Splits the `len` items in `items[start..]`, or in `scratch[0..]` when
# `from_scratch` is set. Those that order before the pivot end up in
# `items[start..]` and the rest in `scratch[0..]`, both in the order they had. When
# `take_same` is set and no item orders before the pivot, the items that are the
# same as the pivot are taken instead. Returns how many it took.
sort_partition : List(item), List(item), U64, U64, Bool, item, Bool, (item, item -> [Before, Same, After]) -> { items : List(item), scratch : List(item), taken : U64 }
sort_partition = |items, scratch, start, len, from_scratch, pivot, take_same, compare_items| {
	var $items = items
	var $scratch = scratch
	var $next = if (from_scratch) 0 else start
	end = plus_infallible($next, len)
	var $taken_end = start
	var $rest_end = 0
	# Every item is written both to the taken items and to the rest. Only the end
	# of the group it belongs to moves, so nothing branches on the comparison, and
	# the stray copy lands in a slot that the next item of that group overwrites.
	# Neither group has more items than were seen, so an unseen item is never
	# overwritten.
	while $next < end {
		item = if (from_scratch) list_move_out_unsafe($scratch, $next) else list_move_out_unsafe($items, $next)
		# Not asking for `Same` lets a comparator that answers `Before` for equal
		# items take part.
		rest = if take_same {
			if (compare_items(item, pivot) == After) 1 else 0
		} else {
			if (compare_items(pivot, item) == After) 0 else 1
		}
		$items = list_move_in_unsafe($items, $taken_end, item)
		$scratch = list_move_in_unsafe($scratch, $rest_end, list_move_out_unsafe($items, $taken_end))
		$rest_end = plus_infallible($rest_end, rest)
		$taken_end = plus_infallible($taken_end, minus_infallible(1, rest))
		$next = plus_infallible($next, 1)
	}
	{ items: $items, scratch: $scratch, taken: minus_infallible(len, $rest_end) }
}

# The slot of an item likely to order near the middle: the median of one item
# from each of three stretches of `len` items, each itself chosen this way when
# the stretch is long enough.
sort_pivot : List(item), U64, U64, U64, U64, (item, item -> [Before, Same, After]) -> U64
sort_pivot = |items, a_start, b_start, c_start, len, compare_items| {
	eighth = len // 8
	(a, b, c) = if eighth == 0 {
		(a_start, b_start, c_start)
	} else {
		sample = |stretch| sort_pivot(items, stretch, stretch + eighth * 4, stretch + eighth * 7, eighth, compare_items)
		(sample(a_start), sample(b_start), sample(c_start))
	}
	a_after_b = compare_items(list_get_unsafe(items, a), list_get_unsafe(items, b)) == After
	if a_after_b != (compare_items(list_get_unsafe(items, a), list_get_unsafe(items, c)) == After) {
		# `a` is between the other two.
		a
	} else if (compare_items(list_get_unsafe(items, b), list_get_unsafe(items, c)) == After) == a_after_b {
		# `a` is the greatest or the least, so the median is the greater of
		# the other two when `a` is the greatest and the lesser when it is the
		# least.
		b
	} else {
		c
	}
}

# ---- Merging ---------------------------------------------------------------

# Merges the sorted runs `src[src_start..][..left_len]` and the rest of
# `src[src_start..][..len]` into `dest[dest_start..]`, a different list.
sort_merge : List(item), U64, List(item), U64, U64, U64, (item, item -> [Before, Same, After]) -> (List(item), List(item))
sort_merge = |dest, dest_start, src, src_start, left_len, len, compare_items| {
	var $dest = dest
	var $left = src_start
	var $left_end = plus_infallible(src_start, left_len)
	var $right = $left_end
	var $right_end = plus_infallible(src_start, len)
	var $out = dest_start
	var $out_end = plus_infallible(dest_start, len)
	while $left < $left_end and $right < $right_end {
		# Each step takes the least item left and the greatest. There are no more
		# steps than the shorter run has items, so every slot read is in its run
		# whatever the comparator answers.
		left_len_now = minus_infallible($left_end, $left)
		right_len_now = minus_infallible($right_end, $right)
		var $steps = if (left_len_now < right_len_now) left_len_now else right_len_now
		while $steps > 0 {
			take_right = if (compare_items(list_get_unsafe(src, $left), list_get_unsafe(src, $right)) == After) 1 else 0
			least = if (take_right == 1) $right else $left
			$dest = list_move_in_unsafe($dest, $out, list_move_out_unsafe(src, least))
			$right = plus_infallible($right, take_right)
			$left = plus_infallible($left, minus_infallible(1, take_right))
			$out = plus_infallible($out, 1)
			left_last = minus_infallible($left_end, 1)
			right_last = minus_infallible($right_end, 1)
			take_left = if (compare_items(list_get_unsafe(src, left_last), list_get_unsafe(src, right_last)) == After) 1 else 0
			greatest = if (take_left == 1) left_last else right_last
			$out_end = minus_infallible($out_end, 1)
			$dest = list_move_in_unsafe($dest, $out_end, list_move_out_unsafe(src, greatest))
			$left_end = minus_infallible($left_end, take_left)
			$right_end = minus_infallible($right_end, minus_infallible(1, take_left))
			$steps = minus_infallible($steps, 1)
		}
	}
	if $left > $left_end or $right > $right_end {
		# The two ends took the same item, which only a comparator that
		# contradicts itself makes them do. Any order will do, so keep `src`'s.
		return (sort_copy_range($dest, dest_start, src, src_start, len), src)
	}
	# At most one of the runs has items left.
	rest = if ($left < $left_end) $left else $right
	(sort_copy_range($dest, $out, src, rest, minus_infallible($out_end, $out)), src)
}

unsigned_plus_try : item, item -> Try(item, [Overflow])
	where [item.plus_overflows : item, item -> Bool, item.plus_wrap : item, item -> item]
unsigned_plus_try = |a, b|
	if a.plus_overflows(b) {
		Err(Overflow)
	} else {
		Ok(a.plus_wrap(b))
	}

unsigned_minus_try : item, item -> Try(item, [Overflow])
	where [item.minus_overflows : item, item -> Bool, item.minus_wrap : item, item -> item]
unsigned_minus_try = |a, b|
	if a.minus_overflows(b) {
		Err(Overflow)
	} else {
		Ok(a.minus_wrap(b))
	}

unsigned_times_try : item, item -> Try(item, [Overflow])
	where [item.times_overflows : item, item -> Bool, item.times_wrap : item, item -> item]
unsigned_times_try = |a, b|
	if a.times_overflows(b) {
		Err(Overflow)
	} else {
		Ok(a.times_wrap(b))
	}

unsigned_div_try : item, item, item -> Try(item, [DivByZero])
	where [item.is_eq : item, item -> Bool, item.div_by : item, item -> item]
unsigned_div_try = |zero, a, b|
	if b == zero {
		Err(DivByZero)
	} else {
		Ok(a / b)
	}

signed_plus_try : item, item -> Try(item, [Overflow])
	where [item.plus_overflows : item, item -> Bool, item.plus_wrap : item, item -> item]
signed_plus_try = |a, b|
	if a.plus_overflows(b) {
		Err(Overflow)
	} else {
		Ok(a.plus_wrap(b))
	}

signed_minus_try : item, item -> Try(item, [Overflow])
	where [item.minus_overflows : item, item -> Bool, item.minus_wrap : item, item -> item]
signed_minus_try = |a, b|
	if a.minus_overflows(b) {
		Err(Overflow)
	} else {
		Ok(a.minus_wrap(b))
	}

signed_times_try : item, item -> Try(item, [Overflow])
	where [item.times_overflows : item, item -> Bool, item.times_wrap : item, item -> item]
signed_times_try = |a, b|
	if a.times_overflows(b) {
		Err(Overflow)
	} else {
		Ok(a.times_wrap(b))
	}

signed_div_try : item, item, item, item, item -> Try(item, [DivByZero, Overflow])
	where [item.is_eq : item, item -> Bool, item.div_by : item, item -> item]
signed_div_try = |lowest, zero, neg_one, a, b|
	if b == zero {
		Err(DivByZero)
	} else if a == lowest {
		if b == neg_one {
			Err(Overflow)
		} else {
			Ok(a / b)
		}
	} else {
		Ok(a / b)
	}

unsigned_pow_try : item, item, item, item, item, item -> Try(item, [Overflow])
	where [
		item.is_eq : item, item -> Bool,
		item.is_gt : item, item -> Bool,
		item.div_by : item, item -> item,
		item.rem_by : item, item -> item,
		item.times : item, item -> item,
		item.times_overflows : item, item -> Bool,
		item.times_wrap : item, item -> item,
	]
unsigned_pow_try = |highest, zero, one, two, base, exponent|
	unsigned_pow_try_step(highest, zero, one, two, one, base, exponent)

unsigned_pow_try_step : item, item, item, item, item, item, item -> Try(item, [Overflow])
	where [
		item.is_eq : item, item -> Bool,
		item.is_gt : item, item -> Bool,
		item.div_by : item, item -> item,
		item.rem_by : item, item -> item,
		item.times : item, item -> item,
		item.times_overflows : item, item -> Bool,
		item.times_wrap : item, item -> item,
	]
unsigned_pow_try_step = |highest, zero, one, two, acc, base, exponent|
	if exponent == zero {
		Ok(acc)
	} else {
		next_acc = if exponent.rem_by(two) == zero {
			Ok(acc)
		} else {
			unsigned_times_try(acc, base)
		}

		match next_acc {
			Err(Overflow) => Err(Overflow)
			Ok(updated_acc) => {
				next_exponent = exponent / two
				if next_exponent == zero {
					Ok(updated_acc)
				} else {
					match unsigned_times_try(base, base) {
						Err(Overflow) => Err(Overflow)
						Ok(updated_base) => unsigned_pow_try_step(highest, zero, one, two, updated_acc, updated_base, next_exponent)
					}
				}
			}
		}
	}

signed_pow_try : item, item, item, item, item, item, item, item -> Try(item, [Overflow, Underflow])
	where [
		item.is_eq : item, item -> Bool,
		item.is_gt : item, item -> Bool,
		item.is_lt : item, item -> Bool,
		item.div_trunc_by : item, item -> item,
		item.div_by : item, item -> item,
		item.rem_by : item, item -> item,
		item.minus : item, item -> item,
		item.times : item, item -> item,
		item.times_overflows : item, item -> Bool,
		item.times_wrap : item, item -> item,
	]
signed_pow_try = |lowest, highest, zero, one, two, neg_one, base, exponent|
	if exponent < zero {
		if base == one {
			Ok(one)
		} else if base == neg_one {
			if exponent.rem_by(two) == zero {
				Ok(one)
			} else {
				Ok(neg_one)
			}
		} else {
			Err(Underflow)
		}
	} else {
		signed_pow_try_step(lowest, highest, zero, one, two, neg_one, one, base, exponent)
	}

signed_pow_try_step : item, item, item, item, item, item, item, item, item -> Try(item, [Overflow, Underflow])
	where [
		item.is_eq : item, item -> Bool,
		item.is_gt : item, item -> Bool,
		item.is_lt : item, item -> Bool,
		item.div_trunc_by : item, item -> item,
		item.div_by : item, item -> item,
		item.rem_by : item, item -> item,
		item.minus : item, item -> item,
		item.times : item, item -> item,
		item.times_overflows : item, item -> Bool,
		item.times_wrap : item, item -> item,
	]
signed_pow_try_step = |lowest, highest, zero, one, two, neg_one, acc, base, exponent|
	if exponent == zero {
		Ok(acc)
	} else {
		next_acc = if exponent.rem_by(two) == zero {
			Ok(acc)
		} else {
			match signed_times_try(acc, base) {
				Ok(result) => Ok(result)
				Err(Overflow) => Err(Overflow)
			}
		}

		match next_acc {
			Err(Overflow) => Err(Overflow)
			Ok(updated_acc) => {
				next_exponent = exponent / two
				if next_exponent == zero {
					Ok(updated_acc)
				} else {
					match signed_times_try(base, base) {
						Err(Overflow) => Err(Overflow)
						Ok(updated_base) => signed_pow_try_step(lowest, highest, zero, one, two, neg_one, updated_acc, updated_base, next_exponent)
					}
				}
			}
		}
	}

unsigned_div_ceil_try : item, item, item, item -> Try(item, [DivByZero])
	where [
		item.is_eq : item, item -> Bool,
		item.plus : item, item -> item,
		item.div_by : item, item -> item,
		item.rem_by : item, item -> item,
	]
unsigned_div_ceil_try = |zero, one, a, b|
	match unsigned_div_try(zero, a, b) {
		Err(DivByZero) => Err(DivByZero)
		Ok(quotient) =>
			if a.rem_by(b) == zero {
				Ok(quotient)
			} else {
				Ok(quotient + one)
			}
	}

signed_div_ceil_try : item, item, item, item, item, item -> Try(item, [DivByZero, Overflow])
	where [
		item.is_eq : item, item -> Bool,
		item.is_gt : item, item -> Bool,
		item.is_lt : item, item -> Bool,
		item.plus_overflows : item, item -> Bool,
		item.plus_wrap : item, item -> item,
		item.div_by : item, item -> item,
		item.rem_by : item, item -> item,
	]
signed_div_ceil_try = |lowest, zero, one, neg_one, a, b|
	match signed_div_try(lowest, zero, neg_one, a, b) {
		Err(DivByZero) => Err(DivByZero)
		Err(Overflow) => Err(Overflow)
		Ok(quotient) =>
			if a.rem_by(b) == zero {
				Ok(quotient)
			} else if a > zero {
				if b > zero {
					match signed_plus_try(quotient, one) {
						Ok(result) => Ok(result)
						Err(Overflow) => Err(Overflow)
					}
				} else {
					Ok(quotient)
				}
			} else if a < zero {
				if b < zero {
					match signed_plus_try(quotient, one) {
						Ok(result) => Ok(result)
						Err(Overflow) => Err(Overflow)
					}
				} else {
					Ok(quotient)
				}
			} else {
				Ok(quotient)
			}
	}

list_append_if_ok : List(a), Try(a, err) -> List(a)
list_append_if_ok = |list, maybe_item|
	match maybe_item {
		Ok(item) => List.append(list, item)
		Err(_) => list
	}

list_prepend_if_ok : List(a), Try(a, err) -> List(a)
list_prepend_if_ok = |list, maybe_item|
	match maybe_item {
		Ok(item) => List.prepend(list, item)
		Err(_) => list
	}

unsigned_plus_saturated : item, item, item -> item
	where [item.plus_overflows : item, item -> Bool, item.plus_wrap : item, item -> item]
unsigned_plus_saturated = |highest, a, b|
	if a.plus_overflows(b) {
		highest
	} else {
		a.plus_wrap(b)
	}

unsigned_minus_saturated : item, item, item -> item
	where [item.minus_overflows : item, item -> Bool, item.minus_wrap : item, item -> item]
unsigned_minus_saturated = |zero, a, b|
	if a.minus_overflows(b) {
		zero
	} else {
		a.minus_wrap(b)
	}

signed_minus_saturated : item, item, item, item, item -> item
	where [item.is_gt : item, item -> Bool, item.minus_overflows : item, item -> Bool, item.minus_wrap : item, item -> item]
signed_minus_saturated = |lowest, highest, zero, a, b|
	if a.minus_overflows(b) {
		if b > zero {
			lowest
		} else {
			highest
		}
	} else {
		a.minus_wrap(b)
	}

unsigned_times_saturated : item, item, item -> item
	where [item.times_overflows : item, item -> Bool, item.times_wrap : item, item -> item]
unsigned_times_saturated = |highest, a, b|
	if a.times_overflows(b) {
		highest
	} else {
		a.times_wrap(b)
	}

signed_times_saturated : item, item, item, item, item -> item
	where [
		item.is_lt : item, item -> Bool,
		item.times_overflows : item, item -> Bool,
		item.times_wrap : item, item -> item,
	]
signed_times_saturated = |lowest, highest, zero, a, b|
	if a.times_overflows(b) {
		if (a < zero) == (b < zero) {
			highest
		} else {
			lowest
		}
	} else {
		a.times_wrap(b)
	}

integer_is_even : item, item, item -> Bool
	where [item.is_eq : item, item -> Bool, item.rem_by : item, item -> item]
integer_is_even = |zero, two, value| value.rem_by(two) == zero

integer_is_odd : item, item, item -> Bool
	where [item.is_eq : item, item -> Bool, item.rem_by : item, item -> item]
integer_is_odd = |zero, two, value| value.rem_by(two) != zero

unsigned_is_multiple_of : item, item, item -> Bool
	where [item.is_eq : item, item -> Bool, item.rem_by : item, item -> item]
unsigned_is_multiple_of = |zero, value, divisor|
	if divisor == zero {
		value == zero
	} else {
		value.rem_by(divisor) == zero
	}

signed_is_multiple_of : item, item, item, item -> Bool
	where [item.is_eq : item, item -> Bool, item.rem_by : item, item -> item]
signed_is_multiple_of = |zero, neg_one, value, divisor|
	if divisor == zero {
		value == zero
	} else if divisor == neg_one {
		True
	} else {
		value.rem_by(divisor) == zero
	}

range_with_step : num, num, num, [Exclusive, Inclusive], [To, From] -> Num.Range(num)
	where [num.range_len_if_known : num, num, num, [Exclusive, Inclusive] -> Try(U64, [Unknown])]
range_with_step = |lower, upper, step, upper_bound, direction|
	Num.Range.custom({
		lower,
		upper,
		step,
		upper_bound,
		direction,
		len_if_known: lower.range_len_if_known(upper, step, upper_bound),
	})

range_len_u64 : U64, U64, [Exclusive, Inclusive] -> Try(U64, [Unknown])
range_len_u64 = |distance, step, upper_bound|
	if step == 0 {
		Ok(0)
	} else {
		match upper_bound {
			Exclusive => Ok((distance - 1) / step + 1)
			Inclusive => match (distance / step).plus_try(1) {
				Ok(len) => Ok(len)
				Err(Overflow) => Err(Unknown)
			}
		}
	}

range_len_u128 : U128, U128, [Exclusive, Inclusive] -> Try(U64, [Unknown])
range_len_u128 = |distance, step, upper_bound|
	if step == 0 {
		Ok(0)
	} else {
		base = match upper_bound {
			Exclusive => (distance - 1) / step
			Inclusive => distance / step
		}
		match base.plus_try(1) {
			Err(Overflow) => Err(Unknown)
			Ok(len_u128) => match len_u128.to_u64_try() {
				Ok(len) => Ok(len)
				Err(OutOfRange) => Err(Unknown)
			}
		}
	}

# Return `value mod step` normalized into `[0, step)`. The explicit checked
# arithmetic is shared by signed integers and Dec; unsigned remainders simply
# take the nonnegative branch.
range_nonnegative_rem : num, num -> Try(num, [NoMore])
	where [
		num.is_lt : num, num -> Bool,
		num.plus_try : num, num -> Try(num, [Overflow]),
		num.rem_by : num, num -> num,
		num.from_numeral : Builtin.Num.Numeral -> Try(num, [InvalidNumeral(Str)]),
	]
range_nonnegative_rem = |value, step| {
	raw = value.rem_by(step)
	if raw < 0 {
		match raw.plus_try(step) {
			Ok(normalized) => Ok(normalized)
			Err(Overflow) => Err(NoMore)
		}
	} else {
		Ok(raw)
	}
}

# Find the greatest member of the lower-anchored progression which satisfies
# the upper bound. Computing the distance modulo `step` from endpoint
# remainders avoids ever materializing `upper - lower`, which can overflow for
# a full-width signed range even though the aligned final member is valid.
range_standard_last : num, num, num, [Exclusive, Inclusive] -> Try(num, [NoMore])
	where [
		num.is_eq : num, num -> Bool,
		num.is_lt : num, num -> Bool,
		num.is_lte : num, num -> Bool,
		num.is_gt : num, num -> Bool,
		num.is_gte : num, num -> Bool,
		num.minus : num, num -> num,
		num.minus_try : num, num -> Try(num, [Overflow]),
		num.plus_try : num, num -> Try(num, [Overflow]),
		num.rem_by : num, num -> num,
		num.from_numeral : Builtin.Num.Numeral -> Try(num, [InvalidNumeral(Str)]),
	]
range_standard_last = |lower, upper, step, upper_bound| {
	has_members = step > 0 and match upper_bound {
		Exclusive => lower < upper
		Inclusive => lower <= upper
	}

	if !has_members {
		Err(NoMore)
	} else {
		lower_rem = range_nonnegative_rem(lower, step)?
		upper_rem = range_nonnegative_rem(upper, step)?
		distance_rem = if upper_rem >= lower_rem {
			upper_rem - lower_rem
		} else {
			step - (lower_rem - upper_rem)
		}

		amount_below_upper = match upper_bound {
			Inclusive => distance_rem
			Exclusive => if (distance_rem == 0) step else distance_rem
		}

		match upper.minus_try(amount_below_upper) {
			Ok(last) => if (last >= lower) Ok(last) else Err(NoMore)
			Err(Overflow) => Err(NoMore)
		}
	}
}

# Shared range iterator for integers and Dec. Concrete numeric `range_iter`
# methods call this helper after static dispatch has selected their arithmetic.
# Both directions use one tagged seed shape, so the public Range source owns a
# single flat iterator representation even when `direction` is only known at
# runtime.
range_iter_standard : num, num, num, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(num)
	where [
		num.is_eq : num, num -> Bool,
		num.is_lt : num, num -> Bool,
		num.is_lte : num, num -> Bool,
		num.is_gt : num, num -> Bool,
		num.is_gte : num, num -> Bool,
		num.minus : num, num -> num,
		num.minus_try : num, num -> Try(num, [Overflow]),
		num.plus_try : num, num -> Try(num, [Overflow]),
		num.rem_by : num, num -> num,
		num.from_numeral : Builtin.Num.Numeral -> Try(num, [InvalidNumeral(Str)]),
	]
range_iter_standard = |lower, upper, step, upper_bound, direction, len_if_known| {
	initial = match direction {
		To => if step > 0 {
			RangeAt(lower)
		} else {
			RangeDone
		}
		From => match range_standard_last(lower, upper, step, upper_bound) {
			Ok(last) => RangeAt(last)
			Err(NoMore) => RangeDone
		}
	}

	Iter.custom(
		initial,
		len_if_known,
		|state|
			match state {
				RangeDone => Err(NoMore)
				RangeAt(current) => match direction {
					To => {
						within_upper = match upper_bound {
							Exclusive => current < upper
							Inclusive => current <= upper
						}
						if step > 0 and within_upper {
							next_state = match current.plus_try(step) {
								Ok(next) => if (next > current) RangeAt(next) else RangeDone
								Err(Overflow) => RangeDone
							}
							Ok((current, next_state))
						} else {
							Err(NoMore)
						}
					}
					From => if step > 0 and current >= lower {
						next_state = if current == lower {
							RangeDone
						} else {
							match current.minus_try(step) {
								Ok(next) => if (next < current and next >= lower) RangeAt(next) else RangeDone
								Err(Overflow) => RangeDone
							}
						}
						Ok((current, next_state))
					} else {
						Err(NoMore)
					}
				}
			},
	)
}

# IEEE floats deliberately support only `_to` constructors. This helper keeps
# their existing repeated-addition/stall semantics; a manually-constructed
# `From` float range is empty because floats do not claim exact reversibility.
range_iter_float : num, num, num, [Exclusive, Inclusive], [To, From], Try(U64, [Unknown]) -> Iter(num)
	where [
		num.is_lt : num, num -> Bool,
		num.is_lte : num, num -> Bool,
		num.is_gt : num, num -> Bool,
		num.plus : num, num -> num,
		num.from_numeral : Builtin.Num.Numeral -> Try(num, [InvalidNumeral(Str)]),
	]
range_iter_float = |current, upper, step, upper_bound, direction, len_if_known| {
	initial = match direction {
		From => RangeDone
		To => if (step > 0) RangeAt(current) else RangeDone
	}
	Iter.custom(
		initial,
		len_if_known,
		|state|
			match state {
				RangeDone => Err(NoMore)
				RangeAt(item) => {
					within_upper = match upper_bound {
						Exclusive => item < upper
						Inclusive => item <= upper
					}

					if step > 0 and within_upper {
						next = item + step
						next_state = if (next > item) RangeAt(next) else RangeDone
						Ok((item, next_state))
					} else {
						Err(NoMore)
					}
				}
			},
	)
}

# The recursive worker behind `Iter.with_index`. It is a registered iterator
# adapter (`static_dispatch_registry.zig`), so it must take the source iterator
# first and exactly one other argument; the public `with_index` is the arity-1
# wrapper that seeds the counter.
iter_with_index : Iter(a), U64 -> Iter((U64, a))
iter_with_index = |src, index|
	Iter.{
		len_if_known: src.len_if_known,
		step: {
			||
				match Iter.next(src) {
					Done => Done
					Skip({ rest }) => Skip({ rest: iter_with_index(rest, index) })
					One({ item, rest }) => One({ item: (index, item), rest: iter_with_index(rest, index + 1) })
				}
		},
	}

# The recursive worker behind `Stream.with_index`; the public `with_index` is
# the arity-1 wrapper that seeds the counter.
stream_with_index : Stream(a), U64 -> Stream((U64, a))
stream_with_index = |src, index|
	Stream.{
		len_if_known: Stream.len_if_known(src),
		step!: {
			||
				match Stream.next!(src) {
					Done => Done
					Skip({ rest }) => Skip({ rest: stream_with_index(rest, index) })
					One({ item, rest }) => One({ item: (index, item), rest: stream_with_index(rest, index + 1) })
				}
		},
	}

# The recursive worker behind `Iter.step_by`, carrying `(stride, pending)`: how
# far apart yielded items are, and how many yielded items are still to be
# dropped before the next one. Skipping inline (rather than delegating to
# `Iter.drop_first`) is what keeps this a registered adapter: a `drop_first`
# layer per yielded item would grow the successor's type without bound, so the
# chain could never mint. The counters ride in one tuple because a registered
# adapter takes the source iterator plus exactly one other argument.
iter_step_by : Iter(item), (U64, U64) -> Iter(item)
iter_step_by = |src, (stride, pending)|
	Iter.{
		len_if_known: match src.len_if_known {
			Ok(len) => if stride == 0 or len <= pending {
				Ok(0)
			} else {
				Ok((len - pending - 1) / stride + 1)
			}
			Err(Unknown) => if stride == 0 {
				Ok(0)
			} else {
				Err(Unknown)
			}
		},
		step: {
			||
				if stride == 0 {
					Done
				} else {
					match Iter.next(src) {
						Done => Done
						Skip({ rest }) => Skip({ rest: iter_step_by(rest, (stride, pending)) })
						One({ item, rest }) =>
							if pending == 0 {
								One({ item, rest: iter_step_by(rest, (stride, stride - 1)) })
							} else {
								Skip({ rest: iter_step_by(rest, (stride, pending - 1)) })
							}
					}
				}
		},
	}

## The result of scanning a JSON string body; all fields are zero-copy slices.
## `after` is the text following the closing quote. The body is:
## - `NoEscapes`—it contains no escapes, so it already IS the decoded value
## - `HasEscapes`—left undecoded, since the caller may be discarding it anyway
ScannedJsonString : { after : Str, body : [NoEscapes(Str), HasEscapes(Str)] }

## Scan a JSON string body to its closing (unescaped) quote, validating escapes
## along the way.
scan_json_string_tail : Str -> Try(ScannedJsonString, [InvalidJson(Str)])
scan_json_string_tail = |tail| {
	{ end, had_escape } = find_json_string_end(tail, 0)?

	# The quote is ASCII, so both cut points are UTF-8 boundaries and the
	# slices are valid strings; slicing past the quote also skips it.
	raw = str_substring_unsafe(tail, 0, end)
	after = str_drop_first_bytes_unsafe(tail, end + 1)

	Ok({ after, body: if (had_escape) HasEscapes(raw) else NoEscapes(raw) })
}

## Find the closing (unescaped) quote of the JSON string whose body begins at
## byte `start`, validating escapes along the way. `end` is the quote's index.
find_json_string_end : Str, U64 -> Try({ end : U64, had_escape : Bool }, [InvalidJson(Str)])
find_json_string_end = |s, start| {
	len = Str.count_utf8_bytes(s)
	var $index = start
	var $had_escape = False

	# Walk the string's bytes in place, consuming each escape atomically, until the
	# closing quote. Every escape must be validated so that invalid escapes are
	# rejected as invalid JSON (even inside skipped strings).
	while $index < len {
		byte = str_get_utf8_byte_unsafe(s, $index)
		match byte {
			# Because we consume escapes atomically, if we hit a quote we know that it's the end
			# of the string.
			'"' => {
				return Ok({ end: $index, had_escape: $had_escape })
			}
			# If we find any backslashes, we mark that we found an escape and consume the full
			# escape sequence atomically
			'\\' => {
				$had_escape = True
				escape = parse_json_escaped_code_point(s, $index)?
				$index = $index + escape.consumed
			}
			# For any other byte besides a quote or a backslash, we continue.
			_ => {
				# JSON requires U+0000 through U+001F to be escaped inside strings.
				if byte < 32 {
					return Err(InvalidJson("unescaped control character in string"))
				} else {
					$index = $index + 1
				}
			}
		}
	}

	# no unescaped closing quote anywhere: the string is unterminated
	Err(InvalidJson("unterminated string"))
}

## The index just past the closing quote of the JSON string whose body begins at
## byte `start`, for skipped values whose content is discarded. Escapes are still
## validated (invalid escapes in skipped fields remain invalid JSON), but the
## body is never decoded.
skip_json_string : Str, U64 -> Try(U64, [InvalidJson(Str)])
skip_json_string = |s, start| {
	{ end, .. } = find_json_string_end(s, start)?
	Ok(end + 1)
}

## Decode a JSON string body: walk it, mapping each escape sequence to its code point and
## copying everything else.
##
## The scan already validated every escape, so decoding re-parses them. This double
## parse is deliberate: it keeps scanning allocation-free, and skipped strings and
## clean strings never decode at all.
decode_json_string_body : Str -> Try(Str, [InvalidJson(Str)])
decode_json_string_body = |raw| {
	len = Str.count_utf8_bytes(raw)
	var $out = u8_list_reserve([], len)
	var $index = 0

	while $index < len {
		byte = str_get_utf8_byte_unsafe(raw, $index)
		match byte {
			'\\' => {
				escape = parse_json_escaped_code_point(raw, $index)?
				$out = append_utf8_code_point($out, escape.code_point)
				$index = $index + escape.consumed
			}
			_ => {
				$out = u8_append($out, byte)
				$index = $index + 1
			}
		}
	}

	match Str.from_utf8($out) {
		Ok(value) => Ok(value)
		# unreachable: every appended byte run and decoded code point is
		# valid UTF-8 by construction
		Err(_) => {
			crash "Json decoder invariant violated: decoded output was not valid UTF-8"
		}
	}
}

## Parse one escaped character from string `s`, starting at byte `index`.
##
## `index` is expected (but not verified) to be the index of the `\` character that starts
## the escape. (Note that we index into `s`, rather than taking a slice and starting at 0,
## because the latter was found to be slower empirically.)
##
## Returns the character's code point and the number of bytes consumed, which could be:
##   2, for simple sequences like `\n`
##   6, for characters represented by a single UTF-16 code unit, like `\u00E9` (é)
##  12, for characters represented by a pair of UTF-16 code units, like `\uD83D\uDE00` (😀)
##
## Each branch checks the length before reading; the three checks mirror the three sizes
## above.
parse_json_escaped_code_point : Str, U64 -> Try({ code_point : U64, consumed : U64 }, [InvalidJson(Str)])
parse_json_escaped_code_point = |s, index| {
	len = Str.count_utf8_bytes(s)
	if index + 2 > len {
		# the backslash ends the input: a truncated escape
		return Err(InvalidJson("truncated escape"))
	}

	match str_get_utf8_byte_unsafe(s, index + 1) {
		'"' => Ok({ code_point: '"', consumed: 2 })
		'\\' => Ok({ code_point: '\\', consumed: 2 })
		'/' => Ok({ code_point: '/', consumed: 2 })
		# backspace
		'b' => Ok({ code_point: 8, consumed: 2 })
		# form feed
		'f' => Ok({ code_point: 12, consumed: 2 })
		# newline
		'n' => Ok({ code_point: 10, consumed: 2 })
		# carriage return
		'r' => Ok({ code_point: 13, consumed: 2 })
		# tab
		't' => Ok({ code_point: 9, consumed: 2 })
		# the four hex digits name a UTF-16 code unit
		'u' => {
			if index + 6 > len {
				# truncated \uXXXX escape
				return Err(InvalidJson("truncated \\uXXXX escape"))
			}
			unit = decode_json_hex4(
				str_get_utf8_byte_unsafe(s, index + 2),
				str_get_utf8_byte_unsafe(s, index + 3),
				str_get_utf8_byte_unsafe(s, index + 4),
				str_get_utf8_byte_unsafe(s, index + 5),
			)?
			if unit >= 0xD800 and unit <= 0xDBFF {
				# a high surrogate (U+D800..U+DBFF) merges with the low
				# surrogate escape that must follow
				if index + 12 > len {
					return Err(InvalidJson("high surrogate escape not followed by a low surrogate escape"))
				}
				if str_get_utf8_byte_unsafe(s, index + 6) != '\\' or str_get_utf8_byte_unsafe(s, index + 7) != 'u' {
					return Err(InvalidJson("high surrogate escape not followed by a low surrogate escape"))
				}
				low = decode_json_hex4(
					str_get_utf8_byte_unsafe(s, index + 8),
					str_get_utf8_byte_unsafe(s, index + 9),
					str_get_utf8_byte_unsafe(s, index + 10),
					str_get_utf8_byte_unsafe(s, index + 11),
				)?
				if low >= 0xDC00 and low <= 0xDFFF {
					Ok({ code_point: 0x10000 + (unit - 0xD800) * 0x400 + (low - 0xDC00), consumed: 12 })
				} else {
					Err(InvalidJson("high surrogate escape not followed by a low surrogate escape"))
				}
			} else if unit >= 0xDC00 and unit <= 0xDFFF {
				# unpaired low surrogate (U+DC00..U+DFFF)
				Err(InvalidJson("unpaired low surrogate escape"))
			} else {
				# a BMP code unit already is the code point
				Ok({ code_point: unit, consumed: 6 })
			}
		}
		# unknown escape
		_ => Err(InvalidJson("unknown escape character"))
	}
}

## Combine 4 hex-digit bytes (as in \uXXXX) into their numeric value.
decode_json_hex4 : U8, U8, U8, U8 -> Try(U64, [InvalidJson(Str)])
decode_json_hex4 = |b0, b1, b2, b3| {
	d0 = decode_json_hex_digit(b0)?
	d1 = decode_json_hex_digit(b1)?
	d2 = decode_json_hex_digit(b2)?
	d3 = decode_json_hex_digit(b3)?
	Ok(((d0 * 16 + d1) * 16 + d2) * 16 + d3)
}

decode_json_hex_digit : U8 -> Try(U64, [InvalidJson(Str)])
decode_json_hex_digit = |byte|
	hex_digit_value(byte)
		.map_ok(|value| value.to_u64())
		.map_err(|_| InvalidJson("invalid hex digit in \\uXXXX escape"))

## JSON whitespace per RFC 8259: space, tab, `\n`, or `\r`.
is_json_whitespace : U8 -> Bool
is_json_whitespace = |byte|
	match byte {
		' ' | '\t' | '\n' | '\r' => True
		_ => False
	}

## Drop leading JSON whitespace as a zero-copy slice. Unlike Str.trim_start,
## bytes outside RFC 8259's `ws` (e.g. a form feed or a no-break space) are
## not treated as skippable. Only the whitespace prefix itself is ever copied
## or revalidated, so a call costs O(leading whitespace).
json_trim_start : Str -> Str
json_trim_start = |s|
	# Most calls find nothing to drop, so that case is decided before the loop.
	if is_json_whitespace(json_byte_at(s, 0)) {
		# the dropped prefix is ASCII whitespace, so the cut is a UTF-8 boundary
		str_drop_first_bytes_unsafe(s, json_whitespace_end(s, 1))
	} else {
		s
	}

## The index of the first byte at or after `start` that is not JSON whitespace,
## or the length of `s` when there is none.
json_whitespace_end : Str, U64 -> U64
json_whitespace_end = |s, start| {
	len = Str.count_utf8_bytes(s)
	var $index = start

	while $index < len {
		if is_json_whitespace(str_get_utf8_byte_unsafe(s, $index)) {
			$index = $index + 1
		} else {
			break
		}
	}

	$index
}

## The index of the delimiter that ends the JSON scalar beginning at byte
## `start`, or the length of `s` when nothing follows the scalar.
json_scalar_end : Str, U64 -> U64
json_scalar_end = |s, start| {
	len = Str.count_utf8_bytes(s)
	var $index = start

	while $index < len {
		if is_json_scalar_delimiter(str_get_utf8_byte_unsafe(s, $index)) {
			break
		} else {
			$index = $index + 1
		}
	}

	$index
}

## The byte at `index`, or 0 past the end of `s`. No JSON token begins with a 0
## byte, so a caller comparing against a token's first byte needs no end check.
json_byte_at : Str, U64 -> U8
json_byte_at = |s, index|
	if index < Str.count_utf8_bytes(s) {
		str_get_utf8_byte_unsafe(s, index)
	} else {
		0
	}

## The byte that closes a JSON object, or a JSON array when `is_object` is False.
json_closing_byte : Bool -> U8
json_closing_byte = |is_object| if (is_object) '}' else ']'

## Optional whitespace around HTTP header values per RFC 9110 (`OWS`):
## space and horizontal tab only.
http_header_is_ows : U8 -> Bool
http_header_is_ows = |byte|
	match byte {
		' ' | '\t' => True
		_ => False
	}

## Drop the optional whitespace around a header value (RFC 9110 `OWS`: spaces
## and horizontal tabs) as a zero-copy slice. Unlike Str.trim, every other byte,
## including other Unicode whitespace such as a form feed or a no-break space,
## is part of the value.
http_header_trim_ows : Str -> Str
http_header_trim_ows = |s| {
	len = Str.count_utf8_bytes(s)
	var $start = 0
	while $start < len {
		if http_header_is_ows(str_get_utf8_byte_unsafe(s, $start)) {
			$start = $start + 1
		} else {
			break
		}
	}

	var $end = len
	while $end > $start {
		if http_header_is_ows(str_get_utf8_byte_unsafe(s, $end - 1)) {
			$end = $end - 1
		} else {
			break
		}
	}

	if $start == 0 and $end == len {
		s
	} else if $start == $end {
		""
	} else {
		# both cuts are next to ASCII whitespace, so they are UTF-8 boundaries
		str_substring_unsafe(s, $start, $end - $start)
	}
}

## Non-empty ASCII decimal digits (`1*DIGIT` per RFC 9110).
http_header_is_digits : Str -> Bool
http_header_is_digits = |s| {
	len = Str.count_utf8_bytes(s)
	if len == 0 {
		return False
	}

	var $index = 0
	while $index < len {
		byte = str_get_utf8_byte_unsafe(s, $index)
		if byte >= '0' and byte <= '9' {
			$index = $index + 1
		} else {
			return False
		}
	}

	True
}

## A byte that ends a JSON scalar: `,`, `}`, `]`, or JSON whitespace.
is_json_scalar_delimiter : U8 -> Bool
is_json_scalar_delimiter = |byte|
	match byte {
		',' | '}' | ']' | ' ' | '\n' | '\t' | '\r' => True
		_ => False
	}

## Append a Unicode code point as UTF-8 bytes. The caller guarantees the code point is at
## most U+10FFFF and not an unpaired surrogate.
append_utf8_code_point : List(U8), U64 -> List(U8)
append_utf8_code_point = |out, code_point|
	if code_point < 128 {
		u8_append(out, code_point.to_u8_wrap())
	} else if code_point < 2048 {
		b0 = 192 + code_point.shr_wrap(6)
		b1 = 128 + code_point.bitwise_and(63)
		u8_append(u8_append(out, b0.to_u8_wrap()), b1.to_u8_wrap())
	} else if code_point < 65536 {
		b0 = 224 + code_point.shr_wrap(12)
		b1 = 128 + code_point.shr_wrap(6).bitwise_and(63)
		b2 = 128 + code_point.bitwise_and(63)
		u8_append(u8_append(u8_append(out, b0.to_u8_wrap()), b1.to_u8_wrap()), b2.to_u8_wrap())
	} else {
		b0 = 240 + code_point.shr_wrap(18)
		b1 = 128 + code_point.shr_wrap(12).bitwise_and(63)
		b2 = 128 + code_point.shr_wrap(6).bitwise_and(63)
		b3 = 128 + code_point.bitwise_and(63)
		u8_append(u8_append(u8_append(u8_append(out, b0.to_u8_wrap()), b1.to_u8_wrap()), b2.to_u8_wrap()), b3.to_u8_wrap())
	}

# Implemented by the compiler, does not perform bounds checks
list_get_unsafe : List(item), U64 -> item

# Implemented by the compiler: the same Bool, marking the branch it decides as
# the one taken in the common case, so the other branch is laid out cold.
bool_likely : Bool -> Bool

# Implemented by the compiler: the same list, with a hint that the item at this
# index is about to be used. It reads nothing, and an index outside the list
# is harmless.
list_prefetched : List(item), U64 -> List(item)

# Implemented by the compiler, does not perform bounds checks
list_append_unsafe : List(item), item -> List(item)

# Implemented by the compiler, does not perform bounds checks
list_set_unsafe : List(item), U64, item -> List(item)

# Implemented by the compiler, does not perform bounds checks.
# Returns the new list paired with the value that was replaced.
list_replace_unsafe : List(item), U64, item -> { list : List(item), prev : item }

# Implemented by the compiler, does not perform bounds checks
list_swap_unsafe : List(item), U64, U64 -> List(item)

# Implemented by the compiler. Returns string slices into the source string.
str_split_first_raw : Str, Str -> { before : Str, found : Bool, after : Str }

str_split_last_raw : Str, Str -> { before : Str, found : Bool, after : Str }

# Implemented by the compiler. Returns a string slice after the prefix when the
# source starts with the prefix using ASCII-caseless comparison.
str_drop_prefix_caseless_ascii_raw : Str, Str -> { after : Str, found : Bool }

# Implemented by the compiler. The caller guarantees the index is in bounds.
str_get_utf8_byte_unsafe : Str, U64 -> U8

# Implemented by the compiler. The caller guarantees the byte range is in bounds.
# The result shares the source string's allocation.
str_substring_unsafe : Str, U64, U64 -> Str

## Drop `count` bytes from the front of a string as a zero-copy slice ("" when
## `count` is at or past the end). Bounds are handled; what is NOT checked is
## that `count` falls on a UTF-8 boundary—the caller guarantees that, so the
## slice is a valid string. (`Str.drop_first_bytes` is the checked version.)
str_drop_first_bytes_unsafe : Str, U64 -> Str
str_drop_first_bytes_unsafe = |s, count| {
	len = Str.count_utf8_bytes(s)
	if count >= len {
		""
	} else {
		str_substring_unsafe(s, count, len - count)
	}
}

# Implemented by the compiler. Moves the input list's ownership into the
# returned list before a list transform tests whether it can reuse the allocation.
list_map_prepare_reuse : List(input) -> List(input)

# Implemented by the compiler. Returns 1 (otherwise 0) when a list transform may
# reuse the prepared list's allocation for its output: the input and output item
# layouts are interchangeable, and at runtime the list is uniquely owned and
# not a seamless slice. Lowered to a constant 0 when the layouts are not
# interchangeable, which lets lowering drop the in-place branch entirely.
# The output list is never evaluated: its type is the returned list's, so its
# item is the one the in-place loop writes.
# Note: success is U8 (0 = false, 1 = true) since Bool is not available at top level
list_map_can_reuse : List(input), List(output) -> U8

# Implemented by the compiler. Retypes a unique, non-slice list in place so
# List.map can overwrite its items without allocating a new list. Must only
# be called on a list for which list_map_can_reuse returned 1. The output list is
# never evaluated: the result has its type.
list_map_cast_unsafe : List(input), List(output) -> List(output)

# Implemented by the compiler. Moves ownership of the item at the given
# index out of the list's buffer; the slot keeps stale bytes until
# list_map_write_unsafe stores its replacement. No bounds checks. The input
# list is never evaluated: the buffer's type names only the output item, so
# the input list's type is what says the slot holds one of its items.
list_map_extract_unsafe : List(output), U64, List(input) -> input

# Implemented by the compiler. Stores an owned item into the slot at the
# given index, which must have been vacated by list_map_extract_unsafe.
# No bounds checks.
list_map_write_unsafe : List(output), U64, output -> List(output)

# Implemented by the compiler: the same move as list_map_extract_unsafe
# for a list whose item type does not change. Moves the item at a caller-valid
# index (below the length, or within spare capacity the caller allocated such
# as `sort`'s scratch list `swap`) out of a uniquely owned list's buffer,
# touching only that slot and doing no refcount work; the slot keeps stale
# bytes until list_move_in_unsafe refills it. No bounds checks.
list_move_out_unsafe : List(item), U64 -> item

# Implemented by the compiler: the same operation as list_map_write_unsafe
# for a list whose item type does not change. Stores an owned item into a
# caller-valid slot (below the length, or within spare capacity the caller
# allocated such as `sort`'s scratch list `swap`), touching only that slot and
# doing no refcount work. No bounds checks.
list_move_in_unsafe : List(item), U64, item -> List(item)

# Implemented by the compiler. Sets a uniquely owned, non-slice list's length to
# one no greater than its current length, keeping its capacity and doing no
# refcount work: the caller has already moved out or released every item past
# the new length. No bounds checks. Only a `list_map_can_reuse` answer of 1
# establishes what it needs: a 1 from `list_owned_unique` may have been proven
# for a unique seamless slice, so the compiler never proves one for a list
# that can reach this.
list_set_len_unsafe : List(item), U64 -> List(item)

# Implemented by the compiler. Returns 1 (otherwise 0) when the list is
# uniquely owned, not a seamless slice, and has an allocation, so its buffer
# may be rewritten in place. Reads the refcount without changing it. A list
# the compiler proved unique makes it a constant 1, also for a unique seamless
# slice or a list with no allocation, unless the list can reach an operation
# that needs a whole allocation, such as `list_set_len_unsafe`. Code it selects
# with a 1 may therefore assume only that the list is the only reference to
# the items below its length.
list_owned_unique : List(item) -> U64

# Implemented by the compiler. Returns 1 (otherwise 0) when the list's item
# layout occupies at most the given number of bytes. Decided from the item
# layout, so a `match` on it keeps only the arm the answer selects.
list_item_size_at_most : List(item), U64 -> U8

# Implemented by the compiler: addition that the backend may assume never
# overflows, with no check. A call is undefined behavior when the sum does not
# fit, so every call site carries the invariant that bounds it; only this file's
# own sort uses these, never anything reachable from user code. In a debug
# build the interpreter checks the sum anyway and panics on an actual overflow.
plus_infallible : U64, U64 -> U64

# Implemented by the compiler: the subtraction counterpart of plus_infallible;
# a call whose result would be negative is undefined behavior.
minus_infallible : U64, U64 -> U64

# Implemented by the compiler, ensures at least spare additional items of capacity
list_reserve : List(item), U64 -> List(item)

# Implemented by the compiler, ensures at least spare additional items of
# capacity ahead of appending them. Unlike list_reserve, growth takes at least
# the next geometric capacity step, so a run of appends stays amortized-linear.
list_reserve_for_append : List(item), U64 -> List(item)

# Implemented by the compiler. Appends count items copied from the list
# itself beginning at start, reading through freshly appended items. The
# caller has already verified start is in bounds and count is nonzero.
list_append_range_within : List(item), U64, U64 -> List(item)

# Implemented by the compiler. Copies count items within the list from
# src_index onward to dest_index onward; the caller has already verified both
# ranges lie inside the list. Overlap behaves like a memmove.
list_copy_range_within : List(item), U64, U64, U64 -> List(item)

# Implemented by the compiler. Appends len items of src beginning at start.
# The caller has already clamped the range to src's length.
list_append_sublist : List(item), List(item), U64, U64 -> List(item)

# Implemented by the compiler. Appends the value's count lowest bytes, least
# significant first. The caller has already verified count is at most 8.
list_append_le_bytes : List(U8), U64, U64 -> List(U8)

# Implemented by the compiler, trims unused list capacity
list_release_excess_capacity : List(item) -> List(item)

# Implemented by the compiler: removes every item, keeping the allocation and
# its capacity when the list is uniquely owned
list_clear : List(item) -> List(item)

# Implemented by the compiler: reverses the items, in place when the list is
# uniquely owned and into a copy otherwise
list_reverse : List(item) -> List(item)

# Unsafe conversion functions - these return simple records instead of Try types
# They are low-level operations that get replaced by the compiler
# Note: success is U8 (0 = false, 1 = true) since Bool is not available at top level
u128_to_dec_try_unsafe : U128 -> { success : U8, val_or_memory_garbage : Dec }

i128_to_dec_try_unsafe : I128 -> { success : U8, val_or_memory_garbage : Dec }

dec_to_i8_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : I8 }

dec_to_i16_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : I16 }

dec_to_i32_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : I32 }

dec_to_i64_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : I64 }

dec_to_u8_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : U8 }

dec_to_u16_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : U16 }

dec_to_u32_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : U32 }

dec_to_u64_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : U64 }

dec_to_u128_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : U128 }

dec_to_f32_try_unsafe : Dec -> { success : U8, val_or_memory_garbage : F32 }

f32_to_i8_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : I8 }

f32_to_i16_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : I16 }

f32_to_i32_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : I32 }

f32_to_i64_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : I64 }

f32_to_i128_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : I128 }

f32_to_u8_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : U8 }

f32_to_u16_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : U16 }

f32_to_u32_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : U32 }

f32_to_u64_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : U64 }

f32_to_u128_try_unsafe : F32 -> { success : U8, val_or_memory_garbage : U128 }

f32_floor_unsafe : F32 -> F32

f32_ceiling_unsafe : F32 -> F32

f32_sqrt_unsafe : F32 -> F32

f32_pow_unsafe : F32, F32 -> F32

f32_sin_unsafe : F32 -> F32

f32_cos_unsafe : F32 -> F32

f32_tan_unsafe : F32 -> F32

f32_asin_unsafe : F32 -> F32

f32_acos_unsafe : F32 -> F32

f32_atan_unsafe : F32 -> F32

f32_atan2_unsafe : F32, F32 -> F32

f64_to_i8_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : I8 }

f64_to_i16_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : I16 }

f64_to_i32_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : I32 }

f64_to_i64_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : I64 }

f64_to_i128_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : I128 }

f64_to_u8_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : U8 }

f64_to_u16_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : U16 }

f64_to_u32_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : U32 }

f64_to_u64_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : U64 }

f64_to_u128_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : U128 }

f64_to_f32_try_unsafe : F64 -> { success : U8, val_or_memory_garbage : F32 }

f64_floor_unsafe : F64 -> F64

f64_ceiling_unsafe : F64 -> F64

f64_sqrt_unsafe : F64 -> F64

f64_pow_unsafe : F64, F64 -> F64

f64_sin_unsafe : F64 -> F64

f64_cos_unsafe : F64 -> F64

f64_tan_unsafe : F64 -> F64

f64_asin_unsafe : F64 -> F64

f64_acos_unsafe : F64 -> F64

f64_atan_unsafe : F64 -> F64

f64_atan2_unsafe : F64, F64 -> F64

# Private declarations used by the checked public lane and memory methods.

simd_u8x16_get_lane_unchecked : Num.U8x16, U64 -> U8

simd_u8x16_with_lane_unchecked : Num.U8x16, U64, U8 -> Num.U8x16

simd_u8x16_load_16_unchecked : List(U8), U64 -> Num.U8x16

simd_u8x16_store_16_unchecked : Num.U8x16, List(U8), U64 -> List(U8)

simd_u8x16_concat_shift_bytes_unchecked : Num.U8x16, Num.U8x16, U8 -> Num.U8x16

simd_i8x16_get_lane_unchecked : Num.I8x16, U64 -> I8

simd_i8x16_with_lane_unchecked : Num.I8x16, U64, I8 -> Num.I8x16

simd_i8x16_load_16_unchecked : List(U8), U64 -> Num.I8x16

simd_i8x16_store_16_unchecked : Num.I8x16, List(U8), U64 -> List(U8)

simd_u16x8_get_lane_unchecked : Num.U16x8, U64 -> U16

simd_u16x8_with_lane_unchecked : Num.U16x8, U64, U16 -> Num.U16x8

simd_u16x8_load_16_unchecked : List(U8), U64 -> Num.U16x8

simd_u16x8_load_units_unchecked : List(U16), U64 -> Num.U16x8

simd_u16x8_store_16_unchecked : Num.U16x8, List(U8), U64 -> List(U8)

simd_i16x8_get_lane_unchecked : Num.I16x8, U64 -> I16

simd_i16x8_with_lane_unchecked : Num.I16x8, U64, I16 -> Num.I16x8

simd_i16x8_load_16_unchecked : List(U8), U64 -> Num.I16x8

simd_i16x8_store_16_unchecked : Num.I16x8, List(U8), U64 -> List(U8)

simd_u32x4_get_lane_unchecked : Num.U32x4, U64 -> U32

simd_u32x4_with_lane_unchecked : Num.U32x4, U64, U32 -> Num.U32x4

simd_u32x4_load_16_unchecked : List(U8), U64 -> Num.U32x4

simd_u32x4_load_units_unchecked : List(U32), U64 -> Num.U32x4

simd_u32x4_store_16_unchecked : Num.U32x4, List(U8), U64 -> List(U8)

simd_i32x4_get_lane_unchecked : Num.I32x4, U64 -> I32

simd_i32x4_with_lane_unchecked : Num.I32x4, U64, I32 -> Num.I32x4

simd_i32x4_load_16_unchecked : List(U8), U64 -> Num.I32x4

simd_i32x4_store_16_unchecked : Num.I32x4, List(U8), U64 -> List(U8)

simd_u64x2_get_lane_unchecked : Num.U64x2, U64 -> U64

simd_u64x2_with_lane_unchecked : Num.U64x2, U64, U64 -> Num.U64x2

simd_u64x2_load_16_unchecked : List(U8), U64 -> Num.U64x2

simd_u64x2_store_16_unchecked : Num.U64x2, List(U8), U64 -> List(U8)

simd_i64x2_get_lane_unchecked : Num.I64x2, U64 -> I64

simd_i64x2_with_lane_unchecked : Num.I64x2, U64, I64 -> Num.I64x2

simd_i64x2_load_16_unchecked : List(U8), U64 -> Num.I64x2

simd_i64x2_store_16_unchecked : Num.I64x2, List(U8), U64 -> List(U8)

# Wide UTF decoding borrows bytes and sizes before allocating. Status 0 is
# success, 1/2 are invalid units, and 3 is an incomplete trailing code unit.
wide_utf_short_max_bytes : U64
wide_utf_short_max_bytes = 23

utf8_width : U64 -> U64
utf8_width = |code_point|
	if code_point < 0x80 {
		1
	} else if code_point < 0x800 {
		2
	} else if code_point < 0x10000 {
		3
	} else {
		4
	}

utf16_result : { index : U64, status : U8, string : Str }, U64 -> Try(Str, [BadUtf16({ problem : Str.Utf16Problem, index : U64 })])
utf16_result = |decoded, offset| {
	match decoded.status {
		0 => Ok(decoded.string)
		1 => Err(BadUtf16({ problem: UnpairedHighSurrogate, index: decoded.index + offset }))
		2 => Err(BadUtf16({ problem: UnpairedLowSurrogate, index: decoded.index + offset }))
		3 => Err(BadUtf16({ problem: UnexpectedEndOfSequence, index: decoded.index + offset }))
		_ => crash "Invalid UTF-16 decoder status"
	}
}

utf16_byte_order : List(U8) -> Try(Bool, [MissingByteOrderMark])
utf16_byte_order = |bytes| {
	if List.len(bytes) < 2 {
		return Err(MissingByteOrderMark)
	}
	if list_get_unsafe(bytes, 0) == 255 and list_get_unsafe(bytes, 1) == 254 {
		Ok(True)
	} else if list_get_unsafe(bytes, 0) == 254 and list_get_unsafe(bytes, 1) == 255 {
		Ok(False)
	} else {
		Err(MissingByteOrderMark)
	}
}

# Caller establishes that a full code unit is available.
utf16_read : List(U8), U64, Bool -> U16
utf16_read = |bytes, index, little_endian| {
	unit = u16_from_le_bytes_unchecked(bytes, index)
	if little_endian {
		unit
	} else {
		unit.shl_wrap(8).bitwise_or(unit.shr_wrap(8))
	}
}

utf16_load : List(U8), U64, Bool -> Num.U16x8
utf16_load = |bytes, index, little_endian| {
	lanes = simd_u16x8_load_16_unchecked(bytes, index)
	if little_endian {
		lanes
	} else {
		lanes.shl_wrap(8).bitwise_or(lanes.shr_wrap(8))
	}
}

utf16_ascii_chunk : List(U8), U64, Bool -> Bool
utf16_ascii_chunk = |bytes, index, little_endian| {
	a = utf16_load(bytes, index, little_endian)
	b = utf16_load(bytes, index + 16, little_endian)
	a.bitwise_or(b).gt_lanes(Num.U16x8.splat(127)).to_bitmask() == 0
}

# The UTF-8 width of the eight code units at `index` when every surrogate among
# them is a high surrogate directly followed by a low one in the same block,
# and otherwise 0. Every other unit is a scalar value of its own, so the width
# is 8 plus one per unit above 0x7F and one more per unit above 0x7FF, less one
# per surrogate, since a pair's two units encode as four bytes (the UTF-8
# length computation of simdutf's UTF-16 kernels).
utf16_block_utf8_width : List(U8), U64, Bool -> U64
utf16_block_utf8_width = |bytes, index, little_endian| {
	units = utf16_load(bytes, index, little_endian)
	tags = units.bitwise_and(Num.U16x8.splat(0xFC00))
	highs = tags.eq_lanes(Num.U16x8.splat(0xD800)).to_bitmask()
	lows = tags.eq_lanes(Num.U16x8.splat(0xDC00)).to_bitmask()
	if lows != highs.shl_wrap(1) or highs >= 0x80 {
		0
	} else {
		above_7f = units.gt_lanes(Num.U16x8.splat(0x7F)).shr_zf_wrap(15)
		above_7ff = units.gt_lanes(Num.U16x8.splat(0x7FF)).shr_zf_wrap(15)
		8 + above_7f.plus_wrap(above_7ff).sum_lanes().to_u64() - highs.bitwise_or(lows).count_one_bits().to_u64()
	}
}

utf16_step : List(U8), U64, Bool -> { scalar : U64, bytes : U64, status : U8 }
utf16_step = |bytes, index, little_endian| {
	remaining = List.len(bytes) - index
	if remaining < 2 {
		return { scalar: 0xFFFD, bytes: remaining, status: 3 }
	}
	unit = utf16_read(bytes, index, little_endian)
	if unit >= 0xD800 and unit <= 0xDBFF {
		if remaining >= 4 {
			low = utf16_read(bytes, index + 2, little_endian)
			if low >= 0xDC00 and low <= 0xDFFF {
				return { scalar: 0x10000 + (unit.to_u64() - 0xD800) * 1024 + (low.to_u64() - 0xDC00), bytes: 4, status: 0 }
			}
		}
		{ scalar: 0xFFFD, bytes: 2, status: 1 }
	} else if unit >= 0xDC00 and unit <= 0xDFFF {
		{ scalar: 0xFFFD, bytes: 2, status: 2 }
	} else {
		{ scalar: unit.to_u64(), bytes: 2, status: 0 }
	}
}

decode_utf16 : List(U8), Bool, Bool -> { index : U64, status : U8, string : Str }
decode_utf16 = |bytes, little_endian, lossy| {
	len = List.len(bytes)
	var $size = 0.U64
	var $index = 0.U64
	while $index < len {
		if len - $index >= 16 {
			if len - $index >= 32 and utf16_read(bytes, $index, little_endian) <= 127 and utf16_ascii_chunk(bytes, $index, little_endian) {
				$size = $size + 16
				$index = $index + 32
			} else {
				block_width = utf16_block_utf8_width(bytes, $index, little_endian)
				if block_width != 0 {
					$size = $size + block_width
					$index = $index + 16
				} else {
					# Surrogates not all paired within the block: size it unit by unit.
					block_end = $index + 16
					while $index < block_end {
						step = utf16_step(bytes, $index, little_endian)
						if step.status != 0 and !lossy {
							return { index: $index, status: step.status, string: "" }
						}
						$size = $size + utf8_width(step.scalar)
						$index = $index + step.bytes
					}
				}
			}
		} else {
			step = utf16_step(bytes, $index, little_endian)
			if step.status != 0 and !lossy {
				return { index: $index, status: step.status, string: "" }
			}
			$size = $size + utf8_width(step.scalar)
			$index = $index + step.bytes
		}
	}
	if $size <= wide_utf_short_max_bytes {
		string = if little_endian {
			str_from_utf16_le_short(bytes)
		} else {
			str_from_utf16_be_short(bytes)
		}
		return { index: 0, status: 0, string }
	}
	var $out = u8_list_with_capacity($size)
	$index = 0
	while $index < len {
		if len - $index >= 32 and utf16_read(bytes, $index, little_endian) <= 127 and utf16_ascii_chunk(bytes, $index, little_endian) {
			a = utf16_load(bytes, $index, little_endian)
			b = utf16_load(bytes, $index + 16, little_endian)
			$out = a.narrow_to_u8x16_wrap(b).append_to($out)
			$index = $index + 32
		} else {
			step = utf16_step(bytes, $index, little_endian)
			$out = append_utf8_code_point($out, step.scalar)
			$index = $index + step.bytes
		}
	}
	{ index: 0, status: 0, string: str_from_utf8_validated($out) }
}

# Private: borrows bytes whose lossy output was sized to at most 23 bytes.
str_from_utf16_le_short : List(U8) -> Str

str_from_utf16_be_short : List(U8) -> Str

utf32_result : { index : U64, status : U8, string : Str }, U64 -> Try(Str, [BadUtf32({ problem : Str.Utf32Problem, index : U64 })])
utf32_result = |decoded, offset| {
	match decoded.status {
		0 => Ok(decoded.string)
		1 => Err(BadUtf32({ problem: CodePointTooLarge, index: decoded.index + offset }))
		2 => Err(BadUtf32({ problem: SurrogateCodePoint, index: decoded.index + offset }))
		3 => Err(BadUtf32({ problem: UnexpectedEndOfSequence, index: decoded.index + offset }))
		_ => crash "Invalid UTF-32 decoder status"
	}
}

utf32_byte_order : List(U8) -> Try(Bool, [MissingByteOrderMark])
utf32_byte_order = |bytes| {
	if List.len(bytes) < 4 {
		return Err(MissingByteOrderMark)
	}
	if list_get_unsafe(bytes, 0) == 255 and list_get_unsafe(bytes, 1) == 254 and list_get_unsafe(bytes, 2) == 0 and list_get_unsafe(bytes, 3) == 0 {
		Ok(True)
	} else if list_get_unsafe(bytes, 0) == 0 and list_get_unsafe(bytes, 1) == 0 and list_get_unsafe(bytes, 2) == 254 and list_get_unsafe(bytes, 3) == 255 {
		Ok(False)
	} else {
		Err(MissingByteOrderMark)
	}
}

# Caller establishes that a full code unit is available.
utf32_read : List(U8), U64, Bool -> U32
utf32_read = |bytes, index, little_endian| {
	unit = u32_from_le_bytes_unchecked(bytes, index)
	if little_endian {
		unit
	} else {
		unit.shl_wrap(24).bitwise_or(unit.bitwise_and(0x0000FF00).shl_wrap(8)).bitwise_or(unit.shr_wrap(8).bitwise_and(0x0000FF00)).bitwise_or(unit.shr_wrap(24))
	}
}

utf32_load : List(U8), U64, Bool -> Num.U32x4
utf32_load = |bytes, index, little_endian| {
	lanes = simd_u32x4_load_16_unchecked(bytes, index)
	if little_endian {
		lanes
	} else {
		lanes.shl_wrap(24).bitwise_or(lanes.bitwise_and(Num.U32x4.splat(0x0000FF00)).shl_wrap(8)).bitwise_or(lanes.shr_wrap(8).bitwise_and(Num.U32x4.splat(0x0000FF00))).bitwise_or(lanes.shr_wrap(24))
	}
}

utf32_ascii_chunk : List(U8), U64, Bool -> Bool
utf32_ascii_chunk = |bytes, index, little_endian| {
	a = utf32_load(bytes, index, little_endian)
	b = utf32_load(bytes, index + 16, little_endian)
	c = utf32_load(bytes, index + 32, little_endian)
	d = utf32_load(bytes, index + 48, little_endian)
	a.bitwise_or(b).bitwise_or(c).bitwise_or(d).gt_lanes(Num.U32x4.splat(127)).to_bitmask() == 0
}

utf32_step : List(U8), U64, Bool -> { scalar : U64, bytes : U64, status : U8 }
utf32_step = |bytes, index, little_endian| {
	remaining = List.len(bytes) - index
	if remaining < 4 {
		return { scalar: 0xFFFD, bytes: remaining, status: 3 }
	}
	unit = utf32_read(bytes, index, little_endian)
	if unit > 0x10FFFF {
		{ scalar: 0xFFFD, bytes: 4, status: 1 }
	} else if unit >= 0xD800 and unit <= 0xDFFF {
		{ scalar: 0xFFFD, bytes: 4, status: 2 }
	} else {
		{ scalar: unit.to_u64(), bytes: 4, status: 0 }
	}
}

decode_utf32 : List(U8), Bool, Bool -> { index : U64, status : U8, string : Str }
decode_utf32 = |bytes, little_endian, lossy| {
	len = List.len(bytes)
	var $size = 0.U64
	var $index = 0.U64
	while $index < len {
		if len - $index >= 64 and utf32_read(bytes, $index, little_endian) <= 127 and utf32_ascii_chunk(bytes, $index, little_endian) {
			$size = $size + 16
			$index = $index + 64
		} else {
			step = utf32_step(bytes, $index, little_endian)
			if step.status != 0 and !lossy {
				return { index: $index, status: step.status, string: "" }
			}
			$size = $size + utf8_width(step.scalar)
			$index = $index + step.bytes
		}
	}
	if $size <= wide_utf_short_max_bytes {
		string = if little_endian {
			str_from_utf32_le_short(bytes)
		} else {
			str_from_utf32_be_short(bytes)
		}
		return { index: 0, status: 0, string }
	}
	var $out = u8_list_with_capacity($size)
	$index = 0
	while $index < len {
		if len - $index >= 64 and utf32_read(bytes, $index, little_endian) <= 127 and utf32_ascii_chunk(bytes, $index, little_endian) {
			a = utf32_load(bytes, $index, little_endian)
			b = utf32_load(bytes, $index + 16, little_endian)
			c = utf32_load(bytes, $index + 32, little_endian)
			d = utf32_load(bytes, $index + 48, little_endian)
			$out = a.narrow_to_u16x8_wrap(b).narrow_to_u8x16_wrap(c.narrow_to_u16x8_wrap(d)).append_to($out)
			$index = $index + 64
		} else {
			step = utf32_step(bytes, $index, little_endian)
			$out = append_utf8_code_point($out, step.scalar)
			$index = $index + step.bytes
		}
	}
	{ index: 0, status: 0, string: str_from_utf8_validated($out) }
}

# Private: borrows bytes whose lossy output was sized to at most 23 bytes.
str_from_utf32_le_short : List(U8) -> Str

str_from_utf32_be_short : List(U8) -> Str

# Private: the UTF decoders establish validity while producing these bytes.
str_from_utf8_validated : List(U8) -> Str

# A builtin the compiler implements has no structural tag union in its type
# (design.md "Builtins Build Their Own Tag Unions"). Each one below is a
# private helper; the public builtin builds its tag union in Roc from the
# helper's result, so a caller may use that union at any wider union.

u8_order_raw : U8, U8 -> Num.RawOrder

i8_order_raw : I8, I8 -> Num.RawOrder

u16_order_raw : U16, U16 -> Num.RawOrder

i16_order_raw : I16, I16 -> Num.RawOrder

u32_order_raw : U32, U32 -> Num.RawOrder

i32_order_raw : I32, I32 -> Num.RawOrder

u64_order_raw : U64, U64 -> Num.RawOrder

i64_order_raw : I64, I64 -> Num.RawOrder

u128_order_raw : U128, U128 -> Num.RawOrder

i128_order_raw : I128, I128 -> Num.RawOrder

dec_order_raw : Dec, Dec -> Num.RawOrder

order_from_raw : Num.RawOrder -> [Before, Same, After]
order_from_raw = |raw| match raw {
	Num.RawOrder.After => After
	Num.RawOrder.Before => Before
	Num.RawOrder.Same => Same
}

bad_num_str : Try(a, {}) -> Try(a, [BadNumStr])
bad_num_str = |raw| match raw {
	Ok(value) => Ok(value)
	Err(_) => Err(BadNumStr)
}

out_of_range : Try(a, {}) -> Try(a, [OutOfRange])
out_of_range = |raw| match raw {
	Ok(value) => Ok(value)
	Err(_) => Err(OutOfRange)
}

str_from_utf8_raw : List(U8) -> Try(Str, { problem : Str.Utf8Problem, index : U64 })

u8_to_i8_try_raw : U8 -> Try(I8, {})

i8_to_u8_try_raw : I8 -> Try(U8, {})

i8_to_u16_try_raw : I8 -> Try(U16, {})

i8_to_u32_try_raw : I8 -> Try(U32, {})

i8_to_u64_try_raw : I8 -> Try(U64, {})

i8_to_u128_try_raw : I8 -> Try(U128, {})

u16_to_i8_try_raw : U16 -> Try(I8, {})

u16_to_i16_try_raw : U16 -> Try(I16, {})

u16_to_u8_try_raw : U16 -> Try(U8, {})

i16_to_i8_try_raw : I16 -> Try(I8, {})

i16_to_u8_try_raw : I16 -> Try(U8, {})

i16_to_u16_try_raw : I16 -> Try(U16, {})

i16_to_u32_try_raw : I16 -> Try(U32, {})

i16_to_u64_try_raw : I16 -> Try(U64, {})

i16_to_u128_try_raw : I16 -> Try(U128, {})

u32_to_i8_try_raw : U32 -> Try(I8, {})

u32_to_i16_try_raw : U32 -> Try(I16, {})

u32_to_i32_try_raw : U32 -> Try(I32, {})

u32_to_u8_try_raw : U32 -> Try(U8, {})

u32_to_u16_try_raw : U32 -> Try(U16, {})

i32_to_i8_try_raw : I32 -> Try(I8, {})

i32_to_i16_try_raw : I32 -> Try(I16, {})

i32_to_u8_try_raw : I32 -> Try(U8, {})

i32_to_u16_try_raw : I32 -> Try(U16, {})

i32_to_u32_try_raw : I32 -> Try(U32, {})

i32_to_u64_try_raw : I32 -> Try(U64, {})

i32_to_u128_try_raw : I32 -> Try(U128, {})

u64_to_i8_try_raw : U64 -> Try(I8, {})

u64_to_i16_try_raw : U64 -> Try(I16, {})

u64_to_i32_try_raw : U64 -> Try(I32, {})

u64_to_i64_try_raw : U64 -> Try(I64, {})

u64_to_u8_try_raw : U64 -> Try(U8, {})

u64_to_u16_try_raw : U64 -> Try(U16, {})

u64_to_u32_try_raw : U64 -> Try(U32, {})

i64_to_i8_try_raw : I64 -> Try(I8, {})

i64_to_i16_try_raw : I64 -> Try(I16, {})

i64_to_i32_try_raw : I64 -> Try(I32, {})

i64_to_u8_try_raw : I64 -> Try(U8, {})

i64_to_u16_try_raw : I64 -> Try(U16, {})

i64_to_u32_try_raw : I64 -> Try(U32, {})

i64_to_u64_try_raw : I64 -> Try(U64, {})

i64_to_u128_try_raw : I64 -> Try(U128, {})

u128_to_i8_try_raw : U128 -> Try(I8, {})

u128_to_i16_try_raw : U128 -> Try(I16, {})

u128_to_i32_try_raw : U128 -> Try(I32, {})

u128_to_i64_try_raw : U128 -> Try(I64, {})

u128_to_i128_try_raw : U128 -> Try(I128, {})

u128_to_u8_try_raw : U128 -> Try(U8, {})

u128_to_u16_try_raw : U128 -> Try(U16, {})

u128_to_u32_try_raw : U128 -> Try(U32, {})

u128_to_u64_try_raw : U128 -> Try(U64, {})

i128_to_i8_try_raw : I128 -> Try(I8, {})

i128_to_i16_try_raw : I128 -> Try(I16, {})

i128_to_i32_try_raw : I128 -> Try(I32, {})

i128_to_i64_try_raw : I128 -> Try(I64, {})

i128_to_u8_try_raw : I128 -> Try(U8, {})

i128_to_u16_try_raw : I128 -> Try(U16, {})

i128_to_u32_try_raw : I128 -> Try(U32, {})

i128_to_u64_try_raw : I128 -> Try(U64, {})

i128_to_u128_try_raw : I128 -> Try(U128, {})
