## Universal value type for crossing the Roc/Host boundary.
## All signal and event values are encoded to this format.
NodeValue := [
	NvI64(I64),
	NvStr(Str),
	NvBool(Bool),
	NvUnit,
	NvF64(F64),
	NvList(List(NodeValue)),
].{

	## Format instance - used as the format argument for encoder_for/decode.
	format : NodeValue
	format = NvUnit

	## Encoder methods for where clause constraints.
	## Pattern: encode_TYPE : TYPE, NodeValue -> Try(NodeValue, [])
	encode_i64 : I64, NodeValue -> Try(NodeValue, [])
	encode_i64 = |n, _state| Ok(NvI64(n))

	encode_str : Str, NodeValue -> Try(NodeValue, [])
	encode_str = |s, _state| Ok(NvStr(s))

	encode_bool : Bool, NodeValue -> Try(NodeValue, [])
	encode_bool = |b, _state| Ok(NvBool(b))

	## A container's parts so far. `open` says whether the state holds the
	## encoding of a part the container does not have yet.
	Parts : { items : List(NodeValue), open : Bool }

	next_part : Parts, NodeValue -> { container : Parts, rest : NodeValue }
	next_part = |parts, state| {
		container: { items: NodeValue.all_parts(parts, state), open: True },
		rest: NodeValue.format,
	}

	all_parts : Parts, NodeValue -> List(NodeValue)
	all_parts = |{ items, open }, state| if open List.append(items, state) else items

	encode_tag_start : NodeValue, Str, U64 -> Try({ container : { parts : Parts, count : U64 }, rest : NodeValue }, err)
	encode_tag_start = |state, name, count| Ok({
		container: { parts: { items: [], open: False }, count },
		rest: match NodeValue.encode_str(name, state) {
				Ok(encoded) => encoded
			},
	})

	encode_tag_payload : { parts : Parts, count : U64 }, NodeValue -> Try({ container : { parts : Parts, count : U64 }, rest : NodeValue }, err)
	encode_tag_payload = |{ parts, count }, state| {
		next = NodeValue.next_part(parts, state)
		Ok({ container: { parts: next.container, count }, rest: next.rest })
	}

	encode_tag_end : { parts : Parts, count : U64 }, NodeValue -> Try(NodeValue, err)
	encode_tag_end = |{ parts, count }, state| {
		if count == 0 {
			Ok(state)
		} else if count == 1 {
			Ok(NvList([state]))
		} else {
			Ok(NvList([NvList(NodeValue.all_parts(parts, state))]))
		}
	}

	encode_record_start : NodeValue, U64 -> Try({ container : Parts, rest : NodeValue }, err)
	encode_record_start = |state, _| Ok({ container: { items: [], open: False }, rest: state })

	encode_record_field : Parts, NodeValue, Str -> Try({ container : Parts, rest : NodeValue }, err)
	encode_record_field = |parts, state, _name| Ok(NodeValue.next_part(parts, state))

	encode_record_end : Parts, NodeValue -> Try(NodeValue, err)
	encode_record_end = |parts, state| Ok(NvList(NodeValue.all_parts(parts, state)))

	encode_tuple_start : NodeValue, U64 -> Try({ container : Parts, rest : NodeValue }, err)
	encode_tuple_start = |state, _| Ok({ container: { items: [], open: False }, rest: state })

	encode_tuple_item : Parts, NodeValue -> Try({ container : Parts, rest : NodeValue }, err)
	encode_tuple_item = |parts, state| Ok(NodeValue.next_part(parts, state))

	encode_tuple_end : Parts, NodeValue -> Try(NodeValue, err)
	encode_tuple_end = |parts, state| Ok(NvList(NodeValue.all_parts(parts, state)))

	encode_list_start : NodeValue, U64 -> Try({ container : Parts, rest : NodeValue }, err)
	encode_list_start = |state, count| NodeValue.encode_tuple_start(state, count)

	encode_list_item : Parts, NodeValue -> Try({ container : Parts, rest : NodeValue }, err)
	encode_list_item = |parts, state| NodeValue.encode_tuple_item(parts, state)

	encode_list_end : Parts, NodeValue -> Try(NodeValue, err)
	encode_list_end = |parts, state| NodeValue.encode_tuple_end(parts, state)

	encoder_for : NodeValue -> (NodeValue, NodeValue -> Try(NodeValue, []))
	encoder_for = |_| |value, _state| Ok(value)

	encode_value : value -> NodeValue
		where [
			value.encoder_for : NodeValue -> (value, NodeValue -> Try(NodeValue, [])),
		]
	encode_value = |value| {
		Value : value
		encode = Value.encoder_for(NodeValue.format)
		match encode(value, NodeValue.format) {
			Ok(encoded) => encoded
		}
	}

	## Decode methods for where clause constraints
	## Pattern: decode_TYPE : NodeValue, NodeValue -> (Try(TYPE, [TypeMismatch]), NodeValue)
	decode_i64 : NodeValue, NodeValue -> (Try(I64, [TypeMismatch]), NodeValue)
	decode_i64 = |_fmt, nv| {
		match nv {
			NvI64(n) => (Ok(n), nv)
			_ => (Err(TypeMismatch), nv)
		}
	}

	decode_str : NodeValue, NodeValue -> (Try(Str, [TypeMismatch]), NodeValue)
	decode_str = |_fmt, nv| {
		match nv {
			NvStr(s) => (Ok(s), nv)
			_ => (Err(TypeMismatch), nv)
		}
	}

	decode_bool : NodeValue, NodeValue -> (Try(Bool, [TypeMismatch]), NodeValue)
	decode_bool = |_fmt, nv| {
		match nv {
			NvBool(b) => (Ok(b), nv)
			_ => (Err(TypeMismatch), nv)
		}
	}

	decode_unit : NodeValue, NodeValue -> (Try({}, [TypeMismatch]), NodeValue)
	decode_unit = |_fmt, nv| {
		match nv {
			NvUnit => (Ok({}), nv)
			_ => (Err(TypeMismatch), nv)
		}
	}

	decode_list :
		NodeValue,
		NodeValue,
		(NodeValue, NodeValue -> (Try(item, [TypeMismatch]), NodeValue)) -> (Try(List(item), [TypeMismatch]), NodeValue)
	decode_list = |fmt, nv, decode_item| {
		match nv {
			NvList(items) => {
				decoded_result =
					List.fold(
						items,
						Ok([]),
						|acc_result, item_nv| {
							match acc_result {
								Ok(acc) => {
									(item_result, _) = decode_item(item_nv, fmt)
									match item_result {
										Ok(item) => Ok(List.append(acc, item))
										Err(err) => Err(err)
									}
								}

								Err(err) => Err(err)
							}
						},
					)

				(decoded_result, nv)
			}

			_ => (Err(TypeMismatch), nv)
		}
	}

	## Helper: Create NodeValue from I64
	from_i64 : I64 -> NodeValue
	from_i64 = |n| NvI64(n)

	## Helper: Create NodeValue from Str
	from_str : Str -> NodeValue
	from_str = |s| NvStr(s)

	## Helper: Create NodeValue from Bool
	from_bool : Bool -> NodeValue
	from_bool = |b| NvBool(b)

	## Helper: Create unit NodeValue
	unit : NodeValue
	unit = NvUnit

	## Helper: Create NodeValue from a list of NodeValues
	from_list : List(NodeValue) -> NodeValue
	from_list = |items| NvList(items)

	## Helper: Get an item from a NodeValue list
	list_get : NodeValue, U64 -> Try(NodeValue, [TypeMismatch])
	list_get = |nv, index| {
		match nv {
			NvList(items) =>
				match List.get(items, index) {
					Ok(item) => Ok(item)
					Err(_) => Err(TypeMismatch)
				}

			_ => Err(TypeMismatch)
		}
	}

	## Helper: Extract I64 from NodeValue (crashes on type mismatch)
	to_i64 : NodeValue -> I64
	to_i64 = |nv| {
		match nv {
			NvI64(n) => n
			_ => ...
		}
	}

	## Helper: Extract Str from NodeValue (crashes on type mismatch)
	to_str : NodeValue -> Str
	to_str = |nv| {
		match nv {
			NvStr(s) => s
			_ => ...
		}
	}

	## Helper: Extract a list from NodeValue (crashes on type mismatch)
	to_list : NodeValue -> List(NodeValue)
	to_list = |nv| {
		match nv {
			NvList(items) => items
			_ => ...
		}
	}
}
