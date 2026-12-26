UnpackInner := { rows : Dict(U64, U64) }.{
	empty : {} -> UnpackInner
	empty = |_| { rows: Dict.empty() }

	insert : UnpackInner, U64, U64 -> UnpackInner
	insert = |t, key, val| match t {
		{ rows } => { rows: rows.insert(key, val) }
	}

	len : UnpackInner -> U64
	len = |{ rows }| rows.len()
}
