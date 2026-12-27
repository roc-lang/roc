import UnpackInner

UnpackOuter := { table : UnpackInner, seq : Dict(U64, U64) }.{
	empty : {} -> UnpackOuter
	empty = |_| { table: UnpackInner.empty({}), seq: Dict.empty() }

	insert : UnpackOuter, U64, U64 -> UnpackOuter
	insert = |o, key, val| match o {
		{ table, seq } => { table: table.insert(key, val), seq: seq.insert(key, 0) }
	}

	write_direct : UnpackOuter, U64, U64 -> UnpackOuter
	write_direct = |o, key, val| match o {
		{ table, seq } => { table: table.insert(key, val), seq }
	}

	len : UnpackOuter -> U64
	len = |{ table, .. }| table.len()
}
