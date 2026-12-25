Probe := [].{
	# The zero-sized field is no member of the struct a host declares, so this
	# passes exactly as a struct of one F64 does.
	ZeroSizedWrapper := { empty : {}, only : F64 }
	TransparentFloat := [FloatOnly(F64)]
	NestedFloatHfa := { wrapped : TransparentFloat, raw : F64 }
	IntegerPair := { first : I64, second : U64 }

	LayoutProbe := [
		Wide(
			{
				label : Str,
				a : Box(U64),
				b : Box(U64),
				c : Box(U64),
				d : Box(U64),
				e : Box(U64),
				f : Box(U64),
				g : Box(U64),
				h : Box(U64),
			},
		),
		# Mixed alignment classes (align-8, pointer, align-4, align-1): the
		# committed field order must be identical at 32- and 64-bit pointer
		# widths, with the pointer field sorting between the 8- and 4-byte
		# alignment bands.
		Aligned(
			{
				marker : U64,
				token : Box(U64),
				flag : U32,
				tiny : U8,
			},
		),
		Empty,
	]

	roundtrip! : LayoutProbe => LayoutProbe

	roundtrip_zero_sized_wrapper! : [Marker], ZeroSizedWrapper => ZeroSizedWrapper
	spill_float_hfa! : F64, F64, F64, F64, F64, F64, F64, NestedFloatHfa => NestedFloatHfa
	spill_integer_pair! : I64, I64, I64, I64, I64, I64, I64, IntegerPair => IntegerPair
	align_i128! : I64, I128 => I128
	spill_i128! : I64, I64, I64, I64, I64, I128 => I128
	compact_stack! : I64, I64, I64, I64, I64, I64, I64, I64, U8, U16, U32 => U64
}
