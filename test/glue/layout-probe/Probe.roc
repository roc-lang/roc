Probe := [].{
	VectorRecord := {
		before : U64,
		bytes : U8x16,
		words : I32x4,
		after : U32,
	}

	VectorQuad := {
		a : U8x16,
		b : I16x8,
		c : U32x4,
		d : I64x2,
	}

	VectorHva := {
		a : U8x16,
		b : U8x16,
		c : U8x16,
		d : U8x16,
	}

	VectorWrapper := { only : U8x16 }

	TransparentVector := [VectorOnly(U8x16)]
	NestedVectorHva := { wrapped : TransparentVector, raw : U8x16 }

	VectorTag := [Bytes(U8x16), Empty, Pair(U64, I16x8)]

	roundtrip_u8x16! : U8x16 => U8x16
	roundtrip_i8x16! : I8x16 => I8x16
	roundtrip_u16x8! : U16x8 => U16x8
	roundtrip_i16x8! : I16x8 => I16x8
	roundtrip_u32x4! : U32x4 => U32x4
	roundtrip_i32x4! : I32x4 => I32x4
	roundtrip_u64x2! : U64x2 => U64x2
	roundtrip_i64x2! : I64x2 => I64x2
	roundtrip_vector_record! : VectorRecord => VectorRecord
	roundtrip_vector_quad! : VectorQuad => VectorQuad
	roundtrip_vector_hva! : VectorHva => VectorHva
	roundtrip_vector_wrapper! : VectorWrapper => VectorWrapper
	roundtrip_vector_tuple! : (U64, U8x16, I16x8) => (U64, U8x16, I16x8)
	roundtrip_vector_tag! : VectorTag => VectorTag
	exhaust_registers! : I64, I64, I64, I64, I64, I64, F64, F64, F64, F64, F64, F64, F64, F64, U8x16 => U8x16
	spill_vector_hva! : U8x16, U8x16, U8x16, U8x16, U8x16, U8x16, U8x16, NestedVectorHva => NestedVectorHva
}
