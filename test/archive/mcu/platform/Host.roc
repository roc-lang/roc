Host := [].{
	Small : { code : U16, delta : I8, flags : U8 }
	Packet : [Empty, Payload(U64)]
	adjust! : U8 => I8
	chain_step! : U64 => U64
	echo_u128! : U128 => U128
	echo_i128! : I128 => I128
	echo_str! : Str => Str
	echo_list! : List(U64) => List(U64)
	echo_box! : Box(List(U64)) => Box(List(U64))
	round_f32! : F32 => F32
	round_f64! : F64 => F64
	round_dec! : Dec => Dec
	round_small! : Small => Small
	round_packet! : Packet => Packet
	mixed! : I16, U16, I32, {}, U64, U32, I64, U64, U8 => U64
}
