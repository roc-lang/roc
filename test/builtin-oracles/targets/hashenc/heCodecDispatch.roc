app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import TokenFormat
import OraclePolicy

## The format protocol behind `encode` and `decode` on Str, Bool, every
## numeric type, and `List.decode`, driven through a custom format
## (TokenFormat). Each `encode` must return exactly the result of the format
## method named for its type, so the token carries that method's prefix and
## the value's own text. Each `decode` must return the format method's value
## and remaining source unchanged; `List.decode` must decode every item with
## the item type's own `decode`. The dispatch adds no allocation of its own,
## and decoding leaves a shared source list unchanged.
Input : { a : U64, b : U64, text : List(U8), items : List(U8), sliced : Bool }

wide : U64, U64 -> U128
wide = |high, low| high.to_u128().shl_wrap(64).bitwise_or(low.to_u128())

## Finite floats only: their text must decode back to the same value.
finite32 : U64 -> F32
finite32 = |a| {
	f = F32.from_bits(a.to_u32_wrap())
	if (f.is_nan() or f.is_infinite()) F32.from_bits(a.to_u32_wrap().bitwise_and(0x807FFFFF)) else f
}

finite64 : U64 -> F64
finite64 = |a| {
	f = F64.from_bits(a)
	if (f.is_nan() or f.is_infinite()) F64.from_bits(a.bitwise_and(0x800FFFFFFFFFFFFF)) else f
}

judge_encoded : Str, Try(Str, [Refused]) -> Bool
judge_encoded = |expected, actual| actual == Ok(expected)

judge_decoded : Try(a, [Empty]), List(Str), (Try(a, [Empty]), List(Str)) -> Bool where [a.is_eq : a, a -> Bool]
judge_decoded = |value, rest, (got, got_rest)| got == value and got_rest == rest

## The source a decode starts from: the token, then a tail that must remain.
source : Bool, List(Str) -> List(Str)
source = |sliced, tokens| {
	full = tokens.append("tail")
	if (sliced) ["junk"].concat(full).drop_first(1) else full
}

budget_ok : Star.Stats, U64 -> Bool
budget_ok = |stats, calls|
	stats.exit_live_allocs <= stats.entry_live_allocs + calls
		and OraclePolicy.lss_ok((stats.allocs + stats.reallocs <= calls and stats.requested_bytes <= calls * 256 + 128))

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.text.len() > 64 or input.items.len() > 32 {
		return Fuzz.reject
	}
	a = input.a
	b = input.b
	fmt = TokenFormat.Plain
	tail = ["tail"]

	# U8
	v_u8 = a.to_u8_wrap()
	token_u8 = "u8:${v_u8.to_str()}"
	enc_u8 = Star.measure!("encode U8", || v_u8.encode(fmt))
	if !judge_encoded(token_u8, enc_u8.value) or !budget_ok(enc_u8.stats, 3) {
		crash "U8.encode returned ${Str.inspect(enc_u8.value)} with ${Str.inspect(enc_u8.stats)}, expected ${token_u8}"
	}
	src_u8 = source(input.sliced, [token_u8])
	snap_u8 = src_u8.map(|s| s.to_utf8())
	dec_u8 = Star.measure!("decode U8", || U8.decode(src_u8, fmt))
	if !judge_decoded(Ok(v_u8), tail, dec_u8.value) or !budget_ok(dec_u8.stats, 0) {
		crash "U8.decode returned ${Str.inspect(dec_u8.value)} with ${Str.inspect(dec_u8.stats)}"
	}
	if src_u8.map(|s| s.to_utf8()) != snap_u8 {
		crash "U8.decode changed its shared source"
	}
	if judge_encoded(token_u8, TokenFormat.encode_i8(fmt, a.to_i8_wrap())) {
		crash "U8: dispatch to encode_i8 went undetected"
	}
	if TokenFormat.decode_i8(fmt, src_u8).0.is_ok() {
		crash "U8: dispatch to decode_i8 went undetected"
	}
	if judge_decoded(Ok(v_u8), tail, (Ok(v_u8), src_u8)) {
		crash "U8: an unadvanced source went undetected"
	}

	# I8
	v_i8 = a.to_i8_wrap()
	token_i8 = "i8:${v_i8.to_str()}"
	enc_i8 = Star.measure!("encode I8", || v_i8.encode(fmt))
	if !judge_encoded(token_i8, enc_i8.value) or !budget_ok(enc_i8.stats, 3) {
		crash "I8.encode returned ${Str.inspect(enc_i8.value)} with ${Str.inspect(enc_i8.stats)}, expected ${token_i8}"
	}
	src_i8 = source(input.sliced, [token_i8])
	snap_i8 = src_i8.map(|s| s.to_utf8())
	dec_i8 = Star.measure!("decode I8", || I8.decode(src_i8, fmt))
	if !judge_decoded(Ok(v_i8), tail, dec_i8.value) or !budget_ok(dec_i8.stats, 0) {
		crash "I8.decode returned ${Str.inspect(dec_i8.value)} with ${Str.inspect(dec_i8.stats)}"
	}
	if src_i8.map(|s| s.to_utf8()) != snap_i8 {
		crash "I8.decode changed its shared source"
	}
	if judge_encoded(token_i8, TokenFormat.encode_u16(fmt, a.to_u16_wrap())) {
		crash "I8: dispatch to encode_u16 went undetected"
	}
	if TokenFormat.decode_u16(fmt, src_i8).0.is_ok() {
		crash "I8: dispatch to decode_u16 went undetected"
	}
	if judge_decoded(Ok(v_i8), tail, (Ok(v_i8), src_i8)) {
		crash "I8: an unadvanced source went undetected"
	}

	# U16
	v_u16 = a.to_u16_wrap()
	token_u16 = "u16:${v_u16.to_str()}"
	enc_u16 = Star.measure!("encode U16", || v_u16.encode(fmt))
	if !judge_encoded(token_u16, enc_u16.value) or !budget_ok(enc_u16.stats, 3) {
		crash "U16.encode returned ${Str.inspect(enc_u16.value)} with ${Str.inspect(enc_u16.stats)}, expected ${token_u16}"
	}
	src_u16 = source(input.sliced, [token_u16])
	snap_u16 = src_u16.map(|s| s.to_utf8())
	dec_u16 = Star.measure!("decode U16", || U16.decode(src_u16, fmt))
	if !judge_decoded(Ok(v_u16), tail, dec_u16.value) or !budget_ok(dec_u16.stats, 0) {
		crash "U16.decode returned ${Str.inspect(dec_u16.value)} with ${Str.inspect(dec_u16.stats)}"
	}
	if src_u16.map(|s| s.to_utf8()) != snap_u16 {
		crash "U16.decode changed its shared source"
	}
	if judge_encoded(token_u16, TokenFormat.encode_i16(fmt, a.to_i16_wrap())) {
		crash "U16: dispatch to encode_i16 went undetected"
	}
	if TokenFormat.decode_i16(fmt, src_u16).0.is_ok() {
		crash "U16: dispatch to decode_i16 went undetected"
	}
	if judge_decoded(Ok(v_u16), tail, (Ok(v_u16), src_u16)) {
		crash "U16: an unadvanced source went undetected"
	}

	# I16
	v_i16 = a.to_i16_wrap()
	token_i16 = "i16:${v_i16.to_str()}"
	enc_i16 = Star.measure!("encode I16", || v_i16.encode(fmt))
	if !judge_encoded(token_i16, enc_i16.value) or !budget_ok(enc_i16.stats, 3) {
		crash "I16.encode returned ${Str.inspect(enc_i16.value)} with ${Str.inspect(enc_i16.stats)}, expected ${token_i16}"
	}
	src_i16 = source(input.sliced, [token_i16])
	snap_i16 = src_i16.map(|s| s.to_utf8())
	dec_i16 = Star.measure!("decode I16", || I16.decode(src_i16, fmt))
	if !judge_decoded(Ok(v_i16), tail, dec_i16.value) or !budget_ok(dec_i16.stats, 0) {
		crash "I16.decode returned ${Str.inspect(dec_i16.value)} with ${Str.inspect(dec_i16.stats)}"
	}
	if src_i16.map(|s| s.to_utf8()) != snap_i16 {
		crash "I16.decode changed its shared source"
	}
	if judge_encoded(token_i16, TokenFormat.encode_u32(fmt, a.to_u32_wrap())) {
		crash "I16: dispatch to encode_u32 went undetected"
	}
	if TokenFormat.decode_u32(fmt, src_i16).0.is_ok() {
		crash "I16: dispatch to decode_u32 went undetected"
	}
	if judge_decoded(Ok(v_i16), tail, (Ok(v_i16), src_i16)) {
		crash "I16: an unadvanced source went undetected"
	}

	# U32
	v_u32 = a.to_u32_wrap()
	token_u32 = "u32:${v_u32.to_str()}"
	enc_u32 = Star.measure!("encode U32", || v_u32.encode(fmt))
	if !judge_encoded(token_u32, enc_u32.value) or !budget_ok(enc_u32.stats, 3) {
		crash "U32.encode returned ${Str.inspect(enc_u32.value)} with ${Str.inspect(enc_u32.stats)}, expected ${token_u32}"
	}
	src_u32 = source(input.sliced, [token_u32])
	snap_u32 = src_u32.map(|s| s.to_utf8())
	dec_u32 = Star.measure!("decode U32", || U32.decode(src_u32, fmt))
	if !judge_decoded(Ok(v_u32), tail, dec_u32.value) or !budget_ok(dec_u32.stats, 0) {
		crash "U32.decode returned ${Str.inspect(dec_u32.value)} with ${Str.inspect(dec_u32.stats)}"
	}
	if src_u32.map(|s| s.to_utf8()) != snap_u32 {
		crash "U32.decode changed its shared source"
	}
	if judge_encoded(token_u32, TokenFormat.encode_i32(fmt, a.to_i32_wrap())) {
		crash "U32: dispatch to encode_i32 went undetected"
	}
	if TokenFormat.decode_i32(fmt, src_u32).0.is_ok() {
		crash "U32: dispatch to decode_i32 went undetected"
	}
	if judge_decoded(Ok(v_u32), tail, (Ok(v_u32), src_u32)) {
		crash "U32: an unadvanced source went undetected"
	}

	# I32
	v_i32 = a.to_i32_wrap()
	token_i32 = "i32:${v_i32.to_str()}"
	enc_i32 = Star.measure!("encode I32", || v_i32.encode(fmt))
	if !judge_encoded(token_i32, enc_i32.value) or !budget_ok(enc_i32.stats, 3) {
		crash "I32.encode returned ${Str.inspect(enc_i32.value)} with ${Str.inspect(enc_i32.stats)}, expected ${token_i32}"
	}
	src_i32 = source(input.sliced, [token_i32])
	snap_i32 = src_i32.map(|s| s.to_utf8())
	dec_i32 = Star.measure!("decode I32", || I32.decode(src_i32, fmt))
	if !judge_decoded(Ok(v_i32), tail, dec_i32.value) or !budget_ok(dec_i32.stats, 0) {
		crash "I32.decode returned ${Str.inspect(dec_i32.value)} with ${Str.inspect(dec_i32.stats)}"
	}
	if src_i32.map(|s| s.to_utf8()) != snap_i32 {
		crash "I32.decode changed its shared source"
	}
	if judge_encoded(token_i32, TokenFormat.encode_u64(fmt, a)) {
		crash "I32: dispatch to encode_u64 went undetected"
	}
	if TokenFormat.decode_u64(fmt, src_i32).0.is_ok() {
		crash "I32: dispatch to decode_u64 went undetected"
	}
	if judge_decoded(Ok(v_i32), tail, (Ok(v_i32), src_i32)) {
		crash "I32: an unadvanced source went undetected"
	}

	# U64
	v_u64 = a
	token_u64 = "u64:${v_u64.to_str()}"
	enc_u64 = Star.measure!("encode U64", || v_u64.encode(fmt))
	if !judge_encoded(token_u64, enc_u64.value) or !budget_ok(enc_u64.stats, 3) {
		crash "U64.encode returned ${Str.inspect(enc_u64.value)} with ${Str.inspect(enc_u64.stats)}, expected ${token_u64}"
	}
	src_u64 = source(input.sliced, [token_u64])
	snap_u64 = src_u64.map(|s| s.to_utf8())
	dec_u64 = Star.measure!("decode U64", || U64.decode(src_u64, fmt))
	if !judge_decoded(Ok(v_u64), tail, dec_u64.value) or !budget_ok(dec_u64.stats, 0) {
		crash "U64.decode returned ${Str.inspect(dec_u64.value)} with ${Str.inspect(dec_u64.stats)}"
	}
	if src_u64.map(|s| s.to_utf8()) != snap_u64 {
		crash "U64.decode changed its shared source"
	}
	if judge_encoded(token_u64, TokenFormat.encode_i64(fmt, a.to_i64_wrap())) {
		crash "U64: dispatch to encode_i64 went undetected"
	}
	if TokenFormat.decode_i64(fmt, src_u64).0.is_ok() {
		crash "U64: dispatch to decode_i64 went undetected"
	}
	if judge_decoded(Ok(v_u64), tail, (Ok(v_u64), src_u64)) {
		crash "U64: an unadvanced source went undetected"
	}

	# I64
	v_i64 = a.to_i64_wrap()
	token_i64 = "i64:${v_i64.to_str()}"
	enc_i64 = Star.measure!("encode I64", || v_i64.encode(fmt))
	if !judge_encoded(token_i64, enc_i64.value) or !budget_ok(enc_i64.stats, 3) {
		crash "I64.encode returned ${Str.inspect(enc_i64.value)} with ${Str.inspect(enc_i64.stats)}, expected ${token_i64}"
	}
	src_i64 = source(input.sliced, [token_i64])
	snap_i64 = src_i64.map(|s| s.to_utf8())
	dec_i64 = Star.measure!("decode I64", || I64.decode(src_i64, fmt))
	if !judge_decoded(Ok(v_i64), tail, dec_i64.value) or !budget_ok(dec_i64.stats, 0) {
		crash "I64.decode returned ${Str.inspect(dec_i64.value)} with ${Str.inspect(dec_i64.stats)}"
	}
	if src_i64.map(|s| s.to_utf8()) != snap_i64 {
		crash "I64.decode changed its shared source"
	}
	if judge_encoded(token_i64, TokenFormat.encode_u128(fmt, wide(a, b))) {
		crash "I64: dispatch to encode_u128 went undetected"
	}
	if TokenFormat.decode_u128(fmt, src_i64).0.is_ok() {
		crash "I64: dispatch to decode_u128 went undetected"
	}
	if judge_decoded(Ok(v_i64), tail, (Ok(v_i64), src_i64)) {
		crash "I64: an unadvanced source went undetected"
	}

	# U128
	v_u128 = wide(a, b)
	token_u128 = "u128:${v_u128.to_str()}"
	enc_u128 = Star.measure!("encode U128", || v_u128.encode(fmt))
	if !judge_encoded(token_u128, enc_u128.value) or !budget_ok(enc_u128.stats, 3) {
		crash "U128.encode returned ${Str.inspect(enc_u128.value)} with ${Str.inspect(enc_u128.stats)}, expected ${token_u128}"
	}
	src_u128 = source(input.sliced, [token_u128])
	snap_u128 = src_u128.map(|s| s.to_utf8())
	dec_u128 = Star.measure!("decode U128", || U128.decode(src_u128, fmt))
	if !judge_decoded(Ok(v_u128), tail, dec_u128.value) or !budget_ok(dec_u128.stats, 0) {
		crash "U128.decode returned ${Str.inspect(dec_u128.value)} with ${Str.inspect(dec_u128.stats)}"
	}
	if src_u128.map(|s| s.to_utf8()) != snap_u128 {
		crash "U128.decode changed its shared source"
	}
	if judge_encoded(token_u128, TokenFormat.encode_i128(fmt, wide(a, b).to_i128_wrap())) {
		crash "U128: dispatch to encode_i128 went undetected"
	}
	if TokenFormat.decode_i128(fmt, src_u128).0.is_ok() {
		crash "U128: dispatch to decode_i128 went undetected"
	}
	if judge_decoded(Ok(v_u128), tail, (Ok(v_u128), src_u128)) {
		crash "U128: an unadvanced source went undetected"
	}

	# I128
	v_i128 = wide(a, b).to_i128_wrap()
	token_i128 = "i128:${v_i128.to_str()}"
	enc_i128 = Star.measure!("encode I128", || v_i128.encode(fmt))
	if !judge_encoded(token_i128, enc_i128.value) or !budget_ok(enc_i128.stats, 3) {
		crash "I128.encode returned ${Str.inspect(enc_i128.value)} with ${Str.inspect(enc_i128.stats)}, expected ${token_i128}"
	}
	src_i128 = source(input.sliced, [token_i128])
	snap_i128 = src_i128.map(|s| s.to_utf8())
	dec_i128 = Star.measure!("decode I128", || I128.decode(src_i128, fmt))
	if !judge_decoded(Ok(v_i128), tail, dec_i128.value) or !budget_ok(dec_i128.stats, 0) {
		crash "I128.decode returned ${Str.inspect(dec_i128.value)} with ${Str.inspect(dec_i128.stats)}"
	}
	if src_i128.map(|s| s.to_utf8()) != snap_i128 {
		crash "I128.decode changed its shared source"
	}
	if judge_encoded(token_i128, TokenFormat.encode_dec(fmt, Dec.from_attos(wide(a, b).to_i128_wrap()))) {
		crash "I128: dispatch to encode_dec went undetected"
	}
	if TokenFormat.decode_dec(fmt, src_i128).0.is_ok() {
		crash "I128: dispatch to decode_dec went undetected"
	}
	if judge_decoded(Ok(v_i128), tail, (Ok(v_i128), src_i128)) {
		crash "I128: an unadvanced source went undetected"
	}

	# Dec
	v_dec = Dec.from_attos(wide(a, b).to_i128_wrap())
	token_dec = "dec:${v_dec.to_str()}"
	enc_dec = Star.measure!("encode Dec", || v_dec.encode(fmt))
	if !judge_encoded(token_dec, enc_dec.value) or !budget_ok(enc_dec.stats, 3) {
		crash "Dec.encode returned ${Str.inspect(enc_dec.value)} with ${Str.inspect(enc_dec.stats)}, expected ${token_dec}"
	}
	src_dec = source(input.sliced, [token_dec])
	snap_dec = src_dec.map(|s| s.to_utf8())
	dec_dec = Star.measure!("decode Dec", || Dec.decode(src_dec, fmt))
	if !judge_decoded(Ok(v_dec), tail, dec_dec.value) or !budget_ok(dec_dec.stats, 0) {
		crash "Dec.decode returned ${Str.inspect(dec_dec.value)} with ${Str.inspect(dec_dec.stats)}"
	}
	if src_dec.map(|s| s.to_utf8()) != snap_dec {
		crash "Dec.decode changed its shared source"
	}
	if judge_encoded(token_dec, TokenFormat.encode_f32(fmt, finite32(a))) {
		crash "Dec: dispatch to encode_f32 went undetected"
	}
	if TokenFormat.decode_f32(fmt, src_dec).0.is_ok() {
		crash "Dec: dispatch to decode_f32 went undetected"
	}
	if judge_decoded(Ok(v_dec), tail, (Ok(v_dec), src_dec)) {
		crash "Dec: an unadvanced source went undetected"
	}

	# F32
	v_f32 = finite32(a)
	token_f32 = "f32:${v_f32.to_str()}"
	enc_f32 = Star.measure!("encode F32", || v_f32.encode(fmt))
	if !judge_encoded(token_f32, enc_f32.value) or !budget_ok(enc_f32.stats, 3) {
		crash "F32.encode returned ${Str.inspect(enc_f32.value)} with ${Str.inspect(enc_f32.stats)}, expected ${token_f32}"
	}
	src_f32 = source(input.sliced, [token_f32])
	snap_f32 = src_f32.map(|s| s.to_utf8())
	dec_f32 = Star.measure!("decode F32", || F32.decode(src_f32, fmt))
	if !judge_decoded(Ok(v_f32), tail, dec_f32.value) or !budget_ok(dec_f32.stats, 0) {
		crash "F32.decode returned ${Str.inspect(dec_f32.value)} with ${Str.inspect(dec_f32.stats)}"
	}
	if src_f32.map(|s| s.to_utf8()) != snap_f32 {
		crash "F32.decode changed its shared source"
	}
	if judge_encoded(token_f32, TokenFormat.encode_f64(fmt, finite64(a))) {
		crash "F32: dispatch to encode_f64 went undetected"
	}
	if TokenFormat.decode_f64(fmt, src_f32).0.is_ok() {
		crash "F32: dispatch to decode_f64 went undetected"
	}
	if judge_decoded(Ok(v_f32), tail, (Ok(v_f32), src_f32)) {
		crash "F32: an unadvanced source went undetected"
	}

	# F64
	v_f64 = finite64(a)
	token_f64 = "f64:${v_f64.to_str()}"
	enc_f64 = Star.measure!("encode F64", || v_f64.encode(fmt))
	if !judge_encoded(token_f64, enc_f64.value) or !budget_ok(enc_f64.stats, 3) {
		crash "F64.encode returned ${Str.inspect(enc_f64.value)} with ${Str.inspect(enc_f64.stats)}, expected ${token_f64}"
	}
	src_f64 = source(input.sliced, [token_f64])
	snap_f64 = src_f64.map(|s| s.to_utf8())
	dec_f64 = Star.measure!("decode F64", || F64.decode(src_f64, fmt))
	if !judge_decoded(Ok(v_f64), tail, dec_f64.value) or !budget_ok(dec_f64.stats, 0) {
		crash "F64.decode returned ${Str.inspect(dec_f64.value)} with ${Str.inspect(dec_f64.stats)}"
	}
	if src_f64.map(|s| s.to_utf8()) != snap_f64 {
		crash "F64.decode changed its shared source"
	}
	if judge_encoded(token_f64, TokenFormat.encode_u8(fmt, a.to_u8_wrap())) {
		crash "F64: dispatch to encode_u8 went undetected"
	}
	if TokenFormat.decode_u8(fmt, src_f64).0.is_ok() {
		crash "F64: dispatch to decode_u8 went undetected"
	}
	if judge_decoded(Ok(v_f64), tail, (Ok(v_f64), src_f64)) {
		crash "F64: an unadvanced source went undetected"
	}

	# Str and Bool
	s = Str.from_utf8_lossy(input.text)
	enc_str = Star.measure!("encode Str", || s.encode(fmt))
	if !judge_encoded("str:${s}", enc_str.value) or !budget_ok(enc_str.stats, 1) {
		crash "Str.encode returned ${Str.inspect(enc_str.value)} with ${Str.inspect(enc_str.stats)}"
	}
	src_str = source(input.sliced, ["str:${s}"])
	dec_str = Star.measure!("decode Str", || Str.decode(src_str, fmt))
	if !judge_decoded(Ok(s), tail, dec_str.value) or !budget_ok(dec_str.stats, 0) {
		crash "Str.decode returned ${Str.inspect(dec_str.value)}"
	}
	flag = a % 2 == 1
	enc_bool = Star.measure!("encode Bool", || flag.encode(fmt))
	if !judge_encoded(if (flag) "bool:yes" else "bool:no", enc_bool.value) or !budget_ok(enc_bool.stats, 1) {
		crash "Bool.encode returned ${Str.inspect(enc_bool.value)} with ${Str.inspect(enc_bool.stats)}"
	}
	if judge_encoded(if (flag) "bool:yes" else "bool:no", (!flag).encode(fmt)) {
		crash "an inverted Bool went undetected"
	}
	Star.mark!("mutant:inverted bool")
	src_bool = source(input.sliced, [if (flag) "bool:yes" else "bool:no"])
	dec_bool = Star.measure!("decode Bool", || Bool.decode(src_bool, fmt))
	if !judge_decoded(Ok(flag), tail, dec_bool.value) or !budget_ok(dec_bool.stats, 0) {
		crash "Bool.decode returned ${Str.inspect(dec_bool.value)} with ${Str.inspect(dec_bool.stats)}"
	}
	Star.mark!(if (flag) "bool true" else "bool false")

	# List.decode reads every item with the item type's decode.
	list_tokens = ["list:${input.items.len().to_str()}"].concat(input.items.map(|x| "u8:${x.to_str()}"))
	src_list = source(input.sliced, list_tokens)
	dec_list_m = Star.measure!(
		"decode List",
		|| {
			r : (Try(List(U8), [Empty]), List(Str))
			r = List.decode(src_list, fmt)
			r
		},
	)
	dec_list = dec_list_m.value
	if !judge_decoded(Ok(input.items), tail, dec_list) or OraclePolicy.lss_violated(dec_list_m.stats.allocs + dec_list_m.stats.reallocs > input.items.len() + 4 or dec_list_m.stats.requested_bytes > 64 * input.items.len() + 256) {
		crash "List.decode returned ${Str.inspect(dec_list)} with ${Str.inspect(dec_list_m.stats)}"
	}
	if !input.items.is_empty() {
		if judge_decoded(Ok(input.items), tail, (Ok(input.items.drop_last(1)), tail)) {
			crash "a dropped list item went undetected"
		}
		Star.mark!("mutant:dropped list item")
		wrong : (Try(List(I8), [Empty]), List(Str))
		wrong = List.decode(src_list, fmt)
		if wrong.0.is_ok() {
			crash "decoding U8 tokens as I8 items succeeded"
		}
		Star.mark!("mutant:wrong item decoder")
		Star.mark!("nonempty list")
	} else {
		Star.mark!("empty list")
	}
	# Malformed and truncated List(Str) decode error paths must release already-decoded heap strings without leaking.
	Star.expect_no_leaks!(
		|| {
			pad_tag = input.text.len().to_str()
			trunc_strs : (Try(List(Str), [Empty]), List(Str))
			trunc_strs = List.decode(["list:3", "str:first-heap-string-exceeding-24B-${pad_tag}", "str:second-heap-string-exceeding-24B"], fmt)
			bad_mid_strs : (Try(List(Str), [Empty]), List(Str))
			bad_mid_strs = List.decode(["list:3", "str:first-heap-string-exceeding-24B-${pad_tag}", "u8:7", "str:tail-unused"], fmt)
			if trunc_strs.0.is_ok() or bad_mid_strs.0.is_ok() {
				crash "truncated or malformed List(Str) decode succeeded"
			}
			{}
		},
	)
	Star.mark!("mutant:wrong encode width")
	Star.mark!("mutant:wrong decode width")
	Star.mark!("mutant:source not advanced")
	Star.mark!(if (input.sliced) "sliced source" else "unique source")
	Fuzz.keep
}

example : Str, Input -> Fuzz.Example(Input)
example = |name, input| Fuzz.example({ name, revision: "1", make: || input })

property = Fuzz.target_with!({
	name: "heCodecDispatch",
	generator: { a: Fuzz.u64, b: Fuzz.u64, text: Fuzz.list(Fuzz.u8, 16), items: Fuzz.list(Fuzz.u8, 8), sliced: Fuzz.map(Fuzz.u8, |x| x % 2 == 1) }.Fuzz,
	examples: [
		example("zeros", { a: 0, b: 0, text: [], items: [], sliced: False }),
		example("maximums", { a: 0xFFFFFFFFFFFFFFFF, b: 0xFFFFFFFFFFFFFFFF, text: "é世🦆".to_utf8(), items: [255, 0, 128], sliced: True }),
		example("signed minimums", { a: 0x8000000000000000, b: 0, text: "str:nested".to_utf8(), items: [1], sliced: False }),
		example("non-finite float bits", { a: 0x7FF8000000000000, b: 0x7FC00000, text: [0x22, 0x5C], items: List.repeat(7, 20), sliced: True }),
		example("small fraction", { a: 0, b: 1, text: "tail".to_utf8(), items: [0], sliced: False }),
		example("heap-allocated string", { a: 1, b: 2, text: List.repeat('q', 40), items: [3], sliced: False }),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	["encode U8", "encode I8", "encode U16", "encode I16", "encode U32", "encode I32", "encode U64", "encode I64", "encode U128", "encode I128", "encode Dec", "encode F32", "encode F64", "encode Str"]
		.concat(["decode U8", "decode I8", "decode U16", "decode I16", "decode U32", "decode I32", "decode U64", "decode I64", "decode U128", "decode I128", "decode Dec", "decode F32", "decode F64", "decode Str"])
		.concat(["bool true", "bool false", "empty list", "nonempty list", "sliced source", "unique source"])
		.concat(["mutant:inverted bool", "mutant:dropped list item", "mutant:wrong item decoder", "mutant:wrong encode width", "mutant:wrong decode width", "mutant:source not advanced"]),
)

## List.decode hands each token to the item decoder once.
listing = Bench.workload({
	name: "decode a token list",
	cases: [128, 256, 512, 1024, 2048, 4096],
	setup: |n| ["list:${n.to_str()}"].concat(List.repeat("u8:7", n)),
	run: |tokens| {
		decoded : (Try(List(U8), [Empty]), List(Str))
		decoded = List.decode(tokens, TokenFormat.Plain)
		decoded.0.map_ok(List.len) ?? 0
	},
	max_growth: Linear,
})

target = Star.suite([property, listing])
