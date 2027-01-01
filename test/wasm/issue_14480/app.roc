app [main] { pf: platform "./platform/main.roc" }

# Keep allocation, checked addition, validation and wide formatting live.
main : U64 -> U64
main = |seed| {
	var $bytes = List.with_capacity(seed + 1)
	var $i = 0
	while $i < seed {
		$bytes = $bytes.append($i.to_u8_wrap())
		$i = $i + 1
	}
	match Str.from_utf8($bytes) {
		Ok(s) => (I128.highest - s.count_utf8_bytes().to_i128()).to_str().count_utf8_bytes().to_u64()
		Err(_) => 0
	}
}
