classify = |v| match v {
	[0, .. as _rest] | [1, .. as _rest] => "small"
	[x, ..] if x > 10 => "big"
	_ => "other"
}
