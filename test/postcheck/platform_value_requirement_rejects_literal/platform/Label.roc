Label(ctx) :: { text : Str, read : ctx -> U64 }.{
	from_quote : Str -> Try(Label(ctx), [BadQuotedBytes(Str)])
	from_quote = |raw| Err(BadQuotedBytes(raw))

	text_len : Label(ctx) -> U64
	text_len = |label| label.text.count_utf8_bytes()
}
