## Dependency module for LiteralDefaultForeign.roc: a nominal whose quotes
## convert at the instance of its parameter.
Sig(ctx) := [Const(Str)].{
	from_quote : Str -> Try(Sig(ctx), [BadQuotedBytes(Str)])
	from_quote = |raw| Ok(Const(raw))

	text : Sig(ctx) -> Str
	text = |sig| match sig {
		Const(t) => t
	}
}
