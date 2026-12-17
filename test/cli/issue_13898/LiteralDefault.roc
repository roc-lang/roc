# Repro for https://github.com/roc-lang/roc/issues/13898
# A `??` default whose literal converts at a type mentioning the nominal's
# parameter, omitted at a closed type and inside a generic function.
LiteralDefault :: [].{}

Sig(ctx) := [Const(Str)].{
	from_quote : Str -> Try(Sig(ctx), [BadQuotedBytes(Str)])
	from_quote = |raw| Ok(Const(raw))

	text : Sig(ctx) -> Str
	text = |sig| match sig {
		Const(t) => t
	}
}

Reader(ctx) := { read : ctx -> Str }.{
	from_quote : Str -> Try(Reader(ctx), [BadQuotedBytes(Str)])
	from_quote = |raw| Ok({ read: |_| raw })
}

Props(ctx) := {
	title : Sig(ctx) ?? "Save",
	reader : Reader(ctx) ?? "Open",
}

closed : Props({})
closed = {}

make : {} -> Props(ctx)
make = |_| {}

title_of : Props(ctx) -> Str
title_of = |props| Sig.text(props.title)

expect title_of(closed) == "Save"
expect title_of(make({})) == "Save"
expect {
	props : Props(U8)
	props = make({})
	(props.reader.read)(1) == "Open"
}

# The default's type mentions an open record row: the construction's extra
# fields are the row variable's instance.
RowProps(r) := {
	title : Sig({ x : U64, ..r }) ?? "Row",
}

row_closed : RowProps({ y : Str })
row_closed = {}

make_row : {} -> RowProps(r)
make_row = |_| {}

expect Sig.text(row_closed.title) == "Row"
expect {
	props : RowProps({ z : U8 })
	props = make_row({})
	Sig.text(props.title) == "Row"
}
