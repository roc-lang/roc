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

make : () -> Props(ctx)
make = || {}

title_of : Props(ctx) -> Str
title_of = |props| Sig.text(props.title)

expect title_of(closed) == "Save"
expect title_of(make()) == "Save"
expect {
	props : Props(U8)
	props = make()
	(props.reader.read)(1) == "Open"
}

# The default's type mentions an open record row: the construction's extra
# fields are the row variable's instance.
RowProps(r) := {
	title : Sig({ x : U64, ..r }) ?? "Row",
}

row_closed : RowProps({ y : Str })
row_closed = {}

make_row : () -> RowProps(r)
make_row = || {}

expect Sig.text(row_closed.title) == "Row"
expect {
	props : RowProps({ z : U8 })
	props = make_row()
	Sig.text(props.title) == "Row"
}

# Several fields and tags the default's type does not list, some with
# payloads, are all part of the row variable's instance.
WideRows(r, t) := {
	record : Sig({ m : U64, ..r }) ?? "Record",
	tags : Sig([M(U64), N, ..t]) ?? "Tags",
}

wide_closed : WideRows({ a : Str, x : U8, z : List(U8) }, [A(Str), X, Y(U8, Str), Z])
wide_closed = {}

make_wide : () -> WideRows(r, t)
make_wide = || {}

expect Sig.text(wide_closed.record) == "Record" and Sig.text(wide_closed.tags) == "Tags"
expect {
	props : WideRows({ a : U8, z : Str }, [B(U8), C, Z(Str)])
	props = make_wide()
	Sig.text(props.record) == "Record" and Sig.text(props.tags) == "Tags"
}

# The literal is in the body of a default that is a function, and the
# parameter's instance is a tag union with a payload.
Handler(ctx) := {
	on : (ctx -> Sig(ctx)) ?? |_| "Handler",
}

handler : Handler([Quit, Resize(U8)])
handler = {}

expect Sig.text((handler.on)(Quit)) == "Handler"
expect Sig.text((handler.on)(Resize(3))) == "Handler"
