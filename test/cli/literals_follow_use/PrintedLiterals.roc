# Literals whose types hold data alone, or a function that prints a value
# nested in a list, in generic functions called at a nominal type and at the
# plain record or tag union it lifts (design.md "Literal Arguments").

PrintedLiterals :: [].{}

# Two types whose conversions differ in what they hold: data alone, and a
# function that prints a value nested in a list.
Data(ctx) :: [Data(Str)].{
	from_quote : Str -> Try(Data(ctx), [BadQuotedBytes(Str)])
	from_quote = |raw| Ok(Data(raw))

	print : Data(ctx), ctx -> Str
	print = |Data(text), c| Str.concat(text, Str.inspect(c))
}

Printer(ctx) :: { text : Str, show : List(ctx) -> Str }.{
	from_quote : Str -> Try(Printer(ctx), [BadQuotedBytes(Str)])
	from_quote = |raw| Ok({ text: raw, show: |c| Str.inspect(c) })

	print : Printer(ctx), List(ctx) -> Str
	print = |printer, c| Str.concat(printer.text, (printer.show)(c))
}

Light := [Red, Green].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

Shown := { id : U64 }.{
	to_inspect : Shown -> Str
	to_inspect = |_| "shown"
}

with_data : a -> Str
with_data = |a| {
	d : Data(a)
	d = "data "
	d.print(a)
}

with_list : a -> Str
with_list = |a| {
	p : Printer(a)
	p = "list "
	p.print([a])
}

close = |c| match c {
	Red => 1
	Green => 2
}

data_of = |c| {
	_ = close(c)
	with_data(c)
}

list_of = |c| {
	_ = close(c)
	with_list(c)
}

# Forwards through a second function before the use lifts.
outer_of = |c| list_of(c)

record_of = |{ id } as r| {
	_ = id
	with_list(r)
}

# A generalized local function closes the union.
local_of = |x| {
	go = |c| {
		_ = match c {
			Red => 1
			Green => 2
		}
		with_list(c)
	}
	go(x)
}

light : Light
light = Red

shown : Shown
shown = { id: 7 }

expect data_of(Green) == "data Green"

expect data_of(light) == "data a light"

expect list_of(Green) == "list [Green]"

expect list_of(light) == "list [a light]"

expect outer_of(Green) == "list [Green]"

expect outer_of(light) == "list [a light]"

expect record_of(shown) == "list [shown]"

expect record_of({ id: 7 }) == "list [{ id: 7.0 }]"

expect local_of(light) == "list [a light]"

expect local_of(Red) == "list [Red]"
