## Functions whose result row is also the row of something else they use: a
## field, an argument, a list's items, a type parameter. Each is called where
## one more tag is allowed. Only the result reaches the caller's union; the
## field, argument or list keeps its declared one (design.md "Closed Result
## Rows At Template Boundaries").
WidenSharedRowImpl := {}

Rec := { status : [Ok(Str), Err(Str)], count : U64 }

count_items : List([Ok(Str), Err(Str)]) -> U64
count_items = |items| items.len()

# The result is a field of the receiver.
Field := { kept : [Ok(Str), Err(Str)] }.{
	status = |self| self.kept
}

# The result is a type parameter.
Cell(a) := { item : a }.{
	status : Cell(a) -> a
	status = |self| self.item
}

# The result is also stored in a record the body builds.
Stored := [Stored(Bool)].{
	status = |Stored(ok)| {
		built = if ok {
			Ok("stored")
		} else {
			Err("stored")
		}
		rec : Rec
		rec = { status: built, count: 1 }
		if rec.count == 1 {
			built
		} else {
			rec.status
		}
	}
}

describe : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
describe = |x| x.status()

# The same shapes called directly.
stored_direct = |ok| {
	built = if ok {
		Ok("direct")
	} else {
		Err("direct")
	}
	if count_items([built]) == 1 {
		built
	} else {
		Err("none")
	}
}

field_direct = |x| Field.status(x)

wide_stored : Bool -> [Ok(Str), Err(Str), Extra]
wide_stored = |ok| stored_direct(ok)

wide_field : Field -> [Ok(Str), Err(Str), Extra]
wide_field = |x| field_direct(x)

show : [Ok(Str), Err(Str), Extra] -> Str
show = |status| match status {
	Ok(text) => "Ok(${text})"
	Err(text) => "Err(${text})"
	Extra => "Extra"
}

field : Field
field = { kept: Err("field") }

cell : Cell([Ok(Str), Err(Str)])
cell = { item: Ok("cell") }

# A type declared inside a function, whose method returns its field.
local_status = |text| {
	Local := { kept : [Ok(Str), Err(Str)] }.{
		status = |self| self.kept
	}
	local : Local
	local = { kept: Ok(text) }
	show(describe(local))
}

expect show(describe(field)) == "Err(field)"

expect show(describe(cell)) == "Ok(cell)"

expect show(describe(Stored.Stored(True))) == "Ok(stored)"

expect show(describe(Stored.Stored(False))) == "Err(stored)"

expect show(wide_stored(True)) == "Ok(direct)"

expect show(wide_field(field)) == "Err(field)"

expect local_status("local") == "Ok(local)"
