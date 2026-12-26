import HeldFunctions

DefaultedFields :: [].{}

Light := [Red, Blue].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

light : Light
light = Blue

show = |c| match c {
	Red => Str.inspect(c)
	Blue => Str.inspect(c)
}

pair = (show, 1.U64)
(taken, _) = pair
fns = { f: |c| show(c) }

# a default taken out of a constant, at the type the field declares
Printers := {
	lit : (Light -> Str) ?? taken,
	plain : ([Red, Blue] -> Str) ?? taken,
	lit_lambda : (Light -> Str) ?? |c| (fns.f)(c),
	plain_lambda : ([Red, Blue] -> Str) ?? |c| (fns.f)(c),
	lit_local : (Light -> Str) ?? {
		inner = |c| match c {
			Red => Str.inspect(c)
			Blue => Str.inspect(c)
		}
		|c| "${inner(c)}/${inner(Red)}"
	},
	imported : (Light -> Str) ?? HeldFunctions.fns.f,
}

printers : Printers
printers = {}

expect ((printers.lit)(light), (printers.plain)(Blue)) == ("a light", "Blue")
expect ((printers.lit_lambda)(light), (printers.plain_lambda)(Blue)) == ("a light", "Blue")
expect (printers.lit_local)(light) == "a light/Red"
expect (printers.imported)(light) == "a light"

# beside a parameter of the type
Labeled(a) := {
	item : a,
	print : (Light, a -> (Str, a)) ?? |c, item| (taken(c), item),
	plain : ([Red, Blue], a -> (Str, a)) ?? |c, item| ((fns.f)(c), item),
}

labeled : a -> Labeled(a)
labeled = |item| { item: item }

numbered : Labeled(U64)
numbered = labeled(3)

named : Labeled(Str)
named = { item: "x" }

expect ((numbered.print)(light, numbered.item), (numbered.plain)(Blue, 4)) == (("a light", 3), ("Blue", 4))
expect ((named.print)(light, named.item), (named.plain)(Red, "y")) == (("a light", "x"), ("Red", "y"))
