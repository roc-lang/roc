Calls := [].{

	## A struct holding a 12-byte `Str`, 4-aligned.
	Named := { name : Str }

	## The same 12 bytes as three `U32`s: no member wider than 4 bytes.
	Flat := { a : U32, b : U32, c : U32 }

	## Eight bytes of padding: a member wider than 4 bytes.
	Padded := { first : U32, _ : U64, second : U32 }

	## A `U64` member makes the struct 8-aligned, as Zig assumes.
	Wide := { a : U64, b : U32 }

	## Affected: the struct starts at r1, after the result pointer.
	greet! : Named => Str

	## Affected: the struct takes r0-r2, and Zig rounds it to r0-r3, so the
	## `U32` moves from r3 to the stack.
	then_u32! : Named, U32 => {}

	## Affected: the padded struct starts at r1, after the result pointer.
	padded! : Padded => Str

	## Unaffected: a flat struct of the same size at r1.
	flat! : Flat => Str

	## Unaffected: the struct starts at r0 and nothing follows it.
	named_only! : Named => {}

	## Unaffected: an 8-aligned struct starts at an even register anyway.
	wide! : Wide => Str

	## Unaffected: a box is a pointer.
	boxed! : Box(Named) => Str

	## Unaffected: four `U32`s fill r0-r3, so the struct starts the stack at
	## offset 0, which is 8-aligned.
	four_then_named! : U32, U32, U32, U32, Named => {}
}
