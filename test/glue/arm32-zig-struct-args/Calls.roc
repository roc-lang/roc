Calls := [].{

	## A struct holding a 12-byte `Str`, 4-aligned.
	Named := { name : Str }

	## The same 12 bytes as three `U32`s: no member wider than 4 bytes.
	Flat := { a : U32, b : U32, c : U32 }

	## Eight bytes of padding: a member wider than 4 bytes.
	Padded := { first : U32, _ : U64, second : U32 }

	## A `U64` member makes the struct 8-aligned, as Zig assumes.
	Wide := { a : U64, b : U32 }

	## 80 bytes, 16-aligned: longer than 64 bytes, so Zig starts it at a
	## multiple of 16 bytes.
	Large := { price : Dec, tax : Dec, tip : Dec, total : Dec, id : U32 }

	## Affected: the struct starts at r1, after the result pointer.
	greet! : Named => Str

	## Affected: the struct takes r0-r2, and Zig rounds it to r0-r3, so the
	## `U32` moves from r3 to the stack.
	then_u32! : Named, U32 => {}

	## Affected: the padded struct starts at r1, after the result pointer.
	padded! : Padded => Str

	## Affected: the large struct starts at r2, and Zig puts all of it on the
	## stack.
	large! : U32, Large => {}

	## Affected: the ninth `F64` is on the stack, so all of the `I128` goes
	## there too. Zig puts its first half in r2-r3.
	i128_after_floats! : F64, F64, F64, F64, F64, F64, F64, F64, F64, U32, I128 => {}

	## Unaffected: a flat struct of the same size at r1.
	flat! : Flat => Str

	## Unaffected: the struct starts at r0 and nothing follows it.
	named_only! : Named => {}

	## Unaffected: an 8-aligned struct starts at an even register anyway.
	wide! : Wide => Str

	## Unaffected: the large struct starts at r0, a multiple of 16 bytes.
	large_only! : Large => {}

	## Unaffected: a `Dec` is a struct, which Zig does not place word by word.
	dec_after_floats! : F64, F64, F64, F64, F64, F64, F64, F64, F64, U32, Dec => {}

	## Unaffected: with the stack empty, an `I128` may be split.
	i128_after_u32! : U32, I128 => {}

	## Unaffected: a box is a pointer.
	boxed! : Box(Named) => Str

	## Unaffected: four `U32`s fill r0-r3, so the struct starts the stack at
	## offset 0, which is 8-aligned.
	four_then_named! : U32, U32, U32, U32, Named => {}
}
