TryHashOrder :: [].{}

# `Try.to_hash` writes 0 for `Ok` and 1 for `Err`, then hashes the payload.
# A key that always equals another is found only when their hashes agree.
Key := { written : Bool, salt : U64, value : Try(Str, Try(U64, Str)) }.{
	is_eq : Key, Key -> Bool
	is_eq = |_, _| True

	to_hash : Key, Hasher -> Hasher
	to_hash = |key, hasher| {
		salted = Hasher.write_u64(hasher, key.salt)
		if key.written {
			match key.value {
				Ok(text) => text.to_hash(Hasher.write_u64(salted, 0))
				Err(Ok(number)) => number.to_hash(Hasher.write_u64(Hasher.write_u64(salted, 1), 0))
				Err(Err(text)) => text.to_hash(Hasher.write_u64(Hasher.write_u64(salted, 1), 1))
			}
		} else {
			key.value.to_hash(salted)
		}
	}
}

agree : Try(Str, Try(U64, Str)) -> Bool
agree = |value|
	[0.U64, 1, 2, 3, 4, 5, 6, 7].all(
		|salt| Set.single(Key.{ written: True, salt, value }).contains(Key.{ written: False, salt, value }),
	)

expect agree(Ok("a string long enough to live on the heap"))

expect agree(Err(Ok(7)))

expect agree(Err(Err("short")))
