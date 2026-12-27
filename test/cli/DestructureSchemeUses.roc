# The kind of a record field belongs to the record; the payload can still
# be instantiated independently at each use of a destructured name.
DestructureSchemeUses := [].{}

single = { tag: B }

{ tag } = single
expect tag == B

before = { a: B }

first : { a : [B] }
first = before

{ a: left } = before

after = { a: B }

{ a: right } = after

last : { a : [B] }
last = after

wrapped = Wrap({ a: B })

Wrap({ a: inner }) = wrapped

ab : [A, B] -> Bool
ab = |v| v == B

bc : [B, C] -> Bool
bc = |v| v == B

expect first == last
expect ab(left) and bc(left)
expect ab(right) and bc(right)
expect ab(inner) and bc(inner)

pair = (B, 0.U64)

add = |x| {
	(_, b) = pair
	x + b
}
expect add(2.U64) == 2

# A refutable alias must be validated even if no binder is read.
result : Try([B], [Bad])
result = Ok(B)

discard = |x| {
	Ok(_) = result
	x
}

take = |x| {
	Ok(a) = result
	(a, x)
}
expect discard(2.U64) == 2
expect take(2.U64) == (B, 2)

items = ([B], {})

take_one = |x| {
	([a], _) = items
	(x, a)
}
expect take_one(2.U64) == (2, B)
