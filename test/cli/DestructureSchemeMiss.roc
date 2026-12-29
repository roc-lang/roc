DestructureSchemeMiss := [].{}

result : Try([B], [Bad])
result = Err(Bad)

discard = |x| {
	Ok(_) = result
	x
}

expect discard(2.U64) == 2
