# Each lambda is given to a method, passes on its input's error with `?`, and
# also returns an error of its own that the input's row names.
bump = |scores, key| scores.update(key, |entry| {
	points = entry?
	if points == 5 Err(Missing) else Ok(points * 2)
})

grade = |marks| marks.map(|mark| {
	value = mark?
	if value > 9 Err(High) else Ok(value + 1)
})

main! = |_| {
	scores : Dict(Str, U64)
	scores = Dict.empty().insert("ann", 4).insert("bob", 5)
	for key in ["zed", "ann", "bob"] {
		next = bump(scores, key)
		echo!("${key}: ${Str.inspect(next.get("ann"))} ${Str.inspect(next.get("bob"))}\n")
	}

	marks : List(Try(U64, [Absent(Str), High]))
	marks = [Err(Absent("flu")), Ok(12), Ok(3), Err(High)]
	echo!("${Str.inspect(grade(marks))}\n")
	Ok({})
}
