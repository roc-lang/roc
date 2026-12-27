# A local declaration with no body evaluates nothing, even when its type is
# erroneous, so the code around it runs.
main! = |args| {
	count = List.len(args)
	level : Nope
	Flag := [Off, On].{
		shade : Nope
	}
	inner = |n| {
		next = n + 1
		depth : Nope
		next
	}
	echo!("${Str.inspect(inner(count))} ${Str.inspect(Flag.On)}\n")
	Ok({})
}
