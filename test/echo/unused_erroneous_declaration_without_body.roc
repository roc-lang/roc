# A local declaration with no body evaluates nothing, even when its type is
# erroneous, so the code around it runs.
main! = |args| {
	level : Nope
	Flag := [Off, On].{
		shade : Nope
	}
	inner = |n| {
		depth : Nope
		n + 1
	}
	echo!("${Str.inspect(inner(List.len(args)))} ${Str.inspect(Flag.On)}\n")
	Ok({})
}
