# Issue 14023: a lambda with a dynamic capture record builds a closed local
# function's value from the captures it reads after its frame exists.

apply = |f, x| f(x)

main! = |args| {
	g = |n| n + args.len()
	h = |n| g(n + 1)
	wrap = |v| |x| apply(h, [v, x].len())
	f = wrap("a")
	echo!(f("b").to_str())
	Ok({})
}
