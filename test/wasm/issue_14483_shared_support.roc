app [main!] { pf: platform "./static-lib-platform/main.roc" }

# The polymorphic append and monomorphic concat reach the same list
# helpers through the Boxy runtime and the builtins respectively.
poly_append : List(a), a -> List(a)
poly_append = |xs, x| xs.append(x)

main! = |n| {
	s = n.to_str()
	a = poly_append([s], s)
	b = a.concat([s, s])
	c = b.map(|x| "${x}!")
	c.len().to_str()
}
