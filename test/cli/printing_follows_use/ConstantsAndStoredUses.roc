ConstantsAndStoredUses :: [].{}

Light := [Red, Blue].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
	is_eq : Light, Light -> Bool
	is_eq = |_, _| True
}

Tree := [Leaf, Node(Tree, Tree)].{
	to_inspect : Tree -> Str
	to_inspect = |_| "a tree"
}

light : Light
light = Blue

show = |c| match c {
	Red => Str.inspect(c)
	Blue => Str.inspect(c)
}

# constants whose types end in a match-closed row
const_shown = show(Red)
const_lifted = show(light)
expect (const_shown, const_lifted) == ("Red", "a light")

shows = { a: show, b: show }
expect ((shows.a)(light), (shows.b)(Red), (shows.a)(Blue)) == ("a light", "Red", "Blue")

wrapped = Wrap(Red)
Wrap(inner) = wrapped
expect (Str.inspect(inner), Str.inspect(wrapped)) == ("Red", "Wrap(Red)")

unwrap = |w| {
	Wrap(v) = w
	(v, show(v))
}
expect Str.inspect((unwrap(Wrap(light)), unwrap(Wrap(Red)))) == "((a light, \"a light\"), (Red, \"Red\"))"

# mutual recursion
even = |c, n| match c {
	Red => if n == 0.U64 Str.inspect(c) else odd(c, n - 1)
	Blue => if n == 0.U64 Str.inspect(c) else odd(c, n - 1)
}
odd = |c, n| if n == 0.U64 "odd ${Str.inspect(c)}" else even(c, n - 1)
expect {
	both = |p, q| (even(p, 3), even(q, 2))
	(both(light, Red), both(Red, light)) == (("odd a light", "Red"), ("odd Red", "a light"))
}

# Try, whose rows closed the same way
is_ok = |r| match r {
	Ok(_) => True
	Err(_) => False
}
describe = |r| match r {
	Ok(v) => "ok ${show(v)}"
	Err(e) => "err ${Str.inspect(e)}"
}
ok_light : Try(Light, [Bad])
ok_light = Ok(light)
expect {
	f = |a, b| (is_ok(a), is_ok(b), describe(a), describe(b))
	f(ok_light, Err(Worse)) == (True, False, "ok a light", "err Worse")
}
expect describe(Ok(Red)) == "ok Red"
expect [Red, Blue].map(|c| Ok(c)).map(describe) == ["ok Red", "ok Blue"]
expect [ok_light].map(describe) == ["ok a light"]

# higher order, composed, and stored
compose = |f, g| |x| g(f(x))
expect {
	same = |c| match c {
		Red => c
		Blue => c
	}
	h = compose(same, show)
	(h(light), compose(same, show)(Red)) == ("a light", "Red")
}

fold_all = |xs, ys| {
	a = xs.fold("", |s, c| Str.concat(s, show(c)))
	b = ys.fold("", |s, c| Str.concat(s, show(c)))
	(a, b)
}
expect fold_all([light, light], [Red, Blue]) == ("a lighta light", "RedBlue")

# eq by method per use
same_as = |p, q| p == q
expect {
	eqs = |a, b, c, d| (same_as(a, b), same_as(c, d))
	red : Light
	red = Red
	eqs(light, red, Red, Blue) == (True, False)
}

# three levels, and an unused result
outer = |p, q, r| {
	_ignored = show(q)
	mid = |x, y| "${show(x)}${show(y)}"
	"${mid(p, q)}/${mid(q, r)}/${mid(r, p)}"
}
expect outer(light, Red, light) == "a lightRed/Reda light/a lighta light"

# loops and vars
looped = |ps, qs| {
	var $s = ""
	for p in ps {
		for q in qs {
			$s = "${$s}${show(p)}${show(q)};"
		}
	}
	$s
}
expect (looped([light], [Red, Blue]), looped([Blue], [light])) == ("a lightRed;a lightBlue;", "Bluea light;")

# dictionaries of records with closed payload rows
