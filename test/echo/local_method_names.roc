# A method of a type declared in a function body can run outside that function,
# so a local name it reads for a function or a constant stands for what the
# name was given, whichever way the name was declared.

is_zero = |n| if (n == 0) "zero" else "more"

shown = |v| Str.inspect(v)

text_of : a -> Str where [a.to_str : a -> Str]
text_of = |v| v.to_str()

limit = 5.U8

limits = [5, 6]

pair = (|s| s.concat("!"), 1)

# A name for a function, and a name for that name.
function_name = |x| {
	direct = is_zero
	chained = direct
	Local := [L].{
		one = |_l| direct(0)
		two = |_l| chained(7)
	}
	{ local: Local.L, text: chained(x) }
}

# Names for constants.
constant_names = |x| {
	n = limit
	ns = limits
	p = pair
	Local := [L].{
		number = |_l| n.to_str()
		count = |_l| ns.len().to_str()
		call = |_l| {
			(f, _) = p
			f("a")
		}
	}
	{ local: Local.L, x }
}

# The name's annotation holds in the method too: `0` is a `U8`, not a `Dec`.
annotated_name = |x| {
	narrow : U8 -> Str
	narrow = shown
	renamed = narrow
	any : b -> Str where [b.to_str : b -> Str]
	any = text_of
	Local := [L].{
		narrowed = |_l| "${narrow(0)} ${renamed(1)} ${shown(2)}"
		given = |_l, v| any(v)
	}
	{ local: Local.L, text: any(x) }
}

# The annotation names the enclosing function's type variable.
enclosing_variable : a -> { local : Str, text : Str } where [a.to_str : a -> Str]
enclosing_variable = |x| {
	same : a -> Str
	same = text_of
	Local := [L].{
		go = |_l, v| same(v)
	}
	{ local: Local.L.go(x), text: same(x) }
}

# The method reaches the name through a local function, and names a local
# function of its own.
through_functions = |x| {
	again = is_zero
	call = |y| again(y)
	exclaim = |s| Str.concat(s, "!")
	louder = exclaim
	Local := [L].{
		reached = |_l| call(0)
		inner = |_l| {
			own = louder
			(|t| own(t))("a")
		}
	}
	{ local: Local.L, text: louder(call(x)) }
}

# Names declared in the type's own block, before and after their uses.
associated_names = |x| {
	Local := [L].{
		early = |_l| "${later(0)} ${Local.shown_as(3)}"
		later = is_zero
		shown_as : U8 -> Str
		shown_as = shown
		named_method = plain
		plain = |l| l.text()
		text = |_l| "text"
		calls_named = |l| named_method(l)
		bound = |_l| maximum.to_str()
		maximum = limit
	}
	{ local: Local.L, x }
}

# A name for a definition of the same recursive group.
turns = |n| {
	again = relay
	Local := [L].{
		go = |_l| again(0).text
	}
	{ local: Local.L, text: if (n == 0) "done" else Local.L.go() }
}

relay = |n| turns(n)

main! = |_| {
	first = function_name(0.U8)
	echo!("${first.local.one()} ${first.local.two()} ${first.text}\n")

	second = constant_names(1.U8)
	echo!("${second.local.number()} ${second.local.count()} ${second.local.call()}\n")

	third = annotated_name(9.U8)
	echo!("${third.local.narrowed()} ${third.local.given(2.5)} ${third.text}\n")

	fourth = enclosing_variable(8.I64)
	echo!("${fourth.local} ${fourth.text}\n")

	fifth = through_functions(3.U8)
	echo!("${fifth.local.reached()} ${fifth.local.inner()} ${fifth.text}\n")

	sixth = associated_names(4.U8).local
	echo!("${sixth.early()} ${sixth.calls_named()} ${sixth.named_method()} ${sixth.bound()}\n")

	seventh = turns(1.U8)
	echo!("${seventh.text} ${seventh.local.go()}\n")

	Ok({})
}
