# A record or tag union a local function, a stored function or a constant
# takes prints as each use has it: the nominal type a use makes it, with its
# inspect override, or the plain record or tag union, under both lowering
# strategies (design.md "Methods On Open Rows", "Polymorphic Constants").

LocalsFollowUse :: [].{}

Shown := { id : U64 }.{
	to_inspect : Shown -> Str
	to_inspect = |_| "shown"

	foo : Shown -> Str
	foo = |_| "foo"
}

Light := [Red, Green].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

light : Light
light = Red

shown : Shown
shown = { id: 7 }

show : a -> Str
show = |a| Str.inspect(a)

apply : (Light -> Str), Light -> Str
apply = |f, x| f(x)

apply_shown : (Shown -> Str), Shown -> Str
apply_shown = |f, x| f(x)

# Local functions that capture, called at a nominal type and at a plain value.

captured_tag = |prefix| {
	go = |c| {
		_ = match c {
			Red => 1
			Green => 2
		}
		Str.concat(prefix, show(c))
	}
	l : Light
	l = Red
	(go(l), go(Green))
}

captured_var = |prefix| {
	go = |c, y| {
		_ = match c {
			Red => 1
			Green => 2
		}
		(Str.concat(prefix, show(c)), y)
	}
	l : Light
	l = Red
	(go(l, 1.U8).0, go(Green, "s").0)
}

captured_record = |prefix| {
	go = |{ id } as r| {
		_ = id
		Str.concat(prefix, show(r))
	}
	s : Shown
	s = { id: 7 }
	(go(s), go({ id: 8.U8 }))
}

captured_open = |prefix| {
	go = |r| {
		_ = r.id
		Str.concat(prefix, show(r))
	}
	s : Shown
	s = { id: 7 }
	(go(s), go({ id: 8.U8 }))
}

captured_foo = |prefix| {
	go = |r| {
		_ = r.id
		Str.concat(prefix, r.foo())
	}
	s : Shown
	s = { id: 7 }
	(go(s), go(s))
}

stored_lambda = |prefix| {
	go = |c| match c {
		Red => Str.concat(prefix, show(c))
		Green => Str.concat(prefix, show(c))
	}
	l : Light
	l = Red
	(List.map([l], go), List.map([Green], go))
}

nested = |prefix| {
	outer = |c| {
		_ = match c {
			Red => 1
			Green => 2
		}
		inner = |y| (Str.concat(prefix, show(c)), y)
		(inner(1.U8).0, inner("s").0)
	}
	l : Light
	l = Red
	(outer(l), outer(Green))
}

alias = |prefix| {
	go = |c| match c {
		Red => Str.concat(prefix, show(c))
		Green => Str.concat(prefix, show(c))
	}
	h = go
	(h(light), h(Green))
}

recursive = |prefix| {
	go = |c, n| match c {
		Red => if n == 0.U8 {
			Str.concat(prefix, show(c))
		} else {
			go(c, n - 1)
		}
		Green => if n == 0.U8 {
			Str.concat(prefix, show(c))
		} else {
			go(c, n - 1)
		}
	}
	(go(light, 2), go(Green, 2))
}

through_lambda = |prefix| {
	go = |c| match c {
		Red => Str.concat(prefix, show(c))
		Green => Str.concat(prefix, show(c))
	}
	(List.map([light], |x| go(x)), List.map([Green], |x| go(x)))
}

through_local = |prefix| {
	go = |c| match c {
		Red => Str.concat(prefix, show(c))
		Green => Str.concat(prefix, show(c))
	}
	twice = |c| Str.concat(go(c), go(c))
	(twice(light), twice(Green))
}

outer_param = |c, prefix| {
	inner = |y| {
		_ = match c {
			Red => 1
			Green => 2
		}
		(Str.concat(prefix, show(c)), y)
	}
	(inner(1.U8).0, inner("s").0)
}

listed = |prefix| {
	go = |c| match c {
		Red => [c]
		Green => [c]
	}
	(Str.concat(prefix, show(go(light))), Str.concat(prefix, show(go(Green))))
}

listed_open = |prefix| {
	go = |r| {
		_ = r.id
		[r]
	}
	(Str.concat(prefix, show(go(shown))), Str.concat(prefix, show(go({ id: 8.U8 }))))
}

returned = |prefix| {
	|c| match c {
		Red => Str.concat(prefix, show(c))
		Green => Str.concat(prefix, show(c))
	}
}

open_tag = |prefix| {
	go = |c| match c {
		Red => Str.concat(prefix, show(c))
		_ => Str.concat(prefix, show(c))
	}
	(go(light), go(Blue))
}

# Functions stored or passed where they are written.

lambda_arg = |prefix| apply(
	|c| match c {
		Red => Str.concat(prefix, show(c))
		Green => Str.concat(prefix, show(c))
	},
	light,
)

lambda_open_arg = |prefix| apply_shown(
	|r| {
		_ = r.id
		Str.concat(prefix, show(r))
	},
	shown,
)

record_field = |prefix| {
	r = {
		f: |c| match c {
			Red => Str.concat(prefix, show(c))
			Green => Str.concat(prefix, show(c))
		},
	}
	(r.f)(light)
}

destructured = |prefix| {
	(f, _g) = (
		|c| match c {
			Red => Str.concat(prefix, show(c))
			Green => Str.concat(prefix, show(c))
		},
		|n| n,
	)
	f(light)
}

# A local value is one value, so its uses share the type one makes it.

both_record = |prefix| {
	r = {
		f: |c| match c {
			Red => Str.concat(prefix, show(c))
			Green => Str.concat(prefix, show(c))
		},
	}
	((r.f)(light), (r.f)(Green))
}

made = |prefix| |c| match c {
	Red => Str.concat(prefix, show(c))
	Green => Str.concat(prefix, show(c))
}

both_made = |prefix| {
	f = made(prefix)
	(f(light), f(Green))
}

both_destructured = |prefix| {
	(f, _g) = (
		|c| match c {
			Red => Str.concat(prefix, show(c))
			Green => Str.concat(prefix, show(c))
		},
		|n| n,
	)
	(f(light), f(Green))
}

# A top-level constant is one value per type its uses give it.

plain = |c| match c {
	Red => show(c)
	Green => show(c)
}

pick = |flag| if (flag) plain else (
	|c| match c {
		Red => show(c)
		Green => "g"
	}
)

picked = pick(Bool.True)

table = { f: plain }

plain_list = [plain]

data = |c| match c {
	Red => c
	Green => c
}

datum = data(Green)

local_datum = || {
	d = data(Green)
	l : Light
	l = d
	(show(l), show(d))
}

as_light : Light -> Str
as_light = |l| show(l)

lambda_table = {
	f: |c| {
		_ = match c {
			Red => 1
			Green => 2
		}
		show(c)
	},
}

expect captured_tag("> ") == ("> a light", "> Green")

expect captured_var("> ") == ("> a light", "> Green")

expect captured_record("> ") == ("> shown", "> { id: 8 }")

expect captured_open("> ") == ("> shown", "> { id: 8 }")

expect captured_foo("> ") == ("> foo", "> foo")

expect stored_lambda("> ") == (["> a light"], ["> Green"])

expect nested("> ") == (("> a light", "> a light"), ("> Green", "> Green"))

expect alias("> ") == ("> a light", "> Green")

expect recursive("> ") == ("> a light", "> Green")

expect through_lambda("> ") == (["> a light"], ["> Green"])

expect through_local("> ") == ("> a light> a light", "> Green> Green")

expect outer_param(light, "> ") == ("> a light", "> a light")

expect outer_param(Green, "> ") == ("> Green", "> Green")

expect listed("> ") == ("> [a light]", "> [Green]")

expect listed_open("> ") == ("> [shown]", "> [{ id: 8 }]")

expect returned("> ")(light) == "> a light"

expect returned("> ")(Green) == "> Green"

expect open_tag("> ") == ("> a light", "> Blue")

expect lambda_arg("> ") == "> a light"

expect lambda_open_arg("> ") == "> shown"

expect record_field("> ") == "> a light"

expect destructured("> ") == "> a light"

expect both_record("> ") == ("> a light", "> a light")

expect both_destructured("> ") == ("> a light", "> a light")

expect both_made("> ") == ("> a light", "> a light")

expect (picked(light), picked(Green)) == ("a light", "Green")

expect ((table.f)(light), (table.f)(Green)) == ("a light", "Green")

expect List.map(plain_list, |f| f(light)) == ["a light"]

expect List.map(plain_list, |f| f(Green)) == ["Green"]

expect (as_light(datum), show(datum)) == ("a light", "Green")

expect local_datum() == ("a light", "a light")

expect (lambda_table.f)(light) == "a light"

expect (lambda_table.f)(Green) == "Green"
