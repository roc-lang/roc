# Two tag unions of one shape, each closed by an exhaustive match, are two
# types: a use can make each of them a different nominal type, or only one of
# them (design.md "Uncommitted Tag Tails").

TwoUnionsFollowUse :: [].{}

Light := [Red, Green].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

Lamp := [Red, Green].{
	to_inspect : Lamp -> Str
	to_inspect = |_| "a lamp"
}

light : Light
light = Red

lamp : Lamp
lamp = Green

show : a -> Str
show = |a| Str.inspect(a)

two = |a, b| {
	_ = match a {
		Red => 1
		Green => 2
	}
	_ = match b {
		Red => 1
		Green => 2
	}
	Str.concat(show(a), show(b))
}

two_direct = |a, b| {
	x = match a {
		Red => Str.inspect(a)
		Green => Str.inspect(a)
	}
	y = match b {
		Red => Str.inspect(b)
		Green => Str.inspect(b)
	}
	Str.concat(x, y)
}

local = |prefix| {
	go = |c| match c {
		Red => Str.concat(prefix, show(c))
		Green => Str.concat(prefix, show(c))
	}
	(go(light), go(Green), go(lamp))
}

code = |c| match c {
	Red => 1.U8
	Green => 2
}

records = |r| {
	_ = code(r.a)
	_ = code(r.b)
	_ = match r.a {
		Red => 1
		Green => 2
	}
	_ = match r.b {
		Red => 1
		Green => 2
	}
	Str.concat(Str.inspect(r.a), Str.inspect(r.b))
}

lists = |xs, ys| {
	_ = List.map(
		xs,
		|x| match x {
			Red => 1.U8
			Green => 2
		},
	)
	_ = List.map(
		ys,
		|y| match y {
			Red => 1.U8
			Green => 2
		},
	)
	Str.concat(Str.inspect(xs), Str.inspect(ys))
}

make_pair = |a, b| {
	_ = match a {
		Red => 1
		Green => 2
	}
	_ = match b {
		Red => 1
		Green => 2
	}
	(a, b)
}

swap = |a, b| {
	(x, y) = make_pair(a, b)
	(y, x)
}

holder = {
	pair: |a, b| {
		_ = match a {
			Red => 1
			Green => 2
		}
		_ = match b {
			Red => 1
			Green => 2
		}
		{ a, b }
	},
}

Box2 := { n : U8 }.{
	both = |self, a, b| {
		_ = match a {
			Red => 1
			Green => 2
		}
		_ = match b {
			Red => 1
			Green => 2
		}
		"${Str.inspect(self.n)} ${Str.inspect(a)} ${Str.inspect(b)}"
	}
}

box2 : Box2
box2 = { n: 3 }

rec = |n, a, b| {
	_ = match a {
		Red => 1
		Green => 2
	}
	_ = match b {
		Red => 1
		Green => 2
	}
	if (n == 0.U8) Str.concat(Str.inspect(a), Str.inspect(b)) else rec(n - 1, a, b)
}

fold_two = |a, b| [1.U8, 2].fold("", |acc, _| "${acc}${Str.inspect(make_pair(a, b))}")

expect records({ a: light, b: lamp }) == "a lighta lamp"

expect records({ a: light, b: Green }) == "a lightGreen"

expect lists([light], [lamp]) == "[a light][a lamp]"

expect lists([Red], [lamp]) == "[Red][a lamp]"

expect Str.inspect(make_pair(light, lamp)) == "(a light, a lamp)"

expect Str.inspect(swap(light, Green)) == "(Green, a light)"

expect Str.inspect(swap(light, lamp)) == "(a lamp, a light)"

expect Str.inspect((holder.pair)(light, lamp)) == "{ a: a light, b: a lamp }"

expect Str.inspect((holder.pair)(Red, lamp)) == "{ a: Red, b: a lamp }"

expect box2.both(light, lamp) == "3 a light a lamp"

expect box2.both(Red, light) == "3 Red a light"

expect rec(2, light, lamp) == "a lighta lamp"

expect rec(2, light, Green) == "a lightGreen"

expect fold_two(light, lamp) == "(a light, a lamp)(a light, a lamp)"

expect fold_two(Green, light) == "(Green, a light)(Green, a light)"

expect two(light, lamp) == "a lighta lamp"

expect two(light, Green) == "a lightGreen"

expect two(Red, lamp) == "Reda lamp"

expect two_direct(Red, lamp) == "Reda lamp"

expect two_direct(light, Green) == "a lightGreen"

expect local("> ") == ("> a light", "> Green", "> a lamp")
