# repro for https://github.com/roc-lang/roc/issues/13702
#
# Every helper gets a record of which it reads only some fields, after other
# fields were updated. Whatever the compiler stores in the fields nothing
# reads, each result is what the whole records give, at run time and in a
# constant.
Rec : { a : List(U64), b : List(U64), t : Str, c : [None, Some(List(U64))], n : U64 }

Outer : { rec : Rec, n : U64 }

list : U64 -> List(U64)
list = |n| [n, n + 1, n + 2]

# Recursive, so they stay calls. Each reads only part of its record.
push : Rec, U64 -> List(U64)
push = |r, k| if (k == 0) r.a.append(r.n) else push(r, k - 1)

count : Rec, U64 -> U64
count = |r, k| if (k == 0) r.b.len() + r.n else count(r, k - 1)

text : Rec, U64 -> Str
text = |r, k| if (k == 0) r.t.concat("!") else text(r, k - 1)

even : Outer, U64 -> U64
even = |o, k| if (k == 0) o.n else odd(o.rec, k - 1)

odd : Rec, U64 -> U64
odd = |r, k| if (k == 0) r.b.len() else even({ rec: r, n: k }, k - 1)

size : List(U64), U64 -> U64
size = |l, k| if (k == 0) l.len() else size(l, k - 1)

# Every helper gets the record after some of its lists were updated.
step : Outer, U64 -> Outer
step = |o, k| if (k == 0) o else {
	r = o.rec
	b = r.b.append(k)
	n = count({ ..r, n: k }, 1)
	a = push({ ..r, b, n: n }, 1)
	b2 = b.append(even({ rec: { ..r, b }, n: k }, 3))
	t = text({ ..r, a, b: b2 }, 1)
	c = match r.c {
		None => Some([k])
		Some(l) => if (k == 2) None else Some(l.append(size(b2, 1)))
	}
	step({ rec: { a, b: b2, t, c, n }, n: o.n + size(r.b, 1) }, k - 1)
}

answer : U64 -> Str
answer = |n| {
	rec = { a: list(n), b: list(n + 10), t: "a string that is stored on the heap", c: None, n }
	Str.inspect(step({ rec, n }, 5))
}

constant : Str
constant = answer(0)

main! = |args| {
	n = args.len() * 0
	echo!("${answer(n)} ${if (answer(n) == constant) "same" else constant}")
	Ok({})
}
