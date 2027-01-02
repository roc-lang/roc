# A copy of a record's field, a value holding part of that field, or a copy of
# the whole record is another holder of the field's allocation. Each case
# below makes one, in the caller or in a function the record is passed to,
# and then takes the same field out through another name for the record and
# changes it with an operation that works in place when it holds the only
# reference. The copy must keep showing the text it was made from.

text : U64 -> Str
text = |n| {
	var $out = Str.with_capacity(n * 16)
	for i in (0.U64).until(n) {
		$out = $out.concat("word${i.to_str()} lower case, ")
	}
	$out
}

Rec : { name : Str, size : U64 }

named : U64 -> Rec
named = |n| { name: text(n), size: n }

tagged : U64 -> [Named(Rec), Anon]
tagged = |n| if n > 100 Anon else Named({ name: text(n), size: n })

pick_name : Rec, U64 -> Str
pick_name = |record, k| {
	if k == 3 {
		record.name
	} else if k > 1000 {
		a = pick_name(named(k), k - 1)
		b = pick_name(named(k + 1), k - 2)
		a.concat(b)
	} else {
		text(k)
	}
}

wrap : Rec -> { inner : Str, n : U64 }
wrap = |r| if r.size > 1000 wrap(named(r.size - 1)) else { inner: r.name, n: r.size }

keep : Rec, List(Str) -> List(Str)
keep = |r, acc| if r.size > 1000 keep(named(r.size - 1), acc) else acc.append(r.name)

keep_on : Rec -> List(Str)
keep_on = |r| if r.size > 1000 keep_on(named(r.size - 1)) else keep(r, [])

names_of : [Named(Rec), Anon] -> List(Str)
names_of = |t| match t {
	Named(r) => if r.size > 1000 names_of(Anon) else [r.name]
	Anon => []
}

Tagged : [Named(Rec), Anon]

Wrapped : [Wrap(Tagged), Bare]

Labeled : [Label(Str), Blank]

names_when : Tagged, U64 -> List(Str)
names_when = |t, k| match t {
	Named(r) => if k > 1000 names_when(Anon, k - 1) else if k > 2 [r.name] else []
	Anon => []
}

records_of : Tagged -> List(Rec)
records_of = |t| match t {
	Named(r) => if r.size > 1000 records_of(Anon) else [r]
	Anon => []
}

main! = |args| {
	n = if List.len(args) > 100 0 else 3

	a = tagged(n)
	a_kept = match a {
		Named(r) => [r.name]
		Anon => []
	}
	a_upper = match a {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("copy, other match ${a_upper}\n${Str.inspect(a_kept)}\n")

	b = tagged(n)
	b_bytes = match b {
		Named(r) => r.name.to_utf8()
		Anon => []
	}
	b_upper = match b {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("bytes, other match ${b_upper}\n${Str.inspect(b_bytes.take_first(5))}\n")

	c = tagged(n)
	c_len = match c {
		Named(r) => r.name.count_utf8_bytes()
		Anon => 0
	}
	c_kept = match c {
		Named(r) => [r.name]
		Anon => []
	}
	c_upper = match c {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("copy, third match ${c_len.to_str()} ${c_upper}\n${Str.inspect(c_kept)}\n")

	d = tagged(n)
	d_kept = match d {
		Named(r) => [r]
		Anon => []
	}
	d_upper = match d {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("record copy ${d_upper}\n${Str.inspect(d_kept)}\n")

	e = named(n)
	e_kept = pick_name(e, n)
	e_upper = e.name.with_ascii_uppercased()
	echo!("callee returns field ${e_upper}\n${e_kept}\n")

	f = named(n)
	f_kept = wrap(f)
	f_upper = f.name.with_ascii_uppercased()
	echo!("callee stores field ${f_upper}\n${f_kept.inner}\n")

	g = named(n)
	g_kept = keep_on(g)
	g_upper = g.name.with_ascii_uppercased()
	echo!("callee passes on ${g_upper}\n${Str.inspect(g_kept)}\n")

	h = tagged(n)
	h_kept = names_of(h)
	h_upper = match h {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("callee matches ${h_upper}\n${Str.inspect(h_kept)}\n")

	var $kept = []
	var $out = []
	for i in (0.U64).until(n + 1) {
		t = tagged(i + 2)
		if i % 2 == 0 {
			$kept = match t {
				Named(r) => $kept.append(r.name)
				Anon => $kept
			}
		} else {
			$out = match t {
				Named(r) => $out.append(r.name.with_ascii_uppercased())
				Anon => $out
			}
		}
	}
	echo!("either per round ${Str.inspect($kept.len())} ${Str.inspect($out.len())}\n${Str.inspect($kept.first())}\n${Str.inspect($out.first())}\n")

	p = tagged(n)
	p_kept = match p {
		Named(r) => if n > 2 [r.name] else []
		Anon => []
	}
	p_upper = match p {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("copy in a branch ${p_upper}\n${Str.inspect(p_kept)}\n")

	var $q = tagged(n)
	var $q_kept = []
	for _ in (0.U64).until(n) {
		$q = match $q {
			Named(r) => {
				$q_kept = $q_kept.append(r.name)
				Named(r)
			}
			Anon => Anon
		}
	}
	q_upper = match $q {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("copy per round, same record ${q_upper}\n${Str.inspect($q_kept)}\n")

	s = named(n)
	s_tagged : Tagged
	s_tagged = if n > 100 Anon else Named(s)
	s_kept = s.name
	s_upper = match s_tagged {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("record wrapped and still read ${s_upper}\n${s_kept}\n")

	u = tagged(n)
	u_kept = names_when(u, n)
	u_upper = match u {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("callee copies in a branch ${u_upper}\n${Str.inspect(u_kept)}\n")

	v = tagged(n)
	v_kept = records_of(v)
	v_upper = match v {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("callee keeps the record ${v_upper}\n${Str.inspect(v_kept)}\n")

	w_text = text(n)
	w_kept = [w_text]
	w_inner : Tagged
	w_inner = Named({ name: w_text, size: n })
	w : Wrapped
	w = if n > 100 Bare else Wrap(w_inner)
	w_upper = match w {
		Wrap(Named(r)) => r.name.with_ascii_uppercased()
		_ => ""
	}
	echo!("shared text in a union in a union ${w_upper}\n${Str.inspect(w_kept)}\n")

	x = tagged(n)
	x_kept = match x {
		Named(r) => [r.name]
		Anon => []
	}
	x_outer : Wrapped
	x_outer = if n > 100 Bare else Wrap(x)
	x_upper = match x_outer {
		Wrap(Named(r)) => r.name.with_ascii_uppercased()
		_ => ""
	}
	echo!("copy, then wrapped again ${x_upper}\n${Str.inspect(x_kept)}\n")

	y = tagged(n)
	y_parts = match y {
		Named(r) => r.name.split_on(",")
		Anon => []
	}
	y_upper = match y {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("parts, other match ${y_upper}\n${Str.inspect(y_parts)}\n")

	z : Labeled
	z = if n > 100 Blank else Label(text(n))
	z_kept = match z {
		Label(t) => [t]
		Blank => []
	}
	z_upper = match z {
		Label(t) => t.with_ascii_uppercased()
		Blank => ""
	}
	echo!("copy of a union's only field ${z_upper}\n${Str.inspect(z_kept)}\n")

	aa = named(n)
	aa_name = aa.name
	aa_tagged : Tagged
	aa_tagged = if n > 100 Anon else Named(aa)
	aa_upper = match aa_tagged {
		Named(r) => r.name.with_ascii_uppercased()
		Anon => ""
	}
	echo!("field read before the wrap ${aa_upper}\n${aa_name.count_utf8_bytes().to_str()} ${aa_name}\n")
	Ok({})
}
