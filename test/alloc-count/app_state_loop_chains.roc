app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# State passed through short chains of helpers that take it apart, put it back
# together, and may fail, in combinations a generator found. Every case adds to
# lists its state holds and reports the allocations its rounds made, then a
# number computed from every item of every list the state holds at the end.

fresh : U64 -> List(U64)
fresh = |n| List.with_capacity(32).append(n).append(n + 1)

sum : List(U64) -> U64
sum = |xs| List.fold(xs, 0, |acc, x| (acc * 3 + x) % 1000003)

a_case! : { w : { w : { a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, o : U64 }, o : U64 } => Str
a_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		{ w: v16, .. } = $s
		n23 = match a_t17(v16.w, v16.o, 1) {
			Ok(w22) => { ..$s, w: { ..v16, w: { ..v16.w, a: { ..v16.w.a, b: w22 } } } }
			Err(_) => $s
		}
		$s = n23
		{ w: v24, .. } = $s
		n31 = match a_t25(v24.w, v24.o, 1) {
			Ok(w30) => { ..$s, w: { ..$s.w, w: { ..$s.w.w, b: w30 } } }
			Err(_) => $s
		}
		$s = n31
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.w.w.a.b) + sum($s.w.w.a.c) + sum($s.w.w.b) + sum($s.w.w.c)
	"a ${allocs.to_str()}/${check.to_str()}"
}

AStep3 := [AStep3((U64 -> AStep3)), ADone3({ w : { a : U64, b : [Has(List(U64)), Gone], c : U64, d : { a : List(U64), b : { a : List(U64), b : List(U64), c : List(U64) }, c : U64 } }, o : U64 })]

a_t25 : { a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, U64, U64 -> Try(List(U64), [Full, Bad(U64)])
a_t25 = |xw, xo, k| {
	x = { w: xw, o: xo }
	if (k % 2 == 0) a_t26(x, k) else a_t29(x.w, x.o, k)
}

a_t29 : { a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, U64, U64 -> Try(List(U64), [Full, Bad(U64)])
a_t29 = |xw, _xo, k| if (k > 1000) Err(Full) else Ok(xw.b.append(k))

a_t26 : { w : { a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, o : U64 }, U64 -> Try(List(U64), [Full, Bad(U64)])
a_t26 = |x, k| if (k % 2 == 0) a_t27(x, k) else a_t28(x.w, x.o, k)

a_t28 : { a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, U64, U64 -> Try(List(U64), [Full, Bad(U64)])
a_t28 = |xw, _xo, k| if (List.len(xw.b) > 900) Err(Bad(7)) else if (k > 1000) Err(Full) else Ok(xw.b.append(k))

a_t27 : { w : { a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, o : U64 }, U64 -> Try(List(U64), [Full, Bad(U64)])
a_t27 = |x, k| if (k > 1000) Err(Bad(7)) else if (k == 999) a_t27(x, k + 1) else Ok(x.w.b.append(k))

a_t17 : { a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, U64, U64 -> Try(List(U64), [Full])
a_t17 = |xw, _xo, k| {
	w21 = a_t18(xw.a, xw.b, xw.c, k)?
	Ok(w21.a.b)
}

a_t18 : { a : U64, b : List(U64), c : List(U64) }, List(U64), List(U64), U64 -> Try({ a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, [Full])
a_t18 = |xa, xb, xc, k| match a_t19({ a: xa, b: xb, c: xc }, k) {
	Ok(w20) => Ok(w20)
	Err(_) => Err(Full)
}

a_t19 : { a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, U64 -> Try({ a : { a : U64, b : List(U64), c : List(U64) }, b : List(U64), c : List(U64) }, [Full])
a_t19 = |x, k| if (k > 1000) Err(Full) else if (k == 999) a_t19(x, k + 1) else Ok({ ..x, a: { ..x.a, b: x.a.b.append(k) } })

b_case! : { w : { w : { a : U64, b : U64, c : [Has(List(U64)), Gone] }, o : List(U64) } } => Str
b_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		{ w: v21, .. } = $s.w
		n31 = match b_t22(v21, 1) {
			Ok(w30) => { ..$s, w: { ..$s.w, w: { ..v21, c: Has(w30) } } }
			Err(_) => $s
		}
		$s = n31
	}
	allocs = Host.alloc_count!() - before
	check = (
		match $s.w.w.c {
			Has(v32) => sum(v32)
			Gone => crash "gone"
		}
	) + sum($s.w.o)
	"b ${allocs.to_str()}/${check.to_str()}"
}

b_t22 : { a : U64, b : U64, c : [Has(List(U64)), Gone] }, U64 -> Try(List(U64), {})
b_t22 = |x, k| {
	w28 = b_t23(x.a, x.b, x.c, k)?
	Ok((
		match w28.c {
			Has(v29) => v29
			Gone => crash "gone"
		}
	))
}

b_t23 : U64, U64, [Has(List(U64)), Gone], U64 -> Try({ a : U64, b : U64, c : [Has(List(U64)), Gone] }, {})
b_t23 = |xa, xb, xc, k| if (k == 998) b_t23(xa, xb, xc, k + 1) else b_t24(xa, xb, xc, k)

b_t24 : U64, U64, [Has(List(U64)), Gone], U64 -> Try({ a : U64, b : U64, c : [Has(List(U64)), Gone] }, {})
b_t24 = |xa, xb, xc, k| {
	x = { a: xa, b: xb, c: xc }
	match b_t25(x.a, x.b, x.c, k) {
		Ok(w27) => Ok({ ..x, c: Has(w27) })
		Err(_) => Err({})
	}
}

b_t25 : U64, U64, [Has(List(U64)), Gone], U64 -> Try(List(U64), {})
b_t25 = |_xa, _xb, xc, k| if (k > 1000) Err({}) else Ok((
	match xc {
		Has(v26) => v26.append(k)
		Gone => crash "gone"
	}
))

c_case! : { w : { w : { a : U64, b : List(U64), c : List(U64) }, o : List(U64) } } => Str
c_case! = |s0| {
	t = if (List.len(s0.w.w.b) > 900) Empty(3) else Full(s0)
	before = Host.alloc_count!()
	r = c_f23(t, 3)
	allocs = Host.alloc_count!() - before
	check = match r {
		Full(s) => sum(s.w.w.b) + sum(s.w.w.c) + sum(s.w.o)
		Empty(e) => e
	}
	"c ${allocs.to_str()}/${check.to_str()}"
}

c_f23 : [Full({ w : { w : { a : U64, b : List(U64), c : List(U64) }, o : List(U64) } }), Empty(U64)], U64 -> [Full({ w : { w : { a : U64, b : List(U64), c : List(U64) }, o : List(U64) } }), Empty(U64)]
c_f23 = |t, k| if (k == 0) t else match t {
	Full(s) => {
		v24 = s.w
		q25 = p27(v24, 1)
		a28 = u29((if (List.len(v24.o) > 900) Nope else Wrap(v24, 1)), 1)
		q30 = c_r31(v24, 1)
		a28x = if (q25 + q30 > 1000000000) [] else a28
		c_f23(Full({ ..s, w: { ..v24, o: a28x } }), k - 1)
	}
	Empty(e) => c_f23(Empty(e + 1), k - 1)
}

c_r31 : { w : { a : U64, b : List(U64), c : List(U64) }, o : List(U64) }, U64 -> U64
c_r31 = |x, k| if (k == 0) List.len(x.w.b) else c_r31(x, k - 1)

u29 : [Wrap({ w : { a : U64, b : List(U64), c : List(U64) }, o : List(U64) }, U64), Nope], U64 -> List(U64)
u29 = |w, k| match w {
	Wrap(x, _) => if (k == 0) x.o.append(k + 7) else u29(w, k - 1)
	Nope => []
}

p27 : { w : { a : U64, b : List(U64), c : List(U64) }, o : List(U64) }, U64 -> U64
p27 = |x, k| if (k == 0) c_r26(x.w, 1) else p27(x, k - 1)

c_r26 : { a : U64, b : List(U64), c : List(U64) }, U64 -> U64
c_r26 = |x, k| if (k == 0) sum(x.c) else c_r26(x, k - 1)

d_case! : { w : { a : List(U64), b : U64, c : U64, d : List(U64) }, o : U64 } => Str
d_case! = |s0| {
	t = if (List.len(s0.w.a) > 900) Empty(3) else Full(s0)
	before = Host.alloc_count!()
	r = d_f8(t, 3)
	allocs = Host.alloc_count!() - before
	check = match r {
		Full(s) => sum(s.w.a) + sum(s.w.d)
		Empty(e) => e
	}
	"d ${allocs.to_str()}/${check.to_str()}"
}

DStep1 := [DStep1((U64 -> DStep1)), DDone1({ w : { w : { a : { a : List(U64), b : U64, c : U64 }, b : List(U64), c : List(U64) } } })]

DStep3 := [DStep3((U64 -> DStep3)), DDone3({ a : { a : U64, b : { a : U64, b : List(U64), c : List(U64) }, c : List(U64) }, b : U64 })]

d_f8 : [Full({ w : { a : List(U64), b : U64, c : U64, d : List(U64) }, o : U64 }), Empty(U64)], U64 -> [Full({ w : { a : List(U64), b : U64, c : U64, d : List(U64) }, o : U64 }), Empty(U64)]
d_f8 = |t, k| if (k == 0) t else match t {
	Full(s) => {
		q10 = d_r11(s.w, 1)
		a12 = u13(Wrap(s.w, 1), 1)
		q14 = d_r15(s.w, 1)
		a12x = if (q10 + q14 > 1000000000) [] else a12
		d_f8(Full({ ..s, w: { a: a12x, b: s.w.b, c: s.w.c, d: s.w.d } }), k - 1)
	}
	Empty(e) => d_f8(Empty(e + 1), k - 1)
}

d_r15 : { a : List(U64), b : U64, c : U64, d : List(U64) }, U64 -> U64
d_r15 = |x, k| if (k == 0) List.len(x.d) else d_r15(x, k - 1)

u13 : [Wrap({ a : List(U64), b : U64, c : U64, d : List(U64) }, U64), Nope], U64 -> List(U64)
u13 = |w, k| match w {
	Wrap(x, _) => if (k == 0) x.a.append(k + 7) else u13(w, k - 1)
	Nope => []
}

d_r11 : { a : List(U64), b : U64, c : U64, d : List(U64) }, U64 -> U64
d_r11 = |x, k| if (k == 0) List.len(x.a) else d_r11(x, k - 1)

e_case! : { w : { w : { a : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, b : U64, c : List(U64), d : List(U64) } }, o : List(U64) } => Str
e_case! = |s0| {
	var $kids = [e_f1(s0)]
	before = Host.alloc_count!()
	for i in [4, 5, 6] {
		{ list, prev } = $kids.replace(0, e_f1p()) ?? crash "kid"
		$kids = match prev {
			EStep0.EStep0(call) => list.set(0, call(i)) ?? crash "kid"
			EStep0.EDone0(_) => list
		}
	}
	allocs = Host.alloc_count!() - before
	s = match $kids.get(0) ?? crash "kid" {
		EStep0.EStep0(call) => match call(99) {
			EStep0.EDone0(d) => d
			EStep0.EStep0(_) => crash "step"
		}
		EStep0.EDone0(d) => d
	}
	check = (
		match s.w.w.a.a {
			Has(v19) => sum(v19)
			Gone => crash "gone"
		}
	) + (
		match s.w.w.a.b {
			Has(v20) => sum(v20)
			Gone => crash "gone"
		}
	) + sum(s.w.w.a.c) + sum(s.w.w.c) + sum(s.w.w.d) + sum(s.o)
	"e ${allocs.to_str()}/${check.to_str()}"
}

EStep0 := [EStep0((U64 -> EStep0)), EDone0({ w : { w : { a : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, b : U64, c : List(U64), d : List(U64) } }, o : List(U64) })]

EStep2 := [EStep2((U64 -> EStep2)), EDone2({ w : { a : List(U64), b : List(U64), c : { a : List(U64), b : List(U64) }, d : List(U64) }, o : U64 })]

e_f1p : () -> EStep0
e_f1p = || EStep0.EStep0(|_| e_f1p())

e_f1 : { w : { w : { a : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, b : U64, c : List(U64), d : List(U64) } }, o : List(U64) } -> EStep0
e_f1 = |s0| {
	held = s0
	EStep0.EStep0(
		|i| if i > 90 {
			EStep0.EDone0(held)
		} else {
			v2 = held.w.w
			n18 = match e_t3(v2.a, v2.b, v2.c, v2.d, (1 + i - i)) {
				Ok(w17) => { ..held, w: { ..held.w, w: { ..v2, a: { ..v2.a, b: Has(w17) } } } }
				Err(_) => held
			}
			e_f1(n18)
		},
	)
}

e_t3 : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, U64, List(U64), List(U64), U64 -> Try(List(U64), {})
e_t3 = |xa, xb, xc, xd, k| if (k % 2 == 0) e_t4({ a: xa, b: xb, c: xc, d: xd }, k) else e_t12(xa, xb, xc, xd, k)

e_t12 : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, U64, List(U64), List(U64), U64 -> Try(List(U64), {})
e_t12 = |xa, xb, xc, xd, k| match e_t13(xa, xb, xc, xd, k) {
	Ok(y) => Ok(y)
	Err(_) => e_t15({ a: xa, b: xb, c: xc, d: xd }, k + 1)
}

e_t15 : { a : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, b : U64, c : List(U64), d : List(U64) }, U64 -> Try(List(U64), {})
e_t15 = |x, k| if (k > 1000) Err({}) else if (k == 999) e_t15(x, k + 1) else Ok((
	match x.a.b {
		Has(v16) => v16.append(k)
		Gone => crash "gone"
	}
))

e_t13 : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, U64, List(U64), List(U64), U64 -> Try(List(U64), {})
e_t13 = |xa, xb, xc, xd, k| {
	x = { a: xa, b: xb, c: xc, d: xd }
	if (k > 1000) Err({}) else if (k == 999) e_t13(x.a, x.b, x.c, x.d, k + 1) else Ok((
		match x.a.b {
			Has(v14) => v14.append(k)
			Gone => crash "gone"
		}
	))
}

e_t4 : { a : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, b : U64, c : List(U64), d : List(U64) }, U64 -> Try(List(U64), {})
e_t4 = |x, k| if (k == 998) e_t4(x, k + 1) else if (k % 2 == 0) e_t5(x.a, x.b, x.c, x.d, k) else e_t10(x, k)

e_t10 : { a : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, b : U64, c : List(U64), d : List(U64) }, U64 -> Try(List(U64), {})
e_t10 = |x, k| if (k > 1000) Err({}) else if (k == 999) e_t10(x, k + 1) else Ok((
	match x.a.b {
		Has(v11) => v11.append(k)
		Gone => crash "gone"
	}
))

e_t5 : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, U64, List(U64), List(U64), U64 -> Try(List(U64), {})
e_t5 = |xa, xb, xc, xd, k| match e_t6(xa, xb, xc, xd, k) {
	Ok(w8) => Ok((
		match w8.a.b {
			Has(v9) => v9
			Gone => crash "gone"
		}
	))
	Err(_) => Err({})
}

e_t6 : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, U64, List(U64), List(U64), U64 -> Try({ a : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone], c : List(U64) }, b : U64, c : List(U64), d : List(U64) }, {})
e_t6 = |xa, xb, xc, xd, k| if (k > 1000) Err({}) else if (k == 999) e_t6(xa, xb, xc, xd, k + 1) else Ok({
	..{ a: xa, b: xb, c: xc, d: xd },
	a: {
		..xa,
		b: Has((
			match xa.b {
				Has(v7) => v7.append(k)
				Gone => crash "gone"
			}
		)),
	},
})

f_case! : { w : { a : List(U64), b : List(U64), c : [Has(List(U64)), Gone], d : List(U64) }, o : U64 } => Str
f_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		{ w: v12, .. } = $s
		q13 = f_r14(v12, 1)
		n24 = match f_t15(v12, (if (q13 > 1000000000) 2000 else 1)) {
			Ok(w23) => { ..$s, w: { ..$s.w, c: Has(w23) } }
			Err(_) => $s
		}
		$s = n24
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.w.a) + sum($s.w.b) + (
		match $s.w.c {
			Has(v25) => sum(v25)
			Gone => crash "gone"
		}
	) + sum($s.w.d)
	"f ${allocs.to_str()}/${check.to_str()}"
}

FStep2 := [FStep2((U64 -> FStep2)), FDone2({ a : List(U64), b : List(U64) })]

f_t15 : { a : List(U64), b : List(U64), c : [Has(List(U64)), Gone], d : List(U64) }, U64 -> Try(List(U64), [Full])
f_t15 = |x, k| if (k == 998) f_t15(x, k + 1) else {
	w22 = f_t16(x, k)?
	Ok(w22)
}

f_t16 : { a : List(U64), b : List(U64), c : [Has(List(U64)), Gone], d : List(U64) }, U64 -> Try(List(U64), [Full])
f_t16 = |x, k| match f_t17(x, k) {
	Ok(y) => Ok(y)
	Err(_) => f_t20(x.a, x.b, x.c, x.d, k + 1)
}

f_t20 : List(U64), List(U64), [Has(List(U64)), Gone], List(U64), U64 -> Try(List(U64), [Full])
f_t20 = |xa, xb, xc, xd, k| {
	x = { a: xa, b: xb, c: xc, d: xd }
	if (k > 1000) Err(Full) else if (k == 999) f_t20(x.a, x.b, x.c, x.d, k + 1) else Ok((
		match x.c {
			Has(v21) => v21.append(k)
			Gone => crash "gone"
		}
	))
}

f_t17 : { a : List(U64), b : List(U64), c : [Has(List(U64)), Gone], d : List(U64) }, U64 -> Try(List(U64), [Msg(Str)])
f_t17 = |x, k| if (
	(
		match x.c {
			Has(v19) => List.len(v19)
			Gone => crash "gone"
		}
	) > 900
) Err(Msg("a message long enough to be on the heap")) else if (k > 1000) Err(Msg("a message long enough to be on the heap")) else Ok((
	match x.c {
		Has(v18) => v18.append(k)
		Gone => crash "gone"
	}
))

f_r14 : { a : List(U64), b : List(U64), c : [Has(List(U64)), Gone], d : List(U64) }, U64 -> U64
f_r14 = |x, k| if (k == 0) List.len(x.b) else f_r14(x, k - 1)

g_case! : { a : List(U64), b : { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, c : List(U64) } => Str
g_case! = |s0| {
	t = if (List.len(s0.a) > 900) Empty(3) else Full(s0)
	before = Host.alloc_count!()
	r = g_f29(t, 3)
	allocs = Host.alloc_count!() - before
	check = match r {
		Full(s) => sum(s.a) + sum(s.b.a.b) + sum(s.b.b) + (
			match s.b.c {
				Has(v44) => sum(v44)
				Gone => crash "gone"
			}
		) + sum(s.c)
		Empty(e) => e
	}
	"g ${allocs.to_str()}/${check.to_str()}"
}

GStep0 := [GStep0((U64 -> GStep0)), GDone0({ w : { w : { a : List(U64), b : List(U64), c : List(U64) } } })]

g_f29 : [Full({ a : List(U64), b : { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, c : List(U64) }), Empty(U64)], U64 -> [Full({ a : List(U64), b : { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, c : List(U64) }), Empty(U64)]
g_f29 = |t, k| if (k == 0) t else match t {
	Full(s) => {
		q31 = g_r32(s, 1)
		n43 = match g_t33(s, (if (q31 > 1000000000) 2000 else 1)) {
			Ok(w42) => { ..s, b: { ..s.b, a: { ..s.b.a, b: w42 } } }
			Err(_) => s
		}
		g_f29(Full(n43), k - 1)
	}
	Empty(e) => g_f29(Empty(e + 1), k - 1)
}

g_t33 : { a : List(U64), b : { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, c : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
g_t33 = |x, k| match g_t34(x, k) {
	Ok(y) => Ok(y)
	Err(_) => g_t39(x.a, x.b, x.c, k + 990)
}

g_t39 : List(U64), { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, List(U64), U64 -> Try(List(U64), [Full, Bad(U64)])
g_t39 = |xa, xb, xc, k| {
	x = { a: xa, b: xb, c: xc }
	{
		w41 = g_t40(x.a, x.b, x.c, k)?
		Ok(w41)
	}
}

g_t40 : List(U64), { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, List(U64), U64 -> Try(List(U64), [Full, Bad(U64)])
g_t40 = |xa, xb, xc, k| if (k > 1000) Err(Bad(7)) else if (k == 999) g_t40(xa, xb, xc, k + 1) else Ok(xb.a.b.append(k))

g_t34 : { a : List(U64), b : { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, c : List(U64) }, U64 -> Try(List(U64), [Full])
g_t34 = |x, k| if (k % 2 == 0) g_t35(x.a, x.b, x.c, k) else g_t38(x.a, x.b, x.c, k)

g_t38 : List(U64), { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, List(U64), U64 -> Try(List(U64), [Full])
g_t38 = |xa, xb, xc, k| {
	x = { a: xa, b: xb, c: xc }
	if (k > 1000) Err(Full) else if (k == 999) g_t38(x.a, x.b, x.c, k + 1) else Ok(x.b.a.b.append(k))
}

g_t35 : List(U64), { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, List(U64), U64 -> Try(List(U64), [Full])
g_t35 = |_xa, xb, _xc, k| match g_t36(xb, k) {
	Ok(w37) => Ok(w37.a.b)
	Err(_) => Err(Full)
}

g_t36 : { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, U64 -> Try({ a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, [Full])
g_t36 = |x, k| if (k > 1000) Err(Full) else if (k == 999) g_t36(x, k + 1) else Ok({ ..x, a: { ..x.a, b: x.a.b.append(k) } })

g_r32 : { a : List(U64), b : { a : { a : U64, b : List(U64), c : U64 }, b : List(U64), c : [Has(List(U64)), Gone] }, c : List(U64) }, U64 -> U64
g_r32 = |x, k| if (k == 0) List.len(x.b.b) else g_r32(x, k - 1)

h_case! : { w : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone] } } => Str
h_case! = |s0| {
	before = Host.alloc_count!()
	s = h_f1(s0, 3)
	allocs = Host.alloc_count!() - before
	check = (
		match s.w.a {
			Has(v14) => sum(v14)
			Gone => crash "gone"
		}
	) + (
		match s.w.b {
			Has(v15) => sum(v15)
			Gone => crash "gone"
		}
	)
	"h ${allocs.to_str()}/${check.to_str()}"
}

h_f1 : { w : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone] } }, U64 -> { w : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone] } }
h_f1 = |s, k| {
	if k == 0 {
		s
	} else {
		v2 = s.w
		q3 = h_r4(v2, 1)
		n13 = match h_t6(v2.a, v2.b, (if (q3 > 1000000000) 2000 else 1)) {
			Ok(w12) => { ..s, w: w12 }
			Err(_) => s
		}
		h_f1(n13, k - 1)
	}
}

h_t6 : [Has(List(U64)), Gone], [Has(List(U64)), Gone], U64 -> Try({ a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone] }, [Msg(Str)])
h_t6 = |xa, xb, k| {
	x = { a: xa, b: xb }
	if (k > 1500) Err(Msg("a message long enough to be on the heap")) else h_t7(x, k)
}

h_t7 : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone] }, U64 -> Try({ a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone] }, [Msg(Str)])
h_t7 = |x, k| {
	w11 = h_t8(x.a, x.b, k)?
	Ok({ ..x, b: Has(w11) })
}

h_t8 : [Has(List(U64)), Gone], [Has(List(U64)), Gone], U64 -> Try(List(U64), [Msg(Str)])
h_t8 = |_xa, xb, k| if (
	(
		match xb {
			Has(v10) => List.len(v10)
			Gone => crash "gone"
		}
	) > 900
) Err(Msg("a message long enough to be on the heap")) else if (k > 1000) Err(Msg("m")) else Ok((
	match xb {
		Has(v9) => v9.append(k)
		Gone => crash "gone"
	}
))

h_r4 : { a : [Has(List(U64)), Gone], b : [Has(List(U64)), Gone] }, U64 -> U64
h_r4 = |x, k| if (k == 0) (
	match x.a {
		Has(v5) => sum(v5)
		Gone => crash "gone"
	}
) else h_r4(x, k - 1)

i_case! : { w : { a : U64, b : List(U64), c : List(U64), d : List(U64) } } => Str
i_case! = |s0| {
	var $kids = [i_f21(s0)]
	before = Host.alloc_count!()
	for i in [4, 5, 6] {
		{ list, prev } = $kids.replace(0, i_f21p()) ?? crash "kid"
		$kids = match prev {
			IStep3.IStep3(call) => list.set(0, call(i)) ?? crash "kid"
			IStep3.IDone3(_) => list
		}
	}
	allocs = Host.alloc_count!() - before
	s = match $kids.get(0) ?? crash "kid" {
		IStep3.IStep3(call) => match call(99) {
			IStep3.IDone3(d) => d
			IStep3.IStep3(_) => crash "step"
		}
		IStep3.IDone3(d) => d
	}
	check = sum(s.w.b) + sum(s.w.c) + sum(s.w.d)
	"i ${allocs.to_str()}/${check.to_str()}"
}

IStep0 := [IStep0((U64 -> IStep0)), IDone0({ w : { a : List(U64), b : List(U64), c : U64 } })]

IStep1 := [IStep1((U64 -> IStep1)), IDone1({ w : { a : List(U64), b : List(U64) }, o : List(U64) })]

IStep3 := [IStep3((U64 -> IStep3)), IDone3({ w : { a : U64, b : List(U64), c : List(U64), d : List(U64) } })]

i_f21p : () -> IStep3
i_f21p = || IStep3.IStep3(|_| i_f21p())

i_f21 : { w : { a : U64, b : List(U64), c : List(U64), d : List(U64) } } -> IStep3
i_f21 = |s0| {
	held = s0
	IStep3.IStep3(
		|i| if i > 90 {
			IStep3.IDone3(held)
		} else {
			q23 = i_r24(held.w, (1 + i - i))
			n31 = match i_t25(held.w, (if (q23 > 1000000000) 2000 else (1 + i - i))) {
				Ok(w30) => { ..held, w: { ..held.w, c: w30 } }
				Err(_) => held
			}
			i_f21(n31)
		},
	)
}

i_t25 : { a : U64, b : List(U64), c : List(U64), d : List(U64) }, U64 -> Try(List(U64), [Full])
i_t25 = |x, k| match i_t26(x, k) {
	Ok(y) => Ok(y)
	Err(_) => i_t29(x.a, x.b, x.c, x.d, k + 0)
}

i_t29 : U64, List(U64), List(U64), List(U64), U64 -> Try(List(U64), [Full])
i_t29 = |xa, xb, xc, xd, k| if (k > 1000) Err(Full) else if (k == 999) i_t29(xa, xb, xc, xd, k + 1) else Ok(xc.append(k))

i_t26 : { a : U64, b : List(U64), c : List(U64), d : List(U64) }, U64 -> Try(List(U64), [Full])
i_t26 = |x, k| if (k % 2 == 0) i_t27(x, k) else i_t28(x, k)

i_t28 : { a : U64, b : List(U64), c : List(U64), d : List(U64) }, U64 -> Try(List(U64), [Full])
i_t28 = |x, k| if (k > 1000) Err(Full) else if (k == 999) i_t28(x, k + 1) else Ok(x.c.append(k))

i_t27 : { a : U64, b : List(U64), c : List(U64), d : List(U64) }, U64 -> Try(List(U64), [Full])
i_t27 = |x, k| if (k > 1000) Err(Full) else if (k == 999) i_t27(x, k + 1) else Ok(x.c.append(k))

i_r24 : { a : U64, b : List(U64), c : List(U64), d : List(U64) }, U64 -> U64
i_r24 = |x, k| if (k == 0) sum(x.b) else i_r24(x, k - 1)

j_case! : { w : { w : { a : List(U64), b : [Has(List(U64)), Gone], c : List(U64) }, o : U64 }, o : List(U64) } => Str
j_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		n14 = match j_t8($s.w, $s.o, 1) {
			Ok(w13) => { ..$s, w: { ..$s.w, w: { ..$s.w.w, b: Has(w13) } } }
			Err(_) => $s
		}
		$s = n14
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.w.w.a) + (
		match $s.w.w.b {
			Has(v15) => sum(v15)
			Gone => crash "gone"
		}
	) + sum($s.w.w.c) + sum($s.o)
	"j ${allocs.to_str()}/${check.to_str()}"
}

JStep2 := [JStep2((U64 -> JStep2)), JDone2({ w : { a : { a : [Has(List(U64)), Gone], b : U64 }, b : { a : { a : List(U64), b : List(U64), c : List(U64) }, b : List(U64), c : [Has(List(U64)), Gone], d : List(U64) }, c : List(U64) } })]

JStep3 := [JStep3((U64 -> JStep3)), JDone3({ a : List(U64), b : List(U64), c : List(U64) })]

j_t8 : { w : { a : List(U64), b : [Has(List(U64)), Gone], c : List(U64) }, o : U64 }, List(U64), U64 -> Try(List(U64), [Full])
j_t8 = |xw, _xo, k| {
	w11 = j_t9(xw.w, xw.o, k)?
	Ok((
		match w11.w.b {
			Has(v12) => v12
			Gone => crash "gone"
		}
	))
}

j_t9 : { a : List(U64), b : [Has(List(U64)), Gone], c : List(U64) }, U64, U64 -> Try({ w : { a : List(U64), b : [Has(List(U64)), Gone], c : List(U64) }, o : U64 }, [Full])
j_t9 = |xw, xo, k| {
	x = { w: xw, o: xo }
	if (k > 1000) Err(Full) else if (k == 999) j_t9(x.w, x.o, k + 1) else Ok({
		..x,
		w: {
			..x.w,
			b: Has((
				match x.w.b {
					Has(v10) => v10.append(k)
					Gone => crash "gone"
				}
			)),
		},
	})
}

k_case! : { w : { a : [Has(List(U64)), Gone], b : List(U64), c : { a : List(U64), b : List(U64), c : List(U64) } }, o : U64 } => Str
k_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		v1 = $s.w
		n4 = match k_t2(v1.a, v1.b, v1.c, 1) {
			Ok(w3) => { ..$s, w: w3 }
			Err(_) => $s
		}
		$s = n4
		v5 = $s.w.c
		n12 = match k_t6(v5.a, v5.b, v5.c, 1) {
			Ok(w11) => { ..$s, w: { ..$s.w, c: w11 } }
			Err(_) => $s
		}
		$s = n12
	}
	allocs = Host.alloc_count!() - before
	check = (
		match $s.w.a {
			Has(v13) => sum(v13)
			Gone => crash "gone"
		}
	) + sum($s.w.b) + sum($s.w.c.a) + sum($s.w.c.b) + sum($s.w.c.c)
	"k ${allocs.to_str()}/${check.to_str()}"
}

KStep1 := [KStep1((U64 -> KStep1)), KDone1({ w : { w : { a : [Has(List(U64)), Gone], b : U64, c : { a : List(U64), b : [Has(List(U64)), Gone], c : List(U64) } } }, o : List(U64) })]

k_t6 : List(U64), List(U64), List(U64), U64 -> Try({ a : List(U64), b : List(U64), c : List(U64) }, [Full, Bad(U64)])
k_t6 = |xa, xb, xc, k| match k_t7({ a: xa, b: xb, c: xc }, k) {
	Ok(y) => Ok(y)
	Err(_) => k_t10({ a: xa, b: xb, c: xc }, k + 990)
}

k_t10 : { a : List(U64), b : List(U64), c : List(U64) }, U64 -> Try({ a : List(U64), b : List(U64), c : List(U64) }, [Full, Bad(U64)])
k_t10 = |x, k| if (List.len(x.a) > 900) Err(Full) else if (k > 1000) Err(Bad(k)) else Ok({ ..x, a: x.a.append(k) })

k_t7 : { a : List(U64), b : List(U64), c : List(U64) }, U64 -> Try({ a : List(U64), b : List(U64), c : List(U64) }, [Full])
k_t7 = |x, k| if (k == 998) k_t7(x, k + 1) else match k_t8(x.a, x.b, x.c, k) {
	Ok(w9) => Ok(w9)
	Err(_) => Err(Full)
}

k_t8 : List(U64), List(U64), List(U64), U64 -> Try({ a : List(U64), b : List(U64), c : List(U64) }, [Full])
k_t8 = |xa, xb, xc, k| if (List.len(xa) > 900) Err(Full) else if (k > 1000) Err(Full) else Ok({ ..{ a: xa, b: xb, c: xc }, a: xa.append(k) })

k_t2 : [Has(List(U64)), Gone], List(U64), { a : List(U64), b : List(U64), c : List(U64) }, U64 -> Try({ a : [Has(List(U64)), Gone], b : List(U64), c : { a : List(U64), b : List(U64), c : List(U64) } }, {})
k_t2 = |xa, xb, xc, k| {
	x = { a: xa, b: xb, c: xc }
	if (k > 1000) Err({}) else Ok({ ..x, c: { ..x.c, c: x.c.c.append(k) } })
}

l_case! : { a : List(U64), b : U64, c : List(U64) } => Str
l_case! = |s0| {
	var $kids = [l_f1(s0)]
	before = Host.alloc_count!()
	for i in [4, 5, 6] {
		{ list, prev } = $kids.replace(0, l_f1p()) ?? crash "kid"
		$kids = match prev {
			LStep0.LStep0(call) => list.set(0, call(i)) ?? crash "kid"
			LStep0.LDone0(_) => list
		}
	}
	allocs = Host.alloc_count!() - before
	s = match $kids.get(0) ?? crash "kid" {
		LStep0.LStep0(call) => match call(99) {
			LStep0.LDone0(d) => d
			LStep0.LStep0(_) => crash "step"
		}
		LStep0.LDone0(d) => d
	}
	check = sum(s.a) + sum(s.c)
	"l ${allocs.to_str()}/${check.to_str()}"
}

LStep0 := [LStep0((U64 -> LStep0)), LDone0({ a : List(U64), b : U64, c : List(U64) })]

LStep2 := [LStep2((U64 -> LStep2)), LDone2({ w : { a : List(U64), b : List(U64), c : List(U64) }, o : List(U64) })]

l_f1p : () -> LStep0
l_f1p = || LStep0.LStep0(|_| l_f1p())

l_f1 : { a : List(U64), b : U64, c : List(U64) } -> LStep0
l_f1 = |s0| {
	held = s0
	LStep0.LStep0(
		|i| if i > 90 {
			LStep0.LDone0(held)
		} else {
			q3 = l_r4(held, (1 + i - i))
			n11 = match l_t5(held.a, held.b, held.c, (if (q3 > 1000000000) 2000 else (1 + i - i))) {
				Ok(w10) => w10
				Err(_) => held
			}
			l_f1(n11)
		},
	)
}

l_t5 : List(U64), U64, List(U64), U64 -> Try({ a : List(U64), b : U64, c : List(U64) }, [Full, Bad(U64)])
l_t5 = |xa, xb, xc, k| {
	x = { a: xa, b: xb, c: xc }
	{
		w9 = l_t6(x, k)?
		Ok({ ..x, c: w9 })
	}
}

l_t6 : { a : List(U64), b : U64, c : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
l_t6 = |x, k| {
	w8 = l_t7(x, k)?
	Ok(w8.c)
}

l_t7 : { a : List(U64), b : U64, c : List(U64) }, U64 -> Try({ a : List(U64), b : U64, c : List(U64) }, [Full, Bad(U64)])
l_t7 = |x, k| if (k > 1000) Err(Bad(7)) else Ok({ ..x, c: x.c.append(k) })

l_r4 : { a : List(U64), b : U64, c : List(U64) }, U64 -> U64
l_r4 = |x, k| if (k == 0) sum(x.c) else l_r4(x, k - 1)

m_case! : { a : List(U64), b : List(U64), c : { a : List(U64), b : List(U64), c : List(U64), d : List(U64) } } => Str
m_case! = |s0| {
	var $kids = [m_f21(s0)]
	before = Host.alloc_count!()
	for i in [4, 5, 6] {
		{ list, prev } = $kids.replace(0, m_f21p()) ?? crash "kid"
		$kids = match prev {
			MStep3.MStep3(call) => list.set(0, call(i)) ?? crash "kid"
			MStep3.MDone3(_) => list
		}
	}
	allocs = Host.alloc_count!() - before
	s = match $kids.get(0) ?? crash "kid" {
		MStep3.MStep3(call) => match call(99) {
			MStep3.MDone3(d) => d
			MStep3.MStep3(_) => crash "step"
		}
		MStep3.MDone3(d) => d
	}
	check = sum(s.a) + sum(s.b) + sum(s.c.a) + sum(s.c.b) + sum(s.c.c) + sum(s.c.d)
	"m ${allocs.to_str()}/${check.to_str()}"
}

MStep0 := [MStep0((U64 -> MStep0)), MDone0({ a : { a : U64, b : List(U64) }, b : List(U64) })]

MStep1 := [MStep1((U64 -> MStep1)), MDone1({ w : { w : { a : U64, b : List(U64), c : List(U64), d : U64 }, o : U64 }, o : U64 })]

MStep2 := [MStep2((U64 -> MStep2)), MDone2({ w : { a : { a : U64, b : List(U64), c : List(U64), d : [Has(List(U64)), Gone] }, b : List(U64) } })]

MStep3 := [MStep3((U64 -> MStep3)), MDone3({ a : List(U64), b : List(U64), c : { a : List(U64), b : List(U64), c : List(U64), d : List(U64) } })]

m_f21p : () -> MStep3
m_f21p = || MStep3.MStep3(|_| m_f21p())

m_f21 : { a : List(U64), b : List(U64), c : { a : List(U64), b : List(U64), c : List(U64), d : List(U64) } } -> MStep3
m_f21 = |s0| {
	held = s0
	MStep3.MStep3(
		|i| if i > 90 {
			MStep3.MDone3(held)
		} else {
			{ c: v22, .. } = held
			n27 = match m_t23(v22.a, v22.b, v22.c, v22.d, (1 + i - i)) {
				Ok(w26) => { ..held, c: { ..v22, c: w26 } }
				Err(_) => held
			}
			m_f21(n27)
		},
	)
}

m_t23 : List(U64), List(U64), List(U64), List(U64), U64 -> Try(List(U64), [Msg(Str)])
m_t23 = |xa, xb, xc, xd, k| {
	x = { a: xa, b: xb, c: xc, d: xd }
	m_t24(x, k)
}

m_t24 : { a : List(U64), b : List(U64), c : List(U64), d : List(U64) }, U64 -> Try(List(U64), [Msg(Str)])
m_t24 = |x, k| if (k > 1500) Err(Msg("m")) else m_t25(x.a, x.b, x.c, x.d, k)

m_t25 : List(U64), List(U64), List(U64), List(U64), U64 -> Try(List(U64), [Msg(Str)])
m_t25 = |xa, xb, xc, xd, k| {
	x = { a: xa, b: xb, c: xc, d: xd }
	if (k > 1000) Err(Msg("a message long enough to be on the heap")) else if (k == 999) m_t25(x.a, x.b, x.c, x.d, k + 1) else Ok(x.c.append(k))
}

n_case! : { w : { a : { a : List(U64), b : U64, c : List(U64) }, b : List(U64), c : { a : U64, b : U64, c : List(U64) } }, o : List(U64) } => Str
n_case! = |s0| {
	var $kids = [n_f30(s0)]
	before = Host.alloc_count!()
	for i in [4, 5, 6] {
		{ list, prev } = $kids.replace(0, n_f30p()) ?? crash "kid"
		$kids = match prev {
			NStep3.NStep3(call) => list.set(0, call(i)) ?? crash "kid"
			NStep3.NDone3(_) => list
		}
	}
	allocs = Host.alloc_count!() - before
	s = match $kids.get(0) ?? crash "kid" {
		NStep3.NStep3(call) => match call(99) {
			NStep3.NDone3(d) => d
			NStep3.NStep3(_) => crash "step"
		}
		NStep3.NDone3(d) => d
	}
	check = sum(s.w.a.a) + sum(s.w.a.c) + sum(s.w.b) + sum(s.w.c.c) + sum(s.o)
	"n ${allocs.to_str()}/${check.to_str()}"
}

NStep0 := [NStep0((U64 -> NStep0)), NDone0({ w : { a : List(U64), b : { a : List(U64), b : List(U64), c : { a : List(U64), b : List(U64) }, d : List(U64) }, c : List(U64), d : [Has(List(U64)), Gone] }, o : List(U64) })]

NStep2 := [NStep2((U64 -> NStep2)), NDone2({ w : { a : List(U64), b : List(U64), c : [Has(List(U64)), Gone] }, o : U64 })]

NStep3 := [NStep3((U64 -> NStep3)), NDone3({ w : { a : { a : List(U64), b : U64, c : List(U64) }, b : List(U64), c : { a : U64, b : U64, c : List(U64) } }, o : List(U64) })]

n_f30p : () -> NStep3
n_f30p = || NStep3.NStep3(|_| n_f30p())

n_f30 : { w : { a : { a : List(U64), b : U64, c : List(U64) }, b : List(U64), c : { a : U64, b : U64, c : List(U64) } }, o : List(U64) } -> NStep3
n_f30 = |s0| {
	held = s0
	NStep3.NStep3(
		|i| if i > 90 {
			NStep3.NDone3(held)
		} else {
			n36 = match n_t32(held.w, (1 + i - i)) {
				Ok(w35) => { ..held, w: { ..held.w, a: { ..held.w.a, c: w35 } } }
				Err(_) => held
			}
			n_f30(n36)
		},
	)
}

n_t32 : { a : { a : List(U64), b : U64, c : List(U64) }, b : List(U64), c : { a : U64, b : U64, c : List(U64) } }, U64 -> Try(List(U64), {})
n_t32 = |x, k| if (k == 998) n_t32(x, k + 1) else if (k % 2 == 0) n_t33(x, k) else n_t34(x.a, x.b, x.c, k)

n_t34 : { a : List(U64), b : U64, c : List(U64) }, List(U64), { a : U64, b : U64, c : List(U64) }, U64 -> Try(List(U64), {})
n_t34 = |xa, xb, xc, k| if (k > 1000) Err({}) else if (k == 999) n_t34(xa, xb, xc, k + 1) else Ok(xa.c.append(k))

n_t33 : { a : { a : List(U64), b : U64, c : List(U64) }, b : List(U64), c : { a : U64, b : U64, c : List(U64) } }, U64 -> Try(List(U64), {})
n_t33 = |x, k| if (k > 1000) Err({}) else Ok(x.a.c.append(k))

o_case! : { w : { a : U64, b : [Has(List(U64)), Gone], c : List(U64) }, o : List(U64) } => Str
o_case! = |s0| {
	var $kids = [o_f20(s0)]
	before = Host.alloc_count!()
	for i in [4, 5, 6] {
		{ list, prev } = $kids.replace(0, o_f20p()) ?? crash "kid"
		$kids = match prev {
			OStep2.OStep2(call) => list.set(0, call(i)) ?? crash "kid"
			OStep2.ODone2(_) => list
		}
	}
	allocs = Host.alloc_count!() - before
	s = match $kids.get(0) ?? crash "kid" {
		OStep2.OStep2(call) => match call(99) {
			OStep2.ODone2(d) => d
			OStep2.OStep2(_) => crash "step"
		}
		OStep2.ODone2(d) => d
	}
	check = (
		match s.w.b {
			Has(v31) => sum(v31)
			Gone => crash "gone"
		}
	) + sum(s.w.c) + sum(s.o)
	"o ${allocs.to_str()}/${check.to_str()}"
}

OStep2 := [OStep2((U64 -> OStep2)), ODone2({ w : { a : U64, b : [Has(List(U64)), Gone], c : List(U64) }, o : List(U64) })]

OStep3 := [OStep3((U64 -> OStep3)), ODone3({ w : { a : List(U64), b : List(U64), c : List(U64) } })]

o_f20p : () -> OStep2
o_f20p = || OStep2.OStep2(|_| o_f20p())

o_f20 : { w : { a : U64, b : [Has(List(U64)), Gone], c : List(U64) }, o : List(U64) } -> OStep2
o_f20 = |s0| {
	held = s0
	OStep2.OStep2(
		|i| if i > 90 {
			OStep2.ODone2(held)
		} else {
			{ w: v21, .. } = held
			n30 = match o_t22(v21, (1 + i - i)) {
				Ok(w29) => { ..held, w: { ..v21, c: w29 } }
				Err(_) => { ..held, w: { ..held.w, c: [] } }
			}
			o_f20(n30)
		},
	)
}

o_t22 : { a : U64, b : [Has(List(U64)), Gone], c : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
o_t22 = |x, k| match o_t23(x.a, x.b, x.c, k) {
	Ok(w28) => Ok(w28)
	Err(_) => Err(Full)
}

o_t23 : U64, [Has(List(U64)), Gone], List(U64), U64 -> Try(List(U64), [Full, Bad(U64)])
o_t23 = |xa, xb, xc, k| match o_t24({ a: xa, b: xb, c: xc }, k) {
	Ok(w27) => Ok(w27)
	Err(_) => Err(Full)
}

o_t24 : { a : U64, b : [Has(List(U64)), Gone], c : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
o_t24 = |x, k| {
	w26 = o_t25(x, k)?
	Ok(w26)
}

o_t25 : { a : U64, b : [Has(List(U64)), Gone], c : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
o_t25 = |x, k| if (k > 1000) Err(Full) else Ok(x.c.append(k))

p_case! : { w : { a : List(U64), b : List(U64), c : { a : U64, b : List(U64), c : List(U64), d : U64 }, d : List(U64) }, o : U64 } => Str
p_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		{ w: v21, .. } = $s
		q22 = p_r23(v21, 1)
		n30 = match p_t24(v21.a, v21.b, v21.c, v21.d, (if (q22 > 1000000000) 2000 else 1)) {
			Ok(w29) => { ..$s, w: w29 }
			Err(_) => $s
		}
		$s = n30
		v31 = $s.w.c
		q32 = p_r33(v31, 1)
		n38 = match p_t34(v31.a, v31.b, v31.c, v31.d, (if (q32 > 1000000000) 2000 else 1)) {
			Ok(w37) => { ..$s, w: { ..$s.w, c: w37 } }
			Err(_) => $s
		}
		$s = n38
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.w.a) + sum($s.w.b) + sum($s.w.c.b) + sum($s.w.c.c) + sum($s.w.d)
	"p ${allocs.to_str()}/${check.to_str()}"
}

PStep0 := [PStep0((U64 -> PStep0)), PDone0({ a : List(U64), b : List(U64), c : List(U64) })]

PStep1 := [PStep1((U64 -> PStep1)), PDone1({ w : { a : { a : [Has(List(U64)), Gone], b : List(U64), c : [Has(List(U64)), Gone] }, b : [Has(List(U64)), Gone], c : U64, d : List(U64) } })]

p_t34 : U64, List(U64), List(U64), U64, U64 -> Try({ a : U64, b : List(U64), c : List(U64), d : U64 }, {})
p_t34 = |xa, xb, xc, xd, k| {
	x = { a: xa, b: xb, c: xc, d: xd }
	if (k % 2 == 0) p_t35(x.a, x.b, x.c, x.d, k) else p_t36(x.a, x.b, x.c, x.d, k)
}

p_t36 : U64, List(U64), List(U64), U64, U64 -> Try({ a : U64, b : List(U64), c : List(U64), d : U64 }, {})
p_t36 = |xa, xb, xc, xd, k| {
	x = { a: xa, b: xb, c: xc, d: xd }
	if (k > 1000) Err({}) else if (k == 999) p_t36(x.a, x.b, x.c, x.d, k + 1) else Ok({ ..x, c: x.c.append(k) })
}

p_t35 : U64, List(U64), List(U64), U64, U64 -> Try({ a : U64, b : List(U64), c : List(U64), d : U64 }, {})
p_t35 = |xa, xb, xc, xd, k| if (k > 1000) Err({}) else if (k == 999) p_t35(xa, xb, xc, xd, k + 1) else Ok({ ..{ a: xa, b: xb, c: xc, d: xd }, c: xc.append(k) })

p_r33 : { a : U64, b : List(U64), c : List(U64), d : U64 }, U64 -> U64
p_r33 = |x, k| if (k == 0) sum(x.b) else p_r33(x, k - 1)

p_t24 : List(U64), List(U64), { a : U64, b : List(U64), c : List(U64), d : U64 }, List(U64), U64 -> Try({ a : List(U64), b : List(U64), c : { a : U64, b : List(U64), c : List(U64), d : U64 }, d : List(U64) }, [Msg(Str)])
p_t24 = |xa, xb, xc, xd, k| match p_t25({ a: xa, b: xb, c: xc, d: xd }, k) {
	Ok(w28) => Ok(w28)
	Err(_) => Err(Msg("a message long enough to be on the heap"))
}

p_t25 : { a : List(U64), b : List(U64), c : { a : U64, b : List(U64), c : List(U64), d : U64 }, d : List(U64) }, U64 -> Try({ a : List(U64), b : List(U64), c : { a : U64, b : List(U64), c : List(U64), d : U64 }, d : List(U64) }, [Msg(Str)])
p_t25 = |x, k| if (k == 998) p_t25(x, k + 1) else {
	w27 = p_t26(x.c, k)?
	Ok({ ..x, c: { ..x.c, b: w27 } })
}

p_t26 : { a : U64, b : List(U64), c : List(U64), d : U64 }, U64 -> Try(List(U64), [Msg(Str)])
p_t26 = |x, k| if (k > 1000) Err(Msg("a message long enough to be on the heap")) else if (k == 999) p_t26(x, k + 1) else Ok(x.b.append(k))

p_r23 : { a : List(U64), b : List(U64), c : { a : U64, b : List(U64), c : List(U64), d : U64 }, d : List(U64) }, U64 -> U64
p_r23 = |x, k| if (k == 0) sum(x.c.c) else p_r23(x, k - 1)

q_case! : { w : { a : List(U64), b : List(U64) }, o : U64 } => Str
q_case! = |s0| {
	var $kids = [q_f38(s0)]
	before = Host.alloc_count!()
	for i in [4, 5, 6] {
		{ list, prev } = $kids.replace(0, q_f38p()) ?? crash "kid"
		$kids = match prev {
			QStep3.QStep3(call) => list.set(0, call(i)) ?? crash "kid"
			QStep3.QDone3(_) => list
		}
	}
	allocs = Host.alloc_count!() - before
	s = match $kids.get(0) ?? crash "kid" {
		QStep3.QStep3(call) => match call(99) {
			QStep3.QDone3(d) => d
			QStep3.QStep3(_) => crash "step"
		}
		QStep3.QDone3(d) => d
	}
	check = sum(s.w.a) + sum(s.w.b)
	"q ${allocs.to_str()}/${check.to_str()}"
}

QStep0 := [QStep0((U64 -> QStep0)), QDone0({ w : { a : List(U64), b : { a : U64, b : List(U64), c : [Has(List(U64)), Gone] }, c : [Has(List(U64)), Gone] }, o : List(U64) })]

QStep2 := [QStep2((U64 -> QStep2)), QDone2({ w : { a : List(U64), b : List(U64), c : List(U64), d : List(U64) }, o : List(U64) })]

QStep3 := [QStep3((U64 -> QStep3)), QDone3({ w : { a : List(U64), b : List(U64) }, o : U64 })]

q_f38p : () -> QStep3
q_f38p = || QStep3.QStep3(|_| q_f38p())

q_f38 : { w : { a : List(U64), b : List(U64) }, o : U64 } -> QStep3
q_f38 = |s0| {
	held = s0
	QStep3.QStep3(
		|i| if i > 90 {
			QStep3.QDone3(held)
		} else {
			{ w: v39, .. } = held
			q40 = q_r41(v39, (1 + i - i))
			n51 = match q_t42(v39, (if (q40 > 1000000000) 2000 else (1 + i - i))) {
				Ok(w50) => { ..held, w: w50 }
				Err(_) => held
			}
			q_f38(n51)
		},
	)
}

q_t42 : { a : List(U64), b : List(U64) }, U64 -> Try({ a : List(U64), b : List(U64) }, [Full, Bad(U64)])
q_t42 = |x, k| if (k % 2 == 0) q_t43(x, k) else q_t48(x, k)

q_t48 : { a : List(U64), b : List(U64) }, U64 -> Try({ a : List(U64), b : List(U64) }, [Full, Bad(U64)])
q_t48 = |x, k| if (k == 998) q_t48(x, k + 1) else q_t49(x, k)

q_t49 : { a : List(U64), b : List(U64) }, U64 -> Try({ a : List(U64), b : List(U64) }, [Full, Bad(U64)])
q_t49 = |x, k| if (k > 1000) Err(Bad(k)) else if (k == 999) q_t49(x, k + 1) else Ok({ ..x, b: x.b.append(k) })

q_t43 : { a : List(U64), b : List(U64) }, U64 -> Try({ a : List(U64), b : List(U64) }, [Full, Bad(U64)])
q_t43 = |x, k| {
	w47 = q_t44(x, k)?
	Ok({ ..x, b: w47 })
}

q_t44 : { a : List(U64), b : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
q_t44 = |x, k| {
	w46 = q_t45(x, k)?
	Ok(w46)
}

q_t45 : { a : List(U64), b : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
q_t45 = |x, k| if (k > 1000) Err(Full) else if (k == 999) q_t45(x, k + 1) else Ok(x.b.append(k))

q_r41 : { a : List(U64), b : List(U64) }, U64 -> U64
q_r41 = |x, k| if (k == 0) sum(x.b) else q_r41(x, k - 1)

r_case! : { w : { a : List(U64), b : List(U64), c : U64 } } => Str
r_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		{ w: v18, .. } = $s
		a19 = u20(Wrap(v18, 1), 1)
		$s = { ..$s, w: { a: v18.a, b: a19, c: v18.c } }
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.w.a) + sum($s.w.b)
	"r ${allocs.to_str()}/${check.to_str()}"
}

RStep0 := [RStep0((U64 -> RStep0)), RDone0({ a : [Has(List(U64)), Gone], b : { a : U64, b : { a : U64, b : List(U64), c : List(U64), d : U64 }, c : { a : U64, b : List(U64), c : List(U64) }, d : { a : List(U64), b : List(U64) } }, c : [Has(List(U64)), Gone] })]

RStep1 := [RStep1((U64 -> RStep1)), RDone1({ w : { w : { a : [Has(List(U64)), Gone], b : List(U64) }, o : U64 }, o : U64 })]

u20 : [Wrap({ a : List(U64), b : List(U64), c : U64 }, U64), Nope], U64 -> List(U64)
u20 = |w, k| match w {
	Wrap(x, _) => if (k == 0) (x.b.set(0, k) ?? crash "set") else u20(w, k - 1)
	Nope => []
}

s_case! : { a : List(U64), b : { a : List(U64), b : List(U64), c : U64 } } => Str
s_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		v11 = $s.b
		q12 = s_r13(v11, 1)
		a14 = u15(Wrap(v11, 1), 1)
		a14x = if (q12 > 1000000000) [] else a14
		$s = { ..$s, b: { ..v11, b: a14x } }
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.a) + sum($s.b.a) + sum($s.b.b)
	"s ${allocs.to_str()}/${check.to_str()}"
}

SStep0 := [SStep0((U64 -> SStep0)), SDone0({ w : { a : List(U64), b : List(U64), c : List(U64) }, o : U64 })]

SStep3 := [SStep3((U64 -> SStep3)), SDone3({ w : { a : List(U64), b : U64, c : U64 }, o : List(U64) })]

u15 : [Wrap({ a : List(U64), b : List(U64), c : U64 }, U64), Nope], U64 -> List(U64)
u15 = |w, k| match w {
	Wrap(x, _) => if (k == 0) (x.b.set(0, k) ?? crash "set") else u15(w, k - 1)
	Nope => []
}

s_r13 : { a : List(U64), b : List(U64), c : U64 }, U64 -> U64
s_r13 = |x, k| if (k == 0) sum(x.b) else s_r13(x, k - 1)

t_case! : { w : { w : { a : { a : List(U64), b : List(U64), c : List(U64) }, b : List(U64), c : U64 }, o : U64 }, o : List(U64) } => Str
t_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		v26 = $s.w.w.a
		q27 = t_r28(v26, 1)
		a29 = u30(Wrap(v26, 1), 1)
		q31 = t_r32(v26, 1)
		a29x = if (q27 + q31 > 1000000000) [] else a29
		$s = { ..$s, w: { ..$s.w, w: { ..$s.w.w, a: { ..$s.w.w.a, c: a29x } } } }
		v33 = $s
		a34 = u35(v33, 1)
		$s = { ..$s, w: { ..$s.w, w: { ..$s.w.w, b: a34 } } }
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.w.w.a.a) + sum($s.w.w.a.b) + sum($s.w.w.a.c) + sum($s.w.w.b) + sum($s.o)
	"t ${allocs.to_str()}/${check.to_str()}"
}

TStep1 := [TStep1((U64 -> TStep1)), TDone1({ w : { a : U64, b : List(U64), c : List(U64) }, o : List(U64) })]

u35 : { w : { w : { a : { a : List(U64), b : List(U64), c : List(U64) }, b : List(U64), c : U64 }, o : U64 }, o : List(U64) }, U64 -> List(U64)
u35 = |x, k| if (k == 0) (x.w.w.b.set(0, 5) ?? x.w.w.b) else u35(x, k - 1)

t_r32 : { a : List(U64), b : List(U64), c : List(U64) }, U64 -> U64
t_r32 = |x, k| if (k == 0) sum(x.b) else t_r32(x, k - 1)

u30 : [Wrap({ a : List(U64), b : List(U64), c : List(U64) }, U64), Nope], U64 -> List(U64)
u30 = |w, k| match w {
	Wrap(x, _) => if (k == 0) (x.c.set(0, 5) ?? x.c) else u30(w, k - 1)
	Nope => []
}

t_r28 : { a : List(U64), b : List(U64), c : List(U64) }, U64 -> U64
t_r28 = |x, k| if (k == 0) sum(x.c) else t_r28(x, k - 1)

u_case! : { w : { w : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, o : List(U64) }, o : U64 } => Str
u_case! = |s0| {
	var $kids = [u_f11(s0)]
	before = Host.alloc_count!()
	for i in [4, 5, 6] {
		{ list, prev } = $kids.replace(0, u_f11p()) ?? crash "kid"
		$kids = match prev {
			UStep1.UStep1(call) => list.set(0, call(i)) ?? crash "kid"
			UStep1.UDone1(_) => list
		}
	}
	allocs = Host.alloc_count!() - before
	s = match $kids.get(0) ?? crash "kid" {
		UStep1.UStep1(call) => match call(99) {
			UStep1.UDone1(d) => d
			UStep1.UStep1(_) => crash "step"
		}
		UStep1.UDone1(d) => d
	}
	check = sum(s.w.w.a.a) + sum(s.w.w.a.b) + sum(s.w.w.a.d) + sum(s.w.w.b.a) + sum(s.w.w.b.b) + sum(s.w.w.b.c) + sum(s.w.o)
	"u ${allocs.to_str()}/${check.to_str()}"
}

UStep1 := [UStep1((U64 -> UStep1)), UDone1({ w : { w : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, o : List(U64) }, o : U64 })]

UStep3 := [UStep3((U64 -> UStep3)), UDone3({ w : { w : { a : List(U64), b : List(U64), c : List(U64), d : List(U64) } } })]

u_f11p : () -> UStep1
u_f11p = || UStep1.UStep1(|_| u_f11p())

u_f11 : { w : { w : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, o : List(U64) }, o : U64 } -> UStep1
u_f11 = |s0| {
	held = s0
	UStep1.UStep1(
		|i| if i > 90 {
			UStep1.UDone1(held)
		} else {
			v12 = held.w
			q13 = p16(v12, (1 + i - i))
			n26 = match u_t17(v12, (if (q13 > 1000000000) 2000 else (1 + i - i))) {
				Ok(w25) => { ..held, w: { ..held.w, w: { ..held.w.w, b: { ..held.w.w.b, c: w25 } } } }
				Err(_) => held
			}
			u_f11(n26)
		},
	)
}

u_t17 : { w : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, o : List(U64) }, U64 -> Try(List(U64), {})
u_t17 = |x, k| if (k % 2 == 0) u_t18(x.w, x.o, k) else u_t23(x.w, x.o, k)

u_t23 : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, List(U64), U64 -> Try(List(U64), {})
u_t23 = |xw, xo, k| if (k > 1500) Err({}) else u_t24({ w: xw, o: xo }, k)

u_t24 : { w : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, o : List(U64) }, U64 -> Try(List(U64), {})
u_t24 = |x, k| if (k > 1000) Err({}) else if (k == 999) u_t24(x, k + 1) else Ok(x.w.b.c.append(k))

u_t18 : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, List(U64), U64 -> Try(List(U64), {})
u_t18 = |xw, xo, k| if (k % 2 == 0) u_t19(xw, xo, k) else u_t22(xw, xo, k)

u_t22 : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, List(U64), U64 -> Try(List(U64), {})
u_t22 = |xw, xo, k| if (k > 1000) Err({}) else if (k == 999) u_t22(xw, xo, k + 1) else Ok(xw.b.c.append(k))

u_t19 : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, List(U64), U64 -> Try(List(U64), {})
u_t19 = |xw, xo, k| {
	x = { w: xw, o: xo }
	{
		w21 = u_t20(x, k)?
		Ok(w21)
	}
}

u_t20 : { w : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, o : List(U64) }, U64 -> Try(List(U64), {})
u_t20 = |x, k| if (k > 1000) Err({}) else if (k == 999) u_t20(x, k + 1) else Ok(x.w.b.c.append(k))

p16 : { w : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, o : List(U64) }, U64 -> U64
p16 = |x, k| if (k == 0) p15(x.w, 1) else p16(x, k - 1)

p15 : { a : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, b : { a : List(U64), b : List(U64), c : List(U64) } }, U64 -> U64
p15 = |x, k| if (k == 0) u_r14(x.a, 1) else p15(x, k - 1)

u_r14 : { a : List(U64), b : List(U64), c : U64, d : List(U64) }, U64 -> U64
u_r14 = |x, k| if (k == 0) List.len(x.b) else u_r14(x, k - 1)

v_case! : { w : { w : { a : List(U64), b : U64, c : List(U64) }, o : U64 } } => Str
v_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		v1 = $s.w.w
		n11 = match v_t2(v1.a, v1.b, v1.c, 1) {
			Ok(w10) => { ..$s, w: { ..$s.w, w: { ..$s.w.w, a: w10 } } }
			Err(_) => $s
		}
		$s = n11
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.w.w.a) + sum($s.w.w.c)
	"v ${allocs.to_str()}/${check.to_str()}"
}

VStep1 := [VStep1((U64 -> VStep1)), VDone1({ w : { w : { a : U64, b : { a : List(U64), b : List(U64), c : List(U64) } }, o : List(U64) } })]

VStep2 := [VStep2((U64 -> VStep2)), VDone2({ a : List(U64), b : List(U64) })]

v_t2 : List(U64), U64, List(U64), U64 -> Try(List(U64), [Full, Bad(U64)])
v_t2 = |xa, xb, xc, k| if (k % 2 == 0) v_t3({ a: xa, b: xb, c: xc }, k) else v_t7({ a: xa, b: xb, c: xc }, k)

v_t7 : { a : List(U64), b : U64, c : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
v_t7 = |x, k| if (k == 998) v_t7(x, k + 1) else if (k % 2 == 0) v_t8(x, k) else v_t9(x, k)

v_t9 : { a : List(U64), b : U64, c : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
v_t9 = |x, k| if (k > 1000) Err(Bad(7)) else if (k == 999) v_t9(x, k + 1) else Ok(x.a.append(k))

v_t8 : { a : List(U64), b : U64, c : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
v_t8 = |x, k| if (k > 1000) Err(Bad(k)) else if (k == 999) v_t8(x, k + 1) else Ok(x.a.append(k))

v_t3 : { a : List(U64), b : U64, c : List(U64) }, U64 -> Try(List(U64), [Full, Bad(U64)])
v_t3 = |x, k| if (k == 998) v_t3(x, k + 1) else if (k > 1500) Err(Bad(k)) else v_t4(x.a, x.b, x.c, k)

v_t4 : List(U64), U64, List(U64), U64 -> Try(List(U64), [Full, Bad(U64)])
v_t4 = |xa, xb, xc, k| if (k == 998) v_t4(xa, xb, xc, k + 1) else match v_t5({ a: xa, b: xb, c: xc }, k) {
	Ok(w6) => Ok(w6.a)
	Err(_) => Err(Bad(7))
}

v_t5 : { a : List(U64), b : U64, c : List(U64) }, U64 -> Try({ a : List(U64), b : U64, c : List(U64) }, [Full, Bad(U64)])
v_t5 = |x, k| if (List.len(x.a) > 900) Err(Bad(k)) else if (k > 1000) Err(Full) else Ok({ ..x, a: x.a.append(k) })

# The list a round adds to comes out of a tag, and goes back into one.
w_case! : { a : List(U64), c : [Has(List(U64)), Gone] } => Str
w_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for _i in [4, 5, 6] {
		$s = match w_t1($s, 1) {
			Ok(w2) => { ..$s, c: Has(w2) }
			Err(_) => $s
		}
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.a) + sum(w_held($s.c))
	"w ${allocs.to_str()}/${check.to_str()}"
}

w_held : [Has(List(U64)), Gone] -> List(U64)
w_held = |t| match t {
	Has(v) => v
	Gone => []
}

w_t1 : { a : List(U64), c : [Has(List(U64)), Gone] }, U64 -> Try(List(U64), [Full])
w_t1 = |x, k| if (k > 1000) Err(Full) else Ok(w_held(x.c).append(k))

XHeld : [Has(List(U64)), Only(List(U64))]

XState : { a : List(U64), c : XHeld, d : { b : List(U64) } }

x_new : U64 -> XState
x_new = |n| { a: fresh(n), c: if (n > 100) Only(fresh(n)) else Has(fresh(n)), d: { b: fresh(n) } }

x_held : XHeld -> List(U64)
x_held = |t| match t {
	Has(v) => v
	Only(v) => v
}

# Two failures share a way out. One helper was given a record holding the list,
# and the other was given nothing yet.
x_case! : XState => Str
x_case! = |s| {
	var $s = s
	before = Host.alloc_count!()
	for i in [4, 9, 6] {
		$s = match x_t1($s, i) {
			Ok(x2) => x2
			Err(_) => $s
		}
	}
	allocs = Host.alloc_count!() - before
	check = sum($s.a) + sum(x_held($s.c)) + sum($s.d.b)
	"x ${allocs.to_str()}/${check.to_str()}"
}

x_t1 : XState, U64 -> Try(XState, [Full, Bad(U64)])
x_t1 = |x, k| {
	x3 = x_t4(x, k)?
	Ok(
		match x_t4(x3, k) {
			Ok(x5) => x5
			Err(_) => x3
		},
	)
}

x_t4 : XState, U64 -> Try(XState, [Full, Bad(U64)])
x_t4 = |x, k| if (k % 2 == 0) (
	if (k == 7) Err(Full) else Ok({
		..x,
		a: match x_t6(x.a, k) {
			Ok(x7) => x7
			Err(_) => x.a
		},
	})
) else (
	match x_t8(x.d, k) {
		Ok(x9) => Ok({ ..x, d: x9 })
		Err(e) => Err(e)
	}
)

x_t8 : { b : List(U64) }, U64 -> Try({ b : List(U64) }, [Full, Bad(U64)])
x_t8 = |x, k| {
	x10 = x_t6(x.b, k)?
	Ok({ ..x, b: x10 })
}

x_t6 : List(U64), U64 -> Try(List(U64), [Full, Bad(U64)])
x_t6 = |x, k| if (k > 1000) Err(Bad(k)) else Ok(x.append(k))

run! : Str => Str
run! = |input| {
	n = Str.count_utf8_bytes(input)
	cases = [
		a_case!({ w: { w: { a: { a: n, b: fresh(n), c: fresh(n) }, b: fresh(n), c: fresh(n) }, o: n }, o: n }),
		b_case!({ w: { w: { a: n, b: n, c: Has(fresh(n)) }, o: fresh(n) } }),
		c_case!({ w: { w: { a: n, b: fresh(n), c: fresh(n) }, o: fresh(n) } }),
		d_case!({ w: { a: fresh(n), b: n, c: n, d: fresh(n) }, o: n }),
		e_case!({ w: { w: { a: { a: Has(fresh(n)), b: Has(fresh(n)), c: fresh(n) }, b: n, c: fresh(n), d: fresh(n) } }, o: fresh(n) }),
		f_case!({ w: { a: fresh(n), b: fresh(n), c: Has(fresh(n)), d: fresh(n) }, o: n }),
		g_case!({ a: fresh(n), b: { a: { a: n, b: fresh(n), c: n }, b: fresh(n), c: Has(fresh(n)) }, c: fresh(n) }),
		h_case!({ w: { a: Has(fresh(n)), b: Has(fresh(n)) } }),
		i_case!({ w: { a: n, b: fresh(n), c: fresh(n), d: fresh(n) } }),
		j_case!({ w: { w: { a: fresh(n), b: Has(fresh(n)), c: fresh(n) }, o: n }, o: fresh(n) }),
		k_case!({ w: { a: Has(fresh(n)), b: fresh(n), c: { a: fresh(n), b: fresh(n), c: fresh(n) } }, o: n }),
		l_case!({ a: fresh(n), b: n, c: fresh(n) }),
		m_case!({ a: fresh(n), b: fresh(n), c: { a: fresh(n), b: fresh(n), c: fresh(n), d: fresh(n) } }),
		n_case!({ w: { a: { a: fresh(n), b: n, c: fresh(n) }, b: fresh(n), c: { a: n, b: n, c: fresh(n) } }, o: fresh(n) }),
		o_case!({ w: { a: n, b: Has(fresh(n)), c: fresh(n) }, o: fresh(n) }),
		p_case!({ w: { a: fresh(n), b: fresh(n), c: { a: n, b: fresh(n), c: fresh(n), d: n }, d: fresh(n) }, o: n }),
		q_case!({ w: { a: fresh(n), b: fresh(n) }, o: n }),
		r_case!({ w: { a: fresh(n + 11), b: fresh(n + 12), c: n } }),
		s_case!({ a: fresh(n + 7), b: { a: fresh(n + 8), b: fresh(n + 9), c: n } }),
		t_case!({ w: { w: { a: { a: fresh(n + 14), b: fresh(n + 15), c: fresh(n + 16) }, b: fresh(n + 17), c: n }, o: n }, o: fresh(n + 18) }),
		u_case!({ w: { w: { a: { a: fresh(n), b: fresh(n), c: n, d: fresh(n) }, b: { a: fresh(n), b: fresh(n), c: fresh(n) } }, o: fresh(n) }, o: n }),
		v_case!({ w: { w: { a: fresh(n), b: n, c: fresh(n) }, o: n } }),
		w_case!({ a: fresh(n), c: Has(fresh(n)) }),
		x_case!(x_new(n)),
	]
	Str.join_with(cases, ", ")
}
