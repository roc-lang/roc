app [main!] {}

# `rebuild` returns a closure whose capture is a whole `Big`. Two boxed closures
# call it in tail position and hand it their own allocation to repack:
# `from_big`'s allocation has room for that capture, and `from_small`'s holds
# only a `U64`.

Eight : { a : U64, b : U64, c : U64, d : U64, e : U64, f : U64, g : U64, h : U64 }

Big : { p : Eight, q : Eight, r : Eight, s : Eight }

eight : U64 -> Eight
eight = |n| { a: n, b: n, c: n, d: n, e: n, f: n, g: n, h: n }

fill : U64 -> Big
fill = |n| { p: eight(n), q: eight(n + 1), r: eight(n + 2), s: eight(n + 3) }

rebuild : Big, U64 -> Box((U64 -> U64))
rebuild = |big, k| if (k > 0) rebuild({ ..big, s: eight(big.s.a + k) }, k - 1) else Box.box(|x| x + big.p.a + big.q.b + big.r.c + big.s.d + big.p.e + big.q.f + big.r.g + big.s.h)

from_big : Big -> Box((U64 -> Box((U64 -> U64))))
from_big = |big| Box.box(|n| rebuild({ ..big, p: eight(big.q.a + n) }, n))

from_small : U64 -> Box((U64 -> Box((U64 -> U64))))
from_small = |s| Box.box(|n| rebuild(fill(s + n), n))

# `from_small` is reached only through this closure, so its boxed closure is
# lowered after `from_big`'s.
later : U64 -> Box((U64 -> Box((U64 -> Box((U64 -> U64))))))
later = |s| Box.box(|n| from_small(s + n))

main! = |args| {
	n = args.len()
	b = Box.unbox(from_big(fill(n)))(n)
	s0 = Box.unbox(later(n))(0)
	s1 = Box.unbox(later(n))(1)
	s2 = Box.unbox(later(n))(2)
	s3 = Box.unbox(later(n))(3)
	r0 = Box.unbox(s0)(0)
	r1 = Box.unbox(s1)(1)
	r2 = Box.unbox(s2)(2)
	r3 = Box.unbox(s3)(3)
	for f in [b, r0, r1, r2, r3] {
		echo!(Box.unbox(f)(1).to_str())
	}
	Ok({})
}
