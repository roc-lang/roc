# repro for https://github.com/roc-lang/roc/issues/13723
#
# `Lib.Nom.is_eq` is bound to a computed where-constrained callable in another
# module. Comparing two `Lib.Nom` values with `==` from this module calls it,
# so `A == B` compares scores 2 and 3 and prints `False`.
import Lib

main! = |args| {
	z = args.len().to_i64_wrap() * 0.I64
	a = if z == 0 Lib.Nom.A else Lib.Nom.B
	b = if z == 0 Lib.Nom.B else Lib.Nom.A
	echo!(if a == b "True" else "False")
	Ok({})
}
