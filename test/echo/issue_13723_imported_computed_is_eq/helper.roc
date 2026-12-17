# repro for https://github.com/roc-lang/roc/issues/13723
#
# The imported computed methods reached without a dispatch of their own: a
# generic helper calls `Lib.Nom.is_eq` through its `where` clause, and
# `Str.inspect` calls `Show.Pip.to_inspect`, an override bound to a computed
# callable in another module.
import Lib
import Show

same_and_score : a, a -> (Bool, I64) where [a.is_eq : a, a -> Bool, a.score : a -> I64]
same_and_score = |x, y| (x == y, x.score() + y.score())

main! = |args| {
	z = args.len().to_i64_wrap() * 0.I64
	a = if z == 0 Lib.Nom.A else Lib.Nom.B
	b = if z == 0 Lib.Nom.B else Lib.Nom.A
	(same, total) = same_and_score(a, b)
	p = if z == 0 Show.Pip.Q else Show.Pip.P
	echo!("${Str.inspect(same)} ${total.to_str()} ${Str.inspect(p)}")
	Ok({})
}
