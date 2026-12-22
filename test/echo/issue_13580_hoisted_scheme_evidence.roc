# repro for https://github.com/roc-lang/roc/issues/13580
# `Q.ready(view)` depends on nothing in `check`, but the parser its requirement
# needs is a requirement of `check`'s own scheme, so it is evaluated in
# `check`'s body rather than as a caller-less compile-time root.
import Issue13580Q

View : { kind : [Admin, Member] }

view : View -> View
view = |m| m

check = |{}| Issue13580Q.ready(view)

shown : Issue13580Q.Prepared(out) -> Str
shown = |p| p.text()

case : Str -> { name : Str, check : Str }
case = |name| { name, check: shown(check({})) }

main! = |_args| {
	echo!("${case("a").check}\n")
	Ok({})
}
