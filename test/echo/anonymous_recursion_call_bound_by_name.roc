# Each `List.map` call holds a lambda whose parameter has an anonymous
# recursive type, so the call crashes where it runs. `helper` and `f` are
# never called, so they never crash; binding `s` runs its call, which crashes
# there, after "before 7" and before "after".
helper = |_| List.map([Nil], |x| if x == Cons(x) 1.U64 else 0)

main! = |args| {
	f = |_| List.map([Nil], |x| if x == Cons(x) 1.U64 else 0)
	n = if List.len(args) > 100 List.len(f(0)) + List.len(helper(0)) else 7
	echo!("before ${n.to_str()}")
	s = List.map([Nil], |x| if x == Cons(x) 1.U64 else 0)
	echo!("after ${List.len(s).to_str()}")
	Ok({})
}
