# Issue 14023: a record whose only refcounted field is passed to List.set,
# with the record read again in the `??` fallback, while another argument
# of the call comes from a closure call.

State : { open : List(U64), done : Bool }

update_at : State, U64, (U64 -> U64) -> State
update_at = |s, i, f| { ..s, open: s.open.set(i, f(1)) ?? s.open }

main! = |_args| {
	inc = |x| x + 1
	hit = update_at({ open: [1, 2], done: Bool.False }, 0, inc)
	miss = update_at({ open: [1, 2], done: Bool.True }, 5, inc)
	echo!("${Str.inspect(hit.open)} ${Str.inspect(miss.open)}")
	Ok({})
}
