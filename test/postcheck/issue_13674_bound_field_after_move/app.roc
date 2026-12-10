app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/13674
# `after` binds a field holding a Str, moves the state into `push`, and reads
# the binding once `push` returns. The binding only borrows the field, and
# nothing reads `items` after the call, so `push` appends to `items` in place
# and `n` calls allocate a number of times that grows less than linearly in n.
Props : { label : Str, wide : Bool }

State : { items : List(U64), props : Props }

push : State, U64 -> State
push = |state, k| { ..state, items: state.items.append(k) }

after : State, U64 -> State
after = |state, k| {
	props = state.props
	next = push(state, k)
	if props.wide next else push(next, 0)
}

probe : U64 -> U64
probe = |n| {
	var $state = { items: [], props: { label: "a label long enough to be on the heap", wide: True } }
	var $k = 0.U64
	while $k < n {
		$state = after($state, $k)
		$k = $k + 1
	}
	$state.items.len()
}
