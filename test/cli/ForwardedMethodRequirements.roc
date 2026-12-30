## Methods without annotations whose types only the methods they call in turn
## decide. A method that forwards a call says nothing about the call's result
## by itself, so a specialization has to follow every requirement of the
## methods it selects, through recursion too.
Owner := { name : Str }

## The value passed from `first` to `second` has a type that only the last
## method of the chain below `first` states.
Forwards := [Forwards].{
	outer = |t, x| t.middle(x)
	middle = |t, x| t.second(t.first(x))
	first = |t, x| t.first_end(x)
	second = |t, x| t.second_end(x)
	first_end = |_, x| x
	second_end = |_, x| x
}

## One method called on its own result.
Repeats := [Repeats].{
	outer = |t, x| t.middle(x)
	middle = |t, x| t.wrap(t.wrap(x))
	wrap = |t, x| t.wrap_end(x)
	wrap_end = |_, x| x
}

## `restart` passes a new empty list back to `walk`, whose element type only
## `size` states.
Restarts := [Restarts].{
	size : Restarts, List(Owner) -> U64
	size = |_, list| list.len()
	walk = |t, x| if (x.len() < 2) t.size(x) else if (x.len() == 2) t.restart(x.drop_first(1)) else t.walk(x.drop_first(1))
	restart = |t, x| if (x.is_empty()) t.size(x) + 10 else t.walk([]) + 100
}

## The same with the calls in the other order.
RestartsLast := [RestartsLast].{
	size : RestartsLast, List(Owner) -> U64
	size = |_, list| list.len()
	walk = |t, x| if (x.len() < 2) t.size(x) else if (x.len() > 2) t.walk(x.drop_first(1)) else t.restart(x)
	restart = |t, x| if (x.is_empty()) t.size(x) + 10 else t.walk([]) + 100
}

## The result of a method that calls its caller again is what another call in
## the caller takes.
Alternates := [Alternates].{
	size : Alternates, List(Owner) -> U64
	size = |_, list| list.len()
	grow = |_, n| n + 1
	walk = |t, x| if (x.is_empty()) t.size(x) else t.grow(t.other(x))
	other = |t, x| t.walk(x.drop_first(1))
}

## A method that returns the same error itself as the one it passes on.
SameError := [SameError].{
	first = |_, x| if (x == 3) Err(Bad) else Ok(x)
	second = |t, x| {
		v = t.first(x)?
		if (v == 9) Err(Bad) else Ok(v)
	}
	third = |t, x| {
		v = t.second(x)?
		Ok(v)
	}
	run = |t, x| t.third(x)
}

owners : List(Owner)
owners = [{ name: "Ada" }, { name: "Bob" }, { name: "Cy" }]

expect Forwards.Forwards.outer("a") == "a"
expect Forwards.Forwards.outer(2.U64) == 2
expect Repeats.Repeats.outer("a") == "a"
expect Restarts.Restarts.walk(owners) == 100
expect RestartsLast.RestartsLast.walk(owners) == 100
expect Alternates.Alternates.walk(owners) == 3
expect SameError.SameError.run(owners.len()) == Err(Bad)
expect SameError.SameError.run(owners.len() + 1) == Ok(4)
