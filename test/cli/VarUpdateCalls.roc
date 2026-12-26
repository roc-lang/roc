VarUpdateCalls :: [].{}

# Var update calls (design.md "Var Update Calls"): `$x->f(args)` written as a
# statement means `$x = $x.f(args)`, and used as a value means
# `{ (returned, $x) = $x.f(args); returned }`.

# A pseudo-random seed. `u8` returns the drawn byte and the advanced seed, in
# that order, so a var update call used as a value takes the byte.
Seed := { state : U64 }.{
    u8 : Seed -> (U8, Seed)
    u8 = |{ state }| {
        next = (state * 1103515245 + 12345) % 2147483648
        ((next % 256).to_u8_wrap(), { state: next })
    }

    skip : Seed, U64 -> Seed
    skip = |{ state }, steps| { state: state + steps }

    new : U64 -> Seed
    new = |state| { state: state }

    state_of : Seed -> U64
    state_of = |{ state }| state
}

# A stack whose `pop` returns the popped item and the remaining stack, and
# fails when the stack is empty.
Stack := { items : List(U64) }.{
    is_eq : _

    pop : Stack -> Try((U64, Stack), [Empty])
    pop = |{ items }| match items.last() {
        Ok(item) => Ok((item, { items: items.drop_last(1) }))
        Err(_) => Err(Empty)
    }

    push : Stack, U64 -> Stack
    push = |{ items }, item| { items: items.append(item) }

    checked_push : Stack, U64 -> Try(Stack, [Full])
    checked_push = |{ items }, item| if items.len() >= 3 Err(Full) else Ok({ items: items.append(item) })

    items_of : Stack -> List(U64)
    items_of = |{ items }| items
}

# Statement form: `$x->f(args)` means `$x = $x.f(args)`.
expect {
    var $list = [1.U64, 2]
    $list->append(3)
    $list->append(4)
    $list == [1, 2, 3, 4]
}

# Statement form in a loop body.
expect {
    var $total = []
    for n in [1.U64, 2, 3] {
        $total->append(n * 10)
    }
    $total == [10, 20, 30]
}

# A var update call written as a block's last line is a statement, so the
# block's value is `{}`.
expect {
    var $list = [1.U64]
    if True {
        $list->append(2)
    }
    $list == [1, 2]
}

# Expression form: `r = $x->f(args)` means `(r, $x) = $x.f(args)`.
expect {
    var $seed = Seed.new(42)
    first = $seed->u8()
    second = $seed->u8()
    expected_first = Seed.new(42).u8()
    expected_second = expected_first.1.u8()
    first == expected_first.0 and second == expected_second.0 and Seed.state_of($seed) == Seed.state_of(expected_second.1)
}

# Expression form inside a larger expression.
expect {
    var $seed = Seed.new(7)
    bytes = [$seed->u8(), $seed->u8()]
    (first, after_first) = Seed.new(7).u8()
    (second, after_second) = after_first.u8()
    bytes == [first, second] and Seed.state_of($seed) == Seed.state_of(after_second)
}

# `?` in the expression form: `r = $x->f(args)?` means `(r, $x) = $x.f(args)?`.
pop_two : Stack -> Try((U64, U64, Stack), [Empty])
pop_two = |stack| {
    var $stack = stack
    top = $stack->pop()?
    below = $stack->pop()?
    Ok((top, below, $stack))
}

expect pop_two(Stack.push(Stack.push(Stack.push({ items: [] }, 1), 2), 3)) == Ok((3, 2, { items: [1] }))
expect pop_two(Stack.push({ items: [] }, 1)) == Err(Empty)

# `?` in the statement form: `$x->f(args)?` means `$x = $x.f(args)?`.
push_all : Stack, List(U64) -> Try(Stack, [Full])
push_all = |stack, items| {
    var $stack = stack
    for item in items {
        $stack->checked_push(item)?
    }
    Ok($stack)
}

expect push_all({ items: [] }, [1, 2, 3]) == Ok({ items: [1, 2, 3] })
expect push_all({ items: [] }, [1, 2, 3, 4]) == Err(Full)

# When the call returns `Err`, the binding keeps its value: the `?` returns
# before anything is assigned.
push_reporting : Stack, U64 -> Try(Stack, [Full(List(U64))])
push_reporting = |stack, item| {
    var $stack = stack
    $stack->checked_push(item) ? |_| Full(Stack.items_of($stack))
    Ok($stack)
}

expect push_reporting({ items: [1, 2] }, 3) == Ok({ items: [1, 2, 3] })
expect push_reporting({ items: [1, 2, 3] }, 4) == Err(Full([1, 2, 3]))

pop_reporting : Stack -> Try(U64, [Empty(List(U64))])
pop_reporting = |stack| {
    var $stack = stack
    top = $stack->pop() ? |_| Empty(Stack.items_of($stack))
    Ok(top)
}

expect pop_reporting({ items: [] }) == Err(Empty([]))
expect pop_reporting({ items: [5] }) == Ok(5)

# A loop body written as the one var update call is a statement.
expect {
    var $list = []
    for n in [1.U64, 2] $list->append(n)
    $list == [1, 2]
}
