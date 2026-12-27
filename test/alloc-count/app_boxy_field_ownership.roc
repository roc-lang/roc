app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Each loop rebuilds a value around a list appended to the list it replaces.
# Every shape below must move that list out of the value it rebuilds, so
# appends stay in place. This pins allocations, not noisy elapsed time.

# A record update over an open row, on the record and on a pattern's rest.
push_open = |r, x| { ..r, items: r.items.append(x) }

push_rest = |{ tag, ..rest }, x| ({ ..rest, items: rest.items.append(x) }, tag)

# A generic helper returning a field of a nominal payload.
Pair(a) := { first : a, items : List(a) }

items_of : Pair(a) -> List(a)
items_of = |{ first: _, items }| items

grow_pair : [Wrap(Pair(a)), Empty], a -> List(a)
grow_pair = |value, x| match value {
    Wrap(pair) => items_of(pair).append(x)
    Empty => [x]
}

# A record whose other field is a recursive nominal.
Node := { next : [More(Node), End], label : Str }

push_node : { node : Node, items : List(a) }, a -> { node : Node, items : List(a) }
push_node = |{ node, items }, x| { node, items: items.append(x) }

open_len : U64 -> U64
open_len = |n| {
    var $r = { tag: "plans", items: [] }
    var $index = 0.U64
    while $index < n {
        $r = push_open($r, "Hello")
        $index = $index + 1
    }
    $r.items.len()
}

rest_len : U64 -> U64
rest_len = |n| {
    var $r = { count: 7.U64, items: [] }
    var $index = 0.U64
    while $index < n {
        (next, _) = push_rest({ tag: "rest", count: $r.count, items: $r.items }, "Hello")
        $r = next
        $index = $index + 1
    }
    $r.items.len() + $r.count - 7
}

pair_len : U64 -> U64
pair_len = |n| {
    var $items = []
    var $index = 0.U64
    while $index < n {
        $items = grow_pair(Wrap(Pair.{ first: "plans", items: $items }), "Hello")
        $index = $index + 1
    }
    $items.len()
}

node_len : U64 -> U64
node_len = |n| {
    var $r = { node: Node.{ next: End, label: "plans" }, items: [] }
    var $index = 0.U64
    while $index < n {
        $r = push_node($r, "Hello")
        $index = $index + 1
    }
    $r.items.len()
}

measure! : (U64 -> U64), U64 => Str
measure! = |grow, n| {
    before = Host.alloc_count!()
    len = grow(n)
    allocations = Host.alloc_count!() - before
    Str.inspect(len == n and allocations <= 64)
}

run! : Str => Str
run! = |input| {
    n = Str.count_utf8_bytes(input).to_u64() * 64
    "open: ${measure!(open_len, n)}, rest: ${measure!(rest_len, n)}, pair: ${measure!(pair_len, n)}, node: ${measure!(node_len, n)}"
}
