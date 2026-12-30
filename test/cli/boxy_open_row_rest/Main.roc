Main := [].{
    # A recursive nominal whose record stores its recursive fields in boxes,
    # while the rest of its row on its own stores them inline.
    Big := [Tip, Fork({ value : I64, left : Big, right : Big })]

    # A recursive nominal whose own record stores its recursive fields in
    # boxes, while the larger record holding them stores them inline.
    Tree := [Leaf, Node({ left : Tree, right : Tree })]

    # A nominal whose backing extends its argument.
    Bag(r) := { tag : Str, ..r }
}

items_of = |r| r.items

with_n = |r| { ..r, n: 1.I64 }

bump = |r| { ..r, value: r.value + 1 }

strip = |{ value: _, ..rest }| rest

push = |r, x| { ..r, items: r.items.append(x) }

push_rest = |{ tag: _, ..rest }, x| { ..rest, items: rest.items.append(x) }

without_items = |{ items: _, ..rest }| rest

recount = |f, r| { ..f(r), count: r.count + r.items.len() }

swap = |{ a, ..x }, { b, ..y }| ({ ..x, b: b + a }, { ..y, a: a + b })

untag = |Main.Bag.{ tag, ..rest }| (tag, rest)

strips : r -> List({ items : U64, ..r } -> r)
strips = |_| [|{ items: _, ..rest }| rest]

count_strips = |{ n: _, ..rest }| strips(rest).len()

same : { ..a } -> { ..a }
same = |r| r

sum_big : Main.Big -> I64
sum_big = |b| match b {
    Tip => 0
    Fork(rec) => rec.value + sum_big(rec.left) + sum_big(rec.right)
}

bump_big : Main.Big -> Main.Big
bump_big = |b| match b {
    Tip => Tip
    Fork(rec) => Fork(bump(rec))
}

leaves : Main.Tree -> U64
leaves = |t| match t {
    Leaf => 1
    Node(rec) => leaves(rec.left) + leaves(rec.right)
}

# An open row's record that dies after a field is taken releases its rest.
expect {
    r = { tag: "a long heap allocated tag string", items: ["first long heap allocated string"], n: 0.I64 }
    s = with_n(r)
    appended = items_of(s).append("second long heap allocated string")
    fresh = items_of(with_n({ tag: "another long heap allocated tag", items: ["x"], n: 0.I64 })).append("y")
    appended.len() == 2 and s.n == 1 and r.items.len() == 1 and fresh == ["x", "y"]
}

# The rest leaves the recursion boxes of a record on a size cycle.
expect {
    leaf = Main.Big.Tip
    big = Main.Big.Fork({ value: 1, left: Main.Big.Fork({ value: 2, left: leaf, right: leaf }), right: leaf })
    sum_big(bump_big(bump_big(big))) == 5 and sum_big(big) == 3
}

# The rest enters the recursion boxes of a record on a size cycle.
expect {
    t = Main.Tree.Node(strip({ value: 7.I64, left: Main.Tree.Node({ left: Main.Tree.Leaf, right: Main.Tree.Leaf }), right: Main.Tree.Leaf }))
    leaves(t) == 3
}

# Updates keep the record's other fields, shared or not.
expect {
    r = { tag: "a long heap allocated tag string", items: [] }
    s = { tag: "another long heap allocated tag", count: 7.U64, items: ["kept"] }
    pushed = push(push(r, "first"), "second")
    rested = push_rest(s, "next")
    pushed.items == ["first", "second"] and pushed.tag == r.tag and rested.items == ["kept", "next"] and rested.count == 7 and s.items == ["kept"]
}

# A row naming no fields over the empty record.
expect {
    same({}) == {} and same({ items: ["kept"] }).items == ["kept"]
}

# A rest a function value returns is updated with a field left in it.
expect {
    r = { count: 7.U64, items: ["kept"] }
    recount(without_items, r) == { count: 8 } and r.items == ["kept"]
}

# Each rest is updated with the field the other pattern takes out.
expect {
    (p, q) = swap({ a: 1.U64, b: 2.U64 }, { a: 3.U64, b: 4.U64 })
    p == { b: 5 } and q == { a: 5 }
}

# A nominal's rest is the record its argument names.
expect {
    untag(Main.Bag.{ tag: "a long heap allocated tag string", count: 7.U64 }) == ("a long heap allocated tag string", { count: 7 })
}

# The functions in the list take a record with a second `items`, which no value
# has, so they compile and nothing calls them.
expect {
    count_strips({ n: 1.U64, items: 3.U64 }) == 1 and count_strips({ n: 1.U64, items: "three" }) == 1
}
