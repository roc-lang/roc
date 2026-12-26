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

push_rest = |{ items, ..rest }, x| { ..rest, items: items.append(x) }

without_items = |{ items: _, ..rest }| rest

restore_items = |f, r| { ..f(r), items: r.items.append("restored") }

both = |{ a, ..x }, { b, ..y }| ({ ..x, a: a + 1 }, { ..y, b: b + 1 })

# Nothing calls this: declaring it is enough to give the nominal an argument that
# names a field the nominal's declaration names too.
retag = |Main.Bag.{ tag, ..rest }| Main.Bag.{ ..rest, tag: tag.concat("!") }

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

# A function value's row variable stands for a record naming the field written
# outside it.
expect {
    r = { count: 7.U64, items: ["kept"] }
    restored = restore_items(without_items, r)
    restored.items == ["kept", "restored"] and restored.count == 7 and without_items(r).count == 7
}

# Each rest holds the field its own pattern takes out of the record.
expect {
    (p, q) = both({ a: 1.U64, b: 2.U64 }, { a: 3.U64, b: 4.U64 })
    p == { a: 2, b: 2 } and q == { a: 3, b: 5 }
}
