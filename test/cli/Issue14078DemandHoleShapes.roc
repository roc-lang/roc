# Repro for issue 14078
#
# No function here reads its `List(a)`, so each specialization leaves the
# list's item type out, wherever the parameter's type holds that list.
Issue14078DemandHoleShapes := {}

Key(a) : { salt : U64, items : List(a) }

Rec(a) := { salt : U64, children : List(Rec(a)), items : List(a) }.{
	ignore : Rec(a), Rec(a) -> U64
	ignore = |_, _| 1
}

rec : List(Rec(Str)), Str -> Rec(Str)
rec = |children, item| Rec.{ salt: 1, children, items: [item] }

long : Str
long = "a string too long to be stored without an allocation"

key : Str -> Key(Str)
key = |item| { salt: 1, items: [item] }

in_tuple : (U64, List(a)), Bool -> U64
in_tuple = |_, flag| if (flag) 2 else 3

in_nested_record : { outer : Key(a), name : Str } -> U64
in_nested_record = |_| 4

in_list : List(Key(a)) -> U64
in_list = |_| 5

in_box : Box(Key(a)) -> U64
in_box = |_| 6

count : List(List(a)) -> U64
count = |lists| lists.len()

swap_loop : Key(a), Key(a), U64 -> U64
swap_loop = |x, y, n| if (n == 0) 7 else swap_loop(y, x, n - 1)

Named(a) : { name : Str, items : List(a) }

fresh : Str -> Named(Str)
fresh = |item| { name: item.concat("!"), items: [item, item.concat("?")] }

self_tail : Named(a), Str, U64 -> U64
self_tail = |_, item, n| if (n == 0) 9 else self_tail(fresh(item), item, n - 1)

# Each call below replaces its caller's frame, so no frame is left to release
# the list or record it passes.
start_list : Str, U64 -> U64
start_list = |item, n| if (n == 0) 0 else end_list([item, item.concat("!")], n - 1)

end_list : List(a), U64 -> U64
end_list = |items, n| if (n == 0) items.len() else start_list(long, n - 1)

start_record : Str, U64 -> U64
start_record = |item, n| if (n == 0) 0 else swap_records(fresh(item), fresh(long), 3, n - 1)

swap_records : Named(a), Named(a), U64, U64 -> U64
swap_records = |x, y, swaps, n| if (swaps == 0) end_record(x, n) else swap_records(y, x, swaps - 1, n)

end_record : Named(a), U64 -> U64
end_record = |_, n| if (n == 0) 10 else start_record(long, n - 1)

# ARC tracks parameter ownership for the first sixteen parameters.
seventeenth : U64, U64, U64, U64, U64, U64, U64, U64, U64, U64, U64, U64, U64, U64, U64, U64, List(a) -> U64
seventeenth = |_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _| 8

expect Rec.ignore(rec([rec([], long)], long), rec([], "short")) == 1

expect in_tuple((1, [long]), True) + in_tuple((1, [2.U8]), False) == 5

expect in_nested_record({ outer: key(long), name: long }) == 4

expect in_list([key(long), key("short")]) == 5

expect in_box(Box.box(key(long))) == 6

expect count([[long], []]) + count([[1.U8], [2, 3], []]) == 5

expect swap_loop(key(long), key("short"), 5) == 7

expect seventeenth(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, [long]) == 8

expect self_tail({ name: long, items: [1.U8] }, long, 5) == 9

expect start_list(long, 5) == 2

expect start_list(long, 100_000) == 0

expect start_record(long, 5) == 10

expect start_record(long, 10_000) == 0
