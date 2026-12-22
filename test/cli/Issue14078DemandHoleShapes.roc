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
