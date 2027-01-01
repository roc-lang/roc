DerivedTraversalDeepMap :: [].{}

ConsList(a) := [Nil, Cons(a, ConsList(a))].{
	fold : _
	map : _
	map_with_index : _
}

count_down : U64, ConsList(U64) -> ConsList(U64)
count_down = |n, rest| if (n == 0) rest else count_down(n - 1, ConsList.Cons(n, rest))

# The recursive call of a derived `map` is a tail call modulo cons, so a
# million-element list maps without a million stack frames.
expect count_down(1_000_000, ConsList.Nil).map(|n| n * 2).fold(0, |sum, n| sum + n) == 1_000_001_000_000

expect count_down(1_000_000, ConsList.Nil).map_with_index(|n, index| n - index).fold(0, |sum, n| sum + n) == 1_000_000
