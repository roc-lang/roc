LocalTypeNestedScopes :: [].{}

import LocalTypeNestedScopesLib

Apple := [Apple(Str)].{
	label : () -> Str
	label = || "apple"
}

Pear := [Pear].{
	label : () -> Str
	label = || "pear"
}

Fig := [Fig(U64)].{
	label : () -> Str
	label = || "fig"
}

apple : Apple
apple = Apple.Apple("a")

fig : Fig
fig = Fig.Fig(1)

expect LocalTypeNestedScopesLib.reads_outer(apple, Pear.Pear)("s") == Ok("shiapple")
expect LocalTypeNestedScopesLib.reads_outer(Pear.Pear, apple)("s") == Ok("shipear")
expect LocalTypeNestedScopesLib.reads_outer_plain(apple, Pear.Pear)("s") == Ok("shiapple")
expect LocalTypeNestedScopesLib.reads_both(apple, Pear.Pear)("s") == Ok("shiapplepear")
expect LocalTypeNestedScopesLib.reads_both(Pear.Pear, apple)("s") == Ok("shipearapple")
expect LocalTypeNestedScopesLib.reads_first(apple, Pear.Pear, fig)("s") == Ok("shiapple")
expect LocalTypeNestedScopesLib.reads_second(apple, Pear.Pear, fig)("s") == Ok("shipear")
expect LocalTypeNestedScopesLib.reads_first_second(apple, Pear.Pear, fig)("s") == Ok("shiapplepear")
expect LocalTypeNestedScopesLib.reads_first_third(apple, Pear.Pear, fig)("s") == Ok("shiapplefig")
expect LocalTypeNestedScopesLib.reads_all(apple, Pear.Pear, fig)("s") == Ok("shiapplepearfig")
expect LocalTypeNestedScopesLib.reads_both_twice(apple, Pear.Pear, fig) == "1hiapplepear2hiapplefig"
expect LocalTypeNestedScopesLib.through_caller(apple, fig)("s") == Ok("shiapplefig")
expect LocalTypeNestedScopesLib.through_caller_swapped(apple, fig)("s") == Ok("shifigapple")
expect LocalTypeNestedScopesLib.leaves_declarer(apple) == "apple"
expect LocalTypeNestedScopesLib.leaves_declarer(Pear.Pear) == "pear"
expect LocalTypeNestedScopesLib.leaves_with_helper(Pear.Pear) == "pearpearpearpearpearpear"
expect LocalTypeNestedScopesLib.leaves_with_equality(apple)
expect LocalTypeNestedScopesLib.leaves_with_equality(Pear.Pear) == False
expect LocalTypeNestedScopesLib.leaves_with_type(apple) == "apple"
expect LocalTypeNestedScopesLib.leaves_with_literal(1.U64) == "141"
expect LocalTypeNestedScopesLib.leaves_with_literal(1.Dec) == "14.01.0"
expect LocalTypeNestedScopesLib.converts_literals(1.U64) == "141"
expect LocalTypeNestedScopesLib.converts_in_sibling(1.U64) == "1414"
expect LocalTypeNestedScopesLib.converts_recursively(1.U64) == "488828"
expect LocalTypeNestedScopesLib.encodes_with_outer_state(LocalTypeNestedScopesLib.log("s"), "hi") == "shik"
expect LocalTypeNestedScopesLib.leaves_two(apple, Pear.Pear) == "applepear"
expect LocalTypeNestedScopesLib.leaves_two(Pear.Pear, fig) == "pearfig"
