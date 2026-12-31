Recursion := [Token].{
	spin : Recursion -> U64
	spin = |x| via_method(x)
}

via_method : t -> U64 where [t.spin : t -> U64]
via_method = |x| x.spin()

even : U64 -> Bool
even = |n| if (n == 0) True else odd(n - 1)

odd : U64 -> Bool
odd = |n| if (n == 0) False else even(n - 1)

local : U64 -> U64
local = |n| {
	again = |i| if (i == 0) 0 else again(i - 1)
	again(n)
}
