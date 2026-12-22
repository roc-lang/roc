even : U64 -> Bool
even = |n| if n == 0 True else odd(n - 1)

odd : U64 -> Bool
odd = |n| if n == 0 False else even(n - 1)

head_or : List(U64) -> U64
head_or = |xs| match xs {
    [first, .. as _rest] => first
    [] => 0
}

expect! even(4)
