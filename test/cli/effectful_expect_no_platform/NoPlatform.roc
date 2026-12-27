double : I64 -> I64
double = |n| n * 2

expect double(2) == 4

expect! double(1) + 1 == 3
