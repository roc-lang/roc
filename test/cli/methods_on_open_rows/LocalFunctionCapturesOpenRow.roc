# A local function that captures a record or tag union ending in `..r`
# compares it with the requirement its enclosing function states for `r`, so
# two equal values compare as equal.

LocalFunctionCapturesOpenRow :: [].{}

same : { id : Str, ..r }, { id : Str, ..r } -> Bool where [r.is_eq : r, r -> Bool]
same = |a, b| {
	equals_a = |x| a == x
	equals_a(b)
}

same_tag : [A(Str), ..r], [A(Str), ..r] -> Bool where [r.is_eq : r, r -> Bool]
same_tag = |a, b| {
	equals_a = |x| a == x
	equals_a(b)
}

expect same({ id: "i", name: "x" }, { id: "i", name: "x" }) == Bool.True
expect same({ id: "i", name: "x" }, { id: "i", name: "y" }) == Bool.False
expect same_tag(B("q"), B("q")) == Bool.True
expect same_tag(B("q"), A("q")) == Bool.False
