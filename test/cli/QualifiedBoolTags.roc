## `Bool.True` and `Bool.False` mean the same values as `True` and `False`, both
## as expressions and as match patterns.
QualifiedBoolTags :: {}.{}

describe_qualified = |value| match value {
	Bool.True => "yes"
	Bool.False => "no"
}

describe_bare : Bool -> Str
describe_bare = |value| match value {
	True => "yes"
	False => "no"
}

flip = |value| match value {
	Bool.True => Bool.False
	Bool.False => Bool.True
}

both = |pair| match pair {
	(Bool.True, Bool.True) => "both"
	(Bool.True, _) | (_, Bool.True) => "one"
	_ => "neither"
}

expect describe_qualified(Bool.True) == "yes"
expect describe_qualified(Bool.False) == "no"
expect describe_qualified(True) == "yes"
expect describe_qualified(False) == "no"
expect describe_bare(Bool.True) == "yes"
expect describe_bare(Bool.False) == "no"
expect flip(Bool.True) == False
expect flip(False) == Bool.True
expect both((Bool.True, True)) == "both"
expect both((False, Bool.True)) == "one"
expect both((Bool.False, False)) == "neither"
expect Str.inspect([Bool.True, Bool.False, True]) == "[True, False, True]"
