# A function that passes a row variable's requirement on to another function
# must state it in its own annotation, for each record type ending in the
# variable.

TwoRowRecordsForwardedRejected :: [].{}

both : { id : U64, ..r }, { key : U64, ..r } -> (Bool, Bool) where [r.is_eq : r, r -> Bool]
both = |x, y| (x == x, y == y)

forward : { id : U64, ..r }, { key : U64, ..r } -> (Bool, Bool)
forward = |x, y| both(x, y)

expect forward({ id: 1, b: 2 }, { key: 1, b: 2 }) == (Bool.True, Bool.True)
