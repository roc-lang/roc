Meters := [Meters(U64)].{
    saved : {} -> ({} -> Str)
    saved = |_| describe(Meters.Meters(7))
}

describe : a -> ({} -> Str)
describe = |value| |_| Str.inspect(value)
