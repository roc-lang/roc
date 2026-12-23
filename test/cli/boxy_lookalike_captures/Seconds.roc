Seconds := [Seconds(U64)].{
    saved : {} -> ({} -> Str)
    saved = |_| describe(Seconds.Seconds(7))
}

describe : a -> ({} -> Str)
describe = |value| |_| Str.inspect(value)
