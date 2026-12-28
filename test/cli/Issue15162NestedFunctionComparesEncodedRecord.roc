Counter := { k : Str }.{
    is_eq : _
    encoder_for : _
}

compare_nested = |s| {
    r = { z: [] }
    encoded = Json.to_str(r)
    is_one = |b| r == { z: [{ k: b }] }
    same = is_one(s)
    counters : List(Counter)
    counters = r.z
    (encoded, same, counters.len())
}

expect compare_nested("a") == ("{\"z\":[]}", False, 0)

main! = |_| Ok({})
