## Runtime behavior of non-exhaustive nominal types, which is the same as
## for the same declarations without the `..`.
NonExhaustiveNominalRuntime := {}

Origin := [ListMap, IterMap, ListSort, ..]

describe : Origin -> Str
describe = |origin| match origin {
    ListMap => "list map"
    IterMap => "iter map"
    ListSort => "list sort"
    _ => "other"
}

Single := [Only(U64), ..]

unwrap : Single -> U64
unwrap = |single| match single {
    Only(n) => n
    _ => 0
}

Never := [..]

either : Try(Str, Never) -> Str
either = |result| match result {
    Ok(s) => s
    Err(_) => "error"
}

origins : List(Origin)
origins = [Origin.ListMap, Origin.IterMap, Origin.ListSort]

expect origins.map(describe) == ["list map", "iter map", "list sort"]
expect [Single.Only(1), Single.Only(2)].map(unwrap) == [1, 2]
expect either(Ok("fine")) == "fine"
expect Str.inspect(Origin.ListSort) == "ListSort"
