app [main!] { pf: platform "./static-lib-platform/main.roc" }

# The derived parser, encoder, `is_eq`, `to_hash` and `Str.inspect` of a
# recursive type, on values nested far deeper than one wasm frame per level
# allows. The depth depends on `seed` so that the values are built at runtime.

Tree := { kids : List(Tree) }.{
    parser_for : _
    encoder_for : _
    is_eq : _
    to_hash : _
}

build : U64 -> Tree
build = |n| {
    var $t = Tree.{ kids: [] }
    var $i = 0
    while $i < n {
        $t = Tree.{ kids: [$t] }
        $i = $i + 1
    }
    $t
}

parse : Str -> Try(Tree, [InvalidJson(Str)])
parse = |json| Json.parse(json)

# A type whose values are compared and hashed through a Dict of themselves.
Dir := { entries : Dict(Str, Dir) }.{
    is_eq : _
    to_hash : _
}

nest : U64 -> Dir
nest = |n| {
    var $d = Dir.{ entries: Dict.empty() }
    var $i = 0
    while $i < n {
        $d = Dir.{ entries: Dict.empty().insert("a name long enough to live on the heap", $d) }
        $i = $i + 1
    }
    $d
}

main! = |seed| {
    n = 20_000 + seed
    tree = build(n)
    json = "${Str.repeat("{\"kids\":[", n)}{\"kids\":[]}${Str.repeat("]}", n)}"
    inspected = "${Str.repeat("{ kids: [", n)}{ kids: [] }${Str.repeat("] }", n)}"

    parsed = parse(json) == Ok(tree)
    encoded = Json.to_str(tree) == json
    equal = tree == build(n) and tree != build(n + 1)
    hashed = Set.empty().insert(tree).insert(build(n)).insert(build(n + 1)).len() == 2
    shown = Str.inspect(tree) == inspected
    dirs = nest(n) == nest(n) and nest(n) != nest(n + 1)
    dirs_hashed = Set.empty().insert(nest(n)).insert(nest(n)).len() == 1

    if parsed and encoded and equal and hashed and shown and dirs and dirs_hashed {
        "ok"
    } else {
        "parsed ${Str.inspect(parsed)} encoded ${Str.inspect(encoded)} equal ${Str.inspect(equal)} hashed ${Str.inspect(hashed)} shown ${Str.inspect(shown)} dirs ${Str.inspect(dirs)} dirs hashed ${Str.inspect(dirs_hashed)}"
    }
}
