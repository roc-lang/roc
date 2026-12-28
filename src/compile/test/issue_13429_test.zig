//! Derived equality over a structural value that holds a recursive nominal
//! compares the nominal through a generated recursive helper. When the
//! structural operand still carries an open row while its body lowers, the
//! comparison is emitted after the body's instantiation graph is frozen, and
//! that emission must lower under `--specialize=yes` like any other.
//! Repro for https://github.com/roc-lang/roc/issues/13429
const harness = @import("lower_to_lir_harness.zig");

const recursive_nominal =
    \\N := [Leaf, Node(N)].{
    \\    is_eq : _
    \\}
    \\
;

fn expectLowersSpecialized(comptime app_body: []const u8) harness.LowerToLirHarnessError!void {
    try harness.expectLowersToLirWithOptions(recursive_nominal ++ app_body, .{ .specialization_strategy = .lss });
}

test "issue 13429: derived equality of a tag union holding a recursive nominal lowers when specialized" {
    try expectLowersSpecialized(
        \\leaf : U64 -> [A(N)]
        \\leaf = |_z| A(N.Leaf)
        \\
        \\node : U64 -> [A(N)]
        \\node = |_z| A(N.Node(N.Leaf))
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    echo!(Str.inspect((leaf(n) == node(n), leaf(n) != node(n))))
        \\    Ok({})
        \\}
    );
}

test "issue 13429: derived equality of an inferred record holding a recursive nominal lowers when specialized" {
    try expectLowersSpecialized(
        \\leaf = |_z| { id: N.Leaf }
        \\
        \\node = |_z| { id: N.Node(N.Leaf) }
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    echo!(Str.inspect((leaf(n) == node(n), leaf(n) != node(n))))
        \\    Ok({})
        \\}
    );
}

test "issue 13429: derived hashing of a tag union holding a recursive nominal lowers when specialized" {
    try harness.expectLowersToLirWithOptions(
        \\H := [Leaf, Node(H)].{
        \\    is_eq : _
        \\    to_hash : _
        \\}
        \\
        \\tagged : U64 -> [A(H)]
        \\tagged = |n| if (n == 0) A(H.Leaf) else A(H.Node(H.Leaf))
        \\
        \\Key :: { n : U64 }.{
        \\    is_eq : Key, Key -> Bool
        \\    is_eq = |a, b| a.n == b.n
        \\
        \\    to_hash : Key, Hasher -> Hasher
        \\    to_hash = |value, hasher| tagged(value.n).to_hash(hasher)
        \\}
        \\
        \\main! = |args| {
        \\    n = args.len()
        \\    keys = Set.empty().insert(Key.{ n: n }).insert(Key.{ n: n + 1 }).insert(Key.{ n: n })
        \\    echo!(keys.len().to_str())
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .lss });
}
