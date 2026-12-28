//! Regression test for https://github.com/roc-lang/roc/issues/13510.
//!
//! A closure that captures a value and passes it to an effectful function
//! annotated with a wildcard nominal argument (`Outer(_) => Str`) checks
//! cleanly and must lower through Monotype specialization.
const harness = @import("lower_to_lir_harness.zig");

test "issue 13510: closure calling an effectful function annotated with a wildcard nominal argument lowers to LIR" {
    try harness.expectLowersToLirWithOptions(
        \\Outer(inner) := { inner : inner }.{
        \\    open! = |outer| {
        \\        _ = outer.inner.send!([])
        \\        Ok({})
        \\    }
        \\}
        \\
        \\Inner(conn) := { conn : conn }.{
        \\    send! = |inner, bytes| inner.conn.write!(bytes)
        \\}
        \\
        \\Conn :: [Conn].{
        \\    write! = |_conn, _bytes| {}
        \\}
        \\
        \\page! : Outer(_) => Str
        \\page! = |_outer| "page"
        \\
        \\run! = |outer, handler!| {
        \\    _ = outer.open!()
        \\    handler!()
        \\}
        \\
        \\route! = |outer| run!(outer, || page!(outer))
        \\
        \\main! = |_args| {
        \\    outer = Outer.{ inner: Inner.{ conn: Conn.Conn } }
        \\    text = route!(outer)
        \\    echo!(text)
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .lss });
}
