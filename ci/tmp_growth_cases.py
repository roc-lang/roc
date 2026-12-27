p = "src/eval/test/eval_deep_nesting_tests.zig"
s = open(p, encoding="utf-8").read()
old = "memoryStressCases(cases ++ boxyVariants(&cases) ++ boxy_cases)"
assert s.count(old) == 1
s = s.replace(old, "memoryStressCases(cases ++ boxyVariants(&cases) ++ boxy_cases ++ growth_cases ++ boxyVariants(&growth_cases))")
s += '''
fn growthCase(comptime name: []const u8, comptime source: []const u8) TestCase {
    return .{ .name = name, .source_kind = .module, .source = source, .expected = .{ .inspect_str = "1" }, .stack_bytes = stack_bytes };
}
const growth_cases = growthAt(1250) ++ growthAt(2500) ++ growthAt(5000);
fn growthAt(comptime n: usize) [6]TestCase {
    const at = std.fmt.comptimePrint(" at {d}", .{n});
    return .{
        growthCase("growth: closures as call arguments" ++ at, "apply = |f, x| f(x)\\nmain = {\\n    a = 1.U64\\n    " ++ repeat("apply(|_| ", n) ++ "a" ++ repeat(", 0.U64)", n) ++ "\\n}\\n"),
        growthCase("growth: lambdas as call arguments" ++ at, "apply = |f, x| f(x)\\nmain = " ++ repeat("apply(|_| ", n) ++ "1.U64" ++ repeat(", 0.U64)", n) ++ "\\n"),
        growthCase("growth: lambdas as method arguments" ++ at, "main = " ++ repeat("[1.U64].map(|_| ", n) ++ "1.U64" ++ repeat(").len()", n) ++ "\\n"),
        growthCase("growth: stateful ifs" ++ at, "count = |n| {\\n    var $total = n\\n" ++ repeat("if $total == 0 {\\n", n) ++ "$total = $total + 1\\n" ++ repeat("} else {}\\n", n) ++ "    $total\\n}\\nmain = count(0.U64)\\n"),
        growthCase("growth: stateful matches" ++ at, "count = |n| {\\n    var $total = n\\n" ++ repeat("match $total {\\n0 => {\\n", n) ++ "$total = $total + 1\\n" ++ repeat("}\\n_ => {}\\n}\\n", n) ++ "    $total\\n}\\nmain = count(0.U64)\\n"),
        growthCase("growth: deep equality" ++ at, "nested = " ++ repeat("Ok(", n) ++ "1.U64" ++ repeat(")", n) ++ "\\ncompare = |n| if n == 0 { 1.U64 } else if nested == nested { 2.U64 } else { 3.U64 }\\nmain = compare(0.U64)\\n"),
    };
}
'''
open(p, "w", encoding="utf-8").write(s)
