"""Temporary: make three eval tests fail so the Windows pool has faults to report."""
p = "src/eval/test/parallel_runner.zig"
s = open(p, encoding="utf-8", newline="").read()
def rep(a, b):
    global s
    assert s.count(a) == 1, a
    s = s.replace(a, b)
rep("fn runSingleTest(io: std.Io, allocator: std.mem.Allocator, tc: TestCase, timeout_ms: u64) TestOutcome {\n",
    "var injected_name: []const u8 = \"\";\n\n"
    "fn runSingleTest(io: std.Io, allocator: std.mem.Allocator, tc: TestCase, timeout_ms: u64) TestOutcome {\n"
    "    injected_name = tc.name;\n"
    "    if (std.mem.eql(u8, tc.name, \"inspect: tuple arithmetic\")) @panic(\"injected crash while compiling\");\n")
rep("        reportBackendStart(timings, backends, display_expected);\n",
    "        reportBackendStart(timings, backends, display_expected);\n"
    "        if (i == 1 and std.mem.eql(u8, injected_name, \"inspect: deeper nested record access\")) @panic(\"injected crash in the dev backend\");\n"
    "        if (i == 1 and std.mem.eql(u8, injected_name, \"inspect: typed simple lambda increment\")) while (true) std.Io.sleep(io, std.Io.Duration.fromMilliseconds(100), .awake) catch {};\n")
open(p, "w", encoding="utf-8", newline="").write(s)
