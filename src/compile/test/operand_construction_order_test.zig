//! A record whose operands only read locals is built after a sibling operand
//! that does work, so the values it holds need no second ownership unit while
//! that operand reads them.
const std = @import("std");
const layout = @import("layout");
const lir = @import("lir");
const harness = @import("lower_to_lir_harness.zig");

/// Only the procedures that match on the operation name contain this text.
const marker = "str_match_set";

var procs_found: usize = 0;
var increfs: usize = 0;

fn countRetains(store: *const lir.LirStore, layouts: *const layout.Store) harness.LowerToLirHarnessError!void {
    procs_found = 0;
    increfs = 0;
    const gpa = std.testing.allocator;
    const buf = try gpa.alloc(u8, 1 << 22);
    defer gpa.free(buf);
    for (0..store.getProcSpecs().len) |index| {
        var writer = std.Io.Writer.fixed(buf);
        try lir.DebugPrint.writeProc(gpa, store, layouts, @fromBackingInt(@intCast(@as(u32, @intCast(index)))), &writer);
        const text = writer.buffered();
        if (std.mem.count(u8, text, marker) == 0) continue;
        procs_found += 1;
        increfs += std.mem.count(u8, text, "incref ");
    }
}

// Each arm of `run` returns the updated machine beside a value computed from
// it. `total` borrows the machine's fields, so evaluating it before the
// machine is built lets the fields move into the record afterwards.
test "a record built beside a call that reads its fields retains none of them" {
    try harness.expectLirInspectionWithOptions(
        \\Machine : { cells : List(U64), names : List(Str), steps : U64 }
        \\
        \\total : Machine, U64 -> U64
        \\total = |machine, limit| {
        \\    var $sum = machine.names.len()
        \\    for cell in machine.cells {
        \\        if cell < limit {
        \\            $sum = $sum.plus_wrap(cell)
        \\        }
        \\    }
        \\    $sum
        \\}
        \\
        \\run : Machine, Str, U64 -> { machine : Machine, value : [Number(U64), Missing] }
        \\run = |machine, name, cell|
        \\    match name {
        \\        "push" => {
        \\            pushed = { ..machine, cells: List.append(machine.cells, cell) }
        \\            { machine: pushed, value: Number(total(pushed, cell)) }
        \\        }
        \\        "drop" => {
        \\            dropped = { ..machine, cells: List.drop_last(machine.cells, 1) }
        \\            { machine: dropped, value: Number(total(dropped, cell)) }
        \\        }
        \\        "twice" => {
        \\            first = run(machine, "push", cell)
        \\            second = run(first.machine, "drop", cell + 1)
        \\            run(second.machine, "push", cell + 2)
        \\        }
        \\        _ => { machine: machine, value: Missing }
        \\    }
        \\
        \\main! = |args| {
        \\    var $machine = { cells: List.with_capacity(64), names: args, steps: args.len() }
        \\    var $sum = 0.U64
        \\    for name in args.append("push").append("twice").append("drop") {
        \\        first = run($machine, name, $sum)
        \\        out = run(first.machine, Str.inspect($sum), $sum)
        \\        $machine = out.machine
        \\        $sum = match out.value {
        \\            Number(n) => $sum.plus_wrap(n)
        \\            Missing => $sum
        \\        }
        \\    }
        \\    echo!(Str.inspect($sum))
        \\    Ok({})
        \\}
    , .{ .inline_mode = .wrappers, .prove_ranges = true }, countRetains);
    try std.testing.expect(procs_found > 0);
    try std.testing.expectEqual(@as(usize, 0), increfs);
}
