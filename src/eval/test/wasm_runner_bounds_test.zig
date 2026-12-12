//! `readWasmStr` reads wasm32 addresses that generated code produced. An
//! address range past the end of linear memory is a compiler invariant
//! violation, reported as one even when the range's end does not fit in `u32`.

const std = @import("std");
const death_test = @import("base").death_test;
const wasm_runner = @import("../wasm_runner.zig");

fn readStrHeaderPastU32Max() error{}!void {
    var mem: [64]u8 = @splat(0);
    std.mem.doNotOptimizeAway(wasm_runner.readWasmStr(&mem, std.math.maxInt(u32) - 4));
}

fn readStrBytesPastU32Max() error{}!void {
    var mem: [64]u8 = @splat(0);
    // A heap RocStr at offset 0 whose bytes start at 0xFFFF_FFF0 and run for
    // 0x20 bytes, so the range's end does not fit in `u32`.
    std.mem.writeInt(u32, mem[0..4], 0xFFFF_FFF0, .little);
    std.mem.writeInt(u32, mem[4..8], 0, .little);
    std.mem.writeInt(u32, mem[8..12], 0x20, .little);
    std.mem.doNotOptimizeAway(wasm_runner.readWasmStr(&mem, 0));
}

test "readWasmStr reports a RocStr header that extends past u32 max as an invariant violation" {
    try death_test.expectPanic("beyond its length 64", readStrHeaderPastU32Max, .{});
}

test "readWasmStr reports RocStr bytes that extend past u32 max as an invariant violation" {
    try death_test.expectPanic("beyond its length 64", readStrBytesPastU32Max, .{});
}
