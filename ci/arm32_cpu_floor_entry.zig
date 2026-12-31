//! A program with `roc`'s arm32 entry: it links libc like `roc` and starts at
//! the same entry symbol, so `ci/check_arm32_cpu_floor.sh` can run the CPU
//! floor check under qemu on CPUs below the floor without building `roc`.
//!
//! On a CPU at the floor it prints its arguments, each in brackets, which
//! shows that libc's `_start` got the initial stack unchanged.

const std = @import("std");
const arm32_floor_check = @import("arm32_floor_check");

comptime {
    @export(&arm32_floor_check.rocEntry, .{ .name = arm32_floor_check.roc_entry_symbol });
}

pub fn main(init: std.process.Init.Minimal) void {
    var args = std.process.Args.Iterator.init(init.args);
    _ = args.next();
    while (args.next()) |arg| {
        writeAll("[");
        writeAll(arg);
        writeAll("]");
    }
    writeAll("\n");
}

fn writeAll(bytes: []const u8) void {
    var rest = bytes;
    while (rest.len != 0) {
        const written = std.c.write(1, rest.ptr, rest.len);
        if (written <= 0) std.c.exit(2);
        rest = rest[@intCast(written)..];
    }
}
