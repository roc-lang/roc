//! How CI splits the eval corpus that runs under qemu-arm-static. Run there,
//! it takes too long for one CI job, so `build.zig` makes a
//! `run-test-eval-arm32-<k>` step for each part (`--partition k/parts`) and
//! MiniCI runs each as a job of its own.

const std = @import("std");

/// How many parts, one CI shard each (see `shards` in src/build/minici.zig).
/// On four CPUs a third of the corpus takes about 21 minutes. Every shard also
/// compiles its own runner, about 26 minutes on a machine with RAM to spare
/// and longer on a CI runner, which compiles partly in swap. Fewer parts would
/// cost fewer compiles but leave less of a shard's 180-minute limit unused.
pub const parts = 3;

/// The step that runs each part, in order: `part_steps[0]` runs part 1.
pub const part_steps = part_steps: {
    var names: [parts][]const u8 = undefined;
    for (&names, 1..) |*name, part| name.* = std.fmt.comptimePrint("run-test-eval-arm32-{d}", .{part});
    break :part_steps names;
};
