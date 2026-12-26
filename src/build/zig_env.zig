//! Zig's own report of its directories, read from `zig env` by the build
//! tools that need them.

const std = @import("std");

/// Why `read` fails: `zig env` could not run or failed, it printed what is
/// not ZON, or memory ran out.
pub const Error = std.process.RunError || error{
    ZigEnvFailed,
    ParseZon,
    OutOfMemory,
};

/// The part of `zig env`'s output the build tools read.
pub const ZigEnv = struct {
    lib_dir: []const u8,
    global_cache_dir: []const u8,
};

/// Where `zig env` runs, and with which environment. `zig env` prints
/// directories under its cwd relative to it.
pub const Options = struct {
    cwd: std.process.Child.Cwd = .inherit,
    environ_map: ?*const std.process.Environ.Map = null,
};

/// Run `zig env` with `zig_exe` and parse its output into `arena`. A failed
/// run prints Zig's output.
pub fn read(
    gpa: std.mem.Allocator,
    arena: std.mem.Allocator,
    io: std.Io,
    zig_exe: []const u8,
    options: Options,
) Error!ZigEnv {
    const result = try std.process.run(arena, io, .{
        .argv = &.{ zig_exe, "env" },
        .cwd = options.cwd,
        .environ_map = options.environ_map,
    });
    if (!result.term.success()) {
        std.debug.print("{s}\n{s}\n", .{ result.stdout, result.stderr });
        return error.ZigEnvFailed;
    }
    var diagnostics: std.zon.parse.Diagnostics = undefined;
    return std.zon.parse.fromSlice(ZigEnv, .{
        .gpa = gpa,
        .arena = arena,
        .source = try arena.dupeSentinel(u8, result.stdout, 0),
        .diagnostics = &diagnostics,
        .ignore_unknown_fields = true,
    }) catch |err| switch (err) {
        error.ParseZon => {
            diagnostics.log("zig env");
            return err;
        },
        error.OutOfMemory => return err,
    };
}
