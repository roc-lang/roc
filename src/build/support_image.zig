//! Build-time tool that converts embedded target objects (either the extern
//! builtins with the Boxy runtime, or the `roc_hot_reload_generation` stub
//! alone) into a single whole-atom `UnitImage` for native fast dev links.
//! Because each image depends only on its input objects, Roc's build graph
//! builds it once and embeds it beside them.
//!
//! The objects must use exactly the sections, symbols and relocations
//! `UnitImage.build` handles; anything else fails Roc's build.
//!
//! Usage: support_image <output.rbxu> <object.o>...

const std = @import("std");
const UnitImage = @import("UnitImage");

const MainError = std.process.Args.ToSliceError || std.Io.Dir.ReadFileAllocError ||
    std.Io.Dir.WriteFileError || UnitImage.BuildError || error{ExpectedOutputAndObjects};

/// Convert the objects named on the command line into one image file.
pub fn main(init: std.process.Init) MainError!void {
    const gpa = init.gpa;
    const args = try init.minimal.args.toSlice(init.arena.allocator());
    if (args.len < 3) return error.ExpectedOutputAndObjects;
    const objects = try gpa.alloc([]const u8, args.len - 2);
    defer gpa.free(objects);
    var read: usize = 0;
    defer for (objects[0..read]) |bytes| gpa.free(bytes);
    for (args[2..], objects) |path, *bytes| {
        bytes.* = try std.Io.Dir.cwd().readFileAlloc(init.io, path, gpa, .unlimited);
        read += 1;
    }
    const image = UnitImage.build(gpa, objects, .{ .keep_debug = false, .atoms = .whole }) catch |err| {
        std.log.err("cannot convert support objects into a unit image: {s}", .{@errorName(err)});
        return err;
    };
    defer gpa.free(image);
    try std.Io.Dir.cwd().writeFile(init.io, .{ .sub_path = args[1], .data = image });
}
