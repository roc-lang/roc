//! Prepare one private runtime before embedding it in the compiler. The app
//! does not yet exist, and its IR would not tell us about calls introduced
//! later by instruction selection. The roots are the runtime ABI, not uses.

const std = @import("std");
const llvm = @import("vendor_llvm_compile_bindings");
const RocTarget = @import("roc_target").RocTarget;
const roots = @import("shim_symbols").llvm_private_runtime_set;

extern fn LLVMWriteBitcodeToFile(module: *llvm.Module, path: [*:0]const u8) c_int;
extern fn LLVMGetIntrinsicID(function: *llvm.Value) c_uint;

/// Prune and verify `<target> <input.bc> <output.bc>` in a fresh LLVM context.
pub fn main(init: std.process.Init) !void {
    const arena = init.arena.allocator();
    const args = try init.minimal.args.toSlice(arena);
    if (args.len != 4) fail("usage: prune_llvm_runtime <target> <input.bc> <output.bc>", .{});
    const target = std.meta.stringToEnum(RocTarget, args[1]) orelse fail("unknown target {s}", .{args[1]});
    const bytes = try std.Io.Dir.cwd().readFileAlloc(init.io, args[2], arena, .unlimited);
    const context = llvm.Context.create();
    defer context.dispose();
    const buffer = llvm.MemoryBuffer.createMemoryBufferWithMemoryRange(bytes.ptr, bytes.len, "roc-llvm-private-runtime-bc", .False);
    defer buffer.dispose();
    var module: *llvm.Module = undefined;
    if (context.parseBitcodeInContext2(buffer, &module).toBool()) fail("cannot parse {s}", .{args[2]});
    defer module.dispose();

    if (module.getNamedGlobal("llvm.used")) |used| used.deleteGlobal();
    if (module.getNamedGlobal("llvm.compiler.used")) |used| used.deleteGlobal();
    var function = module.getFirstFunction();
    while (function) |value| : (function = value.getNextFunction()) {
        if (value.isDeclaration().toBool()) continue;
        // The runtime is compiled for the baseline CPU. The application's
        // target machine supplies the features for the merged module.
        inline for (.{ "target-features", "target-cpu" }) |key|
            value.removeStringAttributeAtIndex(llvm.attribute_function_index, key, key.len);
        internalizeUnlessRoot(value);
    }
    var global = module.getFirstGlobal();
    while (global) |value| : (global = value.getNextGlobal()) {
        if (!value.isDeclaration().toBool()) internalizeUnlessRoot(value);
    }
    var alias = module.getFirstGlobalAlias();
    while (alias) |value| : (alias = value.getNextGlobalAlias()) internalizeUnlessRoot(value);
    llvm.runGlobalDCE(module);

    // Zig exports functions and globals through aliases. Check the
    // definitions that survived, not just the names present before DCE.
    var found: [roots.len]bool = @splat(false);
    function = module.getFirstFunction();
    while (function) |value| : (function = value.getNextFunction()) {
        if (LLVMGetIntrinsicID(value) == 0) checkDefinition(target, value, &found);
    }
    global = module.getFirstGlobal();
    while (global) |value| : (global = value.getNextGlobal()) checkDefinition(target, value, &found);
    alias = module.getFirstGlobalAlias();
    while (alias) |value| : (alias = value.getNextGlobalAlias()) checkDefinition(target, value, &found);
    for (roots, found) |name, defined| {
        if (!defined and required(target, name))
            fail("{s}: private runtime is missing required definition '{s}'", .{ @tagName(target), name });
    }

    var message: [*:0]const u8 = undefined;
    if (module.verify(.ReturnStatus, &message).toBool()) fail("{s}: {s}", .{ args[2], message });
    llvm.disposeMessage(message);
    if (LLVMWriteBitcodeToFile(module, try arena.dupeSentinel(u8, args[3], 0)) != 0)
        fail("cannot write {s}", .{args[3]});
}

fn rootIndex(name: []const u8) ?usize {
    for (roots, 0..) |root, i| if (std.mem.eql(u8, name, root)) return i;
    return null;
}

fn valueName(value: *llvm.Value) []const u8 {
    var len: usize = undefined;
    const ptr = value.getName(&len);
    return ptr[0..len];
}

fn internalizeUnlessRoot(value: *llvm.Value) void {
    if (rootIndex(valueName(value)) == null) value.setLinkage(llvm.internal_linkage);
}

fn checkDefinition(target: RocTarget, value: *llvm.Value, found: *[roots.len]bool) void {
    const name = valueName(value);
    if (value.isDeclaration().toBool())
        fail("{s}: private runtime refers to undefined symbol '{s}'", .{ @tagName(target), name });
    if (rootIndex(name)) |i| found[i] = true;
}

/// Only the platform-specific roots are absent from some compiler-rt builds.
fn required(target: RocTarget, name: []const u8) bool {
    if (std.mem.eql(u8, name, "bzero")) return target.toOsTag().isDarwin();
    if (std.mem.eql(u8, name, "_fltused")) return target.llvmTargetQuery().abi == .msvc;
    if (std.mem.eql(u8, name, "__chkstk")) return target.toOsTag() == .windows;
    if (std.mem.eql(u8, name, "___chkstk_ms")) return target.toOsTag() == .windows and target.llvmTargetQuery().abi == .gnu;
    return true;
}

fn fail(comptime format: []const u8, args: anytype) noreturn {
    std.debug.print("prune_llvm_runtime: " ++ format ++ "\n", args);
    std.process.exit(1);
}
