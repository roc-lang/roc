//! Build tool: compile the LLVM bitcode Zig emitted for a 64-bit ARM ELF
//! target into an object that uses Branch Target Identification (design.md
//! "Branch Target Identification"). Zig has no branch-protection option, so
//! the build compiles the support objects it links into Roc programs to
//! bitcode, and this tool gives each function the landing pads an indirect
//! branch into it needs and marks the object's property note, then runs
//! LLVM's code generation exactly as Zig's own object emission does: the
//! bitcode is already optimized, so only code generation runs.
//!
//! Usage: bti_object <cpu> <features> <codegen> <pic> <sections> <in.bc> <out.o>
//!
//! - `cpu`, `features`: the LLVM CPU name and feature delta of the target
//!   (`roc_target.llvmCpuName`, `roc_target.llvmFeatureString`).
//! - `codegen`: `none` for a Debug object, `aggressive` for an optimized one,
//!   as Zig chooses from the optimize mode.
//! - `pic`: `pic` or `static`.
//! - `sections`: `sections` for one section per function and datum, or
//!   `merged`.

const std = @import("std");

extern fn ZigLLVMInitializeAllTargets() void;
extern fn ZigLLVMEnableBranchTargetEnforcement(module: ?*anyopaque) void;
extern fn ZigLLVMCreateTargetMachine(
    target_ref: ?*anyopaque,
    triple: [*:0]const u8,
    cpu: [*:0]const u8,
    features: [*:0]const u8,
    level: c_int,
    reloc: c_int,
    code_model: c_int,
    function_sections: bool,
    data_sections: bool,
    float_abi: c_int,
    abi_name: ?[*:0]const u8,
    emulated_tls: bool,
) ?*anyopaque;
extern fn ZigLLVMTargetMachineEmitToFile(
    target_machine: ?*anyopaque,
    module: ?*anyopaque,
    error_message: *[*:0]u8,
    options: *const EmitOptions,
) bool;
extern fn LLVMCreateMemoryBufferWithContentsOfFile(path: [*:0]const u8, out_mem_buf: *?*anyopaque, out_message: *[*:0]u8) c_int;
extern fn LLVMParseBitcode2(mem_buf: ?*anyopaque, out_module: *?*anyopaque) c_int;
extern fn LLVMGetTarget(module: ?*anyopaque) [*:0]const u8;
extern fn LLVMGetTargetFromTriple(triple: [*:0]const u8, target: *?*anyopaque, error_message: *[*:0]u8) c_int;

/// `ZigLLVMEmitOptions` in zig_llvm.h.
const EmitOptions = extern struct {
    is_debug: bool,
    ir_opt_level: c_int,
    time_report_out: ?*?[*:0]u8 = null,
    tsan: bool = false,
    sancov: bool = false,
    lto: c_int = 0,
    allow_fast_isel: bool,
    allow_machine_outliner: bool,
    asm_filename: ?[*:0]const u8 = null,
    bin_filename: ?[*:0]const u8,
    llvm_ir_filename: ?[*:0]const u8 = null,
    bitcode_filename: ?[*:0]const u8 = null,
    coverage: Coverage = .{},
    no_target_libcalls: bool = false,
    lower_memory_intrinsics_to_loops: bool = false,
    extra_bin_filenames: ?[*]const [*:0]const u8 = null,
    extra_bin_filename_count: c_uint = 0,
    codegen_threads: c_uint = 1,
    bin_files_written: ?*c_uint = null,
};

/// `ZigLLVMCoverageOptions` in zig_llvm.h, all off.
const Coverage = extern struct {
    coverage_type: c_int = 0,
    indirect_calls: bool = false,
    trace_bb: bool = false,
    trace_cmp: bool = false,
    trace_div: bool = false,
    trace_gep: bool = false,
    use_8bit_counters: bool = false,
    trace_pc: bool = false,
    trace_pc_guard: bool = false,
    inline_8bit_counters: bool = false,
    inline_bool_flag: bool = false,
    pc_table: bool = false,
    no_prune: bool = false,
    stack_depth: bool = false,
    trace_loads: bool = false,
    trace_stores: bool = false,
    collect_control_flow: bool = false,
};

/// `ZigLLVMIROptimizationLevel_O0`: the bitcode is already optimized.
const ir_opt_level_o0: c_int = 2;
const codegen_level_none: c_int = 0;
const codegen_level_aggressive: c_int = 3;
const reloc_static: c_int = 1;
const reloc_pic: c_int = 2;
const code_model_default: c_int = 0;
const float_abi_default: c_int = 0;

/// Compile `<in.bc>` to `<out.o>` with landing pads and the BTI property note.
pub fn main(init: std.process.Init) !void {
    const arena = init.arena.allocator();
    const args = try init.minimal.args.toSlice(arena);
    if (args.len != 8) fail("usage: bti_object <cpu> <features> <none|aggressive> <pic|static> <sections|merged> <in.bc> <out.o>", .{});
    const cpu = try arena.dupeSentinel(u8, args[1], 0);
    const features = try arena.dupeSentinel(u8, args[2], 0);
    const codegen_level = choose(args[3], .{ .{ "none", codegen_level_none }, .{ "aggressive", codegen_level_aggressive } });
    const reloc = choose(args[4], .{ .{ "pic", reloc_pic }, .{ "static", reloc_static } });
    const sections = choose(args[5], .{ .{ "sections", true }, .{ "merged", false } });
    const input = try arena.dupeSentinel(u8, args[6], 0);
    const output = try arena.dupeSentinel(u8, args[7], 0);

    ZigLLVMInitializeAllTargets();
    var buffer: ?*anyopaque = null;
    var message: [*:0]u8 = undefined;
    if (LLVMCreateMemoryBufferWithContentsOfFile(input, &buffer, &message) != 0) fail("cannot read {s}: {s}", .{ input, message });
    var module: ?*anyopaque = null;
    if (LLVMParseBitcode2(buffer, &module) != 0) fail("{s} is not LLVM bitcode this LLVM reads", .{input});

    // The triple the bitcode was produced for, which Zig wrote into it.
    const triple = LLVMGetTarget(module);
    var target: ?*anyopaque = null;
    if (LLVMGetTargetFromTriple(triple, &target, &message) != 0) fail("no LLVM target for {s}: {s}", .{ triple, message });
    const machine = ZigLLVMCreateTargetMachine(target, triple, cpu, features, codegen_level, reloc, code_model_default, sections, sections, float_abi_default, null, false) orelse
        fail("LLVM cannot make a target machine for {s} ({s}, {s})", .{ triple, cpu, features });

    ZigLLVMEnableBranchTargetEnforcement(module);

    const options: EmitOptions = .{
        .is_debug = codegen_level == codegen_level_none,
        .ir_opt_level = ir_opt_level_o0,
        .allow_fast_isel = codegen_level == codegen_level_none,
        .allow_machine_outliner = codegen_level != codegen_level_none,
        .bin_filename = output,
    };
    if (ZigLLVMTargetMachineEmitToFile(machine, module, &message, &options)) fail("emitting {s}: {s}", .{ output, message });
}

fn choose(arg: []const u8, comptime options: anytype) @TypeOf(options[0][1]) {
    inline for (options) |option| {
        if (std.mem.eql(u8, arg, option[0])) return option[1];
    }
    fail("unexpected argument {s}", .{arg});
}

fn fail(comptime format: []const u8, args: anytype) noreturn {
    std.debug.print("bti_object: " ++ format ++ "\n", args);
    std.process.exit(1);
}
