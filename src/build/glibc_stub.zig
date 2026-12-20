//! GNU libc stub generation for test platforms

const std = @import("std");
const target_mod = @import("../target/mod.zig");

/// Generate assembly stub with essential libc symbols
pub fn generateComprehensiveStub(
    writer: anytype,
    target_arch: std.Target.Cpu.Arch,
) !void {
    const arch_class = target_mod.classifyCpuArch(target_arch);
    const ptr_width: u32 = switch (arch_class) {
        .x86_64, .aarch64 => 8,
        .aarch64_be, .arm, .wasm32, .other => 4,
    };

    try writer.writeAll(".text\n");

    // Generate __sysctl symbol
    try writer.print(".balign 8\n.globl __sysctl\n.type __sysctl, %function\n__sysctl:", .{});
    switch (arch_class) {
        .x86_64 => try writer.writeAll("    xor %rax, %rax\n    ret\n\n"),
        .aarch64 => try writer.writeAll("    mov x0, #0\n    ret\n\n"),
        .arm => try writer.writeAll("    mov r0, #0\n    bx lr\n\n"),
        .aarch64_be, .wasm32, .other => try writer.writeAll("    ret\n\n"),
    }

    // Essential libc symbols that must be present for linking
    // These are resolved at runtime from real glibc
    const essential_symbols = [_][]const u8{
        // Core libc
        "__libc_start_main",
        "abort",
        "getauxval",
        "__tls_get_addr", // Thread-local storage
        "__errno_location", // Thread-safe errno access
        // Memory operations
        "memcpy",
        "memmove",
        "memset",
        "mmap",
        "mmap64",
        "munmap",
        "mremap",
        "msync",
        // Used by Zig's CAllocator
        "malloc",
        "calloc",
        "realloc",
        "free",
        "posix_memalign",
        "malloc_usable_size",
        // File I/O
        "close",
        "read",
        "write",
        "readv",
        "writev",
        "openat64",
        "lseek64",
        "pread64",
        "pwritev64",
        "flock",
        "copy_file_range",
        "sendfile64",
        // Path operations
        "realpath",
        "readlink",
        // Environment
        "getenv",
        "isatty",
        "sysconf", // System configuration (page size, etc.)
        // Signal handling
        "sigaction",
        "sigemptyset",
        // std.process.exit, and the fx hosts' fault handler
        // (src/base/signal_handler.zig), which exits with `_exit`
        "exit",
        "_exit",
        "raise",
        "nanosleep",
        "sigaddset",
        "sigaltstack",
        "sigprocmask",
        "pthread_self",
        "pthread_getattr_np",
        "pthread_attr_init",
        "pthread_attr_destroy",
        "pthread_attr_getstack",
        "pthread_attr_getguardsize",
        // Dynamic linker
        "dl_iterate_phdr",
        "getcontext",
        // Math functions
        "fmod",
        "fmodf",
        "trunc",
        "truncf",
    };

    for (essential_symbols) |symbol| {
        try writer.print(".balign 8\n.globl {s}\n.type {s}, %function\n{s}:\n", .{ symbol, symbol, symbol });

        if (std.mem.eql(u8, symbol, "abort")) {
            // abort should exit with code 1
            switch (arch_class) {
                .x86_64 => try writer.writeAll("    mov $1, %rdi\n    mov $60, %rax\n    syscall\n\n"),
                .aarch64 => try writer.writeAll("    mov x0, #1\n    mov x8, #93\n    svc #0\n\n"),
                // exit with status 1 (r0): `exit` is system call 1 (r7) in the ARM EABI.
                .arm => try writer.writeAll("    mov r0, #1\n    mov r7, #1\n    svc #0\n\n"),
                .aarch64_be, .wasm32, .other => try writer.writeAll("    ret\n\n"),
            }
        } else {
            // Other symbols return 0 or are no-ops (resolved at runtime)
            switch (arch_class) {
                .x86_64 => try writer.writeAll("    xor %rax, %rax\n    ret\n\n"),
                .aarch64 => try writer.writeAll("    mov x0, #0\n    ret\n\n"),
                .arm => try writer.writeAll("    mov r0, #0\n    bx lr\n\n"),
                .aarch64_be, .wasm32, .other => try writer.writeAll("    ret\n\n"),
            }
        }
    }

    // Add data section
    try writer.writeAll(".data\n");
    try writer.print("_IO_stdin_used: ", .{});
    if (ptr_width == 8) {
        try writer.writeAll(".quad 1\n");
    } else {
        try writer.writeAll(".long 1\n");
    }

    // environ is a global variable (char **environ)
    try writer.writeAll(".globl environ\n.type environ, %object\nenviron: ");
    if (ptr_width == 8) {
        try writer.writeAll(".quad 0\n");
    } else {
        try writer.writeAll(".long 0\n");
    }
}

/// Compile assembly stub to shared library using Zig's build system
pub fn compileAssemblyStub(
    b: *std.Build,
    asm_path: std.Build.LazyPath,
    target: std.Build.ResolvedTarget,
    optimize: std.builtin.OptimizeMode,
) *std.Build.Step.Compile {
    // Create a dynamic (shared) library
    const lib = b.addLibrary(.{
        .name = "c",
        .linkage = .dynamic, // replaces addSharedLibrary(...)
        .version = .{ .major = 6, .minor = 0, .patch = 0 },
        .root_module = b.createModule(.{
            .target = target,
            .optimize = optimize,
        }),
    });
    // Add the assembly file as a source
    lib.root_module.addAssemblyFile(asm_path);

    // Allow unresolved symbols at link time
    lib.linker_allow_shlib_undefined = true;

    // Shared libraries should not be PIE
    lib.pie = false;
    return lib;
}
