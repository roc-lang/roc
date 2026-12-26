//! Link-time stand-in for OpenBSD's libc.so in default-platform executables.
//!
//! OpenBSD only lets libc make system calls, so the default platform calls
//! libc instead of the kernel. Roc ships no OpenBSD sysroot: an executable
//! links this stub, which records `libc.so` as needed, and ld.so binds the
//! names to the installed libc.so.N.M at load time. The bodies never run.
//!
//! Lists every libc function a default-platform executable calls. A missing
//! name fails the link as an undefined symbol. The math and memory routines
//! come from the default platform's compiler-rt carrier instead.

fn stub() callconv(.c) void {}

comptime {
    for ([_][]const u8{
        // The startup object (crt0.o).
        "_csu_finish",
        "exit",
        // The default platform runtime (c_runtime.zig).
        "__errno",
        "free",
        "malloc",
        "poll",
        "write",
        // Emulated thread-local storage in compiler-rt, which Zig builds into
        // every OpenBSD object it links libc for, and its failure path.
        "abort",
        "posix_memalign",
        "pthread_getspecific",
        "pthread_key_create",
        "pthread_mutex_lock",
        "pthread_mutex_unlock",
        "pthread_setspecific",
        "realloc",
    }) |name| @export(&stub, .{ .name = name });
}
