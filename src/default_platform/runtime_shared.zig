//! Declarations every default app platform runtime uses unchanged, whatever
//! operating system it targets.
//!
//! Nothing here reaches the kernel or a C runtime, so each per-OS runtime root
//! can import this file directly.

/// One source-level frame of a crash's Roc call stack, as compiled code passes
/// it to the runtime.
pub const SourceFrame = extern struct {
    name_ptr: [*]const u8,
    name_len: usize,
    file_ptr: [*]const u8,
    file_len: usize,
    line: u32,
    column: u32,
};

/// What a runtime writes to stderr when the program overflows its stack.
pub const stack_overflow_message = "Roc application overflowed its stack memory\n\n";

/// The alignment an allocation is given: at least a word, so its header words
/// are themselves aligned.
pub fn normalizedAlignment(alignment: usize) usize {
    return @max(alignment, @alignOf(usize));
}

/// Rounds `value` up to a multiple of `alignment`, which is a power of two.
pub fn alignForward(value: usize, alignment: usize) usize {
    return (value + alignment - 1) & ~(alignment - 1);
}

/// Formats `value` in decimal into the end of `buf`, returning the digits.
pub fn formatUnsigned(buf: *[20]u8, value: u64) []const u8 {
    var index = buf.len;
    var n = value;
    while (true) {
        index -= 1;
        buf[index] = '0' + @as(u8, @intCast(n % 10));
        n /= 10;
        if (n == 0) break;
    }
    return buf[index..];
}
