//! The LLVM block budget (see design.md, "LLVM Block Budget"): the longest
//! basic block, in IR instructions, that LLVM's code generation receives.
//! Before code generation, the LLVM pipeline cuts every longer block into
//! pieces of at most this many instructions, each a non-inlinable function the
//! block calls. Only the LLVM backend has a budget; LIR is unchanged.

const std = @import("std");
const base = @import("base");

/// The production budget.
pub const max_instructions: u32 = 2000;

/// The budget this compile uses: `max_instructions`, or the value of the
/// developer-diagnostic variable `ROC_LLVM_BLOCK_INSTRUCTIONS`, which lowers
/// it so every program exercises block splitting.
pub fn fromEnvironment() u32 {
    if (base.dev_diagnostics.get(.llvm_block_instructions)) |text| {
        const instructions = std.fmt.parseInt(u32, text, 10) catch std.debug.panic("ROC_LLVM_BLOCK_INSTRUCTIONS must be an unsigned integer, not {s}", .{text});
        return @max(instructions, 1);
    }
    return max_instructions;
}
