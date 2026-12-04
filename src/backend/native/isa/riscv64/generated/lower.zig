//! Z3-VERIFIED declarative lowering rules for riscv64.
//! Generated from `src/backend/native/isa/riscv64/lower.isle` by `tools/isle_zig/isle_verify_gen.py`.
//! Every rule below was proven `unsat` (exact value, trap, and frame equivalence) by Z3.

/// Enumeration of every Z3-verified lowering rule for this ISA.
pub const VerifiedRule = enum {
    add_wrap64,
    sub_wrap64,
    mul_wrap64,
    sadd_trap64,
    uadd_trap64,
    ssub_trap64,
    usub_trap64,
    umul_trap64,
    smul_trap64,
    sadd_trap128,
    small_str_is_inline,
    small_str_len,
};

/// Static metadata describing a Z3-verified lowering rule.
pub const RuleInfo = struct {
    name: []const u8,
    op_count: u8,
    may_trap: bool,
    ret_words: u8,
};

/// Deterministic compile-time metadata for every Z3-verified lowering rule.
pub fn ruleInfo(rule: VerifiedRule) RuleInfo {
    return switch (rule) {
        .add_wrap64 => .{ .name = "add_wrap64", .op_count = 1, .may_trap = false, .ret_words = 1 },
        .sub_wrap64 => .{ .name = "sub_wrap64", .op_count = 1, .may_trap = false, .ret_words = 1 },
        .mul_wrap64 => .{ .name = "mul_wrap64", .op_count = 1, .may_trap = false, .ret_words = 1 },
        .sadd_trap64 => .{ .name = "sadd_trap64", .op_count = 4, .may_trap = true, .ret_words = 1 },
        .uadd_trap64 => .{ .name = "uadd_trap64", .op_count = 2, .may_trap = true, .ret_words = 1 },
        .ssub_trap64 => .{ .name = "ssub_trap64", .op_count = 4, .may_trap = true, .ret_words = 1 },
        .usub_trap64 => .{ .name = "usub_trap64", .op_count = 2, .may_trap = true, .ret_words = 1 },
        .umul_trap64 => .{ .name = "umul_trap64", .op_count = 3, .may_trap = true, .ret_words = 1 },
        .smul_trap64 => .{ .name = "smul_trap64", .op_count = 4, .may_trap = true, .ret_words = 1 },
        .sadd_trap128 => .{ .name = "sadd_trap128", .op_count = 10, .may_trap = true, .ret_words = 2 },
        .small_str_is_inline => .{ .name = "small_str_is_inline", .op_count = 1, .may_trap = false, .ret_words = 1 },
        .small_str_len => .{ .name = "small_str_len", .op_count = 2, .may_trap = false, .ret_words = 1 },
    };
}

/// Total number of Z3-verified lowering rules generated for this ISA.
pub const verified_rule_count: usize = 12;
