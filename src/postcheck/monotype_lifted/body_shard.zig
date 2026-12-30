//! Private SpecConstr body storage.
//!
//! A worker's virtual IDs name a frozen prefix followed by owned suffixes. The
//! suffixes live only as long as the worker: discovery reads the expressions
//! it creates and hands back call patterns, never program rows.

const std = @import("std");
const ast = @import("ast.zig");

/// Every virtual-ID pool whose frozen boundary a shard must retain.
pub const all_fields = .{
    "exprs",                "pats",                 "stmts",                   "locals",                    "expr_ids",                      "pat_ids",
    "typed_locals",         "stmt_ids",             "field_exprs",             "field_access_segments",     "fn_def_captures",               "capture_operands",
    "record_destructs",     "str_pattern_steps",    "branches",                "if_branches",               "string_literals",               "expr_locs",
    "expr_regions",         "stmt_locs",            "stmt_regions",            "inline_scopes",             "expr_inline_scopes",            "stmt_inline_scopes",
    "local_names",          "fns",                  "const_fn_evidence",       "const_fn_evidence_targets", "const_fn_evidence_structurals", "const_fn_evidence_frames",
    "roots",                "layout_requests",      "runtime_schema_requests", "static_data_values",        "comptime_sites",                "source_files",
    "comptime_value_roots", "comptime_value_reads", "lowering_modules",        "literal_roots",             "signature_var_steps",           "fn_identities",
};

fn fieldIndex(comptime field: []const u8) usize {
    inline for (all_fields, 0..) |name, index| {
        if (comptime std.mem.eql(u8, name, field)) return index;
    }
    @compileError("unknown body shard pool: " ++ field);
}

/// Fixed-size boundary metadata; its size is independent of source program size.
pub const Prefix = struct {
    source: *const ast.Program,
    lengths: [all_fields.len]usize,
    source_fn: ast.FnId,
    patch: ast.Fn,

    pub fn init(source: *const ast.Program, source_fn: ast.FnId) Prefix {
        var result: Prefix = .{
            .source = source,
            .lengths = undefined,
            .source_fn = source_fn,
            .patch = source.getFn(source_fn),
        };
        inline for (all_fields, 0..) |field, index| result.lengths[index] = @field(source, field).len();
        return result;
    }

    pub fn len(self: Prefix, comptime field: []const u8) usize {
        return self.lengths[fieldIndex(field)];
    }
};
