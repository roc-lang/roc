//! Deliberate type-error injection state and emission helpers for
//! `fuzz-build-errors`.
//!
//! Keeping error kinds, site tracking, budget checks, and rejected-construct
//! writers isolated here lets error-mode expansions add rejected constructs
//! without tangling the well-typed generation paths. When `budget == 0`, checks
//! consume no fuzz input bytes.

const std = @import("std");
const FuzzReader = @import("../FuzzReader.zig");
const Symbols = @import("Symbols.zig");
const Types = @import("Types.zig");

pub const Symbol = Symbols.Symbol;
pub const SymbolKind = Symbols.SymbolKind;
pub const SymbolGen = Symbols.SymbolGen;
pub const TypeId = Types.TypeId;
pub const TypeTable = Types.TypeTable;

pub const max_type_errors: u8 = 3;

/// Disjoint symbol ID base for fresh undeclared identifiers emitted by error
/// injection so error-mode symbols never collide with module or wrapper IDs
/// and never shift well-typed declaration symbol IDs.
pub const error_sym_id_base: u32 = 800_000;

/// A construct deliberately written so that checking rejects it.
pub const TypeError = union(enum) {
    /// An expression or pattern written at `written` where `expected` is required.
    wrong_type: struct { expected: TypeId, written: TypeId },
    /// A `.?` access of a field whose kind is required.
    optional_access_of_required_field,
    /// A plain `.` access of a field whose kind is optional.
    required_access_of_optional_field,
    /// An `x: _` unset of a field whose kind is required.
    unset_of_required_field,
    /// A top-level value whose right-hand side calls an effectful method.
    effectful_top_level_value,
    /// A module that imports itself.
    self_import,
    /// A module that imports a later module, which imports it back.
    import_cycle,
    /// A fresh never-declared `.value` symbol referenced in expression position.
    undeclared_value,
    /// A fresh never-declared `.type` symbol used in a type annotation.
    undeclared_type,
    /// A call to a fresh never-declared `.function` on a receiver or nominal/module.
    missing_method,
    /// A call, tag constructor, or tag pattern with one argument too many or too few.
    wrong_arity,
    /// A record literal or record destructure pattern with one field dropped or added.
    missing_or_extra_field,
    /// A fresh never-declared `.tag` qualified by a nominal type name.
    unknown_nominal_tag,
    /// Two top-level values in a module that reference each other.
    mutual_top_level_values,
    /// A non-`Str` expression interpolated inside `"..${expr}.."`.
    wrong_type_interpolation,
    /// A `.?` access on an optional field without a `?? default`.
    bare_optional_access,
    /// An open-row record/tag annotation mismatched with fields/tags or unified across rows.
    open_row_mismatch,
};

pub const TypeErrorKind = std.meta.Tag(TypeError);
pub const kind_count: usize = @typeInfo(TypeErrorKind).@"enum".field_values.len;

pub const ArityFault = enum {
    none,
    too_few,
    too_many,
};

pub const FieldFault = enum {
    none,
    drop_field,
    add_extra_field,
};

/// One construct deliberately written so that checking rejects it.
pub const TypeErrorSite = struct {
    module: u8,
    output_offset: usize,
    err: TypeError,
};

pub const ErrorTracker = struct {
    /// Remaining constructs that may be deliberately rejected. Zero disables
    /// error injection and consumes no fuzz bytes.
    budget: u8 = 0,
    /// Number of rejected constructs actually emitted in the current program.
    written: u8 = 0,
    /// Recorded locations and kinds of rejected constructs.
    sites: [max_type_errors]TypeErrorSite = undefined,
    /// Input-selected focus error kind for the first error slot so rare sites
    /// are not starved by frequent expression sites under a 1..3 budget.
    focus_kind: ?TypeErrorKind = null,
    /// Input-selected target module (including imported non-main modules).
    focus_module: u8 = 0,
    /// Dedicated symbol counter for never-declared symbols.
    syms: SymbolGen = SymbolGen.initAt(error_sym_id_base),

    pub fn allow(self: *ErrorTracker, budget: u8) void {
        self.budget = @min(budget, max_type_errors);
    }

    pub fn resetWritten(self: *ErrorTracker) void {
        self.written = 0;
        self.focus_kind = null;
        self.focus_module = 0;
        self.syms = SymbolGen.initAt(error_sym_id_base);
    }

    /// Select the initial focus kind and target module from `reader`.
    /// Consumes zero bytes when `budget == 0`.
    pub fn prepareRun(self: *ErrorTracker, reader: *FuzzReader, module_count: u8) void {
        if (self.budget == 0) return;
        std.debug.assert(module_count > 0);
        const kind_idx = reader.intRangeLessThan(usize, 0, kind_count);
        var kind: TypeErrorKind = @fromBackingInt(@intCast(kind_idx));
        var mod = reader.intRangeLessThan(u8, 0, module_count);
        if (kind == .import_cycle) {
            if (module_count < 2) {
                kind = .self_import;
            } else if (mod + 1 >= module_count) {
                mod = reader.intRangeLessThan(u8, 0, module_count - 1);
            }
        }
        self.focus_kind = kind;
        self.focus_module = mod;
    }

    pub fn hasBudget(self: *const ErrorTracker) bool {
        return self.budget != 0;
    }

    pub fn wantsFocus(self: *const ErrorTracker, kind: TypeErrorKind, module: u8) bool {
        return self.budget != 0 and self.focus_kind == kind and self.focus_module == module;
    }

    pub fn freshUndeclared(self: *ErrorTracker, kind: SymbolKind) Symbol {
        return self.syms.fresh(kind);
    }

    /// Probabilistically decide whether to inject an error of `kind` in
    /// `module` (1 in `one_in` base chance). Consumes zero bytes when
    /// `budget == 0`.
    pub fn shouldInjectKind(
        self: *const ErrorTracker,
        kind: TypeErrorKind,
        module: u8,
        reader: *FuzzReader,
        one_in: u8,
    ) bool {
        if (self.budget == 0) return false;
        std.debug.assert(one_in > 0);
        if (self.focus_kind) |focus| {
            if (focus == kind and module == self.focus_module) {
                const focused_one_in: u8 = @max(@as(u8, 1), @min(one_in, 2));
                if (focused_one_in == 1) return true;
                return reader.intRangeLessThan(u8, 0, focused_one_in) == focused_one_in - 1;
            }
            if (self.budget == 1) return false;
            const dampened: u8 = @intCast(@min(@as(u16, one_in) * 2, 64));
            return reader.intRangeLessThan(u8, 0, dampened) == dampened - 1;
        }
        if (one_in == 1) return true;
        return reader.intRangeLessThan(u8, 0, one_in) == one_in - 1;
    }

    /// Probabilistically decide whether to inject a `wrong_arity` fault.
    /// Consumes zero bytes when `budget == 0`.
    pub fn chooseArityFault(
        self: *const ErrorTracker,
        module: u8,
        can_drop: bool,
        reader: *FuzzReader,
        one_in: u8,
    ) ArityFault {
        if (!self.shouldInjectKind(.wrong_arity, module, reader, one_in)) return .none;
        if (can_drop and reader.boolean()) return .too_few;
        return .too_many;
    }

    /// Probabilistically decide whether to inject a `missing_or_extra_field`
    /// fault. Consumes zero bytes when `budget == 0`.
    pub fn chooseFieldFault(
        self: *const ErrorTracker,
        module: u8,
        can_drop: bool,
        reader: *FuzzReader,
        one_in: u8,
    ) FieldFault {
        if (!self.shouldInjectKind(.missing_or_extra_field, module, reader, one_in)) return .none;
        if (can_drop and reader.boolean()) return .drop_field;
        return .add_extra_field;
    }

    pub fn record(self: *ErrorTracker, module: u8, output_offset: usize, err: TypeError) void {
        std.debug.assert(self.budget != 0);
        self.sites[self.written] = .{
            .module = module,
            .output_offset = output_offset,
            .err = err,
        };
        self.budget -= 1;
        self.written += 1;
        if (self.focus_kind) |focus| {
            if (focus == std.meta.activeTag(err)) {
                self.focus_kind = null;
            }
        }
    }

    pub fn sitesSlice(self: *const ErrorTracker) []const TypeErrorSite {
        return self.sites[0..self.written];
    }

    /// Emit a fresh never-declared `.value` symbol and record `.undeclared_value`.
    pub fn writeUndeclaredValue(
        self: *ErrorTracker,
        output: *std.ArrayList(u8),
        allocator: std.mem.Allocator,
        module: u8,
    ) std.mem.Allocator.Error!void {
        self.record(module, output.items.len, .undeclared_value);
        try Symbols.writeSymbolTo(output, allocator, self.freshUndeclared(.value));
    }

    /// Emit a fresh never-declared `.type` annotation and record `.undeclared_type`.
    pub fn writeUndeclaredType(
        self: *ErrorTracker,
        output: *std.ArrayList(u8),
        allocator: std.mem.Allocator,
        reader: *FuzzReader,
        module: u8,
    ) std.mem.Allocator.Error!void {
        self.record(module, output.items.len, .undeclared_type);
        const sym = self.freshUndeclared(.type);
        switch (reader.intRangeAtMost(u8, 0, 2)) {
            0 => try Symbols.writeSymbolTo(output, allocator, sym),
            1 => {
                try output.appendSlice(allocator, "List(");
                try Symbols.writeSymbolTo(output, allocator, sym);
                try output.appendSlice(allocator, ")");
            },
            2 => {
                try Symbols.writeSymbolTo(output, allocator, sym);
                try output.appendSlice(allocator, "(U64)");
            },
            else => unreachable,
        }
    }

    /// Emit an open-row type annotation (`{ r0 : ..., ..a }`, `[A0(...), ..a]`,
    /// or cross-row record+tag unification sharing `..a`) and record
    /// `.open_row_mismatch`.
    pub fn writeOpenRowMismatchType(
        self: *ErrorTracker,
        output: *std.ArrayList(u8),
        allocator: std.mem.Allocator,
        shared_fields: []const Symbol,
        shared_tags: []const Symbol,
        reader: *FuzzReader,
        module: u8,
        parens_for_func: bool,
    ) std.mem.Allocator.Error!void {
        self.record(module, output.items.len, .open_row_mismatch);
        const row_var = self.freshUndeclared(.type_var);
        const named_rest = reader.boolean();
        switch (reader.intRangeAtMost(u8, 0, 2)) {
            0 => {
                // Open record with a fresh undeclared required field (and optional named row var).
                const extra_field = self.freshUndeclared(.field);
                try output.appendSlice(allocator, "{ ");
                try Symbols.writeSymbolTo(output, allocator, shared_fields[0]);
                try output.appendSlice(allocator, if (reader.boolean()) " : Str, " else " : Bool, ");
                try Symbols.writeSymbolTo(output, allocator, extra_field);
                try output.appendSlice(allocator, " : U64, ..");
                if (named_rest) try Symbols.writeSymbolTo(output, allocator, row_var);
                try output.appendSlice(allocator, " }");
            },
            1 => {
                // Open tag union with mismatched payload + fresh tag (and optional named row var).
                const extra_tag = self.freshUndeclared(.tag);
                try output.appendSlice(allocator, "[");
                try Symbols.writeSymbolTo(output, allocator, shared_tags[0]);
                try output.appendSlice(allocator, if (reader.boolean()) "(Str), " else "(U64), ");
                try Symbols.writeSymbolTo(output, allocator, extra_tag);
                try output.appendSlice(allocator, "(Bool), ..");
                if (named_rest) try Symbols.writeSymbolTo(output, allocator, row_var);
                try output.appendSlice(allocator, "]");
            },
            2 => {
                // Same row variable unified across a record row and a tag-union row.
                if (reader.boolean()) {
                    try output.appendSlice(allocator, "({ ");
                    try Symbols.writeSymbolTo(output, allocator, shared_fields[0]);
                    try output.appendSlice(allocator, " : Bool, ..");
                    try Symbols.writeSymbolTo(output, allocator, row_var);
                    try output.appendSlice(allocator, " }, [");
                    try Symbols.writeSymbolTo(output, allocator, shared_tags[0]);
                    try output.appendSlice(allocator, ", ..");
                    try Symbols.writeSymbolTo(output, allocator, row_var);
                    try output.appendSlice(allocator, "])");
                } else {
                    if (parens_for_func) try output.appendSlice(allocator, "(");
                    try output.appendSlice(allocator, "{ ");
                    try Symbols.writeSymbolTo(output, allocator, shared_fields[0]);
                    try output.appendSlice(allocator, " : Bool, ..");
                    try Symbols.writeSymbolTo(output, allocator, row_var);
                    try output.appendSlice(allocator, " } -> [");
                    try Symbols.writeSymbolTo(output, allocator, shared_tags[0]);
                    try output.appendSlice(allocator, ", ..");
                    try Symbols.writeSymbolTo(output, allocator, row_var);
                    try output.appendSlice(allocator, "]");
                    if (parens_for_func) try output.appendSlice(allocator, ")");
                }
            },
            else => unreachable,
        }
    }
};
