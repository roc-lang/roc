//! Deliberate type-error injection state for `fuzz-build-errors`.
//!
//! Keeping error kinds, site tracking, and budget checks isolated here lets
//! future error-mode expansions add rejected constructs without tangling the
//! well-typed generation paths. When `budget == 0`, checks consume no fuzz
//! input bytes.

const std = @import("std");
const FuzzReader = @import("../FuzzReader.zig");
const Types = @import("Types.zig");

pub const TypeId = Types.TypeId;

pub const max_type_errors: u8 = 3;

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

    pub fn allow(self: *ErrorTracker, budget: u8) void {
        self.budget = @min(budget, max_type_errors);
    }

    pub fn resetWritten(self: *ErrorTracker) void {
        self.written = 0;
    }

    pub fn hasBudget(self: *const ErrorTracker) bool {
        return self.budget != 0;
    }

    /// Probabilistically decide whether to inject an error at this site (1 in
    /// `one_in` chance). Consumes zero bytes when `budget == 0`.
    pub fn shouldInject(self: *const ErrorTracker, reader: *FuzzReader, one_in: u8) bool {
        if (self.budget == 0) return false;
        std.debug.assert(one_in > 0);
        return reader.intRangeLessThan(u8, 0, one_in) == 0;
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
    }

    pub fn sitesSlice(self: *const ErrorTracker) []const TypeErrorSite {
        return self.sites[0..self.written];
    }
};
