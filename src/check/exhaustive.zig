//! Exhaustiveness and redundancy checking for pattern matching.
//!
//! This module implements Maranget's algorithm from "Warnings for Pattern Matching" (2007)
//! to detect:
//! - Non-exhaustive match expressions (missing cases)
//! - Redundant patterns (unreachable branches)
//! - Unmatchable patterns (patterns on uninhabited types)
//!
//! ## Architecture
//!
//! The implementation uses a two-phase approach:
//!
//! 1. **Pattern Conversion**: CIR patterns are converted to an intermediate representation
//!    (`UnresolvedPattern`) that captures the pattern structure but may not yet know the
//!    full union type (e.g., we see tag name "Ok" but don't know all alternatives yet).
//!
//! 2. **Type Resolution & Checking**: During checking, patterns are resolved on-demand
//!    with full type information using `checkExhaustiveSketched` and `isUsefulSketched`.
//!
//! The algorithm matches record patterns by field name (not positionally) and correctly
//! handles uninhabited types, open unions, and extension chains.
//!
//! ## References
//!
//! - [Warnings for Pattern Matching](http://moscova.inria.fr/~maranget/papers/warn/warn.pdf)
//! - Original Rust implementation in `crates/compiler/exhaustive/`

const std = @import("std");
const collections = @import("collections");
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;
const base = @import("base");
const builtins = @import("builtins");
const i128h = builtins.compiler_rt_128;
const Can = @import("can");
const types = @import("types");
const reporting = @import("reporting");
const problem = @import("problem.zig");

const Ident = base.Ident;
const Region = base.Region;
const StringLiteral = base.StringLiteral;
const TypeView = @import("type_view.zig");
const TypeStore = TypeView;
// Every Var below the public integration boundary is in
// TypeView's analysis namespace, including Pattern, Union, assumptions and
// traversal keys. Only exportBlockers and exportClosedTails convert back to
// mutable source roots.
const Var = types.Var;
const inhabitedness_memo = @import("inhabitedness_memo.zig");
const InhabitednessMemo = inhabitedness_memo.Memo;

fn resolveType(store: *TypeStore, var_: Var) error{OutOfMemory}!TypeView.Resolved {
    return store.resolveVar(var_);
}

fn resolveRoot(store: *TypeStore, var_: Var) Var {
    return store.root(var_);
}

/// Analysis-owned unknowns must never reach mutable solver operations.
fn exportBlockers(store: *TypeStore, blockers: *std.ArrayList(Var)) void {
    var count: usize = 0;
    for (blockers.items) |view| {
        if (store.sourceVar(view)) |source| {
            blockers.items[count] = source;
            count += 1;
        }
    }
    blockers.shrinkRetainingCapacity(count);
}

/// The tails a match closes and the rows that close them, as
/// `exportBlockers` exports tails. A row is null when it is the other tag
/// alone: no branch handles any tag but the ones the match names.
const ClosedTails = struct { tails: []const Var, rows: []const ?Pattern };

fn exportClosedTails(
    allocator: Allocator,
    store: *TypeStore,
    view_tails: []const Var,
    view_rows: []const []const Pattern,
) Allocator.Error!ClosedTails {
    const tails = try allocator.alloc(Var, view_tails.len);
    const rows = try allocator.alloc(?Pattern, view_tails.len);
    var count: usize = 0;
    for (view_tails, view_rows) |view, row| {
        const source = store.sourceVar(view) orelse continue;
        std.debug.assert(row.len == 1);
        var pattern = row[0];
        try pattern.detachAnalysisTypes(allocator);
        tails[count] = source;
        rows[count] = if (isOpenAlternative(pattern)) null else pattern;
        count += 1;
    }
    return .{ .tails = tails[0..count], .rows = rows[0..count] };
}

/// Whether `pattern` is a tag union's open alternative by itself.
fn isOpenAlternative(pattern: Pattern) bool {
    const ctor = switch (pattern) {
        .ctor => |ctor| ctor,
        .anything, .literal, .list => return false,
    };
    if (ctor.union_info.render_as != .tag) return false;
    return switch (ctor.union_info.alternatives[ctor.tag_id.toInt()].name) {
        .tag => |tag| tag.isNone(),
        .opaque_type => false,
    };
}

fn exhaustiveInvariant(comptime message: []const u8, args: anytype) noreturn {
    base.invariant(message, args);
}

/// The inhabitedness of each argument-less nominal declaration whose backing
/// template is final, per query mode, kept across the exhaustiveness reads of
/// one source store.
///
/// Such a declaration's opened backing names no source variable: a view
/// substitutes source variables only for formals, and it has none. So no
/// known-empty assumption, which names source roots, reaches it, and its
/// answer depends on the query mode and the final template alone. Debug
/// builds check every reused answer against a from-scratch solve without
/// assumptions.
pub const ArglessDeclarationAnswers = struct {
    gpa: Allocator,
    /// By `TypeView.nominalDeclarationKey`.
    answers: std.AutoHashMapUnmanaged(u64, Answers) = .empty,

    const Answers = struct {
        known: [mode_count]bool = @splat(false),
        value: [mode_count]bool = @splat(false),
    };
    const mode_count = std.enums.values(InhabitedMode).len;

    pub fn init(gpa: Allocator) ArglessDeclarationAnswers {
        return .{ .gpa = gpa };
    }

    pub fn deinit(self: *ArglessDeclarationAnswers) void {
        self.answers.deinit(self.gpa);
    }

    fn get(self: *const ArglessDeclarationAnswers, key: u64, mode: InhabitedMode) ?bool {
        const answers = self.answers.get(key) orelse return null;
        const slot = @backingInt(mode);
        return if (answers.known[slot]) answers.value[slot] else null;
    }

    fn put(self: *ArglessDeclarationAnswers, key: u64, mode: InhabitedMode, value: bool) Allocator.Error!void {
        const entry = try self.answers.getOrPut(self.gpa, key);
        if (!entry.found_existing) entry.value_ptr.* = .{};
        const slot = @backingInt(mode);
        entry.value_ptr.known[slot] = true;
        entry.value_ptr.value[slot] = value;
    }
};

/// Frozen analysis state scoped to one exhaustiveness entry point.
/// Views own declaration substitutions and complete-query memoization without
/// appending mutable solver variables or outliving returned constraints.
pub const NominalOpenCache = struct {
    allocator: std.mem.Allocator,
    /// Complete queries only; shares the opening cache's mutation-free lifetime.
    /// General queries carry their known-empty assumptions in the key;
    /// constructor-payload queries carry none.
    inhabitedness: InhabitednessMemo = .{},
    payload_inhabitedness: InhabitednessMemo = .{},
    /// One inhabitedness graph per query mode and assumption set, shared by
    /// every query of the read (see `InhabitedGraph.query`).
    inhabited_graphs: InhabitedGraphs = .{},
    views: ?TypeView = null,
    /// Declaration dependency graphs kept across reads, if the caller keeps any.
    shared: ?TypeView.Shared = null,
    /// Settled answers for argument-less declarations kept across reads, if
    /// the caller keeps any (`ArglessDeclarationAnswers`).
    argless_answers: ?*ArglessDeclarationAnswers = null,

    const InhabitedGraphs = struct {
        payload: ?InhabitedGraph = null,
        /// General-mode graphs, each owning its sorted, unique assumptions.
        general: std.ArrayListUnmanaged(GeneralGraph) = .empty,

        const GeneralGraph = struct {
            known_empty: []const Var,
            graph: InhabitedGraph,
        };

        fn deinit(self: *InhabitedGraphs, allocator: std.mem.Allocator) void {
            if (self.payload) |*graph| graph.deinit();
            for (self.general.items) |*entry| {
                entry.graph.deinit();
                allocator.free(entry.known_empty);
            }
            self.general.deinit(allocator);
            self.* = .{};
        }
    };

    /// Own nothing until analysis starts.
    pub fn init(allocator: std.mem.Allocator) NominalOpenCache {
        return .{ .allocator = allocator };
    }

    /// Like `init`, with readers that reuse and extend `shared`'s graphs and,
    /// when given, `argless_answers`.
    pub fn initShared(allocator: std.mem.Allocator, shared: TypeView.Shared, argless_answers: ?*ArglessDeclarationAnswers) NominalOpenCache {
        return .{ .allocator = allocator, .shared = shared, .argless_answers = argless_answers };
    }

    /// Release views and complete-query answers together.
    pub fn deinit(self: *NominalOpenCache) void {
        self.inhabited_graphs.deinit(self.allocator);
        if (self.views) |*views| views.deinit();
        self.inhabitedness.deinit(self.allocator);
        self.payload_inhabitedness.deinit(self.allocator);
    }

    /// The read's graph for `mode` and the canonical `known_empty` set,
    /// created with those assumptions on first use. Like the memos, a cache's
    /// graphs serve one reader.
    fn inhabitedGraph(
        self: *NominalOpenCache,
        store: *TypeStore,
        idents: BuiltinIdents,
        mode: InhabitedMode,
        known_empty: []const Var,
    ) Allocator.Error!*InhabitedGraph {
        const slot = switch (mode) {
            .payload => &self.inhabited_graphs.payload,
            .general => {
                for (self.inhabited_graphs.general.items) |*entry| {
                    if (inhabitedness_memo.varsEqual(entry.known_empty, known_empty)) {
                        std.debug.assert(entry.graph.store == store);
                        return &entry.graph;
                    }
                }
                const owned = try self.allocator.dupe(Var, known_empty);
                errdefer self.allocator.free(owned);
                const entry = try self.inhabited_graphs.general.addOne(self.allocator);
                entry.* = .{ .known_empty = owned, .graph = .init(self.allocator, store, idents, mode) };
                entry.graph.useArglessAnswers(self.shared, self.argless_answers);
                errdefer {
                    entry.graph.deinit();
                    _ = self.inhabited_graphs.general.pop();
                }
                try entry.graph.assume(owned);
                return &entry.graph;
            },
        };
        std.debug.assert(known_empty.len == 0);
        if (slot.* == null) {
            slot.* = .init(self.allocator, store, idents, mode);
            slot.*.?.useArglessAnswers(self.shared, self.argless_answers);
        }
        std.debug.assert(slot.*.?.store == store);
        return &slot.*.?;
    }

    /// One namespace for the complete mutation-free analysis.
    fn reader(self: *NominalOpenCache, source: *types.Store) *TypeStore {
        if (self.views == null) self.views = if (self.shared) |shared|
            TypeView.initShared(self.allocator, source, shared)
        else
            TypeView.init(self.allocator, source);
        std.debug.assert(self.views.?.source == source);
        return &self.views.?;
    }

    /// End the frozen phase before the caller applies returned constraints.
    fn finishRead(self: *NominalOpenCache) void {
        self.inhabited_graphs.deinit(self.allocator);
        if (self.views) |*views| views.deinit();
        self.views = null;
        self.inhabitedness.deinit(self.allocator);
        self.inhabitedness = .{};
        self.payload_inhabitedness.deinit(self.allocator);
        self.payload_inhabitedness = .{};
    }
};

/// Declaration dependency graphs kept across reads of one source store
/// (`TypeView.SharedDependencies`).
pub const SharedNominalDependencies = TypeView.SharedDependencies;
/// A reader's access to `SharedNominalDependencies` (`TypeView.Shared`).
pub const SharedNominalDependenciesAccess = TypeView.Shared;

/// Identifiers and per-entry-point state the exhaustiveness analysis needs
/// from its caller: builtin type names for classifying nominal types, the
/// module's identifier store, and the nominal opening memo.
pub const BuiltinIdents = struct {
    /// The module's identifier store (needed by the declaration-backed
    /// opening operation, which instantiates backing templates).
    idents: *const Ident.Store,
    /// Opening memo for this exhaustiveness entry point (see
    /// `NominalOpenCache`).
    open_cache: *NominalOpenCache,
    /// Borrowed for just one match, while its type view cannot change.
    tag_families: ?*TagFamilies = null,
    /// The Builtin module identifier
    builtin_module: Ident.Idx,
    /// List type identifiers (unqualified and Builtin-qualified)
    list: Ident.Idx,
    builtin_list: Ident.Idx,

    /// Check if a nominal type is the builtin List type.
    pub fn isBuiltinListType(self: BuiltinIdents, nominal: types.NominalType) bool {
        if (!nominal.originIsBuiltin()) return false;
        const ident = nominal.ident.ident_idx;
        return ident.eql(self.list) or ident.eql(self.builtin_list);
    }
};

/// 1-based index for user-facing error messages.
/// Provides ordinal formatting like "1st", "2nd", "3rd", etc.
pub const HumanIndex = struct {
    value: u32, // 0-based internally

    /// Returns the 1-based index number
    pub fn toHuman(self: HumanIndex) u32 {
        return self.value + 1;
    }

    /// Returns ordinal string: "1st", "2nd", "3rd", "4th", etc.
    pub fn ordinal(self: HumanIndex, allocator: std.mem.Allocator) Allocator.Error![]const u8 {
        const n = self.toHuman();
        const suffix = switch (n % 100) {
            11, 12, 13 => "th",
            else => switch (n % 10) {
                // spellchecker:off
                1 => "st",
                2 => "nd",
                3 => "rd",
                else => "th",
                // spellchecker:on
            },
        };
        return std.fmt.allocPrint(allocator, "{d}{s}", .{ n, suffix });
    }
};

/// A pattern for exhaustiveness checking.
/// This is a simplified representation focused only on what matters for coverage analysis.
pub const Pattern = union(enum) {
    /// Matches anything (wildcard, identifier binding).
    /// When generated as a "missing pattern", carries the type for inhabitedness checking.
    anything: ?Var,
    /// Matches a specific literal value
    literal: Literal,
    /// Matches a constructor (tag) with nested patterns for arguments
    ctor: Ctor,
    /// Matches a list with specific arity
    list: List,

    pub const Ctor = struct {
        /// The union this constructor belongs to
        union_info: Union,
        /// Which tag in the union this is
        tag_id: TagId,
        /// Patterns for constructor arguments
        args: []const Pattern,
    };

    pub const List = struct {
        arity: ListArity,
        /// Patterns for list elements
        elements: []const Pattern,
    };

    /// Diagnostics outlive the reader and need names/shapes, not view IDs.
    fn detachAnalysisTypes(self: *Pattern, allocator: std.mem.Allocator) Allocator.Error!void {
        var pending: std.ArrayList(*Pattern) = .empty;
        defer pending.deinit(allocator);
        try pending.append(allocator, self);
        while (pending.pop()) |pattern| {
            switch (pattern.*) {
                .anything => pattern.* = .{ .anything = null },
                .literal => {},
                .ctor => |*ctor| {
                    if (ctor.union_info.render_as == .record) {
                        ctor.union_info.render_as.record.types = &.{};
                    }
                    for (@constCast(ctor.args)) |*arg| try pending.append(allocator, arg);
                },
                .list => |list| for (@constCast(list.elements)) |*elem| try pending.append(allocator, elem),
            }
        }
    }

    /// Check if this pattern can ever match a value (is inhabited).
    /// A pattern is uninhabited if it matches a type with no possible values,
    /// such as an empty tag union or a constructor with uninhabited arguments.
    pub fn isInhabited(self: *const Pattern, type_store: *TypeStore, builtin_idents: BuiltinIdents) error{OutOfMemory}!bool {
        return self.isInhabitedWithKnownEmpty(type_store, builtin_idents, &.{});
    }

    /// Every node of the pattern must be inhabited; nodes are checked in
    /// source order from an explicit work list.
    pub fn isInhabitedWithKnownEmpty(
        self: *const Pattern,
        type_store: *TypeStore,
        builtin_idents: BuiltinIdents,
        known_empty_vars: []const Var,
    ) error{OutOfMemory}!bool {
        var pending: std.ArrayList(Pattern) = .empty;
        defer pending.deinit(type_store.gpa);
        try pending.append(type_store.gpa, self.*);
        while (pending.pop()) |pattern| {
            const children: []const Pattern = switch (pattern) {
                .anything => |maybe_type| {
                    const type_var = maybe_type orelse
                        exhaustiveInvariant("a wildcard checked for inhabitedness has no column type", .{});
                    if (!try isTypeInhabitedWithKnownEmpty(type_store, builtin_idents, type_var, known_empty_vars)) return false;
                    continue;
                },

                // Literals are always inhabited (match their specific value)
                .literal => continue,

                .ctor => |c| blk: {
                    // An empty closed union is uninhabited
                    if (c.union_info.alternatives.len == 0 and c.union_info.flex_extension == null) {
                        return false;
                    }
                    // All arguments must be inhabited for the pattern to be inhabited
                    break :blk c.args;
                },

                // All elements must be inhabited
                .list => |l| l.elements,
            };
            const start = pending.items.len;
            try pending.appendSlice(type_store.gpa, children);
            std.mem.reverse(Pattern, pending.items[start..]);
        }
        return true;
    }
};

/// Identifies a tag within a union
pub const TagId = enum(u32) {
    /// The first/only constructor in a single-constructor type (records, tuples, etc.)
    only = 0,
    _,

    pub fn toInt(self: TagId) u32 {
        return @backingInt(self);
    }
};

/// Represents all possible constructors for a type
pub const Union = struct {
    /// All possible constructors
    alternatives: []const CtorInfo,
    /// How to render this in error messages
    render_as: RenderAs,
    /// The inferred tail. All positions sharing it must agree on closure.
    flex_extension: ?Var = null,
    /// The non-exhaustive nominal type whose declaration this union is the
    /// backing of. Its last alternative stands for the tags the declaration
    /// does not list.
    non_exhaustive_nominal: ?Ident.Idx = null,
};

/// Information about a single constructor
pub const CtorInfo = struct {
    name: CtorName,
    tag_id: TagId,
    arity: u32,
    /// For a tag, its payload run in the opened backing, reused from the range
    /// gathered with the family instead of traversing the row chain again.
    /// `.none` for the synthetic open constructor, which has no payload, and
    /// for record, tuple, and opaque constructors, whose argument types come
    /// from the matrix columns.
    tag_args: CtorArgTypes,

    fn tagArgs(self: CtorInfo) CtorArgTypes {
        std.debug.assert(self.tag_args.len() == self.arity);
        return self.tag_args;
    }

    fn inhabited(self: CtorInfo, family: Union, columns: ColumnTypes) Allocator.Error!bool {
        return switch (family.render_as) {
            .tag => areAllCtorArgTypesInhabited(columns.type_store, columns.builtin_idents, self.tagArgs()),
            .tuple, .record, .opaque_type => isTypeInhabited(columns.type_store, columns.builtin_idents, columns.types[0]),
        };
    }
};

/// Name of a constructor - either a tag or an opaque type
pub const CtorName = union(enum) {
    tag: Ident.Idx,
    opaque_type: Ident.Idx,
};

/// How to render a union in error messages
pub const RenderAs = union(enum) {
    /// Tag union
    tag,
    /// Opaque type
    opaque_type,
    /// Record fields in specialization order, paired with the exact types the
    /// checker judged for their nested sub-patterns. For an optional field,
    /// this is the binder's `Try(payload, [MissingField])`, not the raw payload
    /// stored on the scrutinee row.
    record: RecordColumns,
    /// Tuple
    tuple,
};

/// Parallel record-column metadata used while specializing nested patterns.
pub const RecordColumns = struct {
    names: []const Ident.Idx,
    types: []const Var,
};

/// The arity of a list pattern
pub const ListArity = union(enum) {
    /// Matches exactly N elements: [a, b, c]
    exact: usize,
    /// Matches N or more elements: [a, b, .., c]
    /// Fields are (prefix_len, suffix_len)
    slice: Slice,

    pub const Slice = struct {
        prefix: usize,
        suffix: usize,
    };

    pub fn minLen(self: ListArity) usize {
        return switch (self) {
            .exact => |n| n,
            .slice => |s| s.prefix + s.suffix,
        };
    }

    pub fn coversLength(self: ListArity, length: usize) bool {
        return switch (self) {
            .exact => |n| n == length,
            .slice => |s| s.prefix + s.suffix <= length,
        };
    }
};

/// Literal values that can appear in patterns
pub const Literal = union(enum) {
    int: i128,
    uint: u128,
    bit: bool,
    byte: u8,
    float: u64, // stored as bits
    decimal: i128, // stored as i128 (Dec representation)
    str: StringLiteral.Idx,
    /// A literal whose exact digits live in the module env's numeral table,
    /// identified by an id `NumeralKeyInterner` assigns per distinct digit
    /// spelling: branches repeating the same spelling compare equal (so the
    /// duplicate-branch warning fires), while spelling variants of one value
    /// (`1.5` vs `1.50`) stay distinct—sound for usefulness, since a
    /// literal never covers another pattern.
    exact_numeral: u32,

    pub fn eql(a: Literal, b: Literal) bool {
        const tag_a = std.meta.activeTag(a);
        const tag_b = std.meta.activeTag(b);
        if (tag_a != tag_b) return false;

        return switch (a) {
            .int => |ai| ai == b.int,
            .uint => |au| au == b.uint,
            .bit => |ab| ab == b.bit,
            .byte => |aby| aby == b.byte,
            .float => |af| af == b.float,
            .decimal => |ad| ad == b.decimal,
            // StringLiteral.Store deduplicates strings, so identical strings
            // receive the same index. Direct index comparison is correct.
            .str => |as| as == b.str,
            .exact_numeral => |an| an == b.exact_numeral,
        };
    }
};

/// Severity of exhaustiveness errors. The canonical severity enum lives in
/// `reporting.Severity`; exhaustiveness only ever produces `runtime_error`
/// (an incomplete match crashes if reached) or `warning`.
pub const Severity = reporting.Severity;

/// Errors detected during exhaustiveness checking
pub const Error = union(enum) {
    /// Match expression doesn't cover all cases
    incomplete: Incomplete,
    /// A branch can never be reached
    redundant: Redundant,
    /// A pattern can never match (e.g., matching uninhabited type)
    unmatchable: Unmatchable,

    pub fn severity(self: Error) Severity {
        return switch (self) {
            .incomplete => .runtime_error,
            .redundant, .unmatchable => .warning,
        };
    }

    pub fn region(self: Error) Region {
        return switch (self) {
            .incomplete => |e| e.region,
            .redundant => |e| e.branch_region,
            .unmatchable => |e| e.branch_region,
        };
    }

    pub const Incomplete = struct {
        region: Region,
        context: Context,
        missing_patterns: []const Pattern,
    };

    pub const Redundant = struct {
        overall_region: Region,
        branch_region: Region,
        index: HumanIndex,
    };

    pub const Unmatchable = struct {
        overall_region: Region,
        branch_region: Region,
        index: HumanIndex,
    };
};

/// Context where exhaustiveness checking happens
pub const Context = enum {
    /// Pattern in function argument
    bad_arg,
    /// Pattern in destructuring
    bad_destruct,
    /// Pattern in match/when expression
    bad_case,
};

// CIR Pattern Conversion
//
// These types and functions convert CIR patterns to an intermediate representation
// suitable for exhaustiveness checking. At this stage, we may not yet know the full
// union type for tag patterns (that comes during type resolution).

const CIR = Can.CIR;
const NodeStore = Can.CIR.NodeStore;
const CirPattern = Can.CIR.Pattern;

/// A pattern converted from CIR, potentially before full type information is available.
/// Tag patterns store the tag name but may not yet know all alternatives in the union.
pub const UnresolvedPattern = union(enum) {
    /// Matches anything (wildcard, identifier binding)
    anything,
    /// Matches a specific literal value
    literal: Literal,
    /// Matches a refutable string interpolation predicate.
    str_pattern,
    /// A constructor whose union type is not yet known (tag name only)
    ctor: struct {
        tag_name: Ident.Idx,
        args: []const UnresolvedPattern,
    },
    /// A constructor whose union type IS known (e.g., records and tuples)
    known_ctor: struct {
        union_info: Union,
        tag_id: TagId,
        args: []const UnresolvedPattern,
    },
    /// Matches a list with specific arity
    list: struct {
        arity: ListArity,
        elements: []const UnresolvedPattern,
    },
};

/// A row in the pattern matrix before type resolution
pub const UnresolvedRow = struct {
    /// The patterns for this row (usually just one, but could be more for multiple scrutinees)
    patterns: []const UnresolvedPattern,
    /// The source pattern this row checks: one `|` alternative of a branch
    pattern: CirPattern.Idx,
    /// Whether this branch has a guard condition
    guard: Guard,
    /// Index of the branch this pattern came from (for tracking redundancy)
    branch_index: u32,
};

/// A branch alternative that can never match: covered by earlier patterns
/// (redundant), or matching an uninhabited type (unmatchable).
pub const UselessRow = struct {
    branch_index: u32,
    pattern: CirPattern.Idx,
};

/// Whether a branch has a guard condition
pub const Guard = enum {
    has_guard,
    no_guard,
};

/// Collection of pattern rows for a match expression
pub const UnresolvedRows = struct {
    /// All rows (one per pattern in the match)
    rows: []const UnresolvedRow,
    /// The overall region of the match expression
    overall_region: Region,
};

/// Assigns each exact-path numeral literal pattern a value-identity id from
/// its recorded digit facts: identical spellings intern to the same id, so
/// `Literal.eql` detects duplicate branches without carrying digit slices.
/// Identity is the verbatim digit string (`1.5` ≠ `1.50`), matching
/// `NumeralInfo.keyBytes`' deliberate no-normalization design. A pattern with
/// no recorded digits gets a fresh unique id—the conservative pre-interner
/// occurrence identity.
pub const NumeralKeyInterner = struct {
    module_env: *const Can.ModuleEnv,
    /// Keys borrow the module's digit bytes, which outlive the check.
    map: std.HashMapUnmanaged(types.numeral.Exact, u32, ExactContext, std.hash_map.default_max_load_percentage) = .empty,
    next_id: u32 = 0,

    const ExactContext = struct {
        pub fn hash(_: ExactContext, exact: types.numeral.Exact) u64 {
            var hasher = std.hash.Wyhash.init(0);
            std.hash.autoHash(&hasher, exact.before.len);
            hasher.update(exact.before);
            hasher.update(exact.after);
            std.hash.autoHash(&hasher, exact.scale);
            std.hash.autoHash(&hasher, exact.is_negative);
            std.hash.autoHash(&hasher, exact.is_fractional);
            return hasher.final();
        }

        pub fn eql(_: ExactContext, a: types.numeral.Exact, b: types.numeral.Exact) bool {
            return a.scale == b.scale and
                a.is_negative == b.is_negative and
                a.is_fractional == b.is_fractional and
                bytesEql(a.before, b.before) and
                bytesEql(a.after, b.after);
        }

        fn bytesEql(a: []const u8, b: []const u8) bool {
            // Local byte compare: `std.mem.eql` is banned in src/check.
            if (a.len != b.len) return false;
            for (a, b) |x, y| {
                if (x != y) return false;
            }
            return true;
        }
    };

    /// `allocator` must be the same arena the surrounding check uses: the
    /// map's storage lives in it until the check completes.
    fn idFor(
        self: *NumeralKeyInterner,
        allocator: std.mem.Allocator,
        pattern_idx: CirPattern.Idx,
    ) error{OutOfMemory}!u32 {
        const literal = self.module_env.numeralLiteralForNode(Can.ModuleEnv.nodeIdxFrom(pattern_idx)) orelse
            return self.freshId();
        const entry = try self.map.getOrPut(allocator, self.module_env.exactNumeral(literal));
        if (!entry.found_existing) entry.value_ptr.* = self.freshId();
        return entry.value_ptr.*;
    }

    fn freshId(self: *NumeralKeyInterner) u32 {
        const id = self.next_id;
        self.next_id += 1;
        return id;
    }
};

/// Convert a CIR pattern to an unresolved pattern for exhaustiveness checking.
///
/// This extracts the structure of the pattern. Tag patterns are left with just
/// their tag name; the full union type will be resolved during type checking.
/// Subpatterns are converted from an explicit work list, in source order, each
/// into the slot its parent allocated for it.
pub fn convertPattern(
    allocator: std.mem.Allocator,
    store: *const NodeStore,
    numeral_keys: *NumeralKeyInterner,
    pattern_idx: CirPattern.Idx,
) error{OutOfMemory}!UnresolvedPattern {
    var result: UnresolvedPattern = undefined;
    var pending: std.ArrayList(ConvertPatternItem) = .empty;
    defer pending.deinit(allocator);
    try pending.append(allocator, .{ .pattern = pattern_idx, .dest = &result });
    while (pending.pop()) |item| {
        const start = pending.items.len;
        try convertPatternNode(allocator, store, numeral_keys, item, &pending);
        std.mem.reverse(ConvertPatternItem, pending.items[start..]);
    }
    return result;
}

const ConvertPatternItem = struct {
    pattern: CirPattern.Idx,
    dest: *UnresolvedPattern,
};

/// Convert one pattern node into `item.dest`, queueing each subpattern for
/// the slot allocated for it.
fn convertPatternNode(
    allocator: std.mem.Allocator,
    store: *const NodeStore,
    numeral_keys: *NumeralKeyInterner,
    item: ConvertPatternItem,
    pending: *std.ArrayList(ConvertPatternItem),
) error{OutOfMemory}!void {
    const pattern_idx = item.pattern;
    const pattern = store.getPattern(pattern_idx);

    item.dest.* = node: switch (pattern) {
        // Simple binding patterns match anything
        .assign, .var_assign, .underscore => .anything,

        // As patterns: convert the inner pattern
        .as => |p| return try pending.append(allocator, .{ .pattern = p.pattern, .dest = item.dest }),

        // Tag application: unknown union type, will be resolved later
        .applied_tag => |p| {
            const arg_indices = store.slicePatterns(p.args);
            const args = try allocator.alloc(UnresolvedPattern, arg_indices.len);
            for (arg_indices, 0..) |arg_idx, i| {
                try pending.append(allocator, .{ .pattern = arg_idx, .dest = &args[i] });
            }
            break :node .{ .ctor = .{
                .tag_name = p.name,
                .args = args,
            } };
        },

        // List patterns
        .list => |p| {
            const elem_indices = store.slicePatterns(p.patterns);
            const elements = try allocator.alloc(UnresolvedPattern, elem_indices.len);
            for (elem_indices, 0..) |elem_idx, i| {
                try pending.append(allocator, .{ .pattern = elem_idx, .dest = &elements[i] });
            }

            const arity: ListArity = if (p.rest_info) |rest| blk: {
                // Has rest pattern like [a, .., b]
                const prefix_len = rest.index;
                const suffix_len = elem_indices.len - rest.index;
                break :blk .{ .slice = .{
                    .prefix = prefix_len,
                    .suffix = suffix_len,
                } };
            } else .{ .exact = elem_indices.len };

            break :node .{ .list = .{
                .arity = arity,
                .elements = elements,
            } };
        },

        // Record destructure: single-constructor type
        .record_destructure => |p| {
            const destructs = store.sliceRecordDestructs(p.destructs);
            const args = try allocator.alloc(UnresolvedPattern, destructs.len);
            const field_names = try allocator.alloc(Ident.Idx, destructs.len);
            const field_types = try allocator.alloc(Var, destructs.len);

            var fields: usize = 0;
            for (destructs) |destruct_idx| {
                const destruct = store.getRecordDestruct(destruct_idx);
                // A rest binds the remainder; it does not test a field.
                if (destruct.kind == .Rest) continue;
                field_names[fields] = destruct.label;
                const sub_pattern_idx = destruct.kind.toPatternIdx();
                field_types[fields] = Can.ModuleEnv.varFrom(sub_pattern_idx);
                try pending.append(allocator, .{ .pattern = sub_pattern_idx, .dest = &args[fields] });
                fields += 1;
            }

            const alternatives = try allocator.alloc(CtorInfo, 1);
            alternatives[0] = .{
                .name = .{ .tag = Ident.Idx.NONE },
                .tag_id = .only,
                .arity = @intCast(fields),
                .tag_args = .none,
            };

            break :node .{ .known_ctor = .{
                .union_info = .{
                    .alternatives = alternatives,
                    .render_as = .{ .record = .{ .names = field_names[0..fields], .types = field_types[0..fields] } },
                },
                .tag_id = .only,
                .args = args[0..fields],
            } };
        },

        // Tuple patterns: single-constructor type
        .tuple => |p| {
            const elem_indices = store.slicePatterns(p.patterns);
            const args = try allocator.alloc(UnresolvedPattern, elem_indices.len);
            for (elem_indices, 0..) |elem_idx, i| {
                try pending.append(allocator, .{ .pattern = elem_idx, .dest = &args[i] });
            }

            const alternatives = try allocator.alloc(CtorInfo, 1);
            alternatives[0] = .{
                .name = .{ .tag = Ident.Idx.NONE },
                .tag_id = .only,
                .arity = @intCast(elem_indices.len),
                .tag_args = .none,
            };

            break :node .{ .known_ctor = .{
                .union_info = .{
                    .alternatives = alternatives,
                    .render_as = .tuple,
                },
                .tag_id = .only,
                .args = args,
            } };
        },

        // Numeric literals
        .num_literal => |p| {
            switch (p.value.kind) {
                .i128 => break :node .{ .literal = .{ .int = p.value.toI128() } },
                .u128 => break :node .{ .literal = .{ .uint = @bitCast(p.value.bytes) } },
            }
        },

        .num_from_numeral_literal => {
            break :node .{ .literal = .{ .exact_numeral = try numeral_keys.idFor(allocator, pattern_idx) } };
        },

        // Decimal literals
        .small_dec_literal => |p| {
            break :node .{ .literal = .{ .decimal = p.value.toRocDec().num } };
        },
        .dec_literal => |p| {
            break :node .{ .literal = .{ .decimal = p.value.num } };
        },

        // Float literals
        .frac_f32_literal => |p| {
            break :node .{ .literal = .{ .float = @bitCast(@as(f64, p.value)) } };
        },
        .frac_f64_literal => |p| {
            break :node .{ .literal = .{ .float = @bitCast(p.value) } };
        },

        // String literals
        .str_literal => |p| {
            break :node .{ .literal = .{ .str = p.literal } };
        },
        .str_interpolation => {
            break :node .str_pattern;
        },

        // Nominal patterns: convert the backing pattern
        .nominal => |p| return try pending.append(allocator, .{ .pattern = p.backing_pattern, .dest = item.dest }),
        .nominal_external => |p| return try pending.append(allocator, .{ .pattern = p.backing_pattern, .dest = item.dest }),

        // Runtime errors match anything since we won't reach them
        .runtime_error => .anything,
        .deferred_import_ref => exhaustiveInvariant("deferred import reference pattern reached exhaustiveness checking", .{}),
    };
}

/// Convert all branches of a match expression to unresolved pattern rows.
///
/// Each branch can have multiple patterns (OR patterns like `A | B => ...`),
/// so we create one row per pattern, not per branch.
pub fn convertMatchBranches(
    allocator: std.mem.Allocator,
    store: *const NodeStore,
    numeral_keys: *NumeralKeyInterner,
    branches_span: CIR.Expr.Match.Branch.Span,
    overall_region: Region,
) error{OutOfMemory}!UnresolvedRows {
    const branch_indices = store.matchBranchSlice(branches_span);

    // Reserve all alternatives, including those on guarded branches.
    var total_patterns: usize = 0;

    for (branch_indices) |branch_idx| {
        const branch = store.getMatchBranch(branch_idx);
        const branch_patterns = store.sliceMatchBranchPatterns(branch.patterns);
        total_patterns += branch_patterns.len;
    }

    // Allocate space for all rows
    const rows = try allocator.alloc(UnresolvedRow, total_patterns);
    var row_idx: usize = 0;

    for (branch_indices, 0..) |branch_idx, branch_i| {
        const branch = store.getMatchBranch(branch_idx);
        const branch_patterns = store.sliceMatchBranchPatterns(branch.patterns);
        const has_guard = branch.guard != null;

        for (branch_patterns) |bp_idx| {
            const bp = store.getMatchBranchPattern(bp_idx);

            const converted = try convertPattern(allocator, store, numeral_keys, bp.pattern);

            const pattern_slice = try allocator.alloc(UnresolvedPattern, 1);
            pattern_slice[0] = converted;

            rows[row_idx] = .{
                .patterns = pattern_slice,
                .pattern = bp.pattern,
                .guard = if (has_guard) .has_guard else .no_guard,
                .branch_index = @intCast(branch_i),
            };
            row_idx += 1;
        }
    }

    return .{
        .rows = rows,
        .overall_region = overall_region,
    };
}

// Pattern Resolution
//
// These functions resolve unresolved patterns to concrete patterns using type information.
// In the 1-phase design, resolution happens on-demand during usefulness checking,
// and type errors are propagated immediately rather than silently skipped.

/// Errors that can occur during pattern resolution.
/// These indicate type mismatches that prevent exhaustiveness checking.
pub const PatternResolveError = error{
    OutOfMemory,
    /// Type couldn't be resolved (e.g., polymorphic type with unknown structure)
    TypeError,
};

// Helper types and functions for pattern resolution

const UnionResult = union(enum) {
    success: GatheredUnion,
    not_a_union,
};

/// A union and, when gathering its tags already needed them, its constructor
/// ids by name.
const GatheredUnion = struct { info: Union, names: ?TagIdsByName = null };

/// Extract union information from a type variable.
/// Filters out uninhabited constructors at construction time.
/// The explicit declaration-backed opening operation (issue #9983) for
/// exhaustiveness analysis: instantiate the nominal application's backing
/// template with its actual args substituted for the declaration's formals.
/// Scoped views keep declaration substitution out of the serializable store.
/// Returns null only for invalid declarations whose error was already reported.
/// `nominal_root` is the root that holds `nominal`.
fn openNominalBacking(
    type_store: *TypeStore,
    _: BuiltinIdents,
    nominal_root: Var,
    nominal: types.NominalType,
) error{OutOfMemory}!?Var {
    return type_store.openNominalBackingOf(nominal_root, nominal);
}

fn getUnionFromType(
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    type_var: Var,
) error{OutOfMemory}!UnionResult {
    const resolved = try resolveType(type_store, type_var);
    const content = resolved.desc.content;

    // Try to unwrap as a tag union
    if (content.unwrapTagUnion()) |tag_union| {
        return try buildUnionFromTagUnion(allocator, type_store, tag_union, false);
    }

    // Try to follow aliases and other type wrappers
    switch (content) {
        .alias => |alias| {
            const backing_var = type_store.getAliasBackingVar(alias);
            return getUnionFromType(allocator, type_store, builtin_idents, backing_var);
        },
        // Polymorphic types (flex/rigid vars) cannot be treated as unions because
        // we don't know what constructors they have. This is correct behavior -
        // the caller should handle this by skipping exhaustiveness checking.
        .flex, .rigid => return .not_a_union,
        // Structure might contain tag union or nominal type info
        .structure => |flat_type| {
            switch (flat_type) {
                .tag_union => |tag_union| {
                    return try buildUnionFromTagUnion(allocator, type_store, tag_union, false);
                },
                // Nominal types (like Try, Result) are user-defined types that wrap other types
                // We need to unwrap them to find the underlying tag union
                .nominal_type => |nominal| {
                    const backing_var = (try openNominalBacking(type_store, builtin_idents, resolved.var_, nominal)) orelse return .not_a_union;
                    if (declaresUnlistedTags(type_store, nominal)) {
                        return try nonExhaustiveBackingUnion(allocator, type_store, backing_var, nominal);
                    }
                    return getUnionFromType(allocator, type_store, builtin_idents, backing_var);
                },
                .record,
                .tuple,
                .fn_pure,
                .fn_effectful,
                .fn_unbound,
                .empty_record,
                .empty_tag_union,
                => return .not_a_union,
            }
        },
        .field_presence, .err => {},
    }

    // Not a tag union
    return .not_a_union;
}

/// Whether `nominal`'s declaration ends its tag list with `..`: a value of
/// the type may have a tag the declaration does not list, so every match on
/// it needs a branch for such a tag, and the type always has a value.
fn declaresUnlistedTags(type_store: *const TypeStore, nominal: types.NominalType) bool {
    // Only a declaration can end its tag list with `..`, and an application
    // without a source declaration (hand-built in tests) has none.
    if (!nominal.sourceDecl().present) return false;
    const declaration = type_store.source.lookupNominalDecl(nominal) orelse
        exhaustiveInvariant("a nominal application's source declaration is not in its type store", .{});
    return type_store.source.getNominalDecl(declaration).flags.non_exhaustive;
}

/// The constructor family of a non-exhaustive nominal type: the tags its
/// backing lists, then one alternative for every tag it does not list. The
/// declaration writes the backing as a tag union; like any other type, one
/// checking rejected is not a union.
fn nonExhaustiveBackingUnion(
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    backing_var: Var,
    nominal: types.NominalType,
) error{OutOfMemory}!UnionResult {
    var current = backing_var;
    var gathered: GatheredUnion = while (true) {
        const backing = try resolveType(type_store, current);
        switch (backing.desc.content) {
            .alias => |alias| current = type_store.getAliasBackingVar(alias),
            .structure => |flat| switch (flat) {
                .tag_union => |tag_union| switch (try buildUnionFromTagUnion(allocator, type_store, tag_union, true)) {
                    .success => |success| break success,
                    .not_a_union => unreachable, // buildUnionFromTagUnion always succeeds
                },
                .empty_tag_union => break .{ .info = .{
                    .alternatives = try unlistedTagsAlternatives(allocator, &.{}),
                    .render_as = .tag,
                } },
                .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record => return .not_a_union,
            },
            .flex, .rigid, .field_presence, .err => return .not_a_union,
        }
    };
    gathered.info.non_exhaustive_nominal = nominal.ident.ident_idx;
    return .{ .success = gathered };
}

/// `listed` followed by the one alternative that stands for every tag a union
/// does not list.
fn unlistedTagsAlternatives(allocator: std.mem.Allocator, listed: []const CtorInfo) error{OutOfMemory}![]CtorInfo {
    const alternatives = try allocator.alloc(CtorInfo, listed.len + 1);
    @memcpy(alternatives[0..listed.len], listed);
    alternatives[listed.len] = .{
        .name = .{ .tag = Ident.Idx.NONE },
        .tag_id = @fromBackingInt(@intCast(listed.len)),
        .arity = 0,
        .tag_args = .none,
    };
    return alternatives;
}

/// Build a Union structure from a TagUnion type.
/// Includes all constructors so patterns can be matched.
/// Inhabitedness checking is done separately via isSketchedPatternInhabited.
///
/// IMPORTANT: This function follows extension chains to gather ALL tags.
/// Tag unions from unification may have tags split across the main union
/// and its extension chain (e.g., [Normal, ..ext] where ext = [HasEmpty, ..]).
/// A tag repeated along the chain is one alternative, at its outermost
/// position with its innermost payload (design.md "Row Union Normalization").
/// With `unlisted_tags`, the union is a non-exhaustive declaration's closed
/// backing, and gets the open alternative its closed row does not.
fn buildUnionFromTagUnion(
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    tag_union: types.TagUnion,
    unlisted_tags: bool,
) error{OutOfMemory}!UnionResult {
    // Gather all tags by following the extension chain
    var all_tags: std.ArrayList(GatheredTag) = .empty;
    defer all_tags.deinit(allocator);
    // Only a tag of an outer part can repeat, so a row whose tags are all in
    // one part never needs the ids gathered so far by name.
    var names: ?TagIdsByName = null;

    var is_open = false;
    var flex_extension: ?Var = null;

    // Start with the initial tag union
    var current_tags = tag_union.tags;
    var current_ext = tag_union.ext;

    // Track seen extension variables to detect cycles
    var seen_exts = collections.DenseMap(Var, void).init(allocator);
    defer seen_exts.deinit();

    // Follow extension chain to collect all tags
    while (true) {
        // Add tags from current level
        const tags_slice = type_store.getTagsSlice(current_tags);
        const tag_names = tags_slice.items(.name);
        const tag_args = tags_slice.items(.args);

        if (names == null and tag_names.len != 0 and all_tags.items.len != 0) {
            var ids: TagIdsByName = .empty;
            try ids.ensureTotalCapacity(allocator, all_tags.items.len + tag_names.len);
            for (all_tags.items, 0..) |tag, i| try ids.putNoClobber(allocator, tag.name.idx, @fromBackingInt(@intCast(i)));
            names = ids;
        }
        for (tag_names, tag_args) |name, args_range| {
            if (names) |*ids| {
                const gop = try ids.getOrPut(allocator, name.idx);
                if (gop.found_existing) {
                    all_tags.items[gop.value_ptr.toInt()].args = args_range;
                    continue;
                }
                gop.value_ptr.* = @fromBackingInt(@intCast(all_tags.items.len));
            }
            try all_tags.append(allocator, .{ .name = name, .args = args_range });
        }

        // Resolve the extension variable
        const ext_resolved = try resolveType(type_store, current_ext);
        const ext_var = ext_resolved.var_;

        // Cycle detection: have we seen this variable before?
        const gop = try seen_exts.getOrPut(ext_var);
        if (gop.found_existing) {
            // Cycle detected - treat as closed union and stop
            // This shouldn't happen in well-formed types, but prevents infinite loops
            break;
        }

        // Check what the extension is
        const ext_content = ext_resolved.desc.content;

        switch (ext_content) {
            .flex => {
                // Flex extension = open union, stop here
                is_open = true;
                flex_extension = ext_var;
                break;
            },
            .rigid => {
                // Rigid extension = open union (for exhaustiveness), stop here
                is_open = true;
                break;
            },
            .structure => |flat_type| {
                switch (flat_type) {
                    .tag_union => |ext_tu| {
                        // Extension is another tag union - continue following
                        current_tags = ext_tu.tags;
                        current_ext = ext_tu.ext;
                    },
                    .empty_tag_union => {
                        // Closed union - stop here, unless it ends in the
                        // tags a non-exhaustive declaration does not list
                        // yet, which, like a rigid, no match closes.
                        is_open = type_store.isUnlistedTagsTail(ext_resolved.var_);
                        break;
                    },
                    .record,
                    .tuple,
                    .nominal_type,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .empty_record,
                    => {
                        // Other structure types = closed for our purposes
                        is_open = false;
                        break;
                    },
                }
            },
            .alias => |alias| {
                // Follow alias to its backing var
                current_ext = type_store.getAliasBackingVar(alias);
                // Don't break - continue with the resolved alias
            },
            .field_presence, .err => {
                // Other content types = treat as closed
                is_open = false;
                break;
            },
        }
    }

    std.debug.assert(!(unlisted_tags and is_open)); // a declaration's backing row is closed
    if (unlisted_tags) is_open = true;

    // Allocate alternatives (add one extra for open unions)
    const num_alts = all_tags.items.len + @as(usize, if (is_open) 1 else 0);
    const alternatives = try allocator.alloc(CtorInfo, num_alts);

    for (all_tags.items, 0..) |tag, i| {
        alternatives[i] = .{
            .name = .{ .tag = tag.name },
            .tag_id = @fromBackingInt(@intCast(i)),
            .arity = tag.args.count,
            .tag_args = .{ .vars = tag.args },
        };
    }

    // Add synthetic #Open constructor for open unions
    if (is_open) {
        alternatives[all_tags.items.len] = .{
            .name = .{ .tag = Ident.Idx.NONE }, // Represents "#Open"
            .tag_id = @fromBackingInt(@intCast(all_tags.items.len)),
            .arity = 0,
            .tag_args = .none,
        };
    }

    return .{ .success = .{
        .info = .{
            .alternatives = alternatives,
            .render_as = .tag,
            .flex_extension = flex_extension,
        },
        .names = names,
    } };
}

/// A tag gathered during extension chain traversal
const GatheredTag = struct {
    name: Ident.Idx,
    args: types.Var.SafeList.Range,
};

// Inhabitedness Checking
//
// A type is "inhabited" if it has at least one possible value.
// This is critical for exhaustiveness checking: patterns on uninhabited types
// should not contribute to coverage, and uninhabited constructors should not
// require matching.
//
// Core API:
// - `isTypeInhabitedWithKnownEmpty`: Check if a single type is inhabited.
// - `areAllTypesInhabitedWithKnownEmpty`: Check if all types in a slice are inhabited (AND semantics).
//
// Based on the algorithm from the Rust implementation in crates/compiler/types/src/subs.rs.

/// Check if a type is inhabited (has at least one possible value).
///
/// A type is uninhabited if:
/// - It's an empty tag union with no flex extension
/// - It's a tag union where ALL variants have at least one uninhabited argument
/// - It's a record/tuple with any uninhabited field
/// - It's a nominal type whose backing type is uninhabited
///
/// A type is inhabited if:
/// - It's a flex/rigid variable (unconstrained, could be anything)
/// - It's a recursion var (these only appear in valid recursive types)
/// - It's a function type
/// - It has at least one constructor with all inhabited arguments
///
/// Every nominal type, builtin or not, is answered by its declared backing
/// alone. The types the compiler implements declare a backing that states
/// whether they have values: the one-tag `[ProvidedByCompiler]` of the
/// numbers, `Str` and `List`, and `[ProvidedByCompiler(item)]` for
/// `Box(item)`, which has a value exactly when its item does.
///
fn isTypeInhabited(type_store: *TypeStore, builtin_idents: BuiltinIdents, type_var: Var) error{OutOfMemory}!bool {
    return isTypeInhabitedWithKnownEmpty(type_store, builtin_idents, type_var, &.{});
}

fn isTypeInhabitedWithKnownEmpty(
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    type_var: Var,
    known_empty_vars: []const Var,
) error{OutOfMemory}!bool {
    const cache = builtin_idents.open_cache;
    var assumptions = try InhabitednessMemo.assumptions(cache.allocator, type_store, known_empty_vars);
    defer assumptions.deinit(cache.allocator);
    const key: InhabitednessMemo.Key = .{
        .root = resolveRoot(type_store, type_var),
        .known_empty = assumptions.items,
    };
    if (cache.inhabitedness.get(key)) |answer| return answer;
    const answer = try queryInhabitedGraph(type_store, builtin_idents, key.root, .general, key.known_empty);
    try cache.inhabitedness.put(cache.allocator, key, answer);
    return answer;
}

/// Answer one query on the read's graph for `mode` and the canonical
/// `known_empty` set. Debug builds check every answer against a from-scratch
/// solve.
fn queryInhabitedGraph(
    store: *TypeStore,
    idents: BuiltinIdents,
    root: Var,
    mode: InhabitedMode,
    known_empty: []const Var,
) Allocator.Error!bool {
    const graph = try idents.open_cache.inhabitedGraph(store, idents, mode, known_empty);
    const answer = try graph.query(root);
    if (comptime builtin.mode == .debug) {
        if (answer != try solveInhabitedGraph(store, idents, root, mode, known_empty)) {
            exhaustiveInvariant("an incremental inhabitedness answer differs from a from-scratch solve", .{});
        }
    }
    return answer;
}

const InhabitedMode = enum { general, payload };

/// Record extensions contribute fields through records and aliases only.
/// An unresolved or non-record tail is not itself a required payload.
const RecordRowStep = struct {
    fields: ?types.RecordField.SafeMultiList.Range = null,
    next: ?Var = null,
};

fn recordRowStep(type_store: *TypeStore, content: types.Content) RecordRowStep {
    return switch (content) {
        .alias => |alias| .{ .next = type_store.getAliasBackingVar(alias) },
        .structure => |flat| if (flat == .record)
            .{ .fields = flat.record.fields, .next = flat.record.ext }
        else
            .{},
        .flex, .rigid, .field_presence, .err => .{},
    };
}

/// Greatest fixed point of a finite monotone Boolean graph. Each effective
/// type is expanded once; false facts propagate across each edge at most once.
/// Payload recursion is coinductive. Row-extension cycles are only row lookup
/// cycles and are flattened separately, never interpreted as value witnesses.
///
/// One graph answers many queries with the same mode and assumptions. A query
/// expands only types no earlier query reached, then settles. Every earlier
/// node is fully expanded and settled, and a query adds edges only out of its
/// own new nodes, so an earlier node gains no child and keeps its value, and
/// each answer equals a from-scratch solve.
const InhabitedGraph = struct {
    gpa: Allocator,
    store: *TypeStore,
    idents: BuiltinIdents,
    mode: InhabitedMode,
    nodes: std.ArrayList(Node) = .empty,
    /// Graph nodes, rows, and assumed-empty roots, direct-indexed by root var.
    roots: collections.DenseMap(Var, usize),
    rows: collections.DenseMap(Var, RowSlots),
    known_empty: collections.DenseMap(Var, void),
    pending: std.ArrayList(struct { root: Var, index: usize }) = .empty,
    false_nodes: std.ArrayList(usize) = .empty,
    /// Every node's parent edges, each node's chained from its
    /// `first_parent`, so recording an edge appends to one list rather than
    /// growing a list per node.
    parent_links: std.ArrayList(ParentLink) = .empty,
    /// Nodes below this index hold final values: each was expanded and settled
    /// by an earlier query, and no later edge leaves one.
    settled: usize = 0,
    /// Parents of edges into settled false nodes, propagated by the next
    /// `settle` exactly as a false child's parent links are.
    settled_false_parents: std.ArrayList(usize) = .empty,
    /// Settled answers of argument-less declarations kept across reads, and
    /// the finality of declarations, which decides which answers are kept.
    argless_answers: ?*ArglessDeclarationAnswers = null,
    finality: ?TypeView.Shared = null,
    /// Nodes of argument-less applications this query expands, whose settled
    /// values `query` keeps for their declarations.
    argless_nodes: std.ArrayList(struct { nominal: types.NominalType, index: usize }) = .empty,
    /// The row walk of `rowNode`, kept with its capacity for the next row;
    /// empty between rows.
    row_path: std.ArrayList(RowItem) = .empty,
    /// The tags `rowNode` found in the parts of its row inside the one it is
    /// at, kept with its capacity for the next row.
    row_tags: std.AutoHashMapUnmanaged(Ident.Idx, void) = .empty,
    stats: if (builtin.is_test) Stats else void = if (builtin.is_test) .{} else {},

    const Stats = struct { expanded: usize = 0, rows: usize = 0, edges: usize = 0, propagated: usize = 0 };
    const RowKey = struct { root: Var, role: enum { union_row, record_row } };
    const RowEntry = struct { index: usize, position: ?usize };
    /// A root's row entries, one per row role.
    const RowSlots = struct { entries: [2]?RowEntry = .{ null, null } };
    const RowItem = struct {
        key: RowKey,
        index: usize,
        tags: ?types.Tag.SafeMultiList.Range = null,
        fields: ?types.RecordField.SafeMultiList.Range = null,
        open: bool = false,
        witness: bool = false,
    };
    const Node = struct {
        kind: enum { all, any } = .all,
        value: bool = true,
        /// An unconditional construction proof, never the solver's initial true.
        proven_true: bool = false,
        remaining: usize = 0,
        first_parent: collections.OptionalU32 = .none,
    };
    const ParentLink = struct {
        parent: usize,
        next: collections.OptionalU32,
    };

    fn init(gpa: Allocator, store: *TypeStore, idents: BuiltinIdents, mode: InhabitedMode) InhabitedGraph {
        return .{
            .gpa = gpa,
            .store = store,
            .idents = idents,
            .mode = mode,
            .roots = collections.DenseMap(Var, usize).init(gpa),
            .rows = collections.DenseMap(Var, RowSlots).init(gpa),
            .known_empty = collections.DenseMap(Var, void).init(gpa),
        };
    }

    /// Answer argument-less applications from, and keep their settled
    /// answers in, `answers`, deciding finality by `finality`.
    fn useArglessAnswers(self: *InhabitedGraph, finality: ?TypeView.Shared, answers: ?*ArglessDeclarationAnswers) void {
        const kept = answers orelse return;
        self.finality = finality orelse return;
        self.argless_answers = kept;
    }

    fn rowEntry(self: *InhabitedGraph, key: RowKey) ?*RowEntry {
        const slots = self.rows.getPtr(key.root) orelse return null;
        if (slots.entries[@backingInt(key.role)]) |*entry| return entry;
        return null;
    }

    fn putRowEntry(self: *InhabitedGraph, key: RowKey, entry: RowEntry) Allocator.Error!void {
        const slots = try self.rows.getOrPut(key.root);
        if (!slots.found_existing) slots.value_ptr.* = .{};
        slots.value_ptr.entries[@backingInt(key.role)] = entry;
    }

    fn deinit(self: *InhabitedGraph) void {
        self.parent_links.deinit(self.gpa);
        self.nodes.deinit(self.gpa);
        self.roots.deinit();
        self.rows.deinit();
        self.known_empty.deinit();
        self.pending.deinit(self.gpa);
        self.false_nodes.deinit(self.gpa);
        self.settled_false_parents.deinit(self.gpa);
        self.argless_nodes.deinit(self.gpa);
        self.row_path.deinit(self.gpa);
        self.row_tags.deinit(self.gpa);
    }

    fn node(self: *InhabitedGraph) Allocator.Error!usize {
        const index = self.nodes.items.len;
        try self.nodes.append(self.gpa, .{});
        return index;
    }

    fn typeNode(self: *InhabitedGraph, var_: Var) Allocator.Error!usize {
        const root = resolveRoot(self.store, var_);
        if (self.roots.get(root)) |index| return index;
        const index = try self.node();
        try self.roots.put(root, index);
        try self.pending.append(self.gpa, .{ .root = root, .index = index });
        return index;
    }

    fn edge(self: *InhabitedGraph, parent: usize, child: usize) Allocator.Error!void {
        std.debug.assert(parent >= self.settled);
        if (child < self.settled) {
            // A settled child's value never changes, so it needs no parent link.
            if (!self.nodes.items[child].value) try self.settled_false_parents.append(self.gpa, parent);
        } else {
            const link: u32 = @intCast(self.parent_links.items.len);
            try self.parent_links.append(self.gpa, .{ .parent = parent, .next = self.nodes.items[child].first_parent });
            self.nodes.items[child].first_parent = .some(link);
        }
        self.nodes.items[parent].remaining += 1;
        if (comptime builtin.is_test) self.stats.edges += 1;
    }

    fn typeEdge(self: *InhabitedGraph, parent: usize, child: Var) Allocator.Error!void {
        const index = try self.typeNode(child);
        try self.edge(parent, index);
    }

    fn markFalse(self: *InhabitedGraph, index: usize) Allocator.Error!void {
        std.debug.assert(index >= self.settled);
        if (!self.nodes.items[index].value) return;
        try self.false_nodes.append(self.gpa, index);
        self.nodes.items[index].value = false;
    }

    fn flexInhabited(self: *const InhabitedGraph, flex: types.Flex) bool {
        return switch (self.mode) {
            .general => true,
            .payload => !isUnresolvedUnboundFlex(flex),
        };
    }

    fn finishUnion(self: *InhabitedGraph, index: usize, open: bool) Allocator.Error!void {
        if (open) {
            const witness = try self.node();
            try self.edge(index, witness);
        }
        if (self.nodes.items[index].remaining == 0) try self.markFalse(index);
    }

    /// Row/shape lookup has one successor per node. Contract its functional
    /// graph's SCCs before adding payload dependencies: row cycles alone are
    /// not coinductive witnesses, while explicit recursive payloads are.
    fn rowNode(self: *InhabitedGraph, initial: RowKey) Allocator.Error!usize {
        // Nothing below walks another row, so one path serves every row.
        const path = &self.row_path;
        std.debug.assert(path.items.len == 0);
        defer path.clearRetainingCapacity();
        const conjunction = initial.role == .record_row;
        var key = initial;
        var tail: ?usize = null;
        var cycle_start: ?usize = null;
        while (true) {
            key.root = resolveRoot(self.store, key.root);
            if (self.rowEntry(key)) |existing| {
                tail = existing.index;
                cycle_start = existing.position;
                break;
            }
            const index = try self.node();
            try self.putRowEntry(key, .{ .index = index, .position = path.items.len });
            var item: RowItem = .{ .key = key, .index = index };
            if (comptime builtin.is_test) self.stats.rows += 1;
            if (self.known_empty.contains(key.root)) {
                if (conjunction) try self.markFalse(index);
                try path.append(self.gpa, item);
                break;
            }
            var next: ?RowKey = null;
            const resolved_row = try resolveType(self.store, key.root);
            const content = resolved_row.desc.content;
            if (conjunction) {
                const row = recordRowStep(self.store, content);
                item.fields = row.fields;
                if (row.next) |root| next = .{ .root = root, .role = .record_row };
            } else {
                switch (content) {
                    .alias => |alias| next = .{ .root = self.store.getAliasBackingVar(alias), .role = .union_row },
                    .structure => |flat| if (flat == .tag_union) {
                        item.tags = flat.tag_union.tags;
                        next = .{ .root = flat.tag_union.ext, .role = .union_row };
                    } else if (flat == .empty_tag_union and self.store.isUnlistedTagsTail(resolved_row.var_)) {
                        // The tags a non-exhaustive declaration may gain may
                        // have values.
                        item.open = true;
                    },
                    .flex => |flex| item.open = self.flexInhabited(flex),
                    // A rigid stands for whatever type the enclosing
                    // signature's caller chooses, so it is never empty.
                    .rigid => item.open = true,
                    .field_presence, .err => {},
                }
            }
            // Scan the entire local disjunction before scheduling any payload:
            // a nullary constructor is independent of every other alternative.
            // The exact row assumption above takes precedence over this proof.
            if (item.tags) |tags| {
                for (self.store.getTagsSlice(tags).items(.args)) |args| {
                    if (self.store.sliceVars(args).len == 0) {
                        item.witness = true;
                        break;
                    }
                }
            }
            item.witness = item.witness or item.open;
            try path.append(self.gpa, item);
            if (item.witness) break;
            key = next orelse break;
        }
        if (path.items.len == 0) return tail.?;
        const component: ?usize = if (cycle_start != null) try self.node() else null;
        if (component) |index| self.nodes.items[index].kind = if (conjunction) .all else .any;
        // Suffix proofs can eliminate prefix alternatives, including shared
        // completed rows. A row-only SCC without such a proof stays explicit.
        var position = path.items.len;
        self.row_tags.clearRetainingCapacity();
        var gathers_row_tags = false;
        while (position > 0) {
            position -= 1;
            const item = path.items[position];
            const in_cycle = if (cycle_start) |start| position >= start else false;
            const target = if (in_cycle) component.? else item.index;
            const successor: ?usize = if (position + 1 < path.items.len)
                path.items[position + 1].index
            else
                tail;
            if (!conjunction and !in_cycle and
                (item.witness or (if (successor) |index| self.nodes.items[index].proven_true else false)))
            {
                self.nodes.items[target].proven_true = true;
                self.rowEntry(item.key).?.position = null;
                continue;
            }
            if (!in_cycle) if (item.tags) |tags| {
                // The path is walked from its inner end, so each part's tags
                // are read once, after those of the parts inside the path.
                if (!gathers_row_tags) {
                    gathers_row_tags = true;
                    try self.gatherInnerTags(item.key.root);
                }
                if (try self.repeatsInnerTag(tags, position != 0)) {
                    self.nodes.items[target].kind = .any;
                    try self.flatUnion(target, item.key.root);
                    self.rowEntry(item.key).?.position = null;
                    continue;
                }
            };
            if (in_cycle) {
                try self.edge(item.index, target);
            } else {
                self.nodes.items[target].kind = if (conjunction) .all else .any;
                if (position + 1 < path.items.len) {
                    try self.edge(target, path.items[position + 1].index);
                } else if (tail) |index| {
                    try self.edge(target, index);
                }
            }
            if (item.tags) |tags| {
                for (self.store.getTagsSlice(tags).items(.args)) |args| {
                    const group = try self.node();
                    try self.edge(target, group);
                    for (self.store.sliceVars(args)) |arg| try self.typeEdge(group, arg);
                }
            }
            if (item.fields) |fields| {
                for (self.store.getRecordFieldsSlice(fields).items(.presence)) |presence| {
                    if (try fieldIsAlwaysPresent(self.store, presence)) try self.typeEdge(target, presence.typeVar());
                }
            }
            if (!conjunction and !in_cycle) try self.finishUnion(target, item.open);
            self.rowEntry(item.key).?.position = null;
        }
        if (!conjunction) {
            if (component) |index| try self.finishUnion(index, false);
        }
        return path.items[0].index;
    }

    /// The tag-bearing parts of a union row's extension chain, outermost
    /// first. A cyclic chain's parts can come twice before the walk ends.
    const TagParts = struct {
        graph: *const InhabitedGraph,
        root: Var,
        /// A row the walk passed; coming back to it closes a cycle.
        passed: ?Var = null,
        steps: usize = 0,
        next_passed_at: usize = 1,

        fn next(self: *TagParts) Allocator.Error!?types.Tag.SafeMultiList.Range {
            const store = self.graph.store;
            while (true) {
                const root = resolveRoot(store, self.root);
                if (self.graph.known_empty.contains(root) or self.passed == root) return null;
                self.steps += 1;
                if (self.steps == self.next_passed_at) {
                    self.passed = root;
                    self.next_passed_at *= 2;
                }
                switch ((try resolveType(store, root)).desc.content) {
                    .alias => |alias| self.root = store.getAliasBackingVar(alias),
                    .structure => |flat| {
                        if (flat != .tag_union) return null;
                        self.root = flat.tag_union.ext;
                        if (flat.tag_union.tags.len() != 0) return flat.tag_union.tags;
                    },
                    .flex, .rigid, .field_presence, .err => return null,
                }
            }
        }
    };

    /// Put every tag of the row that the union row part `part` extends in
    /// `row_tags`.
    fn gatherInnerTags(self: *InhabitedGraph, part: Var) Allocator.Error!void {
        const ext = (try resolveType(self.store, part)).desc.content.structure.tag_union.ext;
        var parts: TagParts = .{ .graph = self, .root = ext };
        while (try parts.next()) |tags| {
            for (self.store.getTagsSlice(tags).items(.name)) |name| try self.row_tags.put(self.gpa, name, {});
        }
    }

    /// Whether a part inside the one that lists `tags` repeats one of them.
    /// Adds them to `row_tags` when a part around this one has `outer` tags to
    /// compare.
    fn repeatsInnerTag(self: *InhabitedGraph, tags: types.Tag.SafeMultiList.Range, outer: bool) Allocator.Error!bool {
        const names = self.store.getTagsSlice(tags).items(.name);
        const repeats = for (names) |name| {
            if (self.row_tags.contains(name)) break true;
        } else false;
        if (outer) for (names) |name| try self.row_tags.put(self.gpa, name, {});
        return repeats;
    }

    /// Give `target` one alternative for each label of the union row at
    /// `root`. The occurrences of a repeated tag have equal payloads (design.md
    /// "Row Union Normalization"), so it has a value only when each
    /// occurrence's payload does, even where checking has yet to relate them.
    fn flatUnion(self: *InhabitedGraph, target: usize, root: Var) Allocator.Error!void {
        var parts: TagParts = .{ .graph = self, .root = root };
        var groups: std.AutoHashMapUnmanaged(Ident.Idx, usize) = .empty;
        defer groups.deinit(self.gpa);
        while (try parts.next()) |tags| {
            const slice = self.store.getTagsSlice(tags);
            for (slice.items(.name), slice.items(.args)) |name, args| {
                const group = try groups.getOrPut(self.gpa, name);
                if (!group.found_existing) {
                    group.value_ptr.* = try self.node();
                    try self.edge(target, group.value_ptr.*);
                }
                for (self.store.sliceVars(args)) |arg| try self.typeEdge(group.value_ptr.*, arg);
            }
        }
    }

    fn expand(self: *InhabitedGraph, root: Var, index: usize) Allocator.Error!void {
        if (comptime builtin.is_test) self.stats.expanded += 1;
        if (self.known_empty.contains(root)) return self.markFalse(index);
        const resolved_root = try resolveType(self.store, root);
        const content = resolved_root.desc.content;
        switch (content) {
            .flex => |flex| if (!self.flexInhabited(flex)) {
                try self.markFalse(index);
            },
            .rigid => {},
            .field_presence, .err => {},
            .alias => |alias| try self.typeEdge(index, self.store.getAliasBackingVar(alias)),
            .structure => |flat| switch (flat) {
                // The tags a non-exhaustive declaration does not list yet may
                // have values.
                .empty_tag_union => if (!self.store.isUnlistedTagsTail(resolved_root.var_)) try self.markFalse(index),
                .empty_record, .fn_pure, .fn_effectful, .fn_unbound => {},
                .tuple => |tuple| for (self.store.sliceVars(tuple.elems)) |elem| {
                    try self.typeEdge(index, elem);
                },
                .record => {
                    const row = try self.rowNode(.{ .root = root, .role = .record_row });
                    try self.edge(index, row);
                },
                .tag_union => {
                    const row = try self.rowNode(.{ .root = root, .role = .union_row });
                    try self.edge(index, row);
                },
                .nominal_type => |nominal| {
                    // A value may have a tag the declaration does not list.
                    if (declaresUnlistedTags(self.store, nominal)) return;
                    if (self.argless_answers != null and self.store.sliceNominalArgs(nominal).len == 0) {
                        if (self.argless_answers.?.get(TypeView.nominalDeclarationKey(nominal), self.mode)) |answer| {
                            if (comptime builtin.mode == .debug) {
                                if (answer != try solveInhabitedGraph(self.store, self.idents, root, self.mode, &.{})) {
                                    exhaustiveInvariant("an argument-less declaration's kept inhabitedness differs from a from-scratch solve", .{});
                                }
                            }
                            if (!answer) try self.markFalse(index);
                            return;
                        }
                        try self.argless_nodes.append(self.gpa, .{ .nominal = nominal, .index = index });
                    }
                    if (try openNominalBacking(self.store, self.idents, root, nominal)) |backing| {
                        try self.typeEdge(index, backing);
                    }
                },
            },
        }
    }

    /// Fix the known-empty assumptions before the first query.
    fn assume(self: *InhabitedGraph, assumptions: []const Var) Allocator.Error!void {
        std.debug.assert(self.nodes.items.len == 0);
        for (assumptions) |var_| try self.known_empty.put(resolveRoot(self.store, var_), {});
    }

    fn solve(self: *InhabitedGraph, root: Var, assumptions: []const Var) Allocator.Error!bool {
        try self.assume(assumptions);
        return self.query(root);
    }

    /// Answer `root`, expanding only the types this graph has not reached.
    fn query(self: *InhabitedGraph, root: Var) Allocator.Error!bool {
        std.debug.assert(self.pending.items.len == 0 and self.settled == self.nodes.items.len);
        const result = try self.typeNode(root);
        while (self.pending.pop()) |next| try self.expand(next.root, next.index);
        try self.settle();
        try self.keepArglessAnswers();
        return self.nodes.items[result].value;
    }

    /// Keep the settled answer of each argument-less application this query
    /// expanded whose declaration's backing is final.
    fn keepArglessAnswers(self: *InhabitedGraph) Allocator.Error!void {
        defer self.argless_nodes.clearRetainingCapacity();
        const answers = self.argless_answers orelse return;
        const finality = self.finality.?;
        for (self.argless_nodes.items) |item| {
            const declaration = self.store.source.lookupNominalDecl(item.nominal) orelse continue;
            if (!finality.isFinal(finality.owner, declaration)) continue;
            try answers.put(TypeView.nominalDeclarationKey(item.nominal), self.mode, self.nodes.items[item.index].value);
        }
    }

    /// Pure Boolean propagation; type-reader and mode policies belong solely
    /// to construction. No provisional traversal answer enters this phase.
    fn settle(self: *InhabitedGraph) Allocator.Error!void {
        while (self.settled_false_parents.pop()) |parent| try self.propagateFalse(parent);
        while (self.false_nodes.pop()) |child| {
            var next_link = self.nodes.items[child].first_parent;
            while (next_link.get()) |link| {
                const parent = self.parent_links.items[link].parent;
                next_link = self.parent_links.items[link].next;
                try self.propagateFalse(parent);
            }
        }
        self.settled = self.nodes.items.len;
    }

    /// One false child reaches `parent`.
    fn propagateFalse(self: *InhabitedGraph, parent: usize) Allocator.Error!void {
        if (comptime builtin.is_test) self.stats.propagated += 1;
        const state = &self.nodes.items[parent];
        if (!state.value) return;
        if (state.kind == .all) {
            try self.markFalse(parent);
        } else {
            state.remaining -= 1;
            if (state.remaining == 0) try self.markFalse(parent);
        }
    }
};

/// A constructor-payload query without assumptions, answered once per root
/// within one read.
fn memoizedPayloadQuery(store: *TypeStore, idents: BuiltinIdents, root: Var, comptime mode: InhabitedMode) Allocator.Error!bool {
    const cache = idents.open_cache;
    const memo = switch (mode) {
        .payload => &cache.payload_inhabitedness,
        .general => @compileError("general queries are memoized with their assumptions"),
    };
    const key: InhabitednessMemo.Key = .{ .root = resolveRoot(store, root), .known_empty = &.{} };
    if (memo.get(key)) |answer| return answer;
    const answer = try queryInhabitedGraph(store, idents, key.root, mode, &.{});
    try memo.put(cache.allocator, key, answer);
    return answer;
}

fn solveInhabitedGraph(store: *TypeStore, idents: BuiltinIdents, root: Var, mode: InhabitedMode, assumptions: []const Var) Allocator.Error!bool {
    var arena = base.SingleThreadArena.init(store.gpa);
    defer arena.deinit();
    // Only the final Boolean escapes. Explicit graph cleanup also supports
    // allocation-debug mode, where this scratch arena becomes pass-through.
    var graph: InhabitedGraph = .init(arena.allocator(), store, idents, mode);
    defer graph.deinit();
    return graph.solve(root, assumptions);
}

fn isUnresolvedUnboundFlex(flex: types.Flex) bool {
    // A deferred literal's still-undetermined type is the type of a value
    // (design.md "Deferred Literal Conversion").
    return flex.constraints.len() == 0 and flex.literal == .none;
}

fn appendUniqueVar(gpa: std.mem.Allocator, out: *std.ArrayList(Var), var_: Var) Allocator.Error!void {
    const resolved_var = var_;
    for (out.items) |existing| {
        if (@backingInt(existing) == @backingInt(resolved_var)) return;
    }
    try out.append(gpa, resolved_var);
}

const PayloadSeen = std.AutoHashMapUnmanaged(Var, void);

/// Check constructor payload inhabitedness.
///
/// This differs from general type inhabitedness only for unresolved unbound
/// flex variables: as a constructor payload, one means no value of that payload
/// type has been constructed, so the constructor is not constructible unless a
/// later constraint has already resolved it to a concrete type. A rigid is
/// whatever type the enclosing signature's caller chooses, so it is inhabited.
pub fn isCtorPayloadTypeInhabited(
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    type_var: Var,
) error{OutOfMemory}!bool {
    return memoizedPayloadQuery(type_store, builtin_idents, type_var, .payload);
}

/// Collects unresolved unbound flex variables that make a constructor payload uninhabited.
pub fn collectCtorPayloadBlockers(
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    type_var: Var,
    out: *std.ArrayList(Var),
) error{OutOfMemory}!void {
    var seen: std.AutoHashMapUnmanaged(Var, void) = .empty;
    defer seen.deinit(type_store.gpa);
    try collectCtorPayloadBlockersHelp(type_store, builtin_idents, type_var, out, &seen);
}

fn collectCtorPayloadBlockersHelp(
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    type_var: Var,
    out: *std.ArrayList(Var),
    seen: *std.AutoHashMapUnmanaged(Var, void),
) error{OutOfMemory}!void {
    const resolved = try resolveType(type_store, type_var);
    const content = resolved.desc.content;

    switch (content) {
        .flex => |flex| {
            if (isUnresolvedUnboundFlex(flex)) {
                try appendUniqueVar(type_store.gpa, out, resolved.var_);
            }
            return;
        },
        .rigid, .field_presence, .err => return,
        .alias, .structure => {},
    }

    const gop = try seen.getOrPut(type_store.gpa, resolved.var_);
    if (gop.found_existing) return;

    switch (content) {
        .flex, .rigid, .err, .field_presence => unreachable, // the switch above returns for these contents
        .alias => |alias| {
            try collectCtorPayloadBlockersHelp(
                type_store,
                builtin_idents,
                type_store.getAliasBackingVar(alias),
                out,
                seen,
            );
        },
        .structure => |flat_type| switch (flat_type) {
            .empty_tag_union, .empty_record => {},
            .tag_union => |tag_union| try collectCtorPayloadTagUnionBlockers(
                type_store,
                builtin_idents,
                tag_union,
                out,
                seen,
            ),
            .nominal_type => |nominal| {
                // Always inhabited, so nothing in it blocks a constructor.
                if (declaresUnlistedTags(type_store, nominal)) return;
                const backing_var = (try openNominalBacking(type_store, builtin_idents, resolved.var_, nominal)) orelse return;
                try collectCtorPayloadBlockersHelp(
                    type_store,
                    builtin_idents,
                    backing_var,
                    out,
                    seen,
                );
            },
            .record => try collectRecordPayloadBlockers(type_store, builtin_idents, resolved.var_, out, seen),
            .tuple => |tuple| {
                for (0..tuple.elems.count) |offset| {
                    const elem_var = type_store.getVarAt(tuple.elems, @intCast(offset));
                    if (!try isCtorPayloadTypeInhabited(type_store, builtin_idents, elem_var)) {
                        try collectCtorPayloadBlockersHelp(type_store, builtin_idents, elem_var, out, seen);
                    }
                }
            },
            .fn_pure, .fn_effectful, .fn_unbound => {},
        },
    }
}

fn collectRecordPayloadBlockers(
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    initial_row: Var,
    out: *std.ArrayList(Var),
    seen: *PayloadSeen,
) Allocator.Error!void {
    var seen_rows: PayloadSeen = .empty;
    defer seen_rows.deinit(type_store.gpa);
    var current = initial_row;
    while (true) {
        const resolved = try resolveType(type_store, current);
        const gop = try seen_rows.getOrPut(type_store.gpa, resolved.var_);
        if (gop.found_existing) return;
        const row = recordRowStep(type_store, resolved.desc.content);
        if (row.fields) |fields| {
            for (0..fields.count) |offset| {
                const presence = type_store.getRecordFieldAt(fields, @intCast(offset)).presence;
                if (!try fieldIsAlwaysPresent(type_store, presence)) continue;
                const field_var = presence.typeVar();
                if (try memoizedPayloadQuery(type_store, builtin_idents, field_var, .payload)) continue;
                try collectCtorPayloadBlockersHelp(type_store, builtin_idents, field_var, out, seen);
            }
        }
        current = row.next orelse return;
    }
}

fn collectCtorPayloadTagUnionBlockers(
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    initial_tag_union: types.TagUnion,
    out: *std.ArrayList(Var),
    seen: *std.AutoHashMapUnmanaged(Var, void),
) error{OutOfMemory}!void {
    var seen_exts: collections.DenseMapUnmanaged(Var, void) = .empty;
    defer seen_exts.deinit(type_store.gpa);

    var current_tags = initial_tag_union.tags;
    var current_ext = initial_tag_union.ext;

    while (true) {
        for (0..current_tags.count) |tag_offset| {
            const args_range = type_store.getTagAt(current_tags, @intCast(tag_offset)).args;
            var all_args_inhabited = true;
            for (0..args_range.count) |arg_offset| {
                const arg_var = type_store.getVarAt(args_range, @intCast(arg_offset));
                if (!try isCtorPayloadTypeInhabited(type_store, builtin_idents, arg_var)) {
                    all_args_inhabited = false;
                    break;
                }
            }
            if (!all_args_inhabited) {
                for (0..args_range.count) |arg_offset| {
                    const arg_var = type_store.getVarAt(args_range, @intCast(arg_offset));
                    if (!try isCtorPayloadTypeInhabited(type_store, builtin_idents, arg_var)) {
                        try collectCtorPayloadBlockersHelp(type_store, builtin_idents, arg_var, out, seen);
                    }
                }
            }
        }

        const ext_resolved = try resolveType(type_store, current_ext);
        const gop = try seen_exts.getOrPut(type_store.gpa, ext_resolved.var_);
        if (gop.found_existing) return;

        switch (ext_resolved.desc.content) {
            .flex => |flex| {
                if (isUnresolvedUnboundFlex(flex)) {
                    try appendUniqueVar(type_store.gpa, out, ext_resolved.var_);
                }
                return;
            },
            .rigid => return,
            .structure => |flat_type| switch (flat_type) {
                .tag_union => |ext_tag_union| {
                    current_tags = ext_tag_union.tags;
                    current_ext = ext_tag_union.ext;
                },
                .empty_tag_union => return,
                .record,
                .tuple,
                .nominal_type,
                .fn_pure,
                .fn_effectful,
                .fn_unbound,
                .empty_record,
                => return,
            },
            .alias => |alias| {
                current_ext = type_store.getAliasBackingVar(alias);
            },
            .field_presence, .err => return,
        }
    }
}

/// An optional field may be absent, so the record is inhabited no matter what
/// that field's payload type is: only fields that are always present join the
/// AND. A defaulted field is always present (its default is materialized at
/// every omission site), and a presence that has not resolved to a concrete
/// kind is treated as present so inhabitedness stays conservative.
fn fieldIsAlwaysPresent(type_store: *TypeStore, presence: types.RecordField.Presence) error{OutOfMemory}!bool {
    return switch (presence.decode()) {
        .required => true,
        .unknown => |unknown| switch ((try resolveType(type_store, unknown.presence)).desc.content) {
            .field_presence => |kind| switch (kind) {
                .optional => false,
                .required, .defaulted => true,
            },
            .flex, .rigid, .alias, .structure, .err => true,
        },
    };
}

fn areAllCtorArgTypesInhabited(
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    arg_types: CtorArgTypes,
) error{OutOfMemory}!bool {
    for (0..arg_types.len()) |offset| {
        const arg_type = arg_types.get(type_store, offset);
        if (!try isTypeInhabited(type_store, builtin_idents, arg_type)) {
            return false;
        }
    }
    return true;
}

/// Check if an UnresolvedPattern (sketched pattern) is inhabited.
/// This requires type information to resolve the pattern's constructor types.
///
/// A sketched pattern is uninhabited if:
/// - It's a constructor whose argument types are uninhabited
/// - It's a wildcard matching an uninhabited type
fn isSketchedPatternInhabited(
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    patterns: []const UnresolvedPattern,
    column_types: ColumnTypes,
) PatternResolveError!bool {
    if (patterns.len == 0) return true;
    if (column_types.types.len == 0) return true;

    // Nested constructor arguments are checked in source order from an
    // explicit work list: each argument's type first, then its own pattern.
    var pending: std.ArrayList(SketchedInhabitedItem) = .empty;
    defer pending.deinit(allocator);
    for (patterns, column_types.types) |pattern, col| {
        try pending.append(allocator, .{ .pattern = .{ .pattern = pattern, .type_var = col } });
    }

    while (pending.pop()) |item| {
        switch (item) {
            .arg_type => |arg_type| {
                if (!try isTypeInhabited(type_store, builtin_idents, arg_type)) {
                    return false; // Uninhabited argument = uninhabited pattern
                }
            },
            .pattern => |at| switch (at.pattern) {
                .ctor => |c| {
                    // Look up the union type to get tag_id and argument types
                    const family = try tagFamily(allocator, type_store, builtin_idents, at.type_var);
                    const tag_id = family.names.get(c.tag_name.idx) orelse return error.TypeError;
                    const arg_types = family.info.alternatives[tag_id.toInt()].tagArgs();

                    // Check if any argument type is uninhabited, and also
                    // check nested patterns
                    const start = pending.items.len;
                    for (0..arg_types.len()) |i| {
                        const arg_type = arg_types.get(type_store, i);
                        try pending.append(allocator, .{ .arg_type = arg_type });
                        if (i < c.args.len) {
                            try pending.append(allocator, .{ .pattern = .{ .pattern = c.args[i], .type_var = arg_type } });
                        }
                    }
                    std.mem.reverse(SketchedInhabitedItem, pending.items[start..]);
                },
                .known_ctor => |ctor| {
                    if (!try isTypeInhabited(type_store, builtin_idents, at.type_var)) return false;
                    if (ctor.union_info.render_as == .record) {
                        for (ctor.args, ctor.union_info.render_as.record.types) |arg, field_type| {
                            try pending.append(allocator, .{ .pattern = .{ .pattern = arg, .type_var = field_type } });
                        }
                    } else {
                        const arg_types = try getCtorArgTypes(type_store, builtin_idents, at.type_var);
                        if (arg_types.len() != ctor.args.len) return error.TypeError;
                        for (ctor.args, 0..) |arg, i| {
                            try pending.append(allocator, .{ .pattern = .{ .pattern = arg, .type_var = arg_types.get(type_store, i) } });
                        }
                    }
                },
                .anything => {
                    // Wildcard - check if the type itself is uninhabited
                    if (!try isTypeInhabited(type_store, builtin_idents, at.type_var)) return false;
                },
                .literal, .str_pattern => {}, // Literals and string predicates are always inhabited
                .list => |l| {
                    // Empty list pattern is always inhabited
                    // Non-empty list patterns are uninhabited if the element type is uninhabited
                    if (l.arity.minLen() == 0) continue;

                    // Check if element type is inhabited
                    const elem_type = try getListElemType(type_store, builtin_idents, at.type_var);
                    if (!try isTypeInhabited(type_store, builtin_idents, elem_type)) return false;
                    for (l.elements) |elem| try pending.append(allocator, .{ .pattern = .{ .pattern = elem, .type_var = elem_type } });
                },
            },
        }
    }
    return true;
}

const SketchedInhabitedItem = union(enum) {
    arg_type: Var,
    pattern: struct { pattern: UnresolvedPattern, type_var: Var },
};

const TagFamily = struct { info: Union, names: TagIdsByName };
const TagFamilies = collections.DenseMapUnmanaged(Var, TagFamily);

fn tagFamily(allocator: Allocator, store: *TypeStore, idents: BuiltinIdents, column: Var) PatternResolveError!TagFamily {
    const root = resolveRoot(store, column);
    if (idents.tag_families) |families| if (families.get(root)) |family| return family;
    const gathered = switch (try getUnionFromType(allocator, store, idents, root)) {
        .success => |success| success,
        .not_a_union => return error.TypeError,
    };
    const family: TagFamily = .{ .info = gathered.info, .names = gathered.names orelse try tagIdsByName(allocator, gathered.info) };
    if (idents.tag_families) |families| try families.put(allocator, root, family);
    return family;
}

/// Constructor ids of a union by constructor name, so a constructor pattern
/// resolves its id in constant time however wide the union is.
const TagIdsByName = collections.DenseMapUnmanaged(u29, TagId);

fn tagIdsByName(allocator: std.mem.Allocator, union_info: Union) error{OutOfMemory}!TagIdsByName {
    var tag_ids: TagIdsByName = .empty;
    try tag_ids.ensureTotalCapacity(allocator, @intCast(union_info.alternatives.len));
    for (union_info.alternatives) |alt| {
        const alt_ident = ctorNameIdent(alt.name) orelse continue;
        const gop = try tag_ids.getOrPut(allocator, alt_ident.idx);
        if (!gop.found_existing) gop.value_ptr.* = alt.tag_id;
    }
    return tag_ids;
}

/// Record fields collected across patterns, each field once in first-seen
/// order.
const RecordFieldUnion = struct {
    names: std.ArrayList(Ident.Idx) = .empty,
    types: std.ArrayList(Var) = .empty,
    seen: collections.DenseMapUnmanaged(u29, void) = .empty,

    fn add(self: *RecordFieldUnion, allocator: std.mem.Allocator, name: Ident.Idx, ty: Var) error{OutOfMemory}!void {
        const gop = try self.seen.getOrPut(allocator, name.idx);
        if (gop.found_existing) return;
        try self.names.append(allocator, name);
        try self.types.append(allocator, ty);
    }
};

fn ctorNameIdent(ctor_name: CtorName) ?Ident.Idx {
    return switch (ctor_name) {
        .tag => |tag| if (tag.eql(Ident.Idx.NONE)) null else tag,
        .opaque_type => |opaque_type| opaque_type,
    };
}

fn identSetContains(idents: []const Ident.Idx, ident: Ident.Idx) bool {
    for (idents) |existing| {
        if (existing.eql(ident)) return true;
    }
    return false;
}

/// Whether `alt` is a tag of the scrutinee root's union that its value
/// expression never constructs. Only a root call carries constructed tags.
fn ctorNeverConstructed(constructed_tags: ?[]const Ident.Idx, union_info: Union, alt: CtorInfo) bool {
    const tags = constructed_tags orelse return false;
    if (union_info.render_as != .tag) return false;
    const name = switch (alt.name) {
        .tag => |tag| if (tag.isNone()) return false else tag,
        .opaque_type => return false,
    };
    return !identSetContains(tags, name);
}

/// One alternative, by name, of the union `union_var` is the type of.
pub const ExcludedTag = struct { union_var: Var, name: Ident.Idx };

/// The root tags a scrutinee's value expression constructs, when it is a tag
/// construction, and the variables of the tag patterns that test the
/// scrutinee's own union.
pub const ConstructedRoot = struct { union_vars: []const Var, tags: []const Ident.Idx };

/// The unconstrained flex variables that make some constructor's payload
/// empty, for every alternative of each tag union in `unions` that no entry
/// of `excluded` names and that is not a root alternative `constructed_root`
/// never constructs.
///
/// Each payload is resolved through the union's own type, not just the
/// nominal backing type, so `Try(Str, e)` reports `e` as the blocker for
/// `Err(e)` rather than the backing type parameter.
pub fn collectAlternativePayloadBlockers(
    allocator: std.mem.Allocator,
    source_store: *types.Store,
    builtin_idents: BuiltinIdents,
    unions: []const Var,
    excluded: []const ExcludedTag,
    constructed_root: ?ConstructedRoot,
    out: *std.ArrayList(Var),
) error{OutOfMemory}!void {
    const type_store = builtin_idents.open_cache.reader(source_store);
    defer builtin_idents.open_cache.finishRead();
    var blockers: std.ArrayList(Var) = .empty;
    defer blockers.deinit(type_store.gpa);
    for (unions) |union_var| {
        const union_info = switch (try getUnionFromType(allocator, type_store, builtin_idents, union_var)) {
            .success => |success| success.info,
            .not_a_union => continue,
        };
        const union_root = source_store.resolveVar(union_var).var_;
        for (union_info.alternatives) |alt| {
            const alt_name = ctorNameIdent(alt.name) orelse continue;
            const alt_excluded = for (excluded) |excluded_tag| {
                if (excluded_tag.name.eql(alt_name) and source_store.classHasRoot(excluded_tag.union_var, union_root)) break true;
            } else false;
            if (alt_excluded) continue;
            if (constructed_root) |root| {
                const is_root = for (root.union_vars) |root_var| {
                    if (source_store.classHasRoot(root_var, union_root)) break true;
                } else false;
                if (is_root and ctorNeverConstructed(root.tags, union_info, alt)) continue;
            }
            const arg_types = alt.tagArgs();
            for (0..arg_types.len()) |offset| {
                const arg_type = arg_types.get(type_store, offset);
                // Template-owned blockers cannot be returned to the solver.
                // The declaration's substitution summary proves when every
                // reachable variable is owned, so no inhabitedness graph is
                // needed.
                if (!try type_store.hasSourceDependencies(arg_type)) continue;
                if (!try isCtorPayloadTypeInhabited(type_store, builtin_idents, arg_type)) {
                    try collectCtorPayloadBlockers(type_store, builtin_idents, arg_type, &blockers);
                }
            }
        }
    }
    exportBlockers(type_store, &blockers);
    for (blockers.items) |source_var| {
        try appendUniqueVar(source_store.gpa, out, source_var);
    }
}

/// The payloads of every alternative of each tag union in `unions` that are
/// still type variables, constrained or not, resolved through the union's
/// own type as `collectAlternativePayloadBlockers` resolves them.
pub fn collectAlternativeVariablePayloads(
    allocator: std.mem.Allocator,
    source_store: *types.Store,
    builtin_idents: BuiltinIdents,
    unions: []const Var,
    out: *std.ArrayList(Var),
) error{OutOfMemory}!void {
    const type_store = builtin_idents.open_cache.reader(source_store);
    defer builtin_idents.open_cache.finishRead();
    var payloads: std.ArrayList(Var) = .empty;
    defer payloads.deinit(type_store.gpa);
    for (unions) |union_var| {
        const union_info = switch (try getUnionFromType(allocator, type_store, builtin_idents, union_var)) {
            .success => |success| success.info,
            .not_a_union => continue,
        };
        for (union_info.alternatives) |alt| {
            if (ctorNameIdent(alt.name) == null) continue;
            const arg_types = alt.tagArgs();
            for (0..arg_types.len()) |offset| {
                const arg_type = arg_types.get(type_store, offset);
                if (!try type_store.hasSourceDependencies(arg_type)) continue;
                const resolved = try resolveType(type_store, arg_type);
                if (resolved.desc.content == .flex) try appendUniqueVar(type_store.gpa, &payloads, resolved.var_);
            }
        }
    }
    exportBlockers(type_store, &payloads);
    for (payloads.items) |source_var| {
        try appendUniqueVar(source_store.gpa, out, source_var);
    }
}

/// The argument types of one constructor.
const CtorArgTypes = union(enum) {
    vars: Var.SafeList.Range,
    record_fields: types.RecordField.SafeMultiList.Range,
    none,

    fn len(self: CtorArgTypes) usize {
        return switch (self) {
            .vars => |range| range.count,
            .record_fields => |range| range.count,
            .none => 0,
        };
    }

    /// Read one argument through the stable range each time. Opening a nominal
    /// can append to the type store and relocate its side arrays, so recursive
    /// exhaustiveness code must not retain borrowed slices into those arrays.
    fn get(self: CtorArgTypes, type_store: *TypeStore, offset: usize) Var {
        return switch (self) {
            .vars => |range| type_store.getVarAt(range, @intCast(offset)),
            .record_fields => |range| type_store.getRecordFieldAt(range, @intCast(offset)).presence.typeVar(),
            .none => unreachable, // .none has len 0, so no caller indexes an argument of it
        };
    }
};

/// The argument types of the only constructor of the tuple or record `type_var`
/// is, through aliases and nominal backings. A tag union's constructors carry
/// their own (`CtorInfo.tagArgs`).
fn getCtorArgTypes(type_store: *TypeStore, builtin_idents: BuiltinIdents, type_var: Var) std.mem.Allocator.Error!CtorArgTypes {
    // Aliases and nominal backings are followed in a loop.
    var current = type_var;
    while (true) {
        const resolved = try resolveType(type_store, current);
        const content = resolved.desc.content;

        // Follow aliases and nominal types
        switch (content) {
            .alias => |alias| {
                current = type_store.getAliasBackingVar(alias);
                continue;
            },
            .structure => |flat_type| switch (flat_type) {
                .nominal_type => |nominal| {
                    // The opening operation instantiates the declaration's
                    // backing template with the application's actual args already
                    // substituted for its formals, so the constructor args it
                    // yields are the concrete payload types—no positional
                    // substitution needed.
                    current = (try openNominalBacking(type_store, builtin_idents, resolved.var_, nominal)) orelse return .none;
                    continue;
                },
                .tuple => |tuple| {
                    // Tuples are single-constructor types, return the element types
                    return .{ .vars = tuple.elems };
                },
                .record => |record| {
                    // Records are single-constructor types, return the field types
                    return .{ .record_fields = record.fields };
                },
                .fn_pure,
                .fn_effectful,
                .fn_unbound,
                .empty_record,
                .tag_union,
                .empty_tag_union,
                => {},
            },
            .flex, .rigid, .field_presence, .err => {},
        }

        return .none;
    }
}

/// Get the element type of a column matched by list patterns.
///
/// Returns error.TypeError when the column's type is not the builtin List,
/// which means the list patterns did not type-check against the scrutinee.
fn getListElemType(type_store: *TypeStore, builtin_idents: BuiltinIdents, type_var: Var) PatternResolveError!Var {
    var current = type_var;
    while (true) {
        const content = (try resolveType(type_store, current)).desc.content;
        if (content.unwrapNominalType()) |nominal| {
            if (!builtin_idents.isBuiltinListType(nominal)) return error.TypeError;
            const args = type_store.sliceNominalArgs(nominal);
            if (args.len != 1) return error.TypeError;
            return args[0];
        }
        switch (content) {
            .alias => |alias| current = type_store.getAliasBackingVar(alias),
            .flex, .rigid, .field_presence, .structure, .err => return error.TypeError,
        }
    }
}

// Exhaustiveness Algorithm
//
// Implementation of Maranget's algorithm for checking pattern exhaustiveness.
// The key insight is that we maintain a "pattern matrix" where:
// - Each row represents one branch's patterns
// - Each column represents one position in the scrutinee
//
// We recursively specialize the matrix by constructors and check if all cases are covered.

/// Type information for each column in the pattern matrix.
/// Used to determine inhabitedness of wildcard patterns.
pub const ColumnTypes = struct {
    /// Type variable for each column
    types: []const Var,
    /// Reference to type store for lookups
    type_store: *TypeStore,
    /// Builtin type identifiers for special-casing
    builtin_idents: BuiltinIdents,

    /// Get the number of columns
    pub fn len(self: ColumnTypes) usize {
        return self.types.len;
    }

    /// Get the argument types when specializing by a constructor.
    /// The first column type must be a resolved type (not a flex/rigid var) that
    /// contains the constructor being specialized by.
    ///
    /// Returns error.TypeError if the payload types don't match the expected arity.
    /// This can happen for records where the pattern destructures fewer fields
    /// than the actual record type has. This is a known limitation of the resolved
    /// pattern algorithm that treats record fields positionally instead of by name.
    ///
    /// When this happens, exhaustiveness checking is skipped for the match expression.
    /// The sketched pattern path (`specializeByRecordPattern`) handles records correctly
    /// by matching fields by name. See module-level docs for more details.
    pub fn specializeByConstructor(
        self: ColumnTypes,
        allocator: std.mem.Allocator,
        expected_arity: usize,
    ) error{ OutOfMemory, TypeError }!ColumnTypes {
        // Column types must be available. If not, it indicates a compiler bug.
        std.debug.assert(self.types.len > 0);

        // Look up the constructor's payload types from types[0]
        const payload_types = try getCtorArgTypes(self.type_store, self.builtin_idents, self.types[0]);
        return self.specializeByPayloads(allocator, payload_types, expected_arity);
    }

    fn specializeByPayloads(self: ColumnTypes, allocator: Allocator, payload_types: CtorArgTypes, expected_arity: usize) PatternResolveError!ColumnTypes {
        if (payload_types.len() != expected_arity) {
            return error.TypeError;
        }

        // New types: [payload_types..., self.types[1...]...]
        const new_types = try allocator.alloc(Var, payload_types.len() + self.types.len - 1);
        for (0..payload_types.len()) |offset| {
            new_types[offset] = payload_types.get(self.type_store, offset);
        }
        if (self.types.len > 1) {
            @memcpy(new_types[payload_types.len()..], self.types[1..]);
        }

        return .{ .types = new_types, .type_store = self.type_store, .builtin_idents = self.builtin_idents };
    }

    /// Specialize column types for a record pattern.
    /// Unlike tag unions (positional), records are matched by field name.
    /// `field_names` are the names of the fields being destructured.
    /// Returns the types for those specific fields in the given order.
    pub fn specializeByRecordPattern(
        self: ColumnTypes,
        allocator: std.mem.Allocator,
        record: RecordColumns,
    ) error{OutOfMemory}!ColumnTypes {
        std.debug.assert(self.types.len > 0);
        std.debug.assert(record.names.len == record.types.len);

        // The checker already judged each record field's sub-pattern against
        // its binder type. Consume that exact type here: optional destructures
        // bind `Try(payload, [MissingField])`, which cannot be reconstructed
        // from the scrutinee row's raw payload type.
        const new_types = try allocator.alloc(Var, record.types.len + self.types.len - 1);
        @memcpy(new_types[0..record.types.len], record.types);
        if (self.types.len > 1) {
            @memcpy(new_types[record.types.len..], self.types[1..]);
        }

        return .{ .types = new_types, .type_store = self.type_store, .builtin_idents = self.builtin_idents };
    }

    /// Remove the first column type
    pub fn dropFirst(self: ColumnTypes) ColumnTypes {
        if (self.types.len == 0) {
            return .{ .types = &[_]Var{}, .type_store = self.type_store, .builtin_idents = self.builtin_idents };
        }
        return .{ .types = self.types[1..], .type_store = self.type_store, .builtin_idents = self.builtin_idents };
    }

    /// Expand the first column (a list of `elem_type`) into `elem_count` element columns.
    pub fn specializeForList(
        self: ColumnTypes,
        allocator: std.mem.Allocator,
        elem_type: Var,
        elem_count: usize,
    ) Allocator.Error!ColumnTypes {
        std.debug.assert(self.types.len > 0);

        const new_types = try allocator.alloc(Var, elem_count + self.types.len - 1);
        for (0..elem_count) |i| {
            new_types[i] = elem_type;
        }
        if (self.types.len > 1) {
            @memcpy(new_types[elem_count..], self.types[1..]);
        }

        return .{ .types = new_types, .type_store = self.type_store, .builtin_idents = self.builtin_idents };
    }
};

/// The arities of `column`'s list patterns, in order, followed by `last`.
fn listAritiesWith(
    allocator: std.mem.Allocator,
    column: []const UnresolvedPattern,
    last: ListArity,
) Allocator.Error![]ListArity {
    var count: usize = 0;
    for (column) |p| {
        if (p == .list) count += 1;
    }
    const arities = try allocator.alloc(ListArity, count + 1);
    var i: usize = 0;
    for (column) |p| {
        if (p == .list) {
            arities[i] = p.list.arity;
            i += 1;
        }
    }
    arities[count] = last;
    return arities;
}

/// Build the list of list arities we need to check for exhaustiveness.
/// This handles the complexity of variable-length list patterns.
fn buildListCtorsForChecking(
    allocator: std.mem.Allocator,
    pattern_arities: []const ListArity,
) Allocator.Error![]const ListArity {
    // Find the maximum lengths we need to consider
    var max_exact_len: usize = 0;
    var has_slice = false;
    var max_prefix: usize = 0;
    var max_suffix: usize = 0;

    for (pattern_arities) |arity| {
        switch (arity) {
            .exact => |len| {
                max_exact_len = @max(max_exact_len, len);
            },
            .slice => |s| {
                has_slice = true;
                max_prefix = @max(max_prefix, s.prefix);
                max_suffix = @max(max_suffix, s.suffix);
            },
        }
    }

    if (!has_slice) {
        // Only exact patterns - check each length from 0 to max+1
        const result = try allocator.alloc(ListArity, max_exact_len + 2);
        for (result, 0..) |*arity, len| arity.* = .{ .exact = len };
        return result;
    }

    // Has slice patterns - check each length from 0 to the point where slices take over.
    //
    // The final slice stands for every list of at least `check_until` elements.
    // Its element columns must be the same positions at every such length, so
    // its prefix holds every pattern's prefix and its suffix holds every
    // pattern's suffix without the two overlapping. That requires
    // `check_until >= max_prefix + max_suffix`; with any less, a prefix element
    // of one pattern and a suffix element of another would share a column.
    const check_until = @max(max_exact_len + 1, max_prefix + max_suffix);
    const result = try allocator.alloc(ListArity, check_until + 1);
    for (result[0..check_until], 0..) |*arity, len| arity.* = .{ .exact = len };

    // Add one slice pattern to cover all remaining lengths
    result[check_until] = .{ .slice = .{
        .prefix = check_until - max_suffix,
        .suffix = max_suffix,
    } };

    return result;
}

// Sketched Pattern Path
//
// This implementation works with UnresolvedPattern directly, resolving types
// on-demand during checking. This is the primary implementation used by checkMatch.
//
// The sketched path handles records correctly by matching fields by name rather
// than position. This allows patterns like `{ name, age }` and `{ age, name }` to
// be properly compared even though they list fields in different orders.

/// A matrix of sketched (unresolved) patterns for exhaustiveness checking.
/// Patterns are resolved on-demand when type information is needed.
pub const SketchedMatrix = struct {
    rows: []const []const UnresolvedPattern,
    allocator: std.mem.Allocator,
    tag_partition: ?*const TagPartition = null,

    pub fn init(allocator: std.mem.Allocator, rows: []const []const UnresolvedPattern) SketchedMatrix {
        return .{ .rows = rows, .allocator = allocator };
    }

    pub fn isEmpty(self: SketchedMatrix) bool {
        return self.rows.len == 0;
    }

    fn indexTags(self: SketchedMatrix) Allocator.Error!SketchedMatrix {
        if (self.tag_partition != null) return self;
        const index = try self.allocator.create(TagPartition);
        index.* = .{};
        for (self.rows, 0..) |row, i| try index.add(self.allocator, row, i);
        var result = self;
        result.tag_partition = index;
        return result;
    }

    /// Get the first column of patterns
    pub fn firstColumn(self: SketchedMatrix) error{OutOfMemory}![]const UnresolvedPattern {
        if (self.rows.len == 0) return &[_]UnresolvedPattern{};
        const col = try self.allocator.alloc(UnresolvedPattern, self.rows.len);
        for (self.rows, 0..) |row, i| {
            col[i] = if (row.len > 0) row[0] else .anything;
        }
        return col;
    }
};

/// A constructor sees only its own rows and rows not headed by a tag. Keep
/// the latter once, interleaving the two lists in original order at lookup.
const TagPartition = struct {
    named: collections.DenseMapUnmanaged(u29, std.ArrayList(usize)) = .empty,
    other: std.ArrayList(usize) = .empty,

    fn add(self: *TagPartition, gpa: Allocator, row: []const UnresolvedPattern, i: usize) Allocator.Error!void {
        if (row.len == 0 or row[0] != .ctor) return self.other.append(gpa, i);
        const place = try self.named.getOrPut(gpa, row[0].ctor.tag_name.idx);
        if (!place.found_existing) place.value_ptr.* = .empty;
        try place.value_ptr.append(gpa, i);
    }

    fn candidates(self: *const TagPartition, matrix: SketchedMatrix, name: ?Ident.Idx) Allocator.Error![]const []const UnresolvedPattern {
        const named: []const usize = if (name) |n| if (self.named.get(n.idx)) |bucket| bucket.items else &.{} else &.{};
        const others = self.other.items;
        if (others.len == 0 and named.len == 1) return matrix.rows[named[0]..][0..1];
        if (others.len == matrix.rows.len) return matrix.rows;
        const result = try matrix.allocator.alloc([]const UnresolvedPattern, named.len + others.len);
        var i: usize = 0;
        var j: usize = 0;
        for (result) |*slot| {
            if (j == others.len or (i < named.len and named[i] < others[j])) {
                slot.* = matrix.rows[named[i]];
                i += 1;
            } else {
                slot.* = matrix.rows[others[j]];
                j += 1;
            }
        }
        return result;
    }
};

/// Result of collecting constructors from the first column of a sketched matrix.
/// When resolving fails, returns an error.
const CollectedCtorsSketched = union(enum) {
    /// Only wildcards/anything - pattern is not exhaustive by itself
    non_exhaustive_wildcards,
    /// Specific tag constructors found
    ctors: struct {
        /// Constructor IDs named in this column.
        found_set: collections.DenseMap(TagId, void),
        union_info: Union,
        /// `union_info`'s constructor ids by name.
        tag_ids: TagIdsByName,
    },
    /// List patterns found
    lists: []const ListArity,
    /// Only literal and string patterns found, no wildcard. Literal domains
    /// are infinite, so a value equal to no listed literal reaches no row.
    literals,
};

/// Collect constructors from the first column of a sketched matrix.
/// Resolves constructor patterns on-demand to get union information.
fn collectCtorsSketched(
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    matrix: SketchedMatrix,
    first_col_type: Var,
) PatternResolveError!CollectedCtorsSketched {
    if (matrix.isEmpty()) return .non_exhaustive_wildcards;

    const first_col = try matrix.firstColumn();
    if (first_col.len == 0) return .non_exhaustive_wildcards;

    // Determine what kind of patterns we have
    var found_ctor = false;
    var found_list = false;
    var found_literal = false;
    var found_wildcard = false;
    var union_info: ?Union = null;
    var family_ids: ?TagIdsByName = null;

    // For records, collect all unique field names from all patterns
    var all_record_fields: RecordFieldUnion = .{};
    var is_record = false;

    for (first_col) |pat| {
        switch (pat) {
            .ctor => |c| {
                found_ctor = true;
                if (union_info == null) {
                    const family = try tagFamily(allocator, type_store, builtin_idents, first_col_type);
                    union_info = family.info;
                    family_ids = family.names;
                    // Verify tag exists
                    if (!family.names.contains(c.tag_name.idx)) {
                        return error.TypeError;
                    }
                }
            },
            .known_ctor => |kc| {
                found_ctor = true;
                if (union_info == null) {
                    union_info = kc.union_info;
                }
                // Collect record fields
                switch (kc.union_info.render_as) {
                    .record => |record| {
                        is_record = true;
                        for (record.names, record.types) |field, field_type| {
                            try all_record_fields.add(allocator, field, field_type);
                        }
                    },
                    .tag, .opaque_type, .tuple => {},
                }
            },
            .list => {
                found_list = true;
            },
            .literal, .str_pattern => {
                found_literal = true;
            },
            .anything => {
                found_wildcard = true;
            },
        }
    }

    if (found_ctor) {
        const tag_ids = family_ids orelse try tagIdsByName(allocator, union_info.?);
        // Collect all unique tag IDs
        var tag_set = collections.DenseMap(TagId, void).init(allocator);
        for (first_col) |pat| {
            switch (pat) {
                .ctor => |c| {
                    const tag_id = tag_ids.get(c.tag_name.idx) orelse return error.TypeError;
                    try tag_set.put(tag_id, {});
                },
                .known_ctor => |kc| {
                    try tag_set.put(kc.tag_id, {});
                },
                .anything, .literal, .str_pattern, .list => {},
            }
        }

        // For records, update union_info to include all fields
        var result_union_info = union_info.?;
        if (is_record and all_record_fields.names.items.len > 0) {
            const all_fields = try all_record_fields.names.toOwnedSlice(allocator);
            const all_types = try all_record_fields.types.toOwnedSlice(allocator);
            result_union_info.render_as = .{ .record = .{ .names = all_fields, .types = all_types } };
            // Update the alternative's arity to match total fields
            if (result_union_info.alternatives.len == 1) {
                const new_alts = try allocator.alloc(CtorInfo, 1);
                new_alts[0] = .{
                    .tag_id = result_union_info.alternatives[0].tag_id,
                    .arity = @intCast(all_fields.len),
                    .name = result_union_info.alternatives[0].name,
                    .tag_args = .none,
                };
                result_union_info.alternatives = new_alts;
            }
        }

        return .{ .ctors = .{
            .found_set = tag_set,
            .union_info = result_union_info,
            .tag_ids = tag_ids,
        } };
    }

    if (found_list) {
        // When we have both list patterns and wildcards, we still need to check
        // all list arities. The wildcards will be expanded during specialization
        // (specializeByListAritySketched handles wildcards by expanding them).
        // Previously this returned .non_exhaustive_wildcards when wildcards were
        // present, which caused false non-exhaustive errors because wildcards
        // covering all list arities weren't being considered.
        const arities = try listAritiesWith(allocator, first_col, .{ .slice = .{
            .prefix = 0,
            .suffix = 0,
        } });

        return .{ .lists = arities };
    }

    if (found_literal) {
        if (found_wildcard) {
            return .non_exhaustive_wildcards;
        }
        return .literals;
    }

    return .non_exhaustive_wildcards;
}

/// `prefix` followed by `rest`. A row with nothing in front of `rest` is
/// `rest` itself, shared rather than copied.
fn concatRow(
    allocator: std.mem.Allocator,
    prefix: []const UnresolvedPattern,
    rest: []const UnresolvedPattern,
) error{OutOfMemory}![]const UnresolvedPattern {
    if (prefix.len == 0) return rest;
    const row = try allocator.alloc(UnresolvedPattern, prefix.len + rest.len);
    @memcpy(row[0..prefix.len], prefix);
    @memcpy(row[prefix.len..], rest);
    return row;
}

/// `count` wildcards followed by `rest`, sharing `rest` when `count` is 0.
fn wildcardRow(
    allocator: std.mem.Allocator,
    count: usize,
    rest: []const UnresolvedPattern,
) error{OutOfMemory}![]const UnresolvedPattern {
    if (count == 0) return rest;
    const row = try allocator.alloc(UnresolvedPattern, count + rest.len);
    @memset(row[0..count], .anything);
    @memcpy(row[count..], rest);
    return row;
}

/// The rows of a matrix being specialized, at most one per source row, in
/// one slice sized for every source row.
const SpecializedRows = struct {
    rows: [][]const UnresolvedPattern,
    len: usize = 0,

    fn init(allocator: std.mem.Allocator, source_rows: usize) error{OutOfMemory}!SpecializedRows {
        return .{ .rows = try allocator.alloc([]const UnresolvedPattern, source_rows) };
    }

    fn append(self: *SpecializedRows, row: []const UnresolvedPattern) void {
        self.rows[self.len] = row;
        self.len += 1;
    }

    fn matrix(self: SpecializedRows, allocator: std.mem.Allocator) SketchedMatrix {
        return SketchedMatrix.init(allocator, self.rows[0..self.len]);
    }
};

/// Specialize a sketched matrix by a constructor.
/// Keeps patterns in unresolved form until needed.
/// For records, handles field name matching so patterns with different field sets
/// are properly aligned to the target field order.
fn specializeByConstructorSketched(
    allocator: std.mem.Allocator,
    matrix: SketchedMatrix,
    tag_id: TagId,
    arity: usize,
    union_info: Union,
    tag_ids_by_name: *const TagIdsByName,
) error{OutOfMemory}!SketchedMatrix {
    const rows = if (matrix.tag_partition != null and union_info.render_as == .tag)
        try matrix.tag_partition.?.candidates(matrix, ctorNameIdent(union_info.alternatives[tag_id.toInt()].name))
    else
        matrix.rows;
    var new_rows = try SpecializedRows.init(allocator, rows.len);
    // A record row's field name -> its position among the row's fields.
    var pat_positions: collections.DenseMapUnmanaged(u29, usize) = .empty;
    defer pat_positions.deinit(allocator);

    // For records, get the target field names we're specializing by
    const target_fields: ?[]const Ident.Idx = switch (union_info.render_as) {
        .record => |record| record.names,
        .tag, .opaque_type, .tuple => null,
    };

    for (rows) |row| {
        if (row.len == 0) continue;

        const first = row[0];
        const rest = row[1..];

        switch (first) {
            .ctor => |c| {
                const pat_tag_id = tag_ids_by_name.get(c.tag_name.idx) orelse continue;
                if (@backingInt(pat_tag_id) == @backingInt(tag_id)) {
                    new_rows.append(try concatRow(allocator, c.args, rest));
                }
            },
            .known_ctor => |kc| {
                if (@backingInt(kc.tag_id) == @backingInt(tag_id)) {
                    // For records, we need to match fields by name, not position.
                    // Different patterns may destructure different fields.
                    if (target_fields) |targets| {
                        // Get this pattern's field names
                        const pat_fields: []const Ident.Idx = switch (kc.union_info.render_as) {
                            .record => |record| record.names,
                            .tag, .opaque_type, .tuple => &[_]Ident.Idx{}, // Shouldn't happen for records
                        };

                        // Build the new row with fields aligned to target order
                        const new_row = try allocator.alloc(UnresolvedPattern, arity + rest.len);

                        pat_positions.clearRetainingCapacity();
                        try pat_positions.ensureTotalCapacity(allocator, pat_fields.len);
                        for (pat_fields, 0..) |pat_field, j| {
                            const gop = try pat_positions.getOrPut(allocator, pat_field.idx);
                            if (!gop.found_existing) gop.value_ptr.* = j;
                        }
                        for (targets, 0..) |target_field, i| {
                            // A field the pattern doesn't destructure is a wildcard.
                            const j = pat_positions.get(target_field.idx) orelse {
                                new_row[i] = .anything;
                                continue;
                            };
                            new_row[i] = if (j < kc.args.len) kc.args[j] else .anything;
                        }

                        @memcpy(new_row[arity..], rest);
                        new_rows.append(new_row);
                    } else {
                        // Non-record: use positional matching
                        new_rows.append(try concatRow(allocator, kc.args, rest));
                    }
                }
            },
            .anything => new_rows.append(try wildcardRow(allocator, arity, rest)),
            .literal, .str_pattern, .list => {},
        }
    }

    return new_rows.matrix(allocator);
}

/// Specialize the sketched matrix for wildcard - keep only rows starting with wildcard
fn specializeByAnythingSketched(allocator: std.mem.Allocator, matrix: SketchedMatrix) error{OutOfMemory}!SketchedMatrix {
    var new_rows = try SpecializedRows.init(allocator, matrix.rows.len);

    for (matrix.rows) |row| {
        if (row.len == 0) continue;
        if (row[0] == .anything) {
            new_rows.append(row[1..]);
        }
    }

    return new_rows.matrix(allocator);
}

/// Specialize the sketched matrix by a list arity.
fn specializeByListAritySketched(
    allocator: std.mem.Allocator,
    matrix: SketchedMatrix,
    arity: ListArity,
) error{OutOfMemory}!SketchedMatrix {
    var new_rows = try SpecializedRows.init(allocator, matrix.rows.len);

    const target_len = arity.minLen();

    for (matrix.rows) |row| {
        if (row.len == 0) continue;

        const first = row[0];
        const rest = row[1..];

        switch (first) {
            .list => |l| {
                if (l.arity.coversLength(target_len)) {
                    const new_row = try allocator.alloc(UnresolvedPattern, target_len + rest.len);

                    switch (l.arity) {
                        .exact => {
                            @memcpy(new_row[0..l.elements.len], l.elements);
                        },
                        .slice => |s| {
                            @memcpy(new_row[0..s.prefix], l.elements[0..s.prefix]);
                            const middle_len = target_len - s.prefix - s.suffix;
                            for (s.prefix..s.prefix + middle_len) |i| {
                                new_row[i] = .anything;
                            }
                            if (s.suffix > 0) {
                                const suffix_start = l.elements.len - s.suffix;
                                @memcpy(new_row[s.prefix + middle_len .. target_len], l.elements[suffix_start..]);
                            }
                        },
                    }

                    @memcpy(new_row[target_len..], rest);
                    new_rows.append(new_row);
                }
            },
            .anything => new_rows.append(try wildcardRow(allocator, target_len, rest)),
            .literal, .str_pattern, .ctor, .known_ctor => {},
        }
    }

    return new_rows.matrix(allocator);
}

/// A missing row reported by `checkExhaustiveSketched`, split back into the
/// columns its first column was specialized into and the columns after it.
const SplitMissingRow = struct {
    /// Patterns for the sub-columns of the first column (constructor
    /// arguments or list elements).
    head_args: []const Pattern,
    /// Patterns for the remaining columns after the first.
    rest: []const Pattern,
};

/// Split the missing row of a matrix whose first column was specialized into
/// `head_arity` sub-columns. `column_count` is the column count before
/// specialization. A missing row holds exactly one pattern per column, so the
/// specialized row has `head_arity + column_count - 1` patterns.
fn splitMissingRow(specialized_missing: []const Pattern, head_arity: usize, column_count: usize) SplitMissingRow {
    std.debug.assert(column_count > 0);
    std.debug.assert(specialized_missing.len == head_arity + column_count - 1);
    return .{
        .head_args = specialized_missing[0..head_arity],
        .rest = specialized_missing[head_arity..],
    };
}

/// Build a missing row from the pattern for its first column and the patterns
/// for the remaining columns.
fn missingRowWithHead(allocator: std.mem.Allocator, head: Pattern, rest: []const Pattern) error{OutOfMemory}![]const Pattern {
    const row = try allocator.alloc(Pattern, 1 + rest.len);
    row[0] = head;
    @memcpy(row[1..], rest);
    return row;
}

/// The most missing patterns a report lists. A check looks for one more, to
/// tell a complete list from a partial one.
pub const max_listed_missing = 8;

/// One row of patterns, one per column, that no row of a matrix matches.
const MissingRow = struct {
    patterns: []const Pattern,
    /// One of the first `max_listed_missing + 1` rows the walk found. Every
    /// row a specialized matrix misses becomes exactly one row of the matrix
    /// it came from, so these are the match's first missing rows.
    listed: bool = false,
    /// For a row that shows the open alternative of an inference tail, that
    /// tail's index in `ExhaustiveCtx.open_tails`. Such a row is neither
    /// counted nor listed; it explains why the match closes the tail.
    witness: ?u32 = null,
};

/// The rows a matrix misses that its check keeps. None means the matrix is
/// exhaustive.
const MissingRows = []const MissingRow;

/// Keep `row` among a check's missing rows if it is listed or shows a tail's
/// open alternative. The first row is kept whatever it is, so a matrix that
/// misses something always has a row to show it.
fn keepMissingRow(allocator: std.mem.Allocator, rows: *std.ArrayListUnmanaged(MissingRow), row: MissingRow) error{OutOfMemory}!void {
    if (row.listed or row.witness != null or rows.items.len == 0) try rows.append(allocator, row);
}

/// A value of some type that has another tag in place of an inference tail:
/// the tail, and the shortest such value as a pattern, the other tag written
/// as the tail's open alternative and every other part a wildcard.
const ReachedTail = struct { tail: Var, witness: Pattern };

/// How a value reaches a node of `reachOpenTails`'s search from its parent.
const ReachStep = union(enum) {
    root,
    tag_arg: struct { union_info: Union, tag_id: TagId, index: u32 },
    tuple_elem: struct { elems: []const Var, index: u32 },
    record_field: struct { name: Ident.Idx, field_type: Var },
    list_elem,
};

const ReachNode = struct {
    var_: Var,
    parent: u32,
    step: ReachStep,
};

/// The state every step of one exhaustiveness walk shares.
const ExhaustiveCtx = struct {
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    /// The scrutinee's type and constructed tags (see `checkMatch`).
    scrutinee_type: Var,
    scrutinee_constructed_tags: ?[]const Ident.Idx,
    /// Inference tails this walk treats as closed, by root: their open
    /// alternative is not a value.
    closed: *const collections.DenseMapUnmanaged(Var, void),
    /// The same tails as a list, for inhabitedness queries.
    closed_list: []const Var,
    /// Whether the walk finds the inference tails whose open alternative
    /// some missing value has.
    finds_open_tails: bool,
    /// Those tails, by root, in the order found.
    open_tails: std.ArrayListUnmanaged(Var) = .empty,
    open_tail_index: collections.DenseMapUnmanaged(Var, u32) = .empty,
    /// Every tail the walk could find: given, or else every tail some value
    /// of the scrutinee has another tag in place of, computed once the walk
    /// has more rows than it lists. When the walk has found all of them,
    /// nothing it could still find matters.
    candidates: ?collections.DenseMapUnmanaged(Var, void) = null,
    candidates_found: usize = 0,
    /// Missing rows found, each of which is one missing row of the match.
    found: usize = 0,
    /// Whether the walk stopped before checking every specialized matrix.
    stopped: bool = false,
    /// `reachOpenTails` by type root.
    reached: std.AutoHashMapUnmanaged(Var, []const ReachedTail) = .empty,
    /// Whether the walk goes on past the listed rows to find
    /// `unlisted_tags_type`.
    finds_unlisted_tags: bool,
    /// The first non-exhaustive nominal type whose unlisted tags a missing
    /// row needs, found whether or not that row is listed.
    unlisted_tags_type: ?Ident.Idx = null,
    /// Whether a value of the scrutinee can hold a non-exhaustive nominal
    /// type, computed once the walk has more rows than it lists.
    reaches_unlisted_tags: ?bool = null,

    /// Whether `type_var` has a value with this walk's tails closed.
    fn inhabited(ctx: *const ExhaustiveCtx, type_var: Var) Allocator.Error!bool {
        return isTypeInhabitedWithKnownEmpty(ctx.type_store, ctx.builtin_idents, type_var, ctx.closed_list);
    }

    /// Whether every one of a tag's payload types has a value with this
    /// walk's tails closed.
    fn argsInhabited(ctx: *const ExhaustiveCtx, args: CtorArgTypes) Allocator.Error!bool {
        for (0..args.len()) |offset| {
            if (!try ctx.inhabited(args.get(ctx.type_store, offset))) return false;
        }
        return true;
    }

    /// Whether a value of `alt`, a constructor of the first of `columns`,
    /// exists with this walk's tails closed.
    fn altInhabited(ctx: *const ExhaustiveCtx, alt: CtorInfo, family: Union, columns: ColumnTypes) Allocator.Error!bool {
        return switch (family.render_as) {
            .tag => ctx.argsInhabited(alt.tagArgs()),
            .tuple, .record, .opaque_type => ctx.inhabited(columns.types[0]),
        };
    }

    /// Whether the rest of the walk can change nothing the check reports.
    /// Past the listed rows, only tails not found yet matter.
    fn shouldStop(ctx: *ExhaustiveCtx) PatternResolveError!bool {
        // Whether the match misses unlisted tags decides how it is reported,
        // so the walk goes on until it finds such a row or checks every
        // matrix.
        if (ctx.finds_unlisted_tags and ctx.found > max_listed_missing and ctx.unlisted_tags_type == null) {
            if (ctx.reaches_unlisted_tags == null) ctx.reaches_unlisted_tags = try ctx.reachesUnlistedTags(ctx.scrutinee_type);
            if (ctx.reaches_unlisted_tags.?) return false;
        }
        if (!ctx.finds_open_tails) {
            if (ctx.found > max_listed_missing) ctx.stopped = true;
            return ctx.stopped;
        }
        if (ctx.candidates == null and ctx.found > max_listed_missing) {
            var candidates: collections.DenseMapUnmanaged(Var, void) = .empty;
            const reached = try ctx.reachOpenTails(ctx.scrutinee_type, ctx.scrutinee_constructed_tags);
            for (reached) |entry| try candidates.put(ctx.allocator, entry.tail, {});
            for (ctx.open_tails.items) |tail| std.debug.assert(candidates.contains(tail));
            ctx.candidates = candidates;
            ctx.candidates_found = ctx.open_tails.items.len;
        }
        // Rows a walk that finds tails lists are used only when it finds
        // none, and then it stops only past the listed rows.
        const candidates = ctx.candidates orelse return false;
        if (ctx.candidates_found == candidates.count()) ctx.stopped = true;
        return ctx.stopped;
    }

    /// A missing row showing `row`, a missing value with another tag in place
    /// of `tail`, if this walk looks for tails and has not found `tail` yet.
    fn openTailRow(ctx: *ExhaustiveCtx, tail: Var, row: []const Pattern) Allocator.Error!?MissingRow {
        if (!ctx.finds_open_tails) return null;
        const root = resolveRoot(ctx.type_store, tail);
        const entry = try ctx.open_tail_index.getOrPut(ctx.allocator, root);
        if (entry.found_existing) return null;
        const index: u32 = @intCast(ctx.open_tails.items.len);
        entry.value_ptr.* = index;
        try ctx.open_tails.append(ctx.allocator, root);
        if (ctx.candidates) |candidates| {
            std.debug.assert(candidates.contains(root));
            ctx.candidates_found += 1;
        }
        return .{ .patterns = row, .witness = index };
    }

    /// Keep the rows showing the tails a wildcard of `head_type` in front of
    /// `rest`, a missing row of the remaining columns, has another tag in
    /// place of.
    fn keepWildcardHeadTails(ctx: *ExhaustiveCtx, rows: *std.ArrayListUnmanaged(MissingRow), head_type: Var, rest: []const Pattern) PatternResolveError!void {
        if (!ctx.finds_open_tails) return;
        for (try ctx.reachOpenTails(head_type, null)) |reached| {
            if (ctx.open_tail_index.contains(reached.tail)) continue;
            const row = try missingRowWithHead(ctx.allocator, reached.witness, rest);
            if (try ctx.openTailRow(reached.tail, row)) |witness| try rows.append(ctx.allocator, witness);
        }
    }

    /// The missing rows of an empty matrix over inhabited `column_types`:
    /// one row of wildcards, and the rows showing the tails a value of a
    /// column has another tag in place of.
    fn emptyMatrixRows(ctx: *ExhaustiveCtx, column_types: ColumnTypes, constructed_tags: ?[]const Ident.Idx) PatternResolveError!MissingRows {
        const allocator = ctx.allocator;
        const patterns = try allocator.alloc(Pattern, column_types.types.len);
        for (column_types.types, patterns) |col_type, *pattern| pattern.* = .{ .anything = col_type };
        ctx.found += 1;
        var rows: std.ArrayListUnmanaged(MissingRow) = .empty;
        try rows.append(allocator, .{ .patterns = patterns, .listed = ctx.found <= max_listed_missing + 1 });
        if (!ctx.finds_open_tails) return rows.items;
        for (column_types.types, 0..) |col_type, i| {
            // Only the root call has constructed tags, and its one column is
            // the scrutinee.
            const reached = try ctx.reachOpenTails(col_type, if (i == 0) constructed_tags else null);
            for (reached) |entry| {
                if (ctx.open_tail_index.contains(entry.tail)) continue;
                const row = try allocator.dupe(Pattern, patterns);
                row[i] = entry.witness;
                if (try ctx.openTailRow(entry.tail, row)) |witness| try rows.append(allocator, witness);
            }
        }
        return rows.items;
    }

    /// Whether some value of `type_var` holds a value of a non-exhaustive
    /// nominal type, following the same payloads, list items, record fields
    /// and tuple elements `reachOpenTails` does.
    fn reachesUnlistedTags(ctx: *ExhaustiveCtx, type_var: Var) PatternResolveError!bool {
        const allocator = ctx.allocator;
        const store = ctx.type_store;
        const idents = ctx.builtin_idents;
        var pending: std.ArrayListUnmanaged(Var) = .empty;
        defer pending.deinit(allocator);
        var visited: collections.DenseMapUnmanaged(Var, void) = .empty;
        defer visited.deinit(allocator);
        try pending.append(allocator, resolveRoot(store, type_var));
        try visited.put(allocator, pending.items[0], {});
        while (pending.pop()) |next| {
            var current = next;
            expand: while (true) {
                const resolved = try resolveType(store, current);
                switch (resolved.desc.content) {
                    .alias => |alias| current = store.getAliasBackingVar(alias),
                    .flex, .rigid, .field_presence, .err => break :expand,
                    .structure => |flat| switch (flat) {
                        .nominal_type => |nominal| {
                            if (idents.isBuiltinListType(nominal)) {
                                const args = store.sliceNominalArgs(nominal);
                                if (args.len == 1 and try ctx.inhabited(args[0])) try pushReachVar(allocator, store, &pending, &visited, args[0]);
                                break :expand;
                            }
                            // Only a backing the walk can open splits into its tags.
                            current = (try openNominalBacking(store, idents, resolved.var_, nominal)) orelse break :expand;
                            if (declaresUnlistedTags(store, nominal)) return true;
                        },
                        .tag_union => |tag_union| {
                            const union_info = switch (try buildUnionFromTagUnion(allocator, store, tag_union, false)) {
                                .success => |success| success.info,
                                .not_a_union => break :expand,
                            };
                            for (union_info.alternatives) |alt| {
                                if (!try ctx.argsInhabited(alt.tagArgs())) continue;
                                for (0..alt.arity) |arg| try pushReachVar(allocator, store, &pending, &visited, alt.tag_args.get(store, arg));
                            }
                            break :expand;
                        },
                        .record => {
                            var row_var = resolved.var_;
                            var seen_rows: collections.DenseMapUnmanaged(Var, void) = .empty;
                            defer seen_rows.deinit(allocator);
                            while (true) {
                                const row_resolved = try resolveType(store, row_var);
                                if ((try seen_rows.getOrPut(allocator, row_resolved.var_)).found_existing) break;
                                const row = recordRowStep(store, row_resolved.desc.content);
                                if (row.fields) |fields| {
                                    for (0..fields.count) |offset| {
                                        const field_type = store.getRecordFieldAt(fields, @intCast(offset)).presence.typeVar();
                                        if (try ctx.inhabited(field_type)) try pushReachVar(allocator, store, &pending, &visited, field_type);
                                    }
                                }
                                row_var = row.next orelse break;
                            }
                            break :expand;
                        },
                        .tuple => |tuple| {
                            for (0..tuple.elems.count) |offset| try pushReachVar(allocator, store, &pending, &visited, store.getVarAt(tuple.elems, @intCast(offset)));
                            break :expand;
                        },
                        .empty_record, .empty_tag_union, .fn_pure, .fn_effectful, .fn_unbound => break :expand,
                    },
                }
            }
        }
        return false;
    }

    /// Every inference tail some value of `type_var` has another tag in
    /// place of, each with the shortest such value. A value goes into a tag's
    /// payload only when every payload type is inhabited, into a list only
    /// when its item type is, and into a record field only when the field's
    /// type is. With `root_constructed`, the value itself is one of those
    /// constructed tags (see `checkMatch`).
    fn reachOpenTails(ctx: *ExhaustiveCtx, type_var: Var, root_constructed: ?[]const Ident.Idx) PatternResolveError![]const ReachedTail {
        const root_var = resolveRoot(ctx.type_store, type_var);
        if (root_constructed == null) {
            if (ctx.reached.get(root_var)) |reached| return reached;
        }
        const allocator = ctx.allocator;
        const store = ctx.type_store;
        const idents = ctx.builtin_idents;
        var nodes: std.ArrayListUnmanaged(ReachNode) = .empty;
        defer nodes.deinit(allocator);
        var visited: collections.DenseMapUnmanaged(Var, void) = .empty;
        defer visited.deinit(allocator);
        var tails: std.ArrayListUnmanaged(ReachedTail) = .empty;
        var seen_tails: collections.DenseMapUnmanaged(Var, void) = .empty;
        defer seen_tails.deinit(allocator);

        try nodes.append(allocator, .{ .var_ = root_var, .parent = 0, .step = .root });
        // Constructed tags restrict the scrutinee alone: where its type
        // recurs inside it, any of its tags, and its open alternative, can
        // appear, so the search visits that type again.
        if (root_constructed == null) try visited.put(allocator, root_var, {});
        var next: usize = 0;
        while (next < nodes.items.len) : (next += 1) {
            const node_index: u32 = @intCast(next);
            const restricted = if (next == 0) root_constructed else null;
            var current = nodes.items[next].var_;
            // The nominal type whose backing `current` is, when its
            // declaration is non-exhaustive.
            var unlisted_tags_of: ?types.NominalType = null;
            expand: while (true) {
                const resolved = try resolveType(store, current);
                switch (resolved.desc.content) {
                    .alias => |alias| current = store.getAliasBackingVar(alias),
                    .flex, .rigid, .field_presence, .err => break :expand,
                    .structure => |flat| switch (flat) {
                        .nominal_type => |nominal| {
                            if (idents.isBuiltinListType(nominal)) {
                                const args = store.sliceNominalArgs(nominal);
                                if (args.len == 1 and try ctx.inhabited(args[0])) {
                                    try pushReachNode(allocator, store, &nodes, &visited, args[0], node_index, .list_elem);
                                }
                                break :expand;
                            }
                            current = (try openNominalBacking(store, idents, resolved.var_, nominal)) orelse break :expand;
                            unlisted_tags_of = if (declaresUnlistedTags(store, nominal)) nominal else null;
                        },
                        .tag_union => |tag_union| {
                            const union_result = if (unlisted_tags_of) |nominal|
                                try nonExhaustiveBackingUnion(allocator, store, resolved.var_, nominal)
                            else
                                try buildUnionFromTagUnion(allocator, store, tag_union, false);
                            const union_info = switch (union_result) {
                                .success => |success| success.info,
                                .not_a_union => break :expand,
                            };
                            for (union_info.alternatives) |alt| {
                                switch (alt.name) {
                                    .tag => |tag| if (tag.isNone()) continue,
                                    .opaque_type => {},
                                }
                                if (ctorNeverConstructed(restricted, union_info, alt)) continue;
                                if (!try ctx.argsInhabited(alt.tagArgs())) continue;
                                for (0..alt.arity) |arg| {
                                    try pushReachNode(allocator, store, &nodes, &visited, alt.tag_args.get(store, arg), node_index, .{ .tag_arg = .{
                                        .union_info = union_info,
                                        .tag_id = alt.tag_id,
                                        .index = @intCast(arg),
                                    } });
                                }
                            }
                            const flex = union_info.flex_extension orelse break :expand;
                            if (restricted != null) break :expand;
                            const tail = resolveRoot(store, flex);
                            if (ctx.closed.contains(tail)) break :expand;
                            if ((try seen_tails.getOrPut(allocator, tail)).found_existing) break :expand;
                            const open_alt = union_info.alternatives[union_info.alternatives.len - 1];
                            const open_pattern: Pattern = .{ .ctor = .{ .union_info = union_info, .tag_id = open_alt.tag_id, .args = &.{} } };
                            try tails.append(allocator, .{ .tail = tail, .witness = try reachWitness(allocator, store, nodes.items, node_index, open_pattern) });
                            break :expand;
                        },
                        .record => {
                            var row_var = resolved.var_;
                            var seen_rows: collections.DenseMapUnmanaged(Var, void) = .empty;
                            defer seen_rows.deinit(allocator);
                            while (true) {
                                const row_resolved = try resolveType(store, row_var);
                                if ((try seen_rows.getOrPut(allocator, row_resolved.var_)).found_existing) break;
                                const row = recordRowStep(store, row_resolved.desc.content);
                                if (row.fields) |fields| {
                                    for (0..fields.count) |offset| {
                                        const field = store.getRecordFieldAt(fields, @intCast(offset));
                                        const field_type = field.presence.typeVar();
                                        if (!try ctx.inhabited(field_type)) continue;
                                        try pushReachNode(allocator, store, &nodes, &visited, field_type, node_index, .{ .record_field = .{
                                            .name = field.name,
                                            .field_type = field_type,
                                        } });
                                    }
                                }
                                row_var = row.next orelse break;
                            }
                            break :expand;
                        },
                        .tuple => |tuple| {
                            const elems = try allocator.alloc(Var, tuple.elems.count);
                            for (elems, 0..) |*elem, offset| elem.* = store.getVarAt(tuple.elems, @intCast(offset));
                            for (elems, 0..) |elem, index| {
                                try pushReachNode(allocator, store, &nodes, &visited, elem, node_index, .{ .tuple_elem = .{
                                    .elems = elems,
                                    .index = @intCast(index),
                                } });
                            }
                            break :expand;
                        },
                        .empty_record, .empty_tag_union, .fn_pure, .fn_effectful, .fn_unbound => break :expand,
                    },
                }
            }
        }
        if (root_constructed == null) try ctx.reached.put(allocator, root_var, tails.items);
        return tails.items;
    }
};

fn pushReachVar(
    allocator: std.mem.Allocator,
    store: *TypeStore,
    pending: *std.ArrayListUnmanaged(Var),
    visited: *collections.DenseMapUnmanaged(Var, void),
    var_: Var,
) Allocator.Error!void {
    const root = resolveRoot(store, var_);
    if ((try visited.getOrPut(allocator, root)).found_existing) return;
    try pending.append(allocator, root);
}

fn pushReachNode(
    allocator: std.mem.Allocator,
    store: *TypeStore,
    nodes: *std.ArrayListUnmanaged(ReachNode),
    visited: *collections.DenseMapUnmanaged(Var, void),
    var_: Var,
    parent: u32,
    step: ReachStep,
) Allocator.Error!void {
    const root = resolveRoot(store, var_);
    if ((try visited.getOrPut(allocator, root)).found_existing) return;
    try nodes.append(allocator, .{ .var_ = root, .parent = parent, .step = step });
}

/// The value of the search's root type that holds `pattern` at node `index`,
/// every other part a wildcard.
fn reachWitness(allocator: std.mem.Allocator, store: *TypeStore, nodes: []const ReachNode, index: u32, pattern: Pattern) Allocator.Error!Pattern {
    var current = pattern;
    var node_index = index;
    while (true) {
        const node = nodes[node_index];
        switch (node.step) {
            .root => return current,
            .tag_arg => |step| {
                const alt = step.union_info.alternatives[step.tag_id.toInt()];
                const args = try allocator.alloc(Pattern, alt.arity);
                for (args, 0..) |*arg, i| arg.* = if (i == step.index) current else .{ .anything = alt.tag_args.get(store, i) };
                current = .{ .ctor = .{ .union_info = step.union_info, .tag_id = step.tag_id, .args = args } };
            },
            .tuple_elem => |step| {
                const args = try allocator.alloc(Pattern, step.elems.len);
                for (args, step.elems, 0..) |*arg, elem, i| arg.* = if (i == step.index) current else .{ .anything = elem };
                current = .{ .ctor = .{ .union_info = try singleCtorUnion(allocator, @intCast(args.len), .tuple), .tag_id = .only, .args = args } };
            },
            .record_field => |step| {
                const names = try allocator.dupe(Ident.Idx, &.{step.name});
                const field_types = try allocator.dupe(Var, &.{step.field_type});
                const args = try allocator.dupe(Pattern, &.{current});
                current = .{ .ctor = .{
                    .union_info = try singleCtorUnion(allocator, 1, .{ .record = .{ .names = names, .types = field_types } }),
                    .tag_id = .only,
                    .args = args,
                } };
            },
            .list_elem => {
                const elements = try allocator.dupe(Pattern, &.{current});
                current = .{ .list = .{ .arity = .{ .exact = 1 }, .elements = elements } };
            },
        }
        node_index = node.parent;
    }
}

/// The union of a record or tuple: its one constructor, of `arity` fields.
fn singleCtorUnion(allocator: std.mem.Allocator, arity: u32, render_as: RenderAs) Allocator.Error!Union {
    const alternatives = try allocator.alloc(CtorInfo, 1);
    alternatives[0] = .{ .name = .{ .tag = Ident.Idx.NONE }, .tag_id = .only, .arity = arity, .tag_args = .none };
    return .{ .alternatives = alternatives, .render_as = render_as };
}

/// A record field and its type.
const RecordFieldType = struct { name: Ident.Idx, field_type: Var };

/// Every field of the record `type_var` is, through aliases and nominal
/// backings, with its type.
fn recordFieldsOf(allocator: std.mem.Allocator, store: *TypeStore, idents: BuiltinIdents, type_var: Var) Allocator.Error![]const RecordFieldType {
    var fields: std.ArrayListUnmanaged(RecordFieldType) = .empty;
    var current = type_var;
    var seen_rows: collections.DenseMapUnmanaged(Var, void) = .empty;
    defer seen_rows.deinit(allocator);
    while (true) {
        const resolved = try resolveType(store, current);
        switch (resolved.desc.content) {
            .structure => |flat| switch (flat) {
                .nominal_type => |nominal| {
                    current = (try openNominalBacking(store, idents, resolved.var_, nominal)) orelse return fields.items;
                    continue;
                },
                .record, .tuple, .tag_union, .empty_record, .empty_tag_union, .fn_pure, .fn_effectful, .fn_unbound => {},
            },
            .alias, .flex, .rigid, .field_presence, .err => {},
        }
        if ((try seen_rows.getOrPut(allocator, resolved.var_)).found_existing) return fields.items;
        const row = recordRowStep(store, resolved.desc.content);
        if (row.fields) |range| {
            for (0..range.count) |offset| {
                const field = store.getRecordFieldAt(range, @intCast(offset));
                try fields.append(allocator, .{ .name = field.name, .field_type = field.presence.typeVar() });
            }
        }
        current = row.next orelse return fields.items;
    }
}

/// One specialized matrix to check.
const ExhaustiveCall = struct {
    matrix: SketchedMatrix,
    column_types: ColumnTypes,
    close_open_extension: bool,
    /// The scrutinee root's constructed tags, when its value expression
    /// constructs only these (see `checkMatch`). Only the root call has them.
    constructed_tags: ?[]const Ident.Idx = null,
};

/// A check waiting on the missing patterns of the specialized matrix it
/// queued.
const ExhaustiveFrame = union(enum) {
    /// The first column was all wildcards: a missing row of the remaining
    /// columns gains a `_` of this type in front.
    prepend_anything: Var,
    ctors: ExhaustiveCtorsFrame,
    lists: ExhaustiveListsFrame,
    literals: ExhaustiveLiteralsFrame,
};

/// Check each possible constructor. Seeing a constructor in a row does not
/// imply that the row covers every payload of that constructor.
const ExhaustiveCtorsFrame = struct {
    /// Missing rows found so far, across every alternative checked.
    found_rows: std.ArrayListUnmanaged(MissingRow) = .empty,
    matrix: SketchedMatrix,
    column_types: ColumnTypes,
    alternatives: []const CtorInfo,
    union_info: Union,
    tag_ids_by_name: TagIdsByName,
    constructed_tags: ?[]const Ident.Idx,
    index: usize = 0,
    alt: CtorInfo = undefined,
    specialized: SketchedMatrix = undefined,
    specialized_types: ColumnTypes = undefined,
};

/// List arities of the first column checked one at a time.
const ExhaustiveListsFrame = struct {
    matrix: SketchedMatrix,
    /// Missing rows found so far, across every arity checked.
    found_rows: std.ArrayListUnmanaged(MissingRow) = .empty,
    column_types: ColumnTypes,
    ctors_to_check: []const ListArity,
    elem_type: Var,
    elem_inhabited: bool,
    index: usize = 0,
    list_arity: ListArity = undefined,
    specialized: SketchedMatrix = undefined,
    specialized_types: ColumnTypes = undefined,
};

/// A first column of literals and string patterns, none a wildcard. A value
/// equal to no literal reaches no row. A value equal to a literal reaches the
/// rows naming that literal, and a value a string pattern matches reaches that
/// pattern's row: like usefulness, a string pattern is not assumed to cover
/// any literal, nor a literal any string pattern. Each such case is a
/// specialized matrix of the remaining columns, checked like a constructor's,
/// so those columns are walked whatever their position in the scrutinee.
const ExhaustiveLiteralsFrame = struct {
    /// Missing rows found so far, across every case checked.
    found_rows: std.ArrayListUnmanaged(MissingRow) = .empty,
    column_types: ColumnTypes,
    /// For each case, the first-column pattern of its missing rows.
    heads: []const Pattern,
    /// For each case, the rows its values reach, first column dropped.
    cases: []const SketchedMatrix,
    index: usize = 0,

    const Cases = struct { heads: []const Pattern, cases: []const SketchedMatrix };
};

/// The cases of an `ExhaustiveLiteralsFrame` for `matrix`, whose first column
/// holds only literals and string patterns. The first case is the values equal
/// to no literal, reaching no row; then each distinct literal, in order of
/// first appearance; then each string pattern's row.
fn literalCases(
    allocator: std.mem.Allocator,
    matrix: SketchedMatrix,
    first_col_type: Var,
) error{OutOfMemory}!ExhaustiveLiteralsFrame.Cases {
    var literal_case: std.AutoHashMapUnmanaged(Literal, usize) = .empty;
    defer literal_case.deinit(allocator);
    var heads: std.ArrayListUnmanaged(Pattern) = .empty;
    var case_rows: std.ArrayListUnmanaged(std.ArrayListUnmanaged([]const UnresolvedPattern)) = .empty;
    try heads.append(allocator, .{ .anything = first_col_type });
    try case_rows.append(allocator, .empty);
    for (matrix.rows) |row| {
        std.debug.assert(row.len > 0);
        switch (row[0]) {
            .literal => |lit| {
                const entry = try literal_case.getOrPut(allocator, lit);
                if (!entry.found_existing) {
                    entry.value_ptr.* = heads.items.len;
                    try heads.append(allocator, .{ .literal = lit });
                    try case_rows.append(allocator, .empty);
                }
                try case_rows.items[entry.value_ptr.*].append(allocator, row[1..]);
            },
            .str_pattern => {
                try heads.append(allocator, .{ .anything = first_col_type });
                try case_rows.append(allocator, .empty);
                try case_rows.items[case_rows.items.len - 1].append(allocator, row[1..]);
            },
            .anything, .ctor, .known_ctor, .list => exhaustiveInvariant("a literal column holds a wildcard, constructor or list pattern", .{}),
        }
    }
    const cases = try allocator.alloc(SketchedMatrix, case_rows.items.len);
    for (case_rows.items, cases) |rows, *case| case.* = SketchedMatrix.init(allocator, rows.items);
    return .{ .heads = heads.items, .cases = cases };
}

const ExhaustiveStep = union(enum) {
    done: MissingRows,
    call: ExhaustiveCall,
};

/// What a match's coverage check found.
const Coverage = struct {
    /// The first missing rows of the match, in the order found, one pattern
    /// per column: at most `max_listed_missing + 1`, which shows the list of
    /// `max_listed_missing` is partial.
    listed: []const []const Pattern,
    /// How many missing rows the check found.
    found: usize,
    /// Whether the check found every missing row, so `found` counts them all.
    complete: bool,
    /// The inference tails the match closes, by view root.
    closed_tails: []const Var,
    /// For each of `closed_tails`, at the same index: a missing row with
    /// another tag in the tail's place.
    closed_rows: []const []const Pattern,
    /// The first non-exhaustive nominal type whose unlisted tags a missing
    /// row needs, listed or not.
    unlisted_tags_type: ?Ident.Idx,
};

/// Check whether a sketched pattern matrix is exhaustive. Patterns are
/// resolved on demand when type information is needed.
///
/// A match closes an inference tail when some value with another tag in the
/// tail's place, and a named tag everywhere else, goes unmatched: the other
/// tag alone explains that miss. A value can need another tag in two or more
/// places at once, as `(<other>, <other>)` does against `(A, _)` and
/// `(_, A)`; once those first tails are closed, the match closes every tail
/// such a remaining value has another tag in place of. Closing a tail only
/// removes values, so neither step depends on the order columns are walked
/// in, and closing never makes another tail's open alternative go unmatched.
///
/// Each specialization is a queued call and each check waiting on one is an
/// explicit frame, so nesting depth never becomes native call depth.
fn checkExhaustiveSketched(
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    matrix: SketchedMatrix,
    column_types: ColumnTypes,
    constructed_tags: ?[]const Ident.Idx,
) PatternResolveError!Coverage {
    std.debug.assert(column_types.types.len == 1);
    const run: WalkRun = .{
        .allocator = allocator,
        .type_store = type_store,
        .builtin_idents = builtin_idents,
        .matrix = matrix,
        .column_types = column_types,
        .constructed_tags = constructed_tags,
    };

    // Every tail open: the tails some unmatched value has another tag in
    // place of. No other tail can close.
    var open = try run.walk(&.{}, .all);
    const missed = open.ctx.open_tails.items;
    if (missed.len == 0) return coverage(&open.ctx, open.rows, &.{}, &.{});

    var closed_tails: std.ArrayListUnmanaged(Var) = .empty;
    var closed_rows: std.ArrayListUnmanaged([]const Pattern) = .empty;

    // The tails whose other tag goes unmatched with every other tail closed.
    if (missed.len == 1) {
        try closed_tails.append(allocator, missed[0]);
        try closed_rows.append(allocator, witnessRow(open.rows, 0));
    } else {
        const others = try allocator.alloc(Var, missed.len - 1);
        for (missed, 0..) |tail, i| {
            @memcpy(others[0..i], missed[0..i]);
            @memcpy(others[i..], missed[i + 1 ..]);
            const alone = try run.walk(others, .{ .only = (&tail)[0..1] });
            const found = alone.ctx.open_tails.items;
            std.debug.assert(found.len <= 1);
            if (found.len == 0) continue;
            std.debug.assert(found[0] == tail);
            try closed_tails.append(allocator, tail);
            try closed_rows.append(allocator, witnessRow(alone.rows, 0));
        }
    }

    // The tails a remaining unmatched value has another tag in place of.
    if (closed_tails.items.len < missed.len) {
        var unclosed: std.ArrayListUnmanaged(Var) = .empty;
        for (missed) |tail| {
            if (!varsContain(closed_tails.items, tail)) try unclosed.append(allocator, tail);
        }
        const remaining = try run.walk(closed_tails.items, .{ .only = unclosed.items });
        for (remaining.ctx.open_tails.items, 0..) |tail, index| {
            try closed_tails.append(allocator, tail);
            try closed_rows.append(allocator, witnessRow(remaining.rows, @intCast(index)));
        }
    }

    var listing = try run.walk(closed_tails.items, .none);
    return coverage(&listing.ctx, listing.rows, closed_tails.items, closed_rows.items);
}

fn varsContain(vars: []const Var, var_: Var) bool {
    for (vars) |candidate| {
        if (candidate == var_) return true;
    }
    return false;
}

/// The row of `rows` that shows the open alternative of the walk's tail
/// `index`.
fn witnessRow(rows: MissingRows, index: u32) []const Pattern {
    for (rows) |row| {
        if (row.witness == index) return row.patterns;
    }
    exhaustiveInvariant("a tail a walk found has no row showing its open alternative", .{});
}

/// One match's coverage, walked with different tails closed.
const WalkRun = struct {
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    matrix: SketchedMatrix,
    column_types: ColumnTypes,
    constructed_tags: ?[]const Ident.Idx,

    const Result = struct { ctx: ExhaustiveCtx, rows: MissingRows };

    /// Walk with `closed_list` closed. `finds` says whether the walk finds
    /// tails whose open alternative goes unmatched, and when it is not
    /// `.all`, the only ones it can find.
    fn walk(run: WalkRun, closed_list: []const Var, finds: union(enum) { none, all, only: []const Var }) PatternResolveError!Result {
        const closed = try run.allocator.create(collections.DenseMapUnmanaged(Var, void));
        closed.* = .empty;
        for (closed_list) |tail| try closed.put(run.allocator, tail, {});
        var result: Result = .{
            .ctx = .{
                .allocator = run.allocator,
                .type_store = run.type_store,
                .builtin_idents = run.builtin_idents,
                .scrutinee_type = run.column_types.types[0],
                .scrutinee_constructed_tags = run.constructed_tags,
                .closed = closed,
                .closed_list = try run.allocator.dupe(Var, closed_list),
                .finds_open_tails = finds != .none,
                // Only a walk whose rows a report can use says whether the
                // match misses unlisted tags.
                .finds_unlisted_tags = finds != .only,
            },
            .rows = &.{},
        };
        switch (finds) {
            .none, .all => {},
            .only => |targets| {
                var candidates: collections.DenseMapUnmanaged(Var, void) = .empty;
                for (targets) |tail| try candidates.put(run.allocator, tail, {});
                result.ctx.candidates = candidates;
            },
        }
        result.rows = try walkExhaustiveness(&result.ctx, run.matrix, run.column_types, run.constructed_tags);
        return result;
    }
};

fn coverage(walk: *const ExhaustiveCtx, rows: MissingRows, closed_tails: []const Var, closed_rows: []const []const Pattern) Allocator.Error!Coverage {
    var listed: std.ArrayListUnmanaged([]const Pattern) = .empty;
    for (rows) |row| if (row.listed) try listed.append(walk.allocator, row.patterns);
    std.debug.assert(listed.items.len == @min(walk.found, max_listed_missing + 1));
    return .{
        .listed = listed.items,
        .found = walk.found,
        .complete = !walk.stopped,
        .closed_tails = closed_tails,
        .closed_rows = closed_rows,
        .unlisted_tags_type = walk.unlisted_tags_type,
    };
}

fn walkExhaustiveness(ctx: *ExhaustiveCtx, matrix: SketchedMatrix, column_types: ColumnTypes, constructed_tags: ?[]const Ident.Idx) PatternResolveError!MissingRows {
    const allocator = ctx.allocator;
    var frames: std.ArrayList(ExhaustiveFrame) = .empty;
    defer frames.deinit(allocator);

    var call: ExhaustiveCall = .{
        .matrix = matrix,
        .column_types = column_types,
        .close_open_extension = constructed_tags != null,
        .constructed_tags = constructed_tags,
    };
    next_call: while (true) {
        var input: ?MissingRows = switch (try exhaustiveEnter(ctx, &frames, call)) {
            .done => |missing| missing,
            .call => |child| {
                call = child;
                continue :next_call;
            },
            .pushed => null,
        };
        while (frames.items.len > 0) {
            switch (try exhaustiveResume(ctx, &frames.items[frames.items.len - 1], input)) {
                .done => |missing| {
                    _ = frames.pop();
                    input = missing;
                },
                .call => |child| {
                    call = child;
                    continue :next_call;
                },
            }
        }
        return input.?;
    }
}

/// Start checking one matrix: answered at once, or a frame pushed that waits
/// on specialized matrices (`.call` names its first one; `.pushed` lets the
/// frame choose).
fn exhaustiveEnter(
    ctx: *ExhaustiveCtx,
    frames: *std.ArrayList(ExhaustiveFrame),
    call: ExhaustiveCall,
) PatternResolveError!union(enum) { done: MissingRows, call: ExhaustiveCall, pushed } {
    const allocator = ctx.allocator;
    const type_store = ctx.type_store;
    const builtin_idents = ctx.builtin_idents;
    const matrix = call.matrix;
    const column_types = call.column_types;
    const close_open_extension = call.close_open_extension;

    // An empty matrix covers nothing. It misses a value only if the
    // remaining product has one (including the zero-column product).
    if (matrix.isEmpty()) {
        for (column_types.types) |col| {
            if (!try ctx.inhabited(col)) return .{ .done = &.{} };
        }
        return .{ .done = try ctx.emptyMatrixRows(column_types, call.constructed_tags) };
    }

    // A row of wildcards matches every value, so nothing is missing, and no
    // value with another tag in a tail's place goes unmatched. This covers
    // a matrix of no columns, whose rows are empty.
    for (matrix.rows) |row| {
        for (row) |pattern| {
            if (pattern != .anything) break;
        } else return .{ .done = &.{} };
    }

    std.debug.assert(column_types.types.len > 0);
    const first_col_type = column_types.types[0];
    const ctors = try collectCtorsSketched(allocator, type_store, builtin_idents, matrix, first_col_type);

    switch (ctors) {
        .non_exhaustive_wildcards => {
            // A product with an uninhabited column has no values.
            if (!try ctx.inhabited(first_col_type)) return .{ .done = &.{} };
            const new_matrix = try specializeByAnythingSketched(allocator, matrix);
            try frames.append(allocator, .{ .prepend_anything = first_col_type });
            return .{ .call = .{ .matrix = new_matrix, .column_types = column_types.dropFirst(), .close_open_extension = false } };
        },

        .ctors => |ctor_info| {
            const union_info = ctor_info.union_info;
            const num_alts = union_info.alternatives.len;
            const has_open_synthetic = if (union_info.render_as == .tag and num_alts > 0) switch (union_info.alternatives[num_alts - 1].name) {
                .tag => |tag| tag.isNone(),
                .opaque_type => false,
            } else false;
            // A value with another tag in an inference tail's place exists
            // unless the walk treats the tail as closed; the scrutinee's
            // constructed tags exclude one at the root. A tag a
            // non-exhaustive declaration does not list is never excluded:
            // the declaration may add it whatever the scrutinee constructs.
            const tail_closed = if (union_info.flex_extension) |flex| ctx.closed.contains(resolveRoot(type_store, flex)) else false;
            const omit_open = has_open_synthetic and union_info.non_exhaustive_nominal == null and (close_open_extension or tail_closed);
            const frame: ExhaustiveCtorsFrame = .{
                .matrix = if (union_info.render_as == .tag) try matrix.indexTags() else matrix,
                .column_types = column_types,
                .alternatives = if (omit_open) union_info.alternatives[0 .. num_alts - 1] else union_info.alternatives,
                .union_info = union_info,
                .tag_ids_by_name = ctor_info.tag_ids,
                .constructed_tags = call.constructed_tags,
            };
            try frames.append(allocator, .{ .ctors = frame });
            return .pushed;
        },

        .lists => |arities| {
            const ctors_to_check = try buildListCtorsForChecking(allocator, arities);

            // Check if list elements are inhabited. If not, only the empty list exists.
            const elem_type = try getListElemType(type_store, builtin_idents, first_col_type);
            const elem_inhabited = try ctx.inhabited(elem_type);

            try frames.append(allocator, .{ .lists = .{
                .matrix = matrix,
                .column_types = column_types,
                .ctors_to_check = ctors_to_check,
                .elem_type = elem_type,
                .elem_inhabited = elem_inhabited,
            } });
            return .pushed;
        },

        .literals => {
            const literal_cases = try literalCases(allocator, matrix, first_col_type);
            try frames.append(allocator, .{ .literals = .{
                .column_types = column_types,
                .heads = literal_cases.heads,
                .cases = literal_cases.cases,
            } });
            return .pushed;
        },
    }
}

/// Deliver the missing patterns of the frame's in-flight specialized matrix
/// (null when the frame was just pushed), then either finish the frame or
/// name its next specialized matrix.
fn exhaustiveResume(
    ctx: *ExhaustiveCtx,
    frame: *ExhaustiveFrame,
    input: ?MissingRows,
) PatternResolveError!ExhaustiveStep {
    const allocator = ctx.allocator;
    switch (frame.*) {
        .prepend_anything => |first_type| {
            const rows = input.?;
            var result: std.ArrayListUnmanaged(MissingRow) = .empty;
            try result.ensureTotalCapacity(allocator, rows.len);
            for (rows) |rest| {
                var row = rest;
                row.patterns = try missingRowWithHead(allocator, .{ .anything = first_type }, rest.patterns);
                result.appendAssumeCapacity(row);
            }
            if (rows.len > 0) try ctx.keepWildcardHeadTails(&result, first_type, rows[0].patterns);
            return .{ .done = result.items };
        },

        .ctors => |*ctors| {
            if (input) |rows| {
                const alt = ctors.alt;
                const store = ctors.column_types.type_store;
                for (rows) |missing| {
                    const split = splitMissingRow(missing.patterns, alt.arity, ctors.column_types.len());
                    const missing_pattern = Pattern{ .ctor = .{
                        .union_info = ctors.union_info,
                        .tag_id = alt.tag_id,
                        .args = split.head_args,
                    } };
                    if (comptime builtin.mode == .debug) {
                        if (!try missing_pattern.isInhabitedWithKnownEmpty(store, ctors.column_types.builtin_idents, ctx.closed_list)) {
                            exhaustiveInvariant("a missing row of an inhabited constructor is uninhabited", .{});
                        }
                    }
                    if (missing.witness == null and ctx.unlisted_tags_type == null and alt.tag_id.toInt() == ctors.union_info.alternatives.len - 1) {
                        ctx.unlisted_tags_type = ctors.union_info.non_exhaustive_nominal;
                    }
                    var row = missing;
                    row.patterns = try missingRowWithHead(allocator, missing_pattern, split.rest);
                    try keepMissingRow(allocator, &ctors.found_rows, row);
                }
                if (rows.len > 0) try keepConstructorTails(ctx, ctors, rows[0].patterns);
            }

            while (ctors.index < ctors.alternatives.len) {
                if (try ctx.shouldStop()) break;
                const alt = ctors.alternatives[ctors.index];
                ctors.index += 1;

                // A constructor the scrutinee's value expression never
                // constructs needs no branch at the root.
                if (ctorNeverConstructed(ctors.constructed_tags, ctors.union_info, alt)) continue;

                // Skip uninhabited constructors - they don't need to be matched
                // because no values of that constructor can exist.
                if (!try ctx.altInhabited(alt, ctors.union_info, ctors.column_types)) {
                    continue;
                }

                const specialized = try specializeByConstructorSketched(
                    allocator,
                    ctors.matrix,
                    alt.tag_id,
                    alt.arity,
                    ctors.union_info,
                    &ctors.tag_ids_by_name,
                );

                // Use field-name-based lookup for records, positional for everything else
                const specialized_types = switch (ctors.union_info.render_as) {
                    .record => |record| try ctors.column_types.specializeByRecordPattern(allocator, record),
                    .tag => try ctors.column_types.specializeByPayloads(allocator, alt.tagArgs(), alt.arity),
                    .opaque_type, .tuple => try ctors.column_types.specializeByConstructor(allocator, alt.arity),
                };
                ctors.alt = alt;
                ctors.specialized = specialized;
                ctors.specialized_types = specialized_types;
                return .{ .call = .{ .matrix = specialized, .column_types = specialized_types, .close_open_extension = false } };
            }
            return .{ .done = ctors.found_rows.items };
        },

        .lists => |*lists| {
            if (input) |rows| {
                const min_len = lists.list_arity.minLen();
                for (rows) |missing| {
                    const split = splitMissingRow(missing.patterns, min_len, lists.column_types.len());
                    var row = missing;
                    row.patterns = try missingRowWithHead(allocator, .{ .list = .{
                        .arity = lists.list_arity,
                        .elements = split.head_args,
                    } }, split.rest);
                    try keepMissingRow(allocator, &lists.found_rows, row);
                }
                if (rows.len > 0) try keepListMiddleTails(ctx, lists, rows[0].patterns);
            }

            while (lists.index < lists.ctors_to_check.len) {
                if (try ctx.shouldStop()) break;
                const list_arity = lists.ctors_to_check[lists.index];
                lists.index += 1;
                const min_len = list_arity.minLen();

                // Skip non-empty list arities if elements are uninhabited
                if (min_len > 0 and !lists.elem_inhabited) {
                    continue;
                }

                lists.list_arity = list_arity;
                lists.specialized = try specializeByListAritySketched(allocator, lists.matrix, list_arity);
                lists.specialized_types = try lists.column_types.specializeForList(allocator, lists.elem_type, min_len);
                return .{ .call = .{ .matrix = lists.specialized, .column_types = lists.specialized_types, .close_open_extension = false } };
            }
            return .{ .done = lists.found_rows.items };
        },

        .literals => |*literals| {
            if (input) |rows| {
                const head = literals.heads[literals.index - 1];
                for (rows) |missing| {
                    var row = missing;
                    row.patterns = try missingRowWithHead(allocator, head, missing.patterns);
                    try keepMissingRow(allocator, &literals.found_rows, row);
                }
                if (rows.len > 0) switch (head) {
                    .anything => |head_type| try ctx.keepWildcardHeadTails(&literals.found_rows, head_type.?, rows[0].patterns),
                    .literal => {},
                    .ctor, .list => exhaustiveInvariant("a literal case's head is a constructor or list", .{}),
                };
            }
            if (literals.index < literals.cases.len and !try ctx.shouldStop()) {
                const case = literals.cases[literals.index];
                literals.index += 1;
                return .{ .call = .{ .matrix = case, .column_types = literals.column_types.dropFirst(), .close_open_extension = false } };
            }
            return .{ .done = literals.found_rows.items };
        },
    }
}

/// Keep the rows showing the tails that a missing value of the frame's
/// in-flight constructor has another tag in place of, beyond those its
/// specialized matrix found: the constructor's own open alternative, and the
/// record fields no row destructures. `specialized` is a missing row of the
/// specialized matrix.
fn keepConstructorTails(ctx: *ExhaustiveCtx, ctors: *ExhaustiveCtorsFrame, specialized: []const Pattern) PatternResolveError!void {
    if (!ctx.finds_open_tails) return;
    const allocator = ctx.allocator;
    const alt = ctors.alt;
    const split = splitMissingRow(specialized, alt.arity, ctors.column_types.len());
    switch (ctors.union_info.render_as) {
        .tag => {
            const is_open = switch (alt.name) {
                .tag => |tag| tag.isNone(),
                .opaque_type => false,
            };
            const flex = ctors.union_info.flex_extension orelse return;
            if (!is_open) return;
            const row = try missingRowWithHead(allocator, .{ .ctor = .{ .union_info = ctors.union_info, .tag_id = alt.tag_id, .args = split.head_args } }, split.rest);
            if (try ctx.openTailRow(flex, row)) |witness| try ctors.found_rows.append(allocator, witness);
        },
        .record => |record| {
            const store = ctx.type_store;
            for (try recordFieldsOf(allocator, store, ctx.builtin_idents, ctors.column_types.types[0])) |field| {
                if (identSetContains(record.names, field.name)) continue;
                if (!try ctx.inhabited(field.field_type)) continue;
                for (try ctx.reachOpenTails(field.field_type, null)) |reached| {
                    if (ctx.open_tail_index.contains(reached.tail)) continue;
                    const names = try allocator.alloc(Ident.Idx, record.names.len + 1);
                    @memcpy(names[0..record.names.len], record.names);
                    names[record.names.len] = field.name;
                    const field_types = try allocator.alloc(Var, record.types.len + 1);
                    @memcpy(field_types[0..record.types.len], record.types);
                    field_types[record.types.len] = field.field_type;
                    const args = try allocator.alloc(Pattern, split.head_args.len + 1);
                    @memcpy(args[0..split.head_args.len], split.head_args);
                    args[split.head_args.len] = reached.witness;
                    const head: Pattern = .{ .ctor = .{
                        .union_info = try singleCtorUnion(allocator, @intCast(args.len), .{ .record = .{ .names = names, .types = field_types } }),
                        .tag_id = .only,
                        .args = args,
                    } };
                    const row = try missingRowWithHead(allocator, head, split.rest);
                    if (try ctx.openTailRow(reached.tail, row)) |witness| try ctors.found_rows.append(allocator, witness);
                }
            }
        },
        .tuple, .opaque_type => {},
    }
}

/// Keep the rows showing the tails that an item of a missing list of the
/// frame's in-flight arity has another tag in place of, when that arity
/// stands for longer lists too: items between its prefix and suffix are
/// wildcards. `specialized` is a missing row of the specialized matrix.
fn keepListMiddleTails(ctx: *ExhaustiveCtx, lists: *ExhaustiveListsFrame, specialized: []const Pattern) PatternResolveError!void {
    if (!ctx.finds_open_tails) return;
    const slice = switch (lists.list_arity) {
        .slice => |slice| slice,
        .exact => return,
    };
    if (!lists.elem_inhabited) return;
    const allocator = ctx.allocator;
    const split = splitMissingRow(specialized, lists.list_arity.minLen(), lists.column_types.len());
    for (try ctx.reachOpenTails(lists.elem_type, null)) |reached| {
        if (ctx.open_tail_index.contains(reached.tail)) continue;
        const elements = try allocator.alloc(Pattern, split.head_args.len + 1);
        @memcpy(elements[0..slice.prefix], split.head_args[0..slice.prefix]);
        elements[slice.prefix] = reached.witness;
        @memcpy(elements[slice.prefix + 1 ..], split.head_args[slice.prefix..]);
        const head: Pattern = .{ .list = .{ .arity = .{ .exact = elements.len }, .elements = elements } };
        const row = try missingRowWithHead(allocator, head, split.rest);
        if (try ctx.openTailRow(reached.tail, row)) |witness| try lists.found_rows.append(allocator, witness);
    }
}

/// One row whose usefulness against a matrix is asked.
const UsefulCall = struct {
    matrix: SketchedMatrix,
    row: []const UnresolvedPattern,
    column_types: ColumnTypes,
    close_open_extension: bool,
};

/// A row that is useful exactly when one of its specializations is, tried
/// one at a time.
const UsefulFrame = struct {
    matrix: SketchedMatrix,
    rest: []const UnresolvedPattern,
    column_types: ColumnTypes,
    index: usize = 0,
    kind: union(enum) {
        /// A wildcard against fully covered constructors: every inhabited
        /// constructor, its arguments wildcards.
        ctors: struct { union_info: Union, tag_ids: TagIdsByName },
        /// A wildcard against list patterns: every list arity to check.
        lists: struct { arities: []const ListArity, elem_type: Var, elem_inhabited: bool },
        /// A slice pattern: every arity it covers.
        slice: struct { arities: []const ListArity, elements: []const UnresolvedPattern, arity: ListArity, slice: ListArity.Slice, elem_type: Var },
    },
};

/// Check if a new sketched pattern row is "useful" given existing sketched rows.
/// Resolves patterns on-demand when type information is needed.
///
/// A step that narrows to one specialization continues in the loop; one that
/// tries several keeps an explicit frame, so nesting depth never becomes
/// native call depth.
pub fn isUsefulSketched(
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    existing_matrix: SketchedMatrix,
    new_row: []const UnresolvedPattern,
    column_types: ColumnTypes,
    close_open_extension: bool,
) PatternResolveError!bool {
    var frames: std.ArrayList(UsefulFrame) = .empty;
    defer frames.deinit(allocator);

    var call: UsefulCall = .{
        .matrix = existing_matrix,
        .row = new_row,
        .column_types = column_types,
        .close_open_extension = close_open_extension,
    };
    next_call: while (true) {
        var input: ?bool = switch (try usefulEnter(allocator, type_store, builtin_idents, &frames, call)) {
            .done => |useful| useful,
            .call => |child| {
                call = child;
                continue :next_call;
            },
            .pushed => null,
        };
        while (frames.items.len > 0) {
            if (input orelse false) {
                _ = frames.pop();
                continue;
            }
            if (try usefulNext(allocator, &frames.items[frames.items.len - 1])) |child| {
                call = child;
                continue :next_call;
            }
            _ = frames.pop();
            input = false;
        }
        return input.?;
    }
}

/// The next specialization of the frame's row, or null when none is left.
fn usefulNext(
    allocator: std.mem.Allocator,
    frame: *UsefulFrame,
) PatternResolveError!?UsefulCall {
    const rest = frame.rest;
    switch (frame.kind) {
        .ctors => |*ctors| while (frame.index < ctors.union_info.alternatives.len) {
            const union_info = ctors.union_info;
            const alt = union_info.alternatives[frame.index];
            frame.index += 1;
            // Skip uninhabited constructors
            if (!try alt.inhabited(union_info, frame.column_types)) {
                continue;
            }

            const specialized = try specializeByConstructorSketched(
                allocator,
                frame.matrix,
                alt.tag_id,
                alt.arity,
                union_info,
                &ctors.tag_ids,
            );

            // Use field-name-based lookup for records, positional for everything else
            const specialized_types = switch (union_info.render_as) {
                .record => |record| try frame.column_types.specializeByRecordPattern(allocator, record),
                .tag => try frame.column_types.specializeByPayloads(allocator, alt.tagArgs(), alt.arity),
                .opaque_type, .tuple => try frame.column_types.specializeByConstructor(allocator, alt.arity),
            };

            const extended = try wildcardRow(allocator, alt.arity, rest);

            return .{ .matrix = specialized, .row = extended, .column_types = specialized_types, .close_open_extension = false };
        },

        .lists => |lists| while (frame.index < lists.arities.len) {
            const list_arity = lists.arities[frame.index];
            frame.index += 1;
            const min_len = list_arity.minLen();

            // Skip non-empty list arities if elements are uninhabited
            if (min_len > 0 and !lists.elem_inhabited) {
                continue;
            }

            const specialized = try specializeByListAritySketched(allocator, frame.matrix, list_arity);
            const specialized_types = try frame.column_types.specializeForList(allocator, lists.elem_type, min_len);

            const extended = try wildcardRow(allocator, min_len, rest);

            return .{ .matrix = specialized, .row = extended, .column_types = specialized_types, .close_open_extension = false };
        },

        .slice => |slice| while (frame.index < slice.arities.len) {
            const check_arity = slice.arities[frame.index];
            frame.index += 1;
            const len = check_arity.minLen();
            if (!slice.arity.coversLength(len)) continue;
            const s = slice.slice;

            const specialized = try specializeByListAritySketched(allocator, frame.matrix, check_arity);
            const specialized_types = try frame.column_types.specializeForList(allocator, slice.elem_type, len);

            const extended_row = try allocator.alloc(UnresolvedPattern, len + rest.len);
            @memcpy(extended_row[0..s.prefix], slice.elements[0..s.prefix]);
            const middle_len = len - s.prefix - s.suffix;
            for (s.prefix..s.prefix + middle_len) |i| {
                extended_row[i] = .anything;
            }
            if (s.suffix > 0) {
                const suffix_start = slice.elements.len - s.suffix;
                @memcpy(extended_row[s.prefix + middle_len .. len], slice.elements[suffix_start..]);
            }
            @memcpy(extended_row[len..], rest);

            return .{ .matrix = specialized, .row = extended_row, .column_types = specialized_types, .close_open_extension = false };
        },
    }
    return null;
}

/// Decide one row's usefulness at once, narrow it to one specialization
/// (`.call`), or push a frame that tries several (`.pushed`).
fn usefulEnter(
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    frames: *std.ArrayList(UsefulFrame),
    call: UsefulCall,
) PatternResolveError!union(enum) { done: bool, call: UsefulCall, pushed } {
    const existing_matrix = call.matrix;
    const new_row = call.row;
    const column_types = call.column_types;
    const close_open_extension = call.close_open_extension;

    // Empty matrix = new row is definitely useful, UNLESS the pattern is uninhabited
    if (existing_matrix.isEmpty()) {
        // Check if the pattern is on an uninhabited type
        // For ctor patterns, check if any argument type is uninhabited
        return .{ .done = try isSketchedPatternInhabited(allocator, type_store, builtin_idents, new_row, column_types) };
    }

    // No more patterns to check = not useful (existing rows cover everything)
    if (new_row.len == 0) return .{ .done = false };

    // Column types must match the pattern row length.
    // If this assertion fails, it indicates a compiler bug - likely incomplete type inference.
    std.debug.assert(column_types.types.len >= new_row.len);

    const first = new_row[0];
    const rest = new_row[1..];
    const first_col_type = column_types.types[0];

    switch (first) {
        .ctor => |c| {
            const family = try tagFamily(allocator, type_store, builtin_idents, first_col_type);
            const union_info = family.info;
            const tag_ids = family.names;
            const tag_id = tag_ids.get(c.tag_name.idx) orelse return error.TypeError;

            const specialized = try specializeByConstructorSketched(
                allocator,
                existing_matrix,
                tag_id,
                c.args.len,
                union_info,
                &tag_ids,
            );
            const specialized_types = try column_types.specializeByPayloads(allocator, union_info.alternatives[tag_id.toInt()].tagArgs(), c.args.len);

            const extended_row = try concatRow(allocator, c.args, rest);

            return .{ .call = .{ .matrix = specialized, .row = extended_row, .column_types = specialized_types, .close_open_extension = false } };
        },

        .known_ctor => |kc| {
            // For records, we need to merge field sets from matrix + current pattern
            var merged_union_info = kc.union_info;
            switch (kc.union_info.render_as) {
                .record => |current_record| {
                    // Collect all unique fields from matrix patterns + current pattern
                    var all_fields: RecordFieldUnion = .{};

                    // Add current pattern's fields
                    for (current_record.names, current_record.types) |field, field_type| {
                        try all_fields.add(allocator, field, field_type);
                    }

                    // Add fields from matrix patterns
                    const first_col = try existing_matrix.firstColumn();
                    for (first_col) |pat| {
                        switch (pat) {
                            .known_ctor => |mat_kc| {
                                switch (mat_kc.union_info.render_as) {
                                    .record => |mat_record| {
                                        for (mat_record.names, mat_record.types) |field, field_type| {
                                            try all_fields.add(allocator, field, field_type);
                                        }
                                    },
                                    .tag, .opaque_type, .tuple => {},
                                }
                            },
                            .anything, .literal, .str_pattern, .ctor, .list => {},
                        }
                    }

                    // Update union_info with all fields
                    const all_fields_slice = try all_fields.names.toOwnedSlice(allocator);
                    const all_types_slice = try all_fields.types.toOwnedSlice(allocator);
                    merged_union_info.render_as = .{ .record = .{ .names = all_fields_slice, .types = all_types_slice } };
                    if (merged_union_info.alternatives.len == 1) {
                        const new_alts = try allocator.alloc(CtorInfo, 1);
                        new_alts[0] = .{
                            .tag_id = merged_union_info.alternatives[0].tag_id,
                            .arity = @intCast(all_fields_slice.len),
                            .name = merged_union_info.alternatives[0].name,
                            .tag_args = .none,
                        };
                        merged_union_info.alternatives = new_alts;
                    }
                },
                .tag, .opaque_type, .tuple => {},
            }

            const arity = if (merged_union_info.alternatives.len > 0)
                merged_union_info.alternatives[0].arity
            else
                kc.args.len;

            const merged_tag_ids = try tagIdsByName(allocator, merged_union_info);
            const specialized = try specializeByConstructorSketched(
                allocator,
                existing_matrix,
                kc.tag_id,
                arity,
                merged_union_info,
                &merged_tag_ids,
            );

            // Use field-name-based lookup for records, positional for everything else
            const specialized_types = switch (merged_union_info.render_as) {
                .record => |record| try column_types.specializeByRecordPattern(allocator, record),
                .opaque_type, .tuple => try column_types.specializeByConstructor(allocator, kc.args.len),
                .tag => unreachable, // only a tuple or record pattern knows its constructor before its column's type is read
            };

            // Expand current pattern's args to match merged field set
            const extended_row = switch (merged_union_info.render_as) {
                .record => |merged_record| blk: {
                    const row = try allocator.alloc(UnresolvedPattern, arity + rest.len);
                    const current_fields = switch (kc.union_info.render_as) {
                        .record => |record| record.names,
                        .tag, .opaque_type, .tuple => &[_]Ident.Idx{},
                    };

                    // Map current pattern's args to merged field positions
                    for (merged_record.names, 0..) |merged_field, i| {
                        var found = false;
                        for (current_fields, 0..) |cur_field, j| {
                            if (cur_field.eql(merged_field)) {
                                row[i] = if (j < kc.args.len) kc.args[j] else .anything;
                                found = true;
                                break;
                            }
                        }
                        if (!found) {
                            row[i] = .anything;
                        }
                    }
                    @memcpy(row[arity..], rest);
                    break :blk row;
                },
                .tag, .opaque_type, .tuple => try concatRow(allocator, kc.args, rest),
            };

            return .{ .call = .{ .matrix = specialized, .row = extended_row, .column_types = specialized_types, .close_open_extension = false } };
        },

        .anything => {
            // Check if matrix is complete (covers all constructors)
            const ctors = try collectCtorsSketched(allocator, type_store, builtin_idents, existing_matrix, first_col_type);

            switch (ctors) {
                .non_exhaustive_wildcards => {
                    const specialized = try specializeByAnythingSketched(allocator, existing_matrix);
                    const rest_types = column_types.dropFirst();
                    return .{ .call = .{ .matrix = specialized, .row = rest, .column_types = rest_types, .close_open_extension = false } };
                },

                .ctors => |ctor_info| {
                    const num_found = ctor_info.found_set.count();
                    const num_alts = ctor_info.union_info.alternatives.len;

                    if (num_found < num_alts) {
                        // Not all constructors covered - but check if missing constructors are all uninhabited
                        var any_missing_inhabited = false;
                        for (ctor_info.union_info.alternatives) |alt| {
                            if (!ctor_info.found_set.contains(alt.tag_id)) {
                                if (close_open_extension and ctor_info.union_info.non_exhaustive_nominal == null) {
                                    const is_open_synthetic = switch (alt.name) {
                                        .tag => |tag| tag.isNone(),
                                        .opaque_type => false,
                                    };
                                    if (is_open_synthetic) continue;
                                }

                                if (try alt.inhabited(ctor_info.union_info, column_types)) {
                                    any_missing_inhabited = true;
                                    break;
                                }
                            }
                        }

                        if (any_missing_inhabited) {
                            const specialized = try specializeByAnythingSketched(allocator, existing_matrix);
                            const rest_types = column_types.dropFirst();
                            return .{ .call = .{ .matrix = specialized, .row = rest, .column_types = rest_types, .close_open_extension = false } };
                        }
                    }

                    // Every possible constructor was named. Its payload can
                    // still contain values none of those rows covered.
                    try frames.append(allocator, .{
                        .matrix = if (ctor_info.union_info.render_as == .tag) try existing_matrix.indexTags() else existing_matrix,
                        .rest = rest,
                        .column_types = column_types,
                        .kind = .{ .ctors = .{ .union_info = ctor_info.union_info, .tag_ids = ctor_info.tag_ids } },
                    });
                    return .pushed;
                },

                .lists => |arities| {
                    const ctors_to_check = try buildListCtorsForChecking(allocator, arities);

                    // Check if list elements are inhabited. If not, only the empty list exists.
                    const elem_type = try getListElemType(type_store, builtin_idents, column_types.types[0]);
                    const elem_inhabited = try isTypeInhabited(type_store, builtin_idents, elem_type);

                    try frames.append(allocator, .{
                        .matrix = existing_matrix,
                        .rest = rest,
                        .column_types = column_types,
                        .kind = .{ .lists = .{ .arities = ctors_to_check, .elem_type = elem_type, .elem_inhabited = elem_inhabited } },
                    });
                    return .pushed;
                },

                .literals => {
                    return .{ .done = true };
                },
            }
        },

        .literal => |lit| {
            var matching_rows: std.ArrayList([]const UnresolvedPattern) = .empty;

            for (existing_matrix.rows) |row| {
                if (row.len == 0) continue;
                const row_first = row[0];

                const matches = switch (row_first) {
                    .literal => |l| Literal.eql(l, lit),
                    .anything => true,
                    .str_pattern, .ctor, .known_ctor, .list => false,
                };

                if (matches) {
                    try matching_rows.append(allocator, row[1..]);
                }
            }

            const filtered = SketchedMatrix.init(allocator, try matching_rows.toOwnedSlice(allocator));
            const rest_types = column_types.dropFirst();
            return .{ .call = .{ .matrix = filtered, .row = rest, .column_types = rest_types, .close_open_extension = false } };
        },

        .str_pattern => {
            var matching_rows: std.ArrayList([]const UnresolvedPattern) = .empty;

            for (existing_matrix.rows) |row| {
                if (row.len == 0) continue;
                if (row[0] == .anything) {
                    try matching_rows.append(allocator, row[1..]);
                }
            }

            const filtered = SketchedMatrix.init(allocator, try matching_rows.toOwnedSlice(allocator));
            const rest_types = column_types.dropFirst();
            return .{ .call = .{ .matrix = filtered, .row = rest, .column_types = rest_types, .close_open_extension = false } };
        },

        .list => |l| {
            // Check if list elements are inhabited. If not, only the empty list exists.
            const elem_type = try getListElemType(type_store, builtin_idents, column_types.types[0]);
            const elem_inhabited = try isTypeInhabited(type_store, builtin_idents, elem_type);

            switch (l.arity) {
                .exact => {
                    // If this pattern requires elements but elements are uninhabited,
                    // this pattern can never match, so it's not useful (redundant).
                    if (l.elements.len > 0 and !elem_inhabited) {
                        return .{ .done = false };
                    }

                    const specialized = try specializeByListAritySketched(allocator, existing_matrix, l.arity);
                    const specialized_types = try column_types.specializeForList(allocator, elem_type, l.elements.len);

                    const extended_row = try allocator.alloc(UnresolvedPattern, l.elements.len + rest.len);
                    @memcpy(extended_row[0..l.elements.len], l.elements);
                    @memcpy(extended_row[l.elements.len..], rest);

                    return .{ .call = .{ .matrix = specialized, .row = extended_row, .column_types = specialized_types, .close_open_extension = false } };
                },
                .slice => |s| {
                    // Slice patterns always match at least one non-empty list (prefix + suffix elements),
                    // so if elements are uninhabited, slice patterns are never useful.
                    if (!elem_inhabited) {
                        return .{ .done = false };
                    }

                    const first_col = try existing_matrix.firstColumn();
                    const pattern_arities = try listAritiesWith(allocator, first_col, l.arity);
                    const check_arities = try buildListCtorsForChecking(allocator, pattern_arities);

                    try frames.append(allocator, .{
                        .matrix = existing_matrix,
                        .rest = rest,
                        .column_types = column_types,
                        .kind = .{ .slice = .{ .arities = check_arities, .elements = l.elements, .arity = l.arity, .slice = s, .elem_type = elem_type } },
                    });
                    return .pushed;
                },
            }
        },
    }
}

/// Result of checking rows for redundancy using sketched patterns
pub const RedundancyResultSketched = struct {
    /// Non-redundant rows (useful patterns)
    non_redundant_rows: []const []const UnresolvedPattern,
    /// Redundant rows (covered by previous patterns), in source order
    redundant_rows: []const UselessRow,
    /// Unmatchable rows (patterns on uninhabited types), in source order
    unmatchable_rows: []const UselessRow,
};

/// Process sketched pattern rows and identify redundant and unmatchable patterns.
/// Uses on-demand resolution for type checking.
///
/// A pattern is **unmatchable** if it's on an uninhabited type (e.g., `Err(_)` on `Try(I64, [])`).
/// A pattern is **redundant** if it's covered by previous patterns (e.g., `_` after `Ok(_)` and `Err(_)`).
pub fn checkRedundancySketched(
    allocator: std.mem.Allocator,
    type_store: *TypeStore,
    builtin_idents: BuiltinIdents,
    rows: []const UnresolvedRow,
    column_types: ColumnTypes,
    close_open_extension: bool,
) PatternResolveError!RedundancyResultSketched {
    var non_redundant: std.ArrayList([]const UnresolvedPattern) = .empty;
    var redundant_rows: std.ArrayList(UselessRow) = .empty;
    var unmatchable_rows: std.ArrayList(UselessRow) = .empty;
    var partition: ?TagPartition = null;

    for (rows) |row| {
        // First check if the pattern is on an uninhabited type (unmatchable)
        const is_inhabited = try isSketchedPatternInhabited(
            allocator,
            type_store,
            builtin_idents,
            row.patterns,
            column_types,
        );

        if (!is_inhabited) {
            // Pattern matches an uninhabited type - it's unmatchable
            try unmatchable_rows.append(allocator, .{ .branch_index = row.branch_index, .pattern = row.pattern });
            continue;
        }

        // A guarded arm can itself be unreachable but cannot establish
        // coverage for a later arm, because the guard can fail.
        var matrix = SketchedMatrix.init(allocator, non_redundant.items);
        if (partition == null and row.patterns.len != 0 and row.patterns[0] == .ctor) {
            partition = .{};
            for (non_redundant.items, 0..) |prior, i| try partition.?.add(allocator, prior, i);
        }
        if (partition) |*index| matrix.tag_partition = index;
        const is_useful = try isUsefulSketched(allocator, type_store, builtin_idents, matrix, row.patterns, column_types, close_open_extension);

        if (is_useful) {
            if (row.guard == .no_guard) {
                if (partition) |*index| try index.add(allocator, row.patterns, non_redundant.items.len);
                try non_redundant.append(allocator, row.patterns);
            }
        } else {
            try redundant_rows.append(allocator, .{ .branch_index = row.branch_index, .pattern = row.pattern });
        }
    }

    return .{
        .non_redundant_rows = try non_redundant.toOwnedSlice(allocator),
        .redundant_rows = try redundant_rows.toOwnedSlice(allocator),
        .unmatchable_rows = try unmatchable_rows.toOwnedSlice(allocator),
    };
}

// High-level Integration API
//
// These functions provide a simpler interface for the type checker to call.

/// Result of exhaustiveness and redundancy checking. Every slice below, and
/// every pattern the missing patterns nest, lives in the arena `checkMatch`
/// was given.
pub const CheckResult = struct {
    /// Whether the match is exhaustive
    is_exhaustive: bool,
    /// Diagnostic-only: the first missing patterns, at most
    /// `max_listed_missing`. Analysis type metadata is detached before the
    /// reader ends; only formatting is valid.
    missing_patterns: []const Pattern,
    /// The missing patterns `missing_patterns` leaves out.
    unlisted_missing: problem.UnlistedMissingPatterns,
    /// The first non-exhaustive nominal type whose unlisted tags a missing
    /// pattern needs, whether or not `missing_patterns` lists that pattern:
    /// such a miss needs a branch no value can reach yet.
    unlisted_tags_type: ?Ident.Idx,
    /// Redundant rows (covered by previous patterns), in source order
    redundant_rows: []const UselessRow,
    /// Unmatchable rows (patterns on uninhabited types), in source order
    unmatchable_rows: []const UselessRow,
    /// Flex ext vars to close via unification with empty_tag_union: the
    /// inference tails whose other tag the match leaves unmatched (see
    /// `checkExhaustiveSketched`).
    ext_vars_to_close: []const Var,
    /// For each of `ext_vars_to_close`, at the same index: an unmatched value
    /// with another tag in the tail's place, or null when that value is the
    /// other tag alone. Diagnostic-only, like `missing_patterns`.
    uncovered_open_rows: []const ?Pattern,
};

/// Perform full exhaustiveness and redundancy checking on a match expression.
///
/// This is the main entry point for the type checker.
/// Uses 1-phase on-demand resolution: patterns are converted to UnresolvedPattern
/// and resolved on-demand during checking when type information is needed.
///
/// Returns `error.TypeError` when a pattern cannot be resolved due to type issues
/// (e.g., polymorphic types, type mismatches). The caller should handle this by
/// skipping exhaustiveness error reporting for that match expression.
///
/// `scrutinee_constructed_tags` is the set of tags the scrutinee's value
/// expression can evaluate to, when that expression is a tag construction
/// (through blocks, conditionals, matches and nominal wrappers). It is a fact
/// about this scrutinee alone: a root constructor outside it needs no branch,
/// and its payload type is left exactly as solved.
pub fn checkMatch(
    arena: *base.SingleThreadArena,
    source_store: *types.Store,
    module_env: *const Can.ModuleEnv,
    node_store: *const NodeStore,
    input_idents: BuiltinIdents,
    branches_span: CIR.Expr.Match.Branch.Span,
    scrutinee_type: Var,
    overall_region: Region,
    scrutinee_constructed_tags: ?[]const Ident.Idx,
) PatternResolveError!CheckResult {
    var families: TagFamilies = .empty;
    var builtin_idents = input_idents;
    builtin_idents.tag_families = &families;
    const type_store = builtin_idents.open_cache.reader(source_store);
    defer builtin_idents.open_cache.finishRead();
    // Every allocation, results included, lives in the caller's arena.
    const arena_alloc = arena.allocator();

    // Phase 1: Convert CIR patterns to sketched (unresolved) patterns
    var numeral_keys = NumeralKeyInterner{ .module_env = module_env };
    const sketched = try convertMatchBranches(
        arena_alloc,
        node_store,
        &numeral_keys,
        branches_span,
        overall_region,
    );

    // Create initial column types for on-demand resolution
    const initial_types = try arena_alloc.alloc(Var, 1);
    initial_types[0] = scrutinee_type;
    const column_types = ColumnTypes{
        .types = initial_types,
        .type_store = type_store,
        .builtin_idents = builtin_idents,
    };

    // Phase 2: Check redundancy with on-demand resolution
    // Patterns are resolved as needed when type information is required
    const redundancy = try checkRedundancySketched(
        arena_alloc,
        type_store,
        builtin_idents,
        sketched.rows,
        column_types,
        scrutinee_constructed_tags != null,
    );

    // Phase 3: Check exhaustiveness on non-redundant patterns
    return finishCoverage(arena_alloc, type_store, builtin_idents, column_types, redundancy, scrutinee_constructed_tags);
}

fn finishCoverage(arena_alloc: Allocator, type_store: *TypeStore, builtin_idents: BuiltinIdents, column_types: ColumnTypes, redundancy: RedundancyResultSketched, scrutinee_constructed_tags: ?[]const Ident.Idx) PatternResolveError!CheckResult {
    const sketched_matrix = SketchedMatrix.init(arena_alloc, redundancy.non_redundant_rows);
    const found = try checkExhaustiveSketched(
        arena_alloc,
        type_store,
        builtin_idents,
        sketched_matrix,
        column_types,
        scrutinee_constructed_tags,
    );

    const closed = try exportClosedTails(arena_alloc, type_store, found.closed_tails, found.closed_rows);
    const listed = found.listed[0..@min(found.listed.len, max_listed_missing)];
    const missing_patterns = try arena_alloc.alloc(Pattern, listed.len);
    for (listed, missing_patterns) |row, *pattern| {
        std.debug.assert(row.len == 1);
        pattern.* = row[0];
        try pattern.detachAnalysisTypes(arena_alloc);
    }
    return .{
        .is_exhaustive = found.found == 0,
        .missing_patterns = missing_patterns,
        .unlisted_missing = if (found.found <= max_listed_missing)
            .none
        else if (found.complete)
            .{ .counted = found.found - max_listed_missing }
        else
            .uncounted,
        .unlisted_tags_type = found.unlisted_tags_type,
        .redundant_rows = redundancy.redundant_rows,
        .unmatchable_rows = redundancy.unmatchable_rows,
        .ext_vars_to_close = closed.tails,
        .uncovered_open_rows = closed.rows,
    };
}

/// Perform exhaustiveness checking for a single destructuring pattern.
///
/// This uses the same matrix algorithm as match expressions, with a single row
/// corresponding to the destructure pattern.
pub fn checkDestructure(
    arena: *base.SingleThreadArena,
    source_store: *types.Store,
    module_env: *const Can.ModuleEnv,
    node_store: *const NodeStore,
    builtin_idents: BuiltinIdents,
    pattern_idx: CirPattern.Idx,
    scrutinee_type: Var,
    scrutinee_constructed_tags: ?[]const Ident.Idx,
) PatternResolveError!CheckResult {
    const type_store = builtin_idents.open_cache.reader(source_store);
    defer builtin_idents.open_cache.finishRead();
    // Every allocation, results included, lives in the caller's arena.
    const arena_alloc = arena.allocator();

    var numeral_keys = NumeralKeyInterner{ .module_env = module_env };
    const converted = try convertPattern(arena_alloc, node_store, &numeral_keys, pattern_idx);
    const pattern_slice = try arena_alloc.alloc(UnresolvedPattern, 1);
    pattern_slice[0] = converted;

    const rows = try arena_alloc.alloc(UnresolvedRow, 1);
    rows[0] = .{
        .patterns = pattern_slice,
        .pattern = pattern_idx,
        .guard = .no_guard,
        .branch_index = 0,
    };

    const initial_types = try arena_alloc.alloc(Var, 1);
    initial_types[0] = scrutinee_type;
    const column_types = ColumnTypes{
        .types = initial_types,
        .type_store = type_store,
        .builtin_idents = builtin_idents,
    };

    const redundancy = try checkRedundancySketched(
        arena_alloc,
        type_store,
        builtin_idents,
        rows,
        column_types,
        scrutinee_constructed_tags != null,
    );

    return finishCoverage(arena_alloc, type_store, builtin_idents, column_types, redundancy, scrutinee_constructed_tags);
}

/// Format a pattern for display in error messages.
const ByteList = std.array_list.Managed(u8);
const ByteListRange = problem.ExtraStringIdx;

/// Format a pattern as a string, into the provided buffer, and return the
/// range of the inserted text. An open union's synthetic alternative (the
/// tags the union's patterns do not name) is written as `open_alternative`:
/// `_` the way a branch would cover it, or a placeholder a report explains.
pub fn formatPattern(
    buf: *ByteList,
    ident_store: *const Ident.Store,
    string_store: *const StringLiteral.Store,
    pattern: Pattern,
    open_alternative: []const u8,
) error{OutOfMemory}!ByteListRange {
    const start = buf.items.len;

    var unmanaged = buf.moveToUnmanaged();
    errdefer buf.* = unmanaged.toManaged(buf.allocator);

    var writer_alloc = std.Io.Writer.Allocating.fromArrayList(buf.allocator, &unmanaged);
    var scratch = try ByteList.initCapacity(buf.allocator, 400);
    defer scratch.deinit();

    formatPatternInto(&writer_alloc.writer, ident_store, string_store, &scratch, pattern, open_alternative) catch return error.OutOfMemory;

    unmanaged = writer_alloc.toArrayList();
    buf.* = unmanaged.toManaged(buf.allocator);

    const end = buf.items.len;

    return ByteListRange{
        .start = start,
        .count = end - start,
    };
}

/// Format a pattern as a string, into the provided writer. Nested patterns
/// are written from an explicit work list of literal text and subpatterns.
fn formatPatternInto(
    writer: *std.Io.Writer,
    ident_store: *const Ident.Store,
    string_store: *const StringLiteral.Store,
    scratch: *ByteList,
    pattern: Pattern,
    open_alternative: []const u8,
) error{ OutOfMemory, WriteFailed }!void {
    const gpa = scratch.allocator;
    var pending: std.ArrayList(FormatPatternItem) = .empty;
    defer pending.deinit(gpa);
    try pending.append(gpa, .{ .pattern = pattern });
    while (pending.pop()) |item| {
        switch (item) {
            .text => |text| try writer.writeAll(text),
            .pattern => |next| {
                const start = pending.items.len;
                try formatPatternNode(writer, ident_store, string_store, scratch, next, open_alternative, &pending);
                std.mem.reverse(FormatPatternItem, pending.items[start..]);
            },
        }
    }
}

const FormatPatternItem = union(enum) {
    text: []const u8,
    pattern: Pattern,
};

/// Write one pattern node's leaf text, or queue its pieces in writing order.
fn formatPatternNode(
    writer: *std.Io.Writer,
    ident_store: *const Ident.Store,
    string_store: *const StringLiteral.Store,
    scratch: *ByteList,
    pattern: Pattern,
    open_alternative: []const u8,
    pending: *std.ArrayList(FormatPatternItem),
) error{ OutOfMemory, WriteFailed }!void {
    const gpa = scratch.allocator;
    switch (pattern) {
        .anything => try writer.writeAll("_"),

        .literal => |lit| switch (lit) {
            .int => |i| {
                try scratch.resize(40);
                try writer.writeAll(i128h.i128_to_str(scratch.items, i).str);
            },
            .uint => |u| {
                try scratch.resize(40);
                try writer.writeAll(i128h.u128_to_str(scratch.items, u).str);
            },
            .bit => |b| try writer.writeAll(if (b) "True" else "False"),
            .byte => |b| try writer.print("{}", .{b}),
            .float => |f| {
                const float_val: f64 = @bitCast(f);
                try scratch.resize(400);
                try writer.writeAll(i128h.f64_to_str(scratch.items, float_val));
            },
            .decimal => |d| {
                try scratch.resize(40);
                try writer.writeAll(i128h.i128_to_str(scratch.items, d).str);
            },
            .str => |idx| {
                try writer.writeAll("\"");
                const text = string_store.get(idx);
                try writer.writeAll(text);
                try writer.writeAll("\"");
            },
            // The exact digits live outside this reporter's reach; the region
            // highlight carries the literal's spelling.
            .exact_numeral => try writer.writeAll("<numeric literal>"),
        },

        .ctor => |c| {
            switch (c.union_info.render_as) {
                .tag => {
                    const alt = c.union_info.alternatives[c.tag_id.toInt()];
                    switch (alt.name) {
                        .tag => |t| {
                            if (t.eql(Ident.Idx.NONE)) {
                                // This is the #Open synthetic tag.
                                try writer.writeAll(open_alternative);
                                return;
                            }
                            try writer.writeAll(ident_store.getText(t));
                        },
                        .opaque_type => |o| {
                            try writer.writeAll(ident_store.getText(o));
                        },
                    }
                    if (c.args.len > 0) {
                        try writer.writeAll("(");
                        for (c.args, 0..) |arg, i| {
                            if (i > 0) try pending.append(gpa, .{ .text = ", " });
                            try pending.append(gpa, .{ .pattern = arg });
                        }
                        try pending.append(gpa, .{ .text = ")" });
                    }
                },

                .record => |record| {
                    try writer.writeAll("{ ");
                    for (c.args, 0..) |arg, i| {
                        if (i > 0) try pending.append(gpa, .{ .text = ", " });
                        try pending.append(gpa, .{ .text = if (i < record.names.len) ident_store.getText(record.names[i]) else "_" });
                        try pending.append(gpa, .{ .text = ": " });
                        try pending.append(gpa, .{ .pattern = arg });
                    }
                    try pending.append(gpa, .{ .text = " }" });
                },

                .tuple => {
                    try writer.writeAll("(");
                    for (c.args, 0..) |arg, i| {
                        if (i > 0) try pending.append(gpa, .{ .text = ", " });
                        try pending.append(gpa, .{ .pattern = arg });
                    }
                    try pending.append(gpa, .{ .text = ")" });
                },

                .opaque_type => {
                    const alt = c.union_info.alternatives[c.tag_id.toInt()];
                    switch (alt.name) {
                        .opaque_type => |o| {
                            try writer.writeAll(ident_store.getText(o));
                        },
                        .tag => |t| {
                            try writer.writeAll(ident_store.getText(t));
                        },
                    }
                    if (c.args.len > 0) {
                        try writer.writeAll(".(");
                        try pending.append(gpa, .{ .pattern = c.args[0] });
                        try pending.append(gpa, .{ .text = ")" });
                    }
                },
            }
        },

        .list => |l| {
            try writer.writeAll("[");
            switch (l.arity) {
                .exact => {
                    for (l.elements, 0..) |elem, i| {
                        if (i > 0) try pending.append(gpa, .{ .text = ", " });
                        try pending.append(gpa, .{ .pattern = elem });
                    }
                },
                .slice => |s| {
                    // Format as [prefix.., suffix]
                    for (0..s.prefix) |i| {
                        if (i > 0) try pending.append(gpa, .{ .text = ", " });
                        try pending.append(gpa, .{ .pattern = l.elements[i] });
                    }
                    try pending.append(gpa, .{ .text = if (s.prefix > 0 and s.suffix > 0)
                        ", .., "
                    else if (s.prefix > 0)
                        ", .."
                    else if (s.suffix > 0)
                        ".., "
                    else
                        ".." });
                    const suffix_start = l.elements.len - s.suffix;
                    for (suffix_start..l.elements.len) |i| {
                        if (i > suffix_start) try pending.append(gpa, .{ .text = ", " });
                        try pending.append(gpa, .{ .pattern = l.elements[i] });
                    }
                },
            }
            try pending.append(gpa, .{ .text = "]" });
        },
    }
}

fn resultAllocationFailureCase(gpa: Allocator) (Allocator.Error || Ident.Error || error{TestExpectedEqual})!void {
    var idents = try Ident.Store.initCapacity(std.testing.allocator, 1);
    defer idents.deinit(std.testing.allocator);
    const name = try idents.insert(std.testing.allocator, try Ident.from_bytes("field"));
    const vars = [_]Var{@fromBackingInt(1)};
    var arena = base.SingleThreadArena.init(gpa);
    defer arena.deinit();
    const arena_alloc = arena.allocator();
    const args = try arena_alloc.dupe(Pattern, &.{.{ .anything = vars[0] }});
    const alternatives = [_]CtorInfo{.{ .name = .{ .tag = name }, .tag_id = .only, .arity = 1, .tag_args = .none }};
    const missing = try arena_alloc.dupe(Pattern, &.{.{ .ctor = .{
        .union_info = .{
            .alternatives = try arena_alloc.dupe(CtorInfo, &alternatives),
            .render_as = .{ .record = .{ .names = try arena_alloc.dupe(Ident.Idx, &.{name}), .types = try arena_alloc.dupe(Var, &vars) } },
        },
        .tag_id = .only,
        .args = args,
    } }});
    for (missing) |*pattern| try pattern.detachAnalysisTypes(arena_alloc);
    const result: CheckResult = .{
        .is_exhaustive = false,
        .missing_patterns = missing,
        .unlisted_missing = .none,
        .unlisted_tags_type = null,
        .redundant_rows = try arena_alloc.dupe(UselessRow, &.{.{ .branch_index = 1, .pattern = @fromBackingInt(1) }}),
        .unmatchable_rows = try arena_alloc.dupe(UselessRow, &.{.{ .branch_index = 2, .pattern = @fromBackingInt(2) }}),
        .ext_vars_to_close = try arena_alloc.dupe(Var, &vars),
        .uncovered_open_rows = try arena_alloc.dupe(?Pattern, &.{null}),
    };
    try std.testing.expectEqual(@as(?Var, null), result.missing_patterns[0].ctor.args[0].anything);
    try std.testing.expectEqual(@as(usize, 0), result.missing_patterns[0].ctor.union_info.render_as.record.types.len);
}

test "nominal views result ownership cleans up every allocation failure" {
    // In-place growth under the testing allocator depends on the heap's
    // layout, so the failure check runs over an allocator that refuses it.
    var deterministic = base.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), resultAllocationFailureCase, .{});
}

fn inhabitedGraphAllocationCase(gpa: Allocator) (Allocator.Error || Ident.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    try inhabitedGraphDiamondCase(gpa, 12, false);
}

fn inhabitedGraphDiamondCase(graph_allocator: Allocator, depth: usize, recursive_first: bool) (Allocator.Error || Ident.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 300, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 1);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NotNumeric"));
    var cache = NominalOpenCache.init(gpa);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |field| {
        if (field.type == Ident.Idx) @field(test_idents, field.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;

    var inhabited: [129]Var = undefined;
    var empty: [129]Var = undefined;
    var recursive: [129]Var = undefined;
    const closed = try store.freshFromContent(.{ .structure = .empty_tag_union });
    inhabited[0] = try store.fresh();
    empty[0] = try store.fresh();
    recursive[0] = try store.fresh();
    try store.setVarContent(recursive[0], .{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = sentinel, .args = try store.appendVars(&.{recursive[0]}) }}),
        .ext = closed,
    } } });
    var base_tags = [_]types.Tag{
        .{ .name = sentinel, .args = try store.appendVars(&.{}) },
        .{ .name = try idents.insert(gpa, try Ident.from_bytes("Again")), .args = try store.appendVars(&.{inhabited[0]}) },
    };
    if (recursive_first) std.mem.reverse(types.Tag, &base_tags);
    try store.setVarContent(inhabited[0], .{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&base_tags),
        .ext = closed,
    } } });
    try store.setVarContent(empty[0], .{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{ closed, empty[0] }) } } });
    for (1..depth + 1) |level| {
        inhabited[level] = try store.freshFromContent(.{ .structure = .{ .tuple = .{
            .elems = try store.appendVars(&.{ inhabited[level - 1], inhabited[level - 1] }),
        } } });
        empty[level] = try store.freshFromContent(.{ .structure = .{ .tuple = .{
            .elems = try store.appendVars(&.{ empty[level - 1], empty[level - 1] }),
        } } });
        recursive[level] = try store.freshFromContent(.{ .structure = .{ .tuple = .{
            .elems = try store.appendVars(&.{ recursive[level - 1], recursive[level - 1] }),
        } } });
    }
    const reader = cache.reader(&store);
    for ([_]InhabitedMode{ .general, .payload }) |mode| {
        var graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
        defer graph.deinit();
        try std.testing.expect(try graph.solve(inhabited[depth], &.{}));
        try std.testing.expectEqual(depth + 1, graph.stats.expanded);
        try std.testing.expectEqual(@as(usize, 1), graph.stats.rows);
        try std.testing.expectEqual(depth + 2, graph.nodes.items.len);
        try std.testing.expectEqual(2 * depth + 1, graph.stats.edges);
        try std.testing.expectEqual(@as(usize, 0), graph.stats.propagated);

        var empty_graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
        defer empty_graph.deinit();
        try std.testing.expect(!try empty_graph.solve(empty[depth], &.{}));
        try std.testing.expectEqual(depth + 2, empty_graph.stats.expanded);
        try std.testing.expectEqual(depth + 2, empty_graph.nodes.items.len);
        try std.testing.expectEqual(2 * depth + 2, empty_graph.stats.edges);
        try std.testing.expectEqual(empty_graph.stats.edges, empty_graph.stats.propagated);
        // No finite witness: the coinductive SCC must remain true, and repeated
        // DAG children must still build only one node per exact type identity.
        var recursive_graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
        defer recursive_graph.deinit();
        try std.testing.expect(try recursive_graph.solve(recursive[depth], &.{}));
        try std.testing.expectEqual(depth + 1, recursive_graph.stats.expanded);
        try std.testing.expectEqual(@as(usize, 2), recursive_graph.stats.rows);
        try std.testing.expectEqual(depth + 4, recursive_graph.nodes.items.len);
        try std.testing.expectEqual(2 * depth + 4, recursive_graph.stats.edges);
        try std.testing.expectEqual(@as(usize, 1), recursive_graph.stats.propagated);
        for ([_]Var{ inhabited[depth], empty[depth] }, [_]bool{ true, false }) |root, expected| {
            const answer = switch (mode) {
                .general => try isTypeInhabitedWithKnownEmpty(reader, test_idents, root, &.{}),
                .payload => try isCtorPayloadTypeInhabited(reader, test_idents, root),
            };
            try std.testing.expectEqual(expected, answer);
        }
    }
}

/// The module every type in these type-store fixtures is declared in. The
/// fixtures have no module environment; the type store only compares module
/// identities, so any one identity serves.
const fixture_module: base.ModuleIdentity.Idx = @fromBackingInt(1);

fn incrementalInhabitedGraphCase(graph_allocator: Allocator) (Allocator.Error || Ident.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 32, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 4);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NotNumeric"));
    const other = try idents.insert(gpa, try Ident.from_bytes("Other"));
    // The read's graphs and memos allocate from the cache's allocator.
    var cache = NominalOpenCache.init(graph_allocator);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |field| {
        if (field.type == Ident.Idx) @field(test_idents, field.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;

    const closed = try store.freshFromContent(.{ .structure = .empty_tag_union });
    const unit = try store.freshFromContent(.{ .structure = .empty_record });
    const empty_pair = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{ closed, unit }) } } });
    // Reached after `empty_pair` has settled false.
    const empty_nested = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{ empty_pair, unit }) } } });
    const empty_union = try store.freshFromContent(.{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = other, .args = try store.appendVars(&.{empty_pair}) }}),
        .ext = closed,
    } } });
    const inhabited_union = try store.freshFromContent(.{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{
            .{ .name = other, .args = try store.appendVars(&.{empty_pair}) },
            .{ .name = sentinel, .args = try store.appendVars(&.{unit}) },
        }),
        .ext = closed,
    } } });
    const recursive = try store.fresh();
    try store.setVarContent(recursive, .{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = other, .args = try store.appendVars(&.{recursive}) }}),
        .ext = closed,
    } } });
    const wrapped_recursive = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{ recursive, unit }) } } });
    const roots = [_]Var{ empty_pair, empty_nested, empty_union, inhabited_union, recursive, wrapped_recursive, unit };

    const reader = cache.reader(&store);
    try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, empty_nested, .general, &.{}));
    try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, empty_union, .general, &.{}));
    try std.testing.expect(try solveInhabitedGraph(reader, test_idents, inhabited_union, .general, &.{}));
    for ([_]InhabitedMode{ .general, .payload }) |mode| {
        for ([_][]const Var{ &.{}, &.{unit} }) |assumptions| {
            for ([_]bool{ false, true }) |reversed| {
                var graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
                defer graph.deinit();
                try graph.assume(assumptions);
                for (0..roots.len) |offset| {
                    const root = roots[if (reversed) roots.len - 1 - offset else offset];
                    const fresh = try solveInhabitedGraph(reader, test_idents, root, mode, assumptions);
                    try std.testing.expectEqual(fresh, try graph.query(root));
                }
                // Every reached type stays expanded and settled.
                const expanded = graph.stats.expanded;
                for (roots) |root| {
                    const fresh = try solveInhabitedGraph(reader, test_idents, root, mode, assumptions);
                    try std.testing.expectEqual(fresh, try graph.query(root));
                }
                try std.testing.expectEqual(expanded, graph.stats.expanded);
            }
        }
        // The read's own graphs answer through the memoized entry points.
        for (roots) |root| {
            const fresh = try solveInhabitedGraph(reader, test_idents, root, mode, &.{});
            const answer = switch (mode) {
                .general => try isTypeInhabitedWithKnownEmpty(reader, test_idents, root, &.{}),
                .payload => try isCtorPayloadTypeInhabited(reader, test_idents, root),
            };
            try std.testing.expectEqual(fresh, answer);
        }
    }
    for (roots) |root| {
        const fresh = try solveInhabitedGraph(reader, test_idents, root, .general, &.{unit});
        try std.testing.expectEqual(fresh, try isTypeInhabitedWithKnownEmpty(reader, test_idents, root, &.{ unit, unit }));
    }
}

test "nominal views incremental inhabitedness graphs answer each query as a from-scratch solve" {
    try incrementalInhabitedGraphCase(std.testing.allocator);
}

test "nominal views incremental inhabitedness graphs clean up every allocation failure" {
    // In-place growth under the testing allocator depends on the heap's
    // layout, so the failure check runs over an allocator that refuses it.
    var deterministic = base.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), incrementalInhabitedGraphCase, .{});
}

test "nominal views all inhabitedness modes solve recursive diamonds in graph-linear work" {
    try inhabitedGraphDiamondCase(std.testing.allocator, 128, false);
    try inhabitedGraphDiamondCase(std.testing.allocator, 128, true);
}

fn inhabitedWitnessCase(graph_allocator: Allocator) (Allocator.Error || Ident.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 32, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 3);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NotNumeric"));
    const other = try idents.insert(gpa, try Ident.from_bytes("Other"));
    var cache = NominalOpenCache.init(gpa);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |field| {
        if (field.type == Ident.Idx) @field(test_idents, field.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;
    const closed = try store.freshFromContent(.{ .structure = .empty_tag_union });
    const recursive = try store.fresh();
    try store.setVarContent(recursive, .{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{ recursive, closed }) } } });
    var tags = [_]types.Tag{
        .{ .name = sentinel, .args = try store.appendVars(&.{}) },
        .{ .name = other, .args = try store.appendVars(&.{recursive}) },
        .{ .name = other, .args = try store.appendVars(&.{closed}) },
    };
    var witnesses: [2]Var = undefined;
    for (&witnesses) |*root| {
        root.* = try store.freshFromContent(.{ .structure = .{ .tag_union = .{
            .tags = try store.appendTags(&tags),
            .ext = recursive,
        } } });
        std.mem.reverse(types.Tag, &tags);
    }
    const alias = try store.freshFromContent(try store.mkAlias(.{ .ident_idx = other }, witnesses[0], &.{}, fixture_module));
    const prefix = try store.freshFromContent(.{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = other, .args = try store.appendVars(&.{recursive}) }}),
        .ext = alias,
    } } });
    const local = try store.freshFromContent(.{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{tags[0]}),
        .ext = alias,
    } } });
    const open_tail = try store.freshFromContent(.{ .rigid = types.Rigid.init(other) });
    const open_union = try store.freshFromContent(.{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{tags[2]}),
        .ext = open_tail,
    } } });
    const reader = cache.reader(&store);
    for ([_]InhabitedMode{ .general, .payload }) |mode| {
        for (witnesses) |root| {
            var graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
            defer graph.deinit();
            try std.testing.expect(try graph.solve(root, &.{recursive}));
            try std.testing.expectEqual(@as(usize, 1), graph.stats.expanded);
            try std.testing.expectEqual(@as(usize, 1), graph.stats.rows);
            try std.testing.expectEqual(@as(usize, 1), graph.stats.edges);
            try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, root, mode, &.{root}));
        }
        var graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
        defer graph.deinit();
        try std.testing.expect(try graph.solve(prefix, &.{recursive}));
        try std.testing.expectEqual(@as(usize, 1), graph.stats.expanded);
        try std.testing.expectEqual(@as(usize, 3), graph.stats.rows);
        try std.testing.expectEqual(@as(usize, 1), graph.stats.edges);
        try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, prefix, mode, &.{alias}));
        try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, alias, mode, &.{alias}));
        try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, alias, mode, &.{witnesses[0]}));
        // A known-empty tail cannot remove the independent local constructor.
        try std.testing.expect(try solveInhabitedGraph(reader, test_idents, local, mode, &.{alias}));
        var open_graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
        defer open_graph.deinit();
        try std.testing.expect(try open_graph.solve(open_union, &.{}));
        try std.testing.expectEqual(@as(usize, 1), open_graph.stats.expanded);
        try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, open_union, mode, &.{open_tail}));
    }
}

test "nominal views unconditional union witnesses prune alternatives under exact assumptions" {
    try inhabitedWitnessCase(std.testing.allocator);
}

test "nominal views unconditional union witnesses clean up every allocation failure" {
    // In-place growth under the testing allocator depends on the heap's
    // layout, so the failure check runs over an allocator that refuses it.
    var deterministic = base.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), inhabitedWitnessCase, .{});
}

test "nominal views inhabitedness modes preserve leaf and row-cycle policies" {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 32, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 4);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NotNumeric"));
    const ignored_name = try idents.insert(gpa, try Ident.from_bytes("_others"));
    const named = try idents.insert(gpa, try Ident.from_bytes("a"));
    var cache = NominalOpenCache.init(gpa);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |field| {
        if (field.type == Ident.Idx) @field(test_idents, field.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;
    const closed = try store.freshFromContent(.{ .structure = .empty_tag_union });
    const unit = try store.freshFromContent(.{ .structure = .empty_record });
    const function = try store.freshFromContent(.{ .structure = .{ .fn_pure = .{
        .args = try store.appendVars(&.{}),
        .ret = unit,
    } } });
    const constraints = try store.appendStaticDispatchConstraints(&.{
        .{ .fn_name = sentinel, .fn_var = function, .origin = .method_call },
    });
    const flex = try store.fresh();
    const constrained_flex = try store.freshFromContent(.{ .flex = .{ .name = null, .constraints = constraints } });
    const ignored = try store.freshFromContent(.{ .rigid = types.Rigid.init(ignored_name) });
    const constrained_ignored = try store.freshFromContent(.{ .rigid = .{ .name = ignored_name, .constraints = constraints } });
    const rigid = try store.freshFromContent(.{ .rigid = types.Rigid.init(named) });
    const open_named = try store.freshFromContent(.{ .structure = .{ .tag_union = .{ .tags = .empty(), .ext = rigid } } });
    const payload_cycle = try store.fresh();
    try store.setVarContent(payload_cycle, .{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = sentinel, .args = try store.appendVars(&.{payload_cycle}) }}),
        .ext = closed,
    } } });
    const row_cycle = try store.fresh();
    try store.setVarContent(row_cycle, .{ .structure = .{ .tag_union = .{ .tags = .empty(), .ext = row_cycle } } });
    const false_row = try store.fresh();
    try store.setVarContent(false_row, .{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = sentinel, .args = try store.appendVars(&.{closed}) }}),
        .ext = false_row,
    } } });
    const true_row = try store.fresh();
    try store.setVarContent(true_row, .{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = sentinel, .args = try store.appendVars(&.{}) }}),
        .ext = true_row,
    } } });
    const mixed_cycle = try store.fresh();
    try store.setVarContent(mixed_cycle, .{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = sentinel, .args = try store.appendVars(&.{mixed_cycle}) }}),
        .ext = mixed_cycle,
    } } });
    const alias = try store.freshFromContent(try store.mkAlias(.{ .ident_idx = named }, rigid, &.{}, fixture_module));
    const aliased_row = try store.freshFromContent(.{ .structure = .{ .tag_union = .{ .tags = .empty(), .ext = alias } } });
    const record_name = try idents.insert(gpa, try Ident.from_bytes("RecordWrapper"));
    const source = types.NominalType.Source.init(try types.SourceDecl.fromStatementChecked(0), false, false);
    const no_args = try store.appendVars(&.{});
    _ = try store.registerNominalDecl(.{
        .ident = .{ .ident_idx = record_name },
        .origin_module = fixture_module,
        .source = source,
        .formals = no_args,
        .backing = unit,
        .flags = .{ .valid = true },
    });
    const record_nominal = try store.freshFromContent(.{ .structure = .{ .nominal_type = .{
        .ident = .{ .ident_idx = record_name },
        .origin_module = fixture_module,
        .source = source,
        .args = no_args,
    } } });
    const reader = cache.reader(&store);
    // A rigid is inhabited in every mode whatever its name: an ignored name
    // only silences the unused-variable warning.
    const cases = [_]struct { root: Var, expected: [2]bool }{
        .{ .root = flex, .expected = .{ true, false } },
        .{ .root = constrained_flex, .expected = .{ true, true } },
        .{ .root = ignored, .expected = .{ true, true } },
        .{ .root = constrained_ignored, .expected = .{ true, true } },
        .{ .root = rigid, .expected = .{ true, true } },
        .{ .root = open_named, .expected = .{ true, true } },
        .{ .root = payload_cycle, .expected = .{ true, true } },
        .{ .root = row_cycle, .expected = .{ false, false } },
        .{ .root = false_row, .expected = .{ false, false } },
        .{ .root = true_row, .expected = .{ true, true } },
        .{ .root = mixed_cycle, .expected = .{ true, true } },
        .{ .root = aliased_row, .expected = .{ true, true } },
        .{ .root = record_nominal, .expected = .{ true, true } },
    };
    for (cases) |case| {
        for ([_]InhabitedMode{ .general, .payload }, case.expected) |mode, expected| {
            var graph: InhabitedGraph = .init(gpa, reader, test_idents, mode);
            defer graph.deinit();
            try std.testing.expectEqual(expected, try graph.solve(case.root, &.{}));
            try std.testing.expectEqual(@as(usize, graph.roots.count()), graph.stats.expanded);
            try std.testing.expect(graph.stats.propagated <= graph.stats.edges);
        }
    }
    try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, flex, .general, &.{flex}));
    try std.testing.expect(try solveInhabitedGraph(reader, test_idents, flex, .general, &.{}));
    try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, aliased_row, .general, &.{alias}));
    try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, aliased_row, .general, &.{rigid}));
    try std.testing.expect(try solveInhabitedGraph(reader, test_idents, aliased_row, .general, &.{flex}));
}

test "nominal views shared row tails expand once in either traversal order" {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 160, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 1);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NotNumeric"));
    var cache = NominalOpenCache.init(gpa);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |field| {
        if (field.type == Ident.Idx) @field(test_idents, field.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;
    const closed = try store.freshFromContent(.{ .structure = .empty_tag_union });
    var tails: [129]Var = undefined;
    tails[0] = try store.freshFromContent(.{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = sentinel, .args = try store.appendVars(&.{}) }}),
        .ext = closed,
    } } });
    for (1..tails.len) |index| {
        tails[index] = try store.freshFromContent(.{ .structure = .{ .tag_union = .{ .tags = .empty(), .ext = tails[index - 1] } } });
    }
    const forward = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&tails) } } });
    std.mem.reverse(Var, &tails);
    const backward = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&tails) } } });
    const reader = cache.reader(&store);
    for ([_]InhabitedMode{ .general, .payload }) |mode| {
        for ([_]Var{ forward, backward }) |root| {
            var graph: InhabitedGraph = .init(gpa, reader, test_idents, mode);
            defer graph.deinit();
            try std.testing.expect(try graph.solve(root, &.{}));
            try std.testing.expectEqual(@as(usize, 130), graph.stats.expanded);
            try std.testing.expectEqual(@as(usize, 129), graph.stats.rows);
            try std.testing.expectEqual(@as(usize, 259), graph.nodes.items.len);
            try std.testing.expectEqual(@as(usize, 258), graph.stats.edges);
            try std.testing.expectEqual(@as(usize, 0), graph.stats.propagated);
        }
    }
}

test "nominal views inhabitedness graph cleans up every allocation failure" {
    // The graph grows retained buffers, whose in-place growth under the
    // testing allocator depends on the heap's layout, so the failure check
    // runs over an allocator that refuses in-place growth.
    var deterministic = base.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), inhabitedGraphAllocationCase, .{});
}

/// Constructed Store regressions, not a claim that source checking preserves
/// these particular row shapes. Keep reader allocations outside graph failures.
fn inhabitedRecordRowsCase(graph_allocator: Allocator, depth: usize) (Allocator.Error || Ident.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 32, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 2);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NotNumeric"));
    const field = try idents.insert(gpa, try Ident.from_bytes("impossible"));
    var cache = NominalOpenCache.init(gpa);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |item| {
        if (item.type == Ident.Idx) @field(test_idents, item.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;
    const empty = try store.freshFromContent(.{ .structure = .empty_tag_union });
    const unit = try store.freshFromContent(.{ .structure = .empty_record });
    const flex = try store.fresh();
    const required = try store.appendRecordFields(&.{.{ .name = field, .presence = .required(empty) }});
    const optional_kind = try store.freshFromContent(.{ .field_presence = .optional });
    const optional = try store.appendRecordFields(&.{.{ .name = field, .presence = .unknown(optional_kind, empty) }});
    const impossible = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = required, .ext = unit } } });
    const absent = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = optional, .ext = flex } } });
    const alias = try store.freshFromContent(try store.mkAlias(.{ .ident_idx = field }, impossible, &.{}, fixture_module));
    const cycle_a = try store.fresh();
    const cycle_b = try store.fresh();
    try store.setVarContent(cycle_a, .{ .structure = .{ .record = .{ .fields = .empty(), .ext = cycle_b } } });
    try store.setVarContent(cycle_b, try store.mkAlias(.{ .ident_idx = field }, cycle_a, &.{}, fixture_module));
    const false_cycle = try store.fresh();
    const false_cycle_tail = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = required, .ext = false_cycle } } });
    try store.setVarContent(false_cycle, .{ .structure = .{ .record = .{ .fields = .empty(), .ext = false_cycle_tail } } });
    const recursive = try store.fresh();
    try store.setVarContent(recursive, .{ .structure = .{ .record = .{
        .fields = try store.appendRecordFields(&.{.{ .name = field, .presence = .required(recursive) }}),
        .ext = recursive,
    } } });
    var wrappers: [7]Var = undefined;
    for ([_]Var{ impossible, alias, absent, flex, cycle_a, false_cycle, recursive }, &wrappers) |tail, *wrapper| {
        wrapper.* = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = .empty(), .ext = tail } } });
    }
    var tails: std.ArrayList(Var) = .empty;
    defer tails.deinit(gpa);
    try tails.append(gpa, impossible);
    for (0..depth) |_| {
        try tails.append(gpa, try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = .empty(), .ext = tails.items[tails.items.len - 1] } } }));
    }
    const forward = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(tails.items) } } });
    std.mem.reverse(Var, tails.items);
    const backward = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(tails.items) } } });
    const reader = cache.reader(&store);
    for ([_]InhabitedMode{ .general, .payload }) |mode| {
        for (wrappers, [_]bool{ false, false, true, true, true, false, true }) |root, expected| {
            var graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
            defer graph.deinit();
            try std.testing.expectEqual(expected, try graph.solve(root, &.{}));
            try std.testing.expect(graph.stats.propagated <= graph.stats.edges);
            const answer = switch (mode) {
                .general => try isTypeInhabitedWithKnownEmpty(reader, test_idents, root, &.{}),
                .payload => try isCtorPayloadTypeInhabited(reader, test_idents, root),
            };
            // Zero direct fields do not erase the instantiated record tail.
            try std.testing.expectEqual(expected, answer);
        }
        for ([_]Var{ forward, backward }) |root| {
            var graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
            defer graph.deinit();
            try std.testing.expect(!try graph.solve(root, &.{}));
            try std.testing.expectEqual(depth + 3, graph.stats.expanded);
            try std.testing.expectEqual(depth + 2, graph.stats.rows);
            try std.testing.expectEqual(3 * depth + 4, graph.stats.edges);
            try std.testing.expect(graph.stats.propagated <= graph.stats.edges);
        }
        // Assumptions apply to row and alias identities, not only payloads.
        for ([_]Var{ flex, cycle_a, cycle_b }, [_]Var{ wrappers[3], wrappers[4], wrappers[4] }) |assumption, root| {
            var graph: InhabitedGraph = .init(graph_allocator, reader, test_idents, mode);
            defer graph.deinit();
            try std.testing.expect(!try graph.solve(root, &.{assumption}));
        }
    }
}

test "nominal views record rows preserve mode policies and graph-linear sharing" {
    try inhabitedRecordRowsCase(std.testing.allocator, 128);
}

test "nominal views record rows clean up every graph allocation failure" {
    // The graph's retained buffers grow in place when the heap's layout allows
    // it, so the failure check runs over an allocator that refuses in-place
    // growth; otherwise the allocation count would depend on that layout.
    var deterministic = base.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), inhabitedRecordRowsCase, .{@as(usize, 2)});
}

fn recordTailBlockersCase(analysis_allocator: Allocator, depth: usize) (Allocator.Error || Ident.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 8, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 1);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NotNumeric"));
    const field = try idents.insert(gpa, try Ident.from_bytes("required"));
    const optional_name = try idents.insert(gpa, try Ident.from_bytes("optional"));
    var cache = NominalOpenCache.init(analysis_allocator);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |item| {
        if (item.type == Ident.Idx) @field(test_idents, item.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;

    const blocker = try store.fresh();
    const open_tail = try store.fresh();
    const optional_payload = try store.fresh();
    const optional_kind = try store.freshFromContent(.{ .field_presence = .optional });
    const required = try store.appendRecordFields(&.{.{ .name = field, .presence = .required(blocker) }});
    const optional = try store.appendRecordFields(&.{.{ .name = optional_name, .presence = .unknown(optional_kind, optional_payload) }});
    var tail = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = required, .ext = open_tail } } });
    for (0..depth) |_| {
        tail = try store.freshFromContent(try store.mkAlias(.{ .ident_idx = field }, tail, &.{}, fixture_module));
        tail = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = .empty(), .ext = tail } } });
    }
    const root = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = optional, .ext = tail } } });
    const sibling = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = .empty(), .ext = tail } } });
    const shared = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{ root, sibling }) } } });
    const cycle = try store.fresh();
    const cycle_tail = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = required, .ext = cycle } } });
    try store.setVarContent(cycle, .{ .structure = .{ .record = .{ .fields = .empty(), .ext = cycle_tail } } });
    const empty_cycle = try store.fresh();
    try store.setVarContent(empty_cycle, .{ .structure = .{ .record = .{ .fields = .empty(), .ext = empty_cycle } } });
    const open_record = try store.freshFromContent(.{ .structure = .{ .record = .{ .fields = optional, .ext = open_tail } } });
    const reader = cache.reader(&store);
    for ([_]Var{ root, shared, cycle }) |payload| {
        try std.testing.expect(try isTypeInhabitedWithKnownEmpty(reader, test_idents, payload, &.{}));
        try std.testing.expect(!try solveInhabitedGraph(reader, test_idents, payload, .payload, &.{}));
        var blockers: std.ArrayList(Var) = .empty;
        defer blockers.deinit(analysis_allocator);
        try collectCtorPayloadBlockers(reader, test_idents, payload, &blockers);
        try std.testing.expectEqualSlices(Var, &.{blocker}, blockers.items);
        try std.testing.expect(!try isTypeInhabitedWithKnownEmpty(reader, test_idents, payload, blockers.items));
    }
    for ([_]Var{ open_record, empty_cycle }) |payload| {
        try std.testing.expect(try solveInhabitedGraph(reader, test_idents, payload, .payload, &.{}));
        var blockers: std.ArrayList(Var) = .empty;
        defer blockers.deinit(analysis_allocator);
        try collectCtorPayloadBlockers(reader, test_idents, payload, &blockers);
        // Neither optional fields nor an unresolved record tail is a blocker.
        try std.testing.expectEqual(@as(usize, 0), blockers.items.len);
    }
}

test "record tail blockers follow aliased required fields and preserve row policies" {
    try recordTailBlockersCase(std.testing.allocator, 64);
}

test "record tail blockers clean up every allocation failure" {
    var deterministic = base.DeterministicAllocator.init(std.testing.allocator);
    try std.testing.checkAllAllocationFailures(deterministic.allocator(), recordTailBlockersCase, .{@as(usize, 2)});
}

test "nominal views record tail emptiness removes impossible source constructor" {
    const TestEnv = @import("test/TestEnv.zig");
    var env = try TestEnv.init("RecordTail",
        \\module [f]
        \\
        \\Wrapper(r) := { marker: {}, ..r }
        \\f : [A(Wrapper({ impossible: [] })), B] -> U8
        \\f = |value| match value { B => 0 }
    );
    defer env.deinit();
    // The instantiated record tail makes the A constructor impossible.
    try std.testing.expectEqual(@as(usize, 0), try env.typeProblemCount());
}

test "nominal views inhabitedness graph publishes final recursive answers" {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 8, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 1);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NotNumeric"));
    var cache = NominalOpenCache.init(gpa);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |field| {
        if (field.type == Ident.Idx) @field(test_idents, field.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;
    const empty = try store.freshFromContent(.{ .structure = .empty_tag_union });
    const a = try store.fresh();
    const b = try store.fresh();
    try store.setVarContent(a, .{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{ b, empty }) } } });
    try store.setVarContent(b, .{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{a}) } } });
    const reader = cache.reader(&store);
    for ([_]InhabitedMode{ .general, .payload }) |mode| {
        var graph: InhabitedGraph = .init(gpa, reader, test_idents, mode);
        defer graph.deinit();
        try std.testing.expect(!try graph.solve(a, &.{}));
        try std.testing.expect(!graph.nodes.items[graph.roots.get(b).?].value);
    }
}

test "inhabitedness memo caches complete roots not recursive assumptions" {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 16, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 1);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NumericSentinel"));
    var cache = NominalOpenCache.init(gpa);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |field| {
        if (field.type == Ident.Idx) @field(test_idents, field.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;

    const empty = try store.freshFromContent(.{ .structure = .empty_tag_union });
    const a = try store.fresh();
    const b = try store.fresh();
    try store.setVarContent(a, .{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{ b, empty }) } } });
    try store.setVarContent(b, .{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{a}) } } });
    const before = store.len();
    // While checking A, B sees the provisional recursive A=true. That does
    // not authorize caching B=true: querying B independently reaches empty.
    for ([_]Var{ a, b, a, b }) |root| {
        try std.testing.expect(!try isTypeInhabitedWithKnownEmpty(cache.reader(&store), test_idents, root, &.{}));
    }
    try std.testing.expectEqual(before, store.len());
    try std.testing.expectEqual(@as(u32, 2), cache.inhabitedness.answers.count());
}

test "inhabitedness memo preserves shared DAG queries and assumption isolation" {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 16, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 1);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NumericSentinel"));
    var cache = NominalOpenCache.init(gpa);
    defer cache.deinit();
    var test_idents: BuiltinIdents = undefined;
    inline for (base.structFields(BuiltinIdents)) |field| {
        if (field.type == Ident.Idx) @field(test_idents, field.name) = sentinel;
    }
    test_idents.idents = &idents;
    test_idents.open_cache = &cache;

    const leaf = try store.fresh();
    const left = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{leaf}) } } });
    const right = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{leaf}) } } });
    const root = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{ left, right }) } } });
    const before = store.len();
    for (0..2) |_| {
        try std.testing.expect(try isTypeInhabitedWithKnownEmpty(cache.reader(&store), test_idents, root, &.{}));
        try std.testing.expect(!try isTypeInhabitedWithKnownEmpty(cache.reader(&store), test_idents, root, &.{leaf}));
        try std.testing.expect(!try isTypeInhabitedWithKnownEmpty(cache.reader(&store), test_idents, root, &.{ leaf, leaf }));
    }
    try std.testing.expectEqual(before, store.len());
    try std.testing.expectEqual(@as(u32, 2), cache.inhabitedness.answers.count());
}

test "argument-less declarations keep their settled inhabitedness across reads" {
    const gpa = std.testing.allocator;
    var store = try types.Store.initCapacity(gpa, 16, 0);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 4);
    defer idents.deinit(gpa);
    const sentinel = try idents.insert(gpa, try Ident.from_bytes("NotNumeric"));
    const module: base.ModuleIdentity.Idx = @fromBackingInt(1);
    const Finality = struct {
        fn isFinal(_: *const anyopaque, _: types.NominalDecl.Idx) bool {
            return true;
        }
    };
    var shared = SharedNominalDependencies.init(gpa, &store);
    defer shared.deinit();
    var answers = ArglessDeclarationAnswers.init(gpa);
    defer answers.deinit();

    // `Empty :: []` has no values and `Unit :: [U]` has one; a tuple holding
    // either asks about the declaration through an argument-less application.
    var applications: [2]types.NominalType = undefined;
    var holders: [2]Var = undefined;
    const unit_tag = try idents.insert(gpa, try Ident.from_bytes("U"));
    const empty = try store.freshFromContent(.{ .structure = .empty_tag_union });
    const unit = try store.freshFromContent(.{ .structure = .{ .tag_union = .{
        .tags = try store.appendTags(&.{.{ .name = unit_tag, .args = try store.appendVars(&.{}) }}),
        .ext = try store.freshFromContent(.{ .structure = .empty_tag_union }),
    } } });
    for ([_][]const u8{ "Empty", "Unit" }, [_]Var{ empty, unit }, 0..) |name, backing, index| {
        const ident: types.TypeIdent = .{ .ident_idx = try idents.insert(gpa, try Ident.from_bytes(name)) };
        const source = try types.NominalType.Source.initChecked(
            try types.SourceDecl.fromStatementChecked(@intCast(store.nominalDeclCount())),
            false,
            false,
        );
        const formals = try store.appendVars(&.{});
        _ = try store.registerNominalDecl(.{
            .ident = ident,
            .origin_module = module,
            .source = source,
            .formals = formals,
            .backing = backing,
            .flags = .{ .valid = true },
        });
        applications[index] = .{ .ident = ident, .origin_module = module, .source = source, .args = formals };
        holders[index] = try store.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = try store.appendVars(&.{
            try store.freshFromContent(.{ .structure = .{ .nominal_type = applications[index] } }),
        }) } } });
    }

    for (0..2) |read| {
        var cache = NominalOpenCache.initShared(gpa, .{ .graphs = &shared, .owner = &shared, .isFinal = Finality.isFinal }, &answers);
        defer cache.deinit();
        var test_idents: BuiltinIdents = undefined;
        inline for (base.structFields(BuiltinIdents)) |field| {
            if (field.type == Ident.Idx) @field(test_idents, field.name) = sentinel;
        }
        test_idents.idents = &idents;
        test_idents.open_cache = &cache;
        const reader = cache.reader(&store);
        for ([_]InhabitedMode{ .general, .payload }) |mode| {
            const graph = try cache.inhabitedGraph(reader, test_idents, mode, &.{});
            try std.testing.expect(!try graph.query(holders[0]));
            try std.testing.expect(try graph.query(holders[1]));
            // The second read answers both declarations without expanding
            // their backings; the first keeps the answers it settles.
            if (read == 1) try std.testing.expectEqual(@as(usize, 4), graph.stats.expanded);
            try std.testing.expectEqual(false, answers.get(TypeView.nominalDeclarationKey(applications[0]), mode).?);
            try std.testing.expectEqual(true, answers.get(TypeView.nominalDeclarationKey(applications[1]), mode).?);
        }
        cache.finishRead();
    }
}
