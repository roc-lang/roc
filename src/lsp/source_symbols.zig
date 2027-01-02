//! Source occurrences for LSP refactoring. Checked CIR supplies binding identity;
//! the parser supplies exact written tokens, never canonical qualified spellings.
//! This index is built only by the language server and never enters compiler caches.

const std = @import("std");
const base = @import("base");
const can = @import("can");
const parse = @import("parse");
const reporting = @import("reporting");
const collections = @import("collections");
const queries = @import("cir_queries.zig");
const position = @import("position.zig");
const module_lookup = @import("module_lookup.zig");
const CirVisitor = @import("cir_visitor.zig").CirVisitor;
const VisitAction = @import("cir_visitor.zig").VisitAction;
const Allocator = std.mem.Allocator;
const CIR = can.CIR;
const ModuleEnv = can.ModuleEnv;
const Region = base.Region;

/// Where a method call's implementation lives, as far as a source rename can tell.
pub const MethodTarget = union(enum) {
    local: CIR.Pattern.Idx,
    external,
    unresolved,
};

/// Resolves a receiver method call to the binding that implements it.
pub const ResolveMethod = *const fn (env: *ModuleEnv, receiver: CIR.Expr.Idx, method_name: base.Ident.Idx) MethodTarget;

/// A renameable binding's source name and the region where it is declared.
pub const Binding = struct {
    name: []const u8,
    region: Region,
    associated: bool,
};

/// One written occurrence of a binding's name in the document source.
pub const Occurrence = struct {
    region: Region,
    /// The binding named here. A name every alternative of a match branch binds
    /// is one binding, known by the pattern the first alternative binds it with.
    pattern: CIR.Pattern.Idx,
    declaration: bool,
    /// Whether the name is also a record field's: `{ age }` is `{ age: age }`
    /// in an expression and in a pattern alike. The field keeps its name when
    /// the binding gets a new one.
    shorthand: bool,

    fn lessThan(_: void, a: Occurrence, b: Occurrence) bool {
        if (a.region.start.offset != b.region.start.offset) return a.region.start.offset < b.region.start.offset;
        if (a.region.end.offset != b.region.end.offset) return a.region.end.offset < b.region.end.offset;
        if (a.pattern != b.pattern) return @backingInt(a.pattern) < @backingInt(b.pattern);
        return @intFromBool(a.declaration) < @intFromBool(b.declaration);
    }
};

/// An error checking reported in a document: what kind it is and where.
pub const ErrorSite = struct {
    /// The report's title, which outlives the report: titles are literals.
    title: []const u8,
    /// Null for an error that is about the document as a whole.
    region: ?base.RegionInfo,
    /// Whether `region` is in the document, not in the source of another
    /// module the error highlights, such as its platform's.
    in_document: bool,

    /// Append the errors among the `reports` about the document at `path`.
    pub fn appendFromReports(allocator: Allocator, sites: *std.ArrayList(ErrorSite), path: []const u8, reports: []const reporting.Report) Allocator.Error!void {
        for (reports) |*report| {
            if (!report.severity.isError()) continue;
            const location = report.getLocation() orelse {
                try sites.append(allocator, .{ .title = report.title, .region = null, .in_document = false });
                continue;
            };
            try sites.append(allocator, .{
                .title = report.title,
                .region = location.region,
                .in_document = if (location.filename) |filename| std.mem.eql(u8, filename, path) else false,
            });
        }
    }
};

/// What an edited document means compared with the original.
pub const Preservation = enum {
    preserved,
    /// The renamed binding and another one of the new name are confused: a use
    /// of either is now a use of the other.
    captured,
    /// Some other binding is different, or there is a new diagnostic or error.
    changed,
};

/// An immutable checked document's source-level binding occurrences.
pub const Index = struct {
    allocator: Allocator,
    env: *ModuleEnv,
    bindings: collections.DenseMapUnmanaged(CIR.Pattern.Idx, Binding) = .empty,
    occurrences: std.ArrayList(Occurrence) = .empty,
    unresolved_methods: std.ArrayList([]const u8) = .empty,
    /// The `to_inspect` methods inspection renders their types with. It finds
    /// them by name for any value of the type, wherever the value is inspected.
    inspect_overrides: collections.DenseMapUnmanaged(CIR.Pattern.Idx, void) = .empty,
    /// The definitions an app provides to its platform, which finds them by name.
    required_by_platform: collections.DenseMapUnmanaged(CIR.Pattern.Idx, void) = .empty,

    pub fn deinit(self: *Index) void {
        self.bindings.deinit(self.allocator);
        self.occurrences.deinit(self.allocator);
        self.unresolved_methods.deinit(self.allocator);
        self.inspect_overrides.deinit(self.allocator);
        self.required_by_platform.deinit(self.allocator);
    }

    pub fn init(allocator: Allocator, env: *ModuleEnv, resolve_method: ResolveMethod) Allocator.Error!Index {
        var result = Index{ .allocator = allocator, .env = env };
        errdefer result.deinit();

        var parse_env = try ModuleEnv.init(allocator, env.common.source);
        defer parse_env.deinit();
        const ast = try parse.file(allocator, &parse_env.common);
        defer ast.deinit();

        var walk = Walk{ .index = &result, .resolve_method = resolve_method };
        defer walk.read_names.deinit(allocator);
        defer walk.binder_names.deinit(allocator);
        defer walk.associated_names.deinit(allocator);
        defer walk.representatives.deinit(allocator);
        defer walk.branch_binders.deinit(allocator);

        // The parser records which token spells each name. Index them by the
        // complete source span of the checked node, not by identifier text.
        for (ast.store.nodes.field(.tag), 0..) |tag, i| {
            if (tag == .ident) {
                const expr = ast.store.getExpr(@fromBackingInt(@intCast(i))).ident;
                const name = nameRegion(ast, expr.token) orelse continue;
                try walk.read_names.put(allocator, RegionKey.of(ast.tokenizedRegionToRegion(expr.region)), .{ .region = name, .shorthand = false });
            } else if (tag == .record_field) {
                const field = ast.store.getRecordField(@fromBackingInt(@intCast(i)));
                if (field.value != .punned) continue;
                const name = nameRegion(ast, field.name) orelse continue;
                try walk.read_names.put(allocator, RegionKey.of(ast.tokenizedRegionToRegion(field.region)), .{ .region = name, .shorthand = true });
            } else if (tag == .record_field_patt) {
                const field = ast.store.getPatternRecordField(@fromBackingInt(@intCast(i)));
                if (field.value != null) continue;
                const name = nameRegion(ast, field.name orelse continue) orelse continue;
                // `..rest` names no field, so its name is the binding's alone.
                try walk.binder_names.put(allocator, RegionKey.of(ast.tokenizedRegionToRegion(field.region)), .{ .region = name, .shorthand = !field.rest });
            } else if (tag == .as_patt) {
                const as = ast.store.getPattern(@fromBackingInt(@intCast(i))).as;
                const name = nameRegion(ast, as.name) orelse continue;
                try walk.binder_names.put(allocator, RegionKey.of(ast.tokenizedRegionToRegion(as.region)), .{ .region = name, .shorthand = false });
            }
        }

        for (env.method_defs.entries.items()) |entry| {
            const def = env.store.getDef(entry.value.def_idx);
            try walk.associated_names.put(allocator, def.pattern, entry.key.methodIdent());
        }

        var visitor = CirVisitor(Walk).init(&walk, .{
            .visit_pattern_pre = Walk.pattern,
            .visit_stmt_pre = Walk.statement,
            .visit_expr_pre = Walk.expr,
        });
        for (env.store.sliceDefs(env.all_defs)) |def_idx| {
            const def = env.store.getDef(def_idx);
            visitor.walkPattern(&env.store, def.pattern);
            if (walk.oom) |err| return err;
            if (def.annotation) |anno| try walk.annotation(def.pattern, anno);
            visitor.walkExpr(&env.store, def.expr);
            if (walk.oom) |err| return err;
        }
        visitor.walkModule(&env.store, env.all_statements);
        if (walk.oom) |err| return err;
        for (env.store.write_occurrences.items()) |write| {
            try walk.append(write.pattern_idx, .{ .region = write.region(), .shorthand = false }, false);
        }
        try walk.header(ast);
        if (env.module_kind == .app or env.module_kind == .default_app) {
            for (env.store.sliceDefs(env.exports)) |def_idx| {
                try result.required_by_platform.put(allocator, env.store.getDef(def_idx).pattern, {});
            }
        }

        for (env.inspect_override_instances.items()) |instance| {
            try result.inspect_overrides.put(allocator, env.store.getDef(instance.def()).pattern, {});
        }

        std.mem.sort(Occurrence, result.occurrences.items, {}, Occurrence.lessThan);
        var len: usize = 0;
        for (result.occurrences.items) |item| {
            if (len > 0 and std.meta.eql(result.occurrences.items[len - 1], item)) continue;
            result.occurrences.items[len] = item;
            len += 1;
        }
        result.occurrences.shrinkRetainingCapacity(len);
        return result;
    }

    pub fn at(self: *const Index, offset: u32) ?Occurrence {
        for (self.occurrences.items) |item| {
            // Editors also request rename with the caret just after the name.
            if (item.region.start.offset <= offset and offset <= item.region.end.offset) return item;
        }
        return null;
    }

    /// Whether every use of the binding's name is known, and may be edited.
    pub fn complete(self: *const Index, pattern: CIR.Pattern.Idx) bool {
        const binding = self.bindings.get(pattern) orelse return false;
        if (!binding.associated) return true;
        if (self.inspect_overrides.contains(pattern)) return false;
        for (self.unresolved_methods.items) |name| {
            if (std.mem.eql(u8, name, binding.name)) return false;
        }
        return true;
    }

    pub fn ranges(self: *const Index, pattern: CIR.Pattern.Idx, include_declaration: bool) Allocator.Error![]queries.LspRange {
        var result: std.ArrayList(queries.LspRange) = .empty;
        errdefer result.deinit(self.allocator);
        const line_offsets = try position.LineOffsets.init(self.allocator, self.env.common.source);
        defer line_offsets.deinit();
        for (self.occurrences.items) |item| {
            if (item.pattern != pattern or (!include_declaration and item.declaration)) continue;
            if (queries.regionToRangeIn(&line_offsets, item.region)) |range| try result.append(self.allocator, range);
        }
        return result.toOwnedSlice(self.allocator);
    }

    pub fn edit(self: *const Index, pattern: CIR.Pattern.Idx, new_name: []const u8) Allocator.Error!Edit {
        var result = Edit{ .allocator = self.allocator };
        errdefer result.deinit();
        const binding = self.bindings.get(pattern) orelse return result;
        const shorthand_field = try shorthandFieldText(self.allocator, binding.name, new_name);
        defer self.allocator.free(shorthand_field);
        var previous: u32 = 0;
        for (self.occurrences.items) |item| {
            if (item.pattern != pattern) continue;
            try result.text.appendSlice(self.allocator, self.env.common.source[previous..item.region.start.offset]);
            try result.text.appendSlice(self.allocator, if (item.shorthand) shorthand_field else new_name);
            const name_end = std.math.cast(u32, result.text.items.len) orelse return error.OutOfMemory;
            try result.regions.append(self.allocator, .{
                .before = item.region,
                .after_name = Region.from_raw_offsets(name_end - @as(u32, @intCast(new_name.len)), name_end),
            });
            previous = item.region.end.offset;
        }
        try result.text.appendSlice(self.allocator, self.env.common.source[previous..]);
        return result;
    }

    /// What the edit renaming `pattern` did to the document's meaning, given
    /// the `candidate` index of the edited document.
    ///
    /// A successful check is not enough: a captured read can still type-check.
    /// Compare every recorded local occurrence, including unedited ones, by its
    /// declaration's source identity across the edit's exact offset mapping.
    pub fn preservation(
        self: *const Index,
        candidate: *const Index,
        edit_: *const Edit,
        pattern: CIR.Pattern.Idx,
        renamed: CIR.Pattern.Idx,
    ) Preservation {
        if (!self.sameUses(candidate, edit_, pattern, renamed)) return .captured;
        if (self.occurrences.items.len != candidate.occurrences.items.len) return .changed;
        for (self.occurrences.items, candidate.occurrences.items) |before, after| {
            if (before.declaration != after.declaration or !std.meta.eql(edit_.mapRegion(before.region), after.region)) return .changed;
            const old_binding = self.env.store.getPatternRegion(before.pattern);
            const new_binding = candidate.env.store.getPatternRegion(after.pattern);
            if (!std.meta.eql(edit_.mapRegion(old_binding), new_binding)) return .changed;
        }
        // Canonicalization reports duplicate declarations and shadowing even
        // when no read was captured. Existing diagnostics remain permissible,
        // and may go away: renaming a binding is how a shadowing one is fixed.
        if (self.addsDiagnostics(candidate, edit_)) return .changed;
        // Checking also records erroneous source nodes independently of
        // canonicalization diagnostics. An edit must not introduce a rejected
        // dispatch or a type error while leaving the lexical reads unchanged.
        const old_errors = self.env.erroneous_nodes.items();
        var next: usize = 0;
        for (candidate.env.erroneous_nodes.items()) |after| {
            const after_region = candidate.env.store.getRegionAt(@fromBackingInt(after.node_idx));
            while (true) : (next += 1) {
                if (next == old_errors.len) return .changed;
                const before_region = self.env.store.getRegionAt(@fromBackingInt(old_errors[next].node_idx));
                if (std.meta.eql(edit_.mapRegion(before_region), after_region)) break;
            }
            next += 1;
        }
        return .preserved;
    }

    /// Whether `renamed` is used in `candidate` exactly where `pattern` was.
    fn sameUses(self: *const Index, candidate: *const Index, edit_: *const Edit, pattern: CIR.Pattern.Idx, renamed: CIR.Pattern.Idx) bool {
        var next: usize = 0;
        for (self.occurrences.items) |before| {
            if (before.pattern != pattern) continue;
            while (next < candidate.occurrences.items.len and candidate.occurrences.items[next].pattern != renamed) next += 1;
            if (next == candidate.occurrences.items.len) return false;
            if (!std.meta.eql(edit_.mapRegion(before.region), candidate.occurrences.items[next].region)) return false;
            next += 1;
        }
        for (candidate.occurrences.items[next..]) |after| {
            if (after.pattern == renamed) return false;
        }
        return true;
    }

    /// Whether `candidate` has a canonicalization diagnostic this document does
    /// not. Both list theirs in the same order. The warning that a name's `$`
    /// does not match how it is declared is about the spelling the author
    /// chose, so gaining it changes nothing.
    fn addsDiagnostics(self: *const Index, candidate: *const Index, edit_: *const Edit) bool {
        var old: DiagnosticSites = .{ .env = self.env };
        var new: DiagnosticSites = .{ .env = candidate.env };
        while (new.next()) |after| {
            while (true) {
                const before = old.next() orelse return true;
                if (before.tag == after.tag and std.meta.eql(edit_.mapRegion(before.region), after.region)) break;
            }
        }
        return false;
    }

    const DiagnosticSites = struct {
        env: *ModuleEnv,
        index: usize = 0,

        const Site = struct { tag: std.meta.Tag(CIR.Diagnostic), region: Region };

        fn next(self: *DiagnosticSites) ?Site {
            const diagnostics = self.env.store.sliceDiagnostics(self.env.diagnostics);
            while (self.index < diagnostics.len) {
                const idx = diagnostics[self.index];
                self.index += 1;
                const tag = std.meta.activeTag(self.env.store.getDiagnostic(idx));
                if (tag == .binding_name_does_not_match_mutability) continue;
                return .{ .tag = tag, .region = self.env.store.getRegionAt(ModuleEnv.nodeIdxFrom(idx)) };
            }
            return null;
        }
    };

    /// Whether the edited document has an error the original did not. Checking
    /// finds some errors, such as a missing method, that no source node records.
    pub fn addsErrors(self: *const Index, candidate: *const Index, edit_: *const Edit, before: []const ErrorSite, after: []const ErrorSite) Allocator.Error!bool {
        const old = try sortedErrors(self.allocator, self.env.common.source, before, edit_);
        defer self.allocator.free(old);
        const new = try sortedErrors(self.allocator, candidate.env.common.source, after, null);
        defer self.allocator.free(new);
        var next: usize = 0;
        for (new) |err| {
            while (next < old.len and LocatedError.order(old[next], err) == .lt) next += 1;
            if (next == old.len or LocatedError.order(old[next], err) != .eq) return true;
            next += 1;
        }
        return false;
    }

    const LocatedError = struct {
        in_document: bool,
        /// Byte offsets in the document, or a line and a column elsewhere.
        start: [2]u32,
        end: [2]u32,
        title: []const u8,

        fn order(a: LocatedError, b: LocatedError) std.math.Order {
            return std.math.order(@intFromBool(a.in_document), @intFromBool(b.in_document))
                .differ() orelse std.mem.order(u32, &a.start, &b.start)
                .differ() orelse std.mem.order(u32, &a.end, &b.end)
                .differ() orelse std.mem.order(u8, a.title, b.title);
        }

        fn lessThan(_: void, a: LocatedError, b: LocatedError) bool {
            return order(a, b) == .lt;
        }
    };

    /// `errors` in a fixed order, those in the document moved to where `edit_`
    /// puts them.
    fn sortedErrors(allocator: Allocator, source: []const u8, errors: []const ErrorSite, edit_: ?*const Edit) Allocator.Error![]LocatedError {
        var line_starts = try base.RegionInfo.findLineStarts(allocator, source);
        defer line_starts.deinit(allocator);
        const lines = line_starts.items();
        const result = try allocator.alloc(LocatedError, errors.len);
        for (errors, result) |err, *located| {
            located.* = .{ .in_document = err.in_document, .start = .{ 0, 0 }, .end = .{ 0, 0 }, .title = err.title };
            const info = err.region orelse continue;
            if (!err.in_document) {
                located.start = .{ info.start_line_idx, info.start_col_idx };
                located.end = .{ info.end_line_idx, info.end_col_idx };
                continue;
            }
            // Report positions count lines and columns from 1.
            var region = Region.from_raw_offsets(
                lines[info.start_line_idx - 1] + info.start_col_idx - 1,
                lines[info.end_line_idx - 1] + info.end_col_idx - 1,
            );
            if (edit_) |change| region = change.mapRegion(region);
            located.start = .{ 0, region.start.offset };
            located.end = .{ 0, region.end.offset };
        }
        std.mem.sort(LocatedError, result, {}, LocatedError.lessThan);
        return result;
    }
};

/// What a shorthand record field becomes when the binding it names is renamed:
/// the field keeps its own name. Renaming a binding to the name it already has
/// leaves the shorthand as it is. Caller owns the result.
pub fn shorthandFieldText(allocator: Allocator, old_name: []const u8, new_name: []const u8) Allocator.Error![]u8 {
    if (std.mem.eql(u8, old_name, new_name)) return allocator.dupe(u8, new_name);
    return std.fmt.allocPrint(allocator, "{s}: {s}", .{ old_name, new_name });
}

/// Source edits and their monotone mapping from old to new byte boundaries.
pub const Edit = struct {
    allocator: Allocator,
    /// Each edited name in source order, and where its new spelling is.
    regions: std.ArrayList(struct { before: Region, after_name: Region }) = .empty,
    text: std.ArrayList(u8) = .empty,

    pub fn deinit(self: *Edit) void {
        self.regions.deinit(self.allocator);
        self.text.deinit(self.allocator);
    }

    /// How many edited names end at or before `offset`.
    fn editsBefore(self: *const Edit, offset: u32) usize {
        var low: usize = 0;
        var high = self.regions.items.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (self.regions.items[mid].before.end.offset <= offset) low = mid + 1 else high = mid;
        }
        return low;
    }

    fn mapOffset(self: *const Edit, offset: u32) u32 {
        const count = self.editsBefore(offset);
        if (count == 0) return offset;
        const change = self.regions.items[count - 1];
        return change.after_name.end.offset + (offset - change.before.end.offset);
    }

    /// Where the source at `region` is after the edit. An edited name maps to
    /// its new spelling, without the field name a shorthand field keeps.
    pub fn mapRegion(self: *const Edit, region: Region) Region {
        const next = self.editsBefore(region.start.offset);
        if (next < self.regions.items.len) {
            const change = self.regions.items[next];
            if (std.meta.eql(change.before, region)) return change.after_name;
        }
        return Region.from_raw_offsets(self.mapOffset(region.start.offset), self.mapOffset(region.end.offset));
    }
};

const RegionKey = struct {
    start: u32,
    end: u32,

    fn of(region: Region) RegionKey {
        return .{ .start = region.start.offset, .end = region.end.offset };
    }
};

/// Where the source spells the name a checked node reads or binds.
const WrittenName = struct {
    region: Region,
    /// Whether the name is also a record field's. See `Occurrence.shorthand`.
    shorthand: bool,
};

/// The identifier a token spells, without a leading dot.
fn nameRegion(ast: *const parse.AST, token: parse.tokenize.Token.Idx) ?Region {
    const ident = ast.tokens.resolveIdentifier(token) orelse return null;
    const end = ast.tokens.resolve(token).end.offset;
    return Region.from_raw_offsets(end - @as(u32, @intCast(ast.env.getIdent(ident).len)), end);
}

const Walk = struct {
    index: *Index,
    resolve_method: ResolveMethod,
    /// The names read by expressions, by the region of the whole expression.
    read_names: std.AutoHashMapUnmanaged(RegionKey, WrittenName) = .{},
    /// The names of binders whose pattern spans more than a plain name, by the
    /// region of the whole pattern.
    binder_names: std.AutoHashMapUnmanaged(RegionKey, WrittenName) = .{},
    /// For each binder of a later alternative in a match branch, the binder of
    /// the same name in the first alternative, which the branch body reads.
    representatives: collections.DenseMapUnmanaged(CIR.Pattern.Idx, CIR.Pattern.Idx) = .empty,
    /// The first alternative's binders by name, for the branch being recorded.
    branch_binders: std.AutoHashMapUnmanaged(base.Ident.Idx, CIR.Pattern.Idx) = .{},
    associated_names: collections.DenseMapUnmanaged(CIR.Pattern.Idx, base.Ident.Idx) = .empty,
    oom: ?Allocator.Error = null,

    fn append(self: *Walk, pattern_idx: CIR.Pattern.Idx, name: WrittenName, declaration: bool) Allocator.Error!void {
        try self.index.occurrences.append(self.index.allocator, .{
            .pattern = self.representatives.get(pattern_idx) orelse pattern_idx,
            .region = name.region,
            .declaration = declaration,
            .shorthand = name.shorthand,
        });
    }

    fn bind(self: *Walk, pattern_idx: CIR.Pattern.Idx, written: WrittenName) Allocator.Error!void {
        const region = written.region;
        const env = self.index.env;
        const ident = self.associated_names.get(pattern_idx) orelse
            module_lookup.extractIdentFromPattern(&env.store, pattern_idx) orelse return;
        const name = env.common.idents.getText(ident);
        if (region.end.offset > env.common.source.len or region.start.offset > region.end.offset) return;
        if (!std.mem.eql(u8, env.getSource(region), name)) return;
        if (!self.representatives.contains(pattern_idx)) try self.index.bindings.put(self.index.allocator, pattern_idx, .{
            .name = name,
            .region = region,
            .associated = self.associated_names.contains(pattern_idx),
        });
        try self.append(pattern_idx, written, true);
    }

    fn annotation(self: *Walk, pattern_idx: CIR.Pattern.Idx, anno: CIR.Annotation.Idx) Allocator.Error!void {
        const region = self.index.env.store.getAnnotation(anno).name_region orelse return;
        const name = WrittenName{ .region = region, .shorthand = false };
        if (!self.index.bindings.contains(pattern_idx)) try self.bind(pattern_idx, name);
        try self.append(pattern_idx, name, true);
    }

    /// Records the module's own definitions its header names.
    fn header(self: *Walk, ast: *const parse.AST) Allocator.Error!void {
        const env = self.index.env;
        switch (ast.store.getHeader(ast.store.getFile().header)) {
            .app => |app| try self.exposedValues(ast, app.provides),
            inline .module, .package, .hosted => |exposing| try self.exposedValues(ast, exposing.exposes),
            .platform => |platform| {
                try self.exposedValues(ast, platform.exposes);
                // Canonicalization records one entry per name, in source order.
                const entries = env.provides_entries.items();
                var next: usize = 0;
                for (ast.store.symbolMapEntrySlice(platform.provides)) |entry_idx| {
                    const name = nameRegion(ast, ast.store.getSymbolMapEntry(entry_idx).func) orelse continue;
                    const def = entries[next].local_def;
                    next += 1;
                    try self.append(env.store.getDef(def orelse continue).pattern, .{ .region = name, .shorthand = false }, false);
                }
            },
            .type_module, .default_app, .malformed => {},
        }
    }

    fn exposedValues(self: *Walk, ast: *const parse.AST, exposes: parse.AST.Collection.Idx) Allocator.Error!void {
        const env = self.index.env;
        const items = ast.store.getCollection(exposes);
        for (ast.store.exposedItemSlice(.{ .span = items.span })) |item_idx| {
            const item = ast.store.getExposedItem(item_idx);
            if (item != .lower_ident) continue;
            const token = item.lower_ident.ident;
            const name = nameRegion(ast, token) orelse continue;
            const ident = env.common.findIdent(ast.env.getIdent(ast.tokens.resolveIdentifier(token) orelse continue)) orelse continue;
            const node = env.getExposedValueNodeIndexById(ident) orelse continue;
            // A destructured name is exposed as its binder, any other as its
            // definition.
            const pattern_idx: CIR.Pattern.Idx = if (env.store.isDefNode(node))
                env.store.getDef(@fromBackingInt(@intCast(node))).pattern
            else
                @fromBackingInt(@intCast(node));
            try self.append(pattern_idx, .{ .region = name, .shorthand = false }, false);
        }
    }

    /// Ties the binders of a branch's later alternatives to the first one's,
    /// which are the bindings the guard and the body read.
    fn matchBranches(self: *Walk, branches: CIR.Expr.Match.Branch.Span) Allocator.Error!void {
        const store = &self.index.env.store;
        for (store.sliceMatchBranches(branches)) |branch_idx| {
            const alternatives = store.sliceMatchBranchPatterns(store.getMatchBranch(branch_idx).patterns);
            if (alternatives.len < 2) continue;
            self.branch_binders.clearRetainingCapacity();
            for (alternatives, 0..) |alternative_idx, i| {
                var binders = AlternativeBinders{ .walk = self, .representative = i == 0 };
                var visitor = CirVisitor(AlternativeBinders).init(&binders, .{ .visit_pattern_pre = AlternativeBinders.pattern });
                visitor.walkPattern(store, store.getMatchBranchPattern(alternative_idx).pattern);
                if (binders.oom) |err| return err;
            }
        }
    }

    const AlternativeBinders = struct {
        walk: *Walk,
        representative: bool,
        oom: ?Allocator.Error = null,

        fn pattern(self: *AlternativeBinders, idx: CIR.Pattern.Idx, _: CIR.Pattern) VisitAction {
            self.record(idx) catch |err| {
                self.oom = err;
                return .stop;
            };
            return .continue_traversal;
        }

        fn record(self: *AlternativeBinders, idx: CIR.Pattern.Idx) Allocator.Error!void {
            const walk = self.walk;
            const ident = module_lookup.extractIdentFromPattern(&walk.index.env.store, idx) orelse return;
            if (self.representative) {
                try walk.branch_binders.put(walk.index.allocator, ident, idx);
            } else if (walk.branch_binders.get(ident)) |representative| {
                try walk.representatives.put(walk.index.allocator, idx, representative);
            }
        }
    };

    fn pattern(self: *Walk, idx: CIR.Pattern.Idx, patt: CIR.Pattern) VisitAction {
        if (patt == .assign or patt == .var_assign or patt == .as) {
            const region = self.index.env.store.getPatternRegion(idx);
            const name = self.binder_names.get(RegionKey.of(region)) orelse WrittenName{ .region = region, .shorthand = false };
            self.bind(idx, name) catch |err| {
                self.oom = err;
                return .stop;
            };
        }
        return .continue_traversal;
    }

    fn statement(self: *Walk, _: CIR.Statement.Idx, stmt: CIR.Statement) VisitAction {
        const pattern_idx = module_lookup.getDeclarationPattern(stmt) orelse return .continue_traversal;
        const anno = switch (stmt) {
            .s_decl => |decl| decl.anno,
            .s_var => |decl| decl.anno,
            .s_var_uninitialized => |decl| decl.anno,
            .s_reassign,
            .s_crash,
            .s_dbg,
            .s_expr,
            .s_expect,
            .s_for,
            .s_while,
            .s_infinite_loop,
            .s_breakable_loop,
            .s_break,
            .s_continue,
            .s_return,
            .s_import,
            .s_alias_decl,
            .s_nominal_decl,
            .s_where_alias_decl,
            .s_type_anno,
            .s_type_var_alias,
            .s_runtime_error,
            => null,
        };
        if (anno) |idx| self.annotation(pattern_idx, idx) catch |err| {
            self.oom = err;
            return .stop;
        };
        return .continue_traversal;
    }

    fn expr(self: *Walk, idx: CIR.Expr.Idx, value: CIR.Expr) VisitAction {
        self.recordExpr(idx, value) catch |err| {
            self.oom = err;
            return .stop;
        };
        return .continue_traversal;
    }

    fn recordExpr(self: *Walk, idx: CIR.Expr.Idx, value: CIR.Expr) Allocator.Error!void {
        const env = self.index.env;
        switch (value) {
            .e_lookup_local => |lookup| {
                const name = self.read_names.get(RegionKey.of(env.store.getExprRegion(idx))) orelse return;
                try self.append(lookup.pattern_idx, name, false);
            },
            .e_lookup_associated_resolved => |lookup| {
                if (lookup.module_identity != env.selfModuleIdentity()) return;
                const name = self.read_names.get(RegionKey.of(env.store.getExprRegion(idx))) orelse return;
                try self.append(env.store.getDef(lookup.target_def_idx).pattern, name, false);
            },
            .e_match => |match| try self.matchBranches(match.branches),
            .e_method_call => |call| try self.methodCall(call.method_name, call.method_name_region, call.receiver),
            .e_dispatch_call => |call| try self.methodCall(call.method_name, call.method_name_region, call.receiver),
            .e_type_method_call => |call| try self.methodCall(call.method_name, call.method_name_region, null),
            .e_type_dispatch_call => |call| try self.methodCall(call.method_name, call.method_name_region, null),
            .e_method_eq, .e_structural_eq => try self.index.unresolved_methods.append(self.index.allocator, env.getIdent(env.idents.is_eq)),
            .e_structural_hash => try self.index.unresolved_methods.append(self.index.allocator, env.getIdent(env.idents.to_hash)),
            .e_interpolation => try self.index.unresolved_methods.append(self.index.allocator, env.getIdent(env.idents.from_interpolation)),
            .e_num,
            .e_frac_f32,
            .e_frac_f64,
            .e_dec,
            .e_dec_small,
            .e_num_from_numeral,
            .e_typed_int,
            .e_typed_frac,
            .e_typed_num_from_numeral,
            .e_str_segment,
            .e_str,
            .e_bytes_literal,
            .e_lookup_external,
            .e_deferred_import_ref,
            .e_lookup_associated_local,
            .e_lookup_associated,
            .e_lookup_required,
            .e_list,
            .e_empty_list,
            .e_tuple,
            .e_if,
            .e_call,
            .e_record,
            .e_empty_record,
            .e_block,
            .e_tag,
            .e_nominal,
            .e_nominal_external,
            .e_zero_argument_tag,
            .e_closure,
            .e_lambda,
            .e_binop,
            .e_unary_minus,
            .e_field_access,
            .e_tuple_access,
            .e_runtime_error,
            .e_crash,
            .e_dbg,
            .e_expect_err,
            .e_expect,
            .e_ellipsis,
            .e_anno_only,
            .e_derived_method,
            .e_return,
            .e_break,
            .e_continue,
            .e_for,
            .e_hosted_lambda,
            .e_run_low_level,
            => {},
        }
    }

    fn methodCall(self: *Walk, method_name: base.Ident.Idx, method_name_region: Region, receiver: ?CIR.Expr.Idx) Allocator.Error!void {
        const env = self.index.env;
        const name = env.common.idents.getText(method_name);
        // Operators and other desugarings have no replaceable method
        // token. Changing their implementation's name cannot rewrite
        // the surface syntax as a name-for-name edit.
        if (!std.mem.eql(u8, env.getSource(method_name_region), name)) {
            try self.index.unresolved_methods.append(self.index.allocator, name);
            return;
        }
        const target: MethodTarget = if (receiver) |receiver_idx| self.resolve_method(env, receiver_idx, method_name) else .unresolved;
        switch (target) {
            .local => |patt| try self.append(patt, .{ .region = method_name_region, .shorthand = false }, false),
            .external => {},
            .unresolved => try self.index.unresolved_methods.append(self.index.allocator, name),
        }
    }
};
