//! TODO
const std = @import("std");
const Allocator = std.mem.Allocator;
const base = @import("base");
const can = @import("can");
const types_mod = @import("types");

const unify_mod = @import("../unify.zig");
const problem_mod = @import("../problem.zig");
const occurs = @import("../occurs.zig");
const snapshot_mod = @import("../snapshot.zig");

const Ident = base.Ident;

const ModuleEnv = can.ModuleEnv;

const Scratch = unify_mod.Scratch;
const Result = unify_mod.Result;

const TypeIdent = types_mod.TypeIdent;
const Var = types_mod.Var;
const Flex = types_mod.Flex;
const Rigid = types_mod.Rigid;
const Content = types_mod.Content;
const Tuple = types_mod.Tuple;
const Record = types_mod.Record;
const RecordField = types_mod.RecordField;
const TagUnion = types_mod.TagUnion;
const Tag = types_mod.Tag;
const Desc = types_mod.Descriptor;
const Slot = types_mod.Slot;

const UnifyTestError = Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult, VarNotRoot };

/// A lightweight test harness used in unification and type inference tests.
///
/// `TestEnv` bundles together the following components:
/// * a module env for holding things like idents
/// * a type store for registering and resolving types
/// * a reusable `Scratch` buffer for managing field partitions and temporary variables
///
/// This is intended to simplify unit test setup, particularly for unifying records,
/// functions, aliases, and other structured types.
const TestEnv = struct {
    const Self = @This();

    module_env: *ModuleEnv,
    snapshots: snapshot_mod.Store,
    problems: problem_mod.Store,
    type_writer: types_mod.TypeWriter,
    scratch: Scratch,
    occurs_scratch: occurs.Scratch,
    /// Per-name declaration statements minted by `mkNominalTypeWithOpacity`,
    /// so repeated helper calls for one name share one declaration identity.
    nominal_decl_statements: std.AutoHashMapUnmanaged(Ident.Idx, u32),
    next_nominal_decl_statement: u32,

    /// Init everything needed to test unify
    /// This includes allocating module_env on the heap
    ///
    /// TODO: Is heap allocation unideal here? If we want to optimize tests, we
    /// could pull module_env's initialization out of here, but this results in
    /// slight more verbose setup for each test
    fn init(gpa: std.mem.Allocator) std.mem.Allocator.Error!Self {
        const module_env = try gpa.create(ModuleEnv);
        module_env.* = try ModuleEnv.init(gpa, try gpa.dupe(u8, ""));
        try module_env.initCIRFields("Test");
        try module_env.ensureContentIdentity(&.{});
        return .{
            .module_env = module_env,
            .snapshots = try snapshot_mod.Store.initCapacity(gpa, 16),
            .problems = try problem_mod.Store.initCapacity(gpa, 16),
            .type_writer = try types_mod.TypeWriter.initFromParts(gpa, &module_env.types, module_env.getIdentStore(), null),
            .scratch = try Scratch.init(module_env.gpa),
            .occurs_scratch = try occurs.Scratch.init(module_env.gpa),
            .nominal_decl_statements = .empty,
            .next_nominal_decl_statement = 0,
        };
    }

    /// Deinit the test env, including deallocing the module_env from the heap
    fn deinit(self: *Self) void {
        const gpa = self.module_env.gpa;
        self.nominal_decl_statements.deinit(gpa);
        self.snapshots.deinit();
        self.problems.deinit();
        self.type_writer.deinit();
        self.scratch.deinit();
        self.occurs_scratch.deinit();
        self.module_env.deinit();
        gpa.destroy(self.module_env);
    }

    /// Helper function to call unify with args from TestEnv
    fn unify(self: *Self, a: Var, b: Var) std.mem.Allocator.Error!Result {
        const env = unify_mod.Env{
            .ident_store = self.module_env.getIdentStoreConst(),
            .self_module_identity = self.module_env.selfModuleIdentity(),
            .types = &self.module_env.types,
            .problems = &self.problems,
            .snapshots = &self.snapshots,
            .type_writer = &self.type_writer,
            .unify_scratch = &self.scratch,
            .occurs_scratch = &self.occurs_scratch,
        };
        return try unify_mod.unify(&env, a, b, &.{ .actual_region = base.Region.zero() }, .mismatch);
    }

    fn unifyWithOptions(self: *Self, a: Var, b: Var, opts: unify_mod.Options) std.mem.Allocator.Error!Result {
        return self.unifyRepeatedLabelRows(a, b, opts, .mismatch);
    }

    fn unifyRepeatedLabelRows(self: *Self, a: Var, b: Var, opts: unify_mod.Options, repeated_label_rows: unify_mod.RepeatedLabelRows) std.mem.Allocator.Error!Result {
        const env = unify_mod.Env{
            .ident_store = self.module_env.getIdentStoreConst(),
            .self_module_identity = self.module_env.selfModuleIdentity(),
            .types = &self.module_env.types,
            .problems = &self.problems,
            .snapshots = &self.snapshots,
            .type_writer = &self.type_writer,
            .unify_scratch = &self.scratch,
            .occurs_scratch = &self.occurs_scratch,
        };
        var region_opts = opts;
        region_opts.actual_region = base.Region.zero();
        return try unify_mod.unify(&env, a, b, &region_opts, repeated_label_rows);
    }

    /// Helper to call the write-no-report unify variant from TestEnv.
    fn unifyWriteNoReport(self: *Self, a: Var, b: Var) std.mem.Allocator.Error!Result {
        const env = unify_mod.Env{
            .ident_store = self.module_env.getIdentStoreConst(),
            .self_module_identity = self.module_env.selfModuleIdentity(),
            .types = &self.module_env.types,
            .problems = &self.problems,
            .snapshots = &self.snapshots,
            .type_writer = &self.type_writer,
            .unify_scratch = &self.scratch,
            .occurs_scratch = &self.occurs_scratch,
        };
        return try unify_mod.unify(&env, a, b, &.{ .on_mismatch = .write_no_report }, .mismatch);
    }

    fn unifyExact(self: *Self, a: Var, b: Var) std.mem.Allocator.Error!Result {
        const env = unify_mod.Env{
            .ident_store = self.module_env.getIdentStoreConst(),
            .self_module_identity = self.module_env.selfModuleIdentity(),
            .types = &self.module_env.types,
            .problems = &self.problems,
            .snapshots = &self.snapshots,
            .type_writer = &self.type_writer,
            .unify_scratch = &self.scratch,
            .occurs_scratch = &self.occurs_scratch,
        };
        return try unify_mod.unify(&env, a, b, &.{
            .on_mismatch = .write_no_report,
            .row_width_relation = .exact,
        }, .mismatch);
    }

    const Error = error{ VarIsNotRoot, IsNotRecord, IsNotTagUnion };

    /// Get a desc from a root var
    fn getDescForRootVar(self: *Self, var_: Var) error{VarIsNotRoot}!Desc {
        switch (self.module_env.types.getSlot(var_)) {
            .root => |desc_idx| return self.module_env.types.getDesc(desc_idx),
            .redirect => return error.VarIsNotRoot,
        }
    }

    /// Unwrap a record or throw
    fn getRecordOrErr(desc: Desc) error{IsNotRecord}!Record {
        return desc.content.unwrapRecord() orelse error.IsNotRecord;
    }

    /// Unwrap a record or throw
    fn getTagUnionOrErr(desc: Desc) error{IsNotTagUnion}!TagUnion {
        return desc.content.unwrapTagUnion() orelse error.IsNotTagUnion;
    }

    fn mkTypeIdent(self: *Self, name: []const u8) std.mem.Allocator.Error!TypeIdent {
        const ident_idx = try self.module_env.getIdentStore().insert(self.module_env.gpa, Ident.for_text(name));
        return TypeIdent{ .ident_idx = ident_idx };
    }

    // helpers - rigid var //

    fn mkRigidVar(self: *Self, name: []const u8) std.mem.Allocator.Error!Content {
        const ident_idx = try self.module_env.getIdentStore().insert(self.module_env.gpa, Ident.for_text(name));
        return Self.mkRigidVarFromIdent(ident_idx);
    }

    fn mkRigidVarFromIdent(ident_idx: Ident.Idx) Content {
        return .{ .rigid = Rigid.init(ident_idx) };
    }

    // helpers - alias //

    fn mkAlias(self: *Self, name: []const u8, backing_var: Var, args: []const Var) std.mem.Allocator.Error!Content {
        const module_identity = try self.module_env.internModuleIdentity(&(@as([32]u8, @splat(0x22))), Ident.Idx.NONE);
        return try self.module_env.types.mkAlias(try self.mkTypeIdent(name), backing_var, args, module_identity);
    }

    // helpers - structure - tuple //

    fn mkTuple(self: *Self, slice: []const Var) std.mem.Allocator.Error!Content {
        const elems_range = try self.module_env.types.appendVars(slice);
        return Content{ .structure = .{ .tuple = .{ .elems = elems_range } } };
    }

    // helpers - nominal type //

    /// Make a nominal application AND (once per name) register its
    /// declaration in the store's declaration table, exactly as the checker
    /// does for local declarations. The test's arg vars double as the
    /// declaration's formals: opening seeds an identity substitution, and
    /// since test vars are not generalized the open yields the very backing
    /// graph the test built—preserving pre-#9983 test semantics where the
    /// backing was embedded in the application.
    fn mkNominalTypeWithOpacity(self: *Self, name: []const u8, backing_var: Var, args: []const Var, is_opaque: bool) std.mem.Allocator.Error!Content {
        const ident = try self.mkTypeIdent(name);

        const gop = try self.nominal_decl_statements.getOrPut(self.module_env.gpa, ident.ident_idx);
        if (!gop.found_existing) {
            self.next_nominal_decl_statement += 1;
            gop.value_ptr.* = self.next_nominal_decl_statement;
            _ = try self.module_env.types.registerNominalDecl(.{
                .ident = ident,
                .origin_module = self.module_env.selfModuleIdentity(),
                .source = try types_mod.NominalType.Source.initChecked(
                    try types_mod.SourceDecl.fromStatementChecked(gop.value_ptr.*),
                    is_opaque,
                    false,
                ),
                .formals = try self.module_env.types.appendVars(args),
                .backing = backing_var,
                .flags = .{ .valid = true },
            });
        }

        return try self.module_env.types.mkNominalWithSourceDecl(
            ident,
            args,
            self.module_env.selfModuleIdentity(), // Use this module's identity for proper canLiftInner check
            gop.value_ptr.*,
            is_opaque,
        );
    }

    fn mkNominalType(self: *Self, name: []const u8, backing_var: Var, args: []const Var) std.mem.Allocator.Error!Content {
        return try self.mkNominalTypeWithOpacity(name, backing_var, args, false);
    }

    fn mkOpaqueType(self: *Self, name: []const u8, backing_var: Var, args: []const Var) std.mem.Allocator.Error!Content {
        return try self.mkNominalTypeWithOpacity(name, backing_var, args, true);
    }

    fn mkBox(self: *Self, elem_var: Var) std.mem.Allocator.Error!Content {
        return try self.mkNominalType("Box", elem_var, &[_]Var{elem_var});
    }

    // helpers - structure - func //

    fn mkFuncPure(self: *Self, args: []const Var, ret: Var) std.mem.Allocator.Error!Content {
        return try self.module_env.types.mkFuncPure(args, ret);
    }

    fn mkFuncEffectful(self: *Self, args: []const Var, ret: Var) std.mem.Allocator.Error!Content {
        return try self.module_env.types.mkFuncEffectful(args, ret);
    }

    fn mkFuncUnbound(self: *Self, args: []const Var, ret: Var) std.mem.Allocator.Error!Content {
        return try self.module_env.types.mkFuncUnbound(args, ret);
    }

    // helpers - structure - records //

    fn mkRecordField(self: *Self, name: []const u8, var_: Var) std.mem.Allocator.Error!RecordField {
        const ident_idx = try self.module_env.getIdentStore().insert(self.module_env.gpa, Ident.for_text(name));
        return Self.mkRecordFieldFromIdent(ident_idx, var_);
    }

    fn mkRecordFieldFromIdent(ident_idx: Ident.Idx, var_: Var) RecordField {
        return RecordField{ .name = ident_idx, .presence = .required(var_) };
    }

    /// A field whose presence is still undetermined: `presence_var` is a
    /// presence-sort variable (flex, or resolved to a `field_presence` fact) and
    /// `type_var` is the field's type on the second axis.
    fn mkUnknownRecordField(self: *Self, name: []const u8, presence_var: Var, type_var: Var) std.mem.Allocator.Error!RecordField {
        const ident_idx = try self.module_env.getIdentStore().insert(self.module_env.gpa, Ident.for_text(name));
        return RecordField{ .name = ident_idx, .presence = .unknown(presence_var, type_var) };
    }

    const RecordInfo = struct { record: Record, content: Content };

    fn mkRecord(self: *Self, fields: []const RecordField, ext_var: Var) std.mem.Allocator.Error!RecordInfo {
        const fields_range = try self.module_env.types.appendRecordFields(fields);
        const record = Record{ .fields = fields_range, .ext = ext_var };
        return .{ .content = Content{ .structure = .{ .record = record } }, .record = record };
    }

    fn mkRecordOpen(self: *Self, fields: []const RecordField) std.mem.Allocator.Error!RecordInfo {
        const ext_var = try self.module_env.types.freshFromContent(.{ .flex = Flex.init() });
        return self.mkRecord(fields, ext_var);
    }

    fn mkRecordClosed(self: *Self, fields: []const RecordField) std.mem.Allocator.Error!RecordInfo {
        const ext_var = try self.module_env.types.freshFromContent(.{ .structure = .empty_record });
        return self.mkRecord(fields, ext_var);
    }

    /// Build two closed records that each hold a single (same-named) field and
    /// unify them, exercising the shared-field presence path. On success `a`
    /// redirects to `b`, so callers inspect `b`.
    const OneFieldUnify = struct { a: Var, b: Var, result: Result };
    fn unifyOneFieldRecords(self: *Self, a_field: RecordField, b_field: RecordField) std.mem.Allocator.Error!OneFieldUnify {
        const a = try self.module_env.types.freshFromContent((try self.mkRecordClosed(&[_]RecordField{a_field})).content);
        const b = try self.module_env.types.freshFromContent((try self.mkRecordClosed(&[_]RecordField{b_field})).content);
        const result = try self.unify(a, b);
        return .{ .a = a, .b = b, .result = result };
    }

    /// Resolve a record var and return its single field's presence.
    fn onlyFieldPresence(self: *Self, record_var: Var) error{ VarIsNotRoot, IsNotRecord, TestExpectedEqual }!RecordField.Presence {
        const rec = try TestEnv.getRecordOrErr(try self.getDescForRootVar(record_var));
        const fields = self.module_env.types.getRecordFieldsSlice(rec.fields);
        try std.testing.expectEqual(@as(usize, 1), fields.len);
        return fields.items(.presence)[0];
    }

    // helpers - structure - tag union //

    const TagUnionInfo = struct { tag_union: TagUnion, content: Content };

    fn mkTag(self: *Self, name: []const u8, args: []const Var) std.mem.Allocator.Error!Tag {
        const ident_idx = try self.module_env.getIdentStore().insert(self.module_env.gpa, Ident.for_text(name));
        return Tag{ .name = ident_idx, .args = try self.module_env.types.appendVars(args) };
    }

    fn mkTagUnion(self: *Self, tags: []const Tag, ext_var: Var) std.mem.Allocator.Error!TagUnionInfo {
        const tags_range = try self.module_env.types.appendTags(tags);
        const tag_union = TagUnion{ .tags = tags_range, .ext = ext_var };
        return .{ .content = Content{ .structure = .{ .tag_union = tag_union } }, .tag_union = tag_union };
    }

    fn mkTagUnionOpen(self: *Self, tags: []const Tag) std.mem.Allocator.Error!TagUnionInfo {
        const ext_var = try self.module_env.types.freshFromContent(.{ .flex = Flex.init() });
        return self.mkTagUnion(tags, ext_var);
    }

    fn mkTagUnionClosed(self: *Self, tags: []const Tag) std.mem.Allocator.Error!TagUnionInfo {
        const ext_var = try self.module_env.types.freshFromContent(.{ .structure = .empty_tag_union });
        return self.mkTagUnion(tags, ext_var);
    }
};

// unification - flex_vars //

test "unify - row extensions preserve either merged equivalence class" {
    for ([_]bool{ false, true }) |reverse| {
        for ([_]bool{ false, true }) |is_record| {
            var env = try TestEnv.init(std.testing.allocator);
            defer env.deinit();
            const store = &env.module_env.types;
            const tail = try store.fresh();
            const content = if (is_record)
                (try env.mkRecord(&.{}, tail)).content
            else
                (try env.mkTagUnion(&.{try env.mkTag("Oops", &.{})}, tail)).content;
            const row = try store.freshFromContent(content);
            try std.testing.expectEqual(.unified, if (reverse) try env.unify(row, tail) else try env.unify(tail, row));
            try std.testing.expectEqual(.valid, try occurs.occurs(store, &env.occurs_scratch, row));
            const merged = store.resolveVar(row).desc.content.structure;
            const ext = if (is_record) merged.record.ext else merged.tag_union.ext;
            try std.testing.expect(store.resolveVar(ext).desc_idx != store.resolveVar(row).desc_idx);
            try std.testing.expectEqual(.flex, std.meta.activeTag(store.resolveVar(ext).desc.content));
            if (!is_record) try std.testing.expectEqual(@as(u32, 1), merged.tag_union.tags.len());
        }
    }
}

// unification - ranks of created rows //

const old_rank = types_mod.Rank.outermost;
const young_rank = types_mod.Rank.outermost.next();

fn rankOf(env: *TestEnv, var_: Var) types_mod.Rank {
    return env.module_env.types.resolveVar(var_).desc.rank;
}

fn flexAt(env: *TestEnv, rank: types_mod.Rank) std.mem.Allocator.Error!Var {
    return env.module_env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, rank);
}

const RowShape = enum { tag_union, record };
const RowOverlap = enum { young_extends_old, old_extends_young, both_extend };

/// An old row and a young row sharing `Shared`. The young row has an
/// unshared entry whose payload is the young `payload`, over the young
/// `young_ext`; under `both_extend` the old row has an unshared entry too.
fn mkRankedRows(env: *TestEnv, shape: RowShape, overlap: RowOverlap, payload: Var, young_ext: Var) std.mem.Allocator.Error![2]Var {
    const store = &env.module_env.types;
    const shared_value = try store.freshFromContentWithRank(.{ .structure = .empty_record }, old_rank);
    const old_ext = try flexAt(env, old_rank);
    const old_has_own = overlap != .young_extends_old;
    const young_has_own = overlap != .old_extends_young;
    const old_content, const young_content = switch (shape) {
        .tag_union => blk: {
            const shared = try env.mkTag("Shared", &.{shared_value});
            const old_tags: []const Tag = if (old_has_own) &.{ shared, try env.mkTag("Old", &.{}) } else &.{shared};
            const young_tags: []const Tag = if (young_has_own) &.{ shared, try env.mkTag("Young", &.{payload}) } else &.{shared};
            break :blk .{ (try env.mkTagUnion(old_tags, old_ext)).content, (try env.mkTagUnion(young_tags, young_ext)).content };
        },
        .record => blk: {
            const shared = try env.mkRecordField("shared", shared_value);
            const old_fields: []const RecordField = if (old_has_own) &.{ shared, try env.mkRecordField("old", shared_value) } else &.{shared};
            const young_fields: []const RecordField = if (young_has_own) &.{ shared, try env.mkRecordField("young", payload) } else &.{shared};
            break :blk .{ (try env.mkRecord(old_fields, old_ext)).content, (try env.mkRecord(young_fields, young_ext)).content };
        },
    };
    return .{
        try store.freshFromContentWithRank(old_content, old_rank),
        try store.freshFromContentWithRank(young_content, young_rank),
    };
}

test "unify - a row made of the younger operand's unshared entries holds nothing younger than itself" {
    // Ranks never increase going deeper (design.md "Def Checking Order"): the
    // row unification makes for the younger operand's unshared entries is
    // created at the older rank, so the younger payload and extension it
    // holds are lowered to that rank, in either operand order.
    for ([_]RowShape{ .tag_union, .record }) |shape| {
        for ([_]RowOverlap{ .young_extends_old, .both_extend }) |overlap| {
            for ([_]bool{ false, true }) |young_first| {
                var env = try TestEnv.init(std.testing.allocator);
                defer env.deinit();
                const payload = try flexAt(&env, young_rank);
                const young_ext = try flexAt(&env, young_rank);
                const rows = try mkRankedRows(&env, shape, overlap, payload, young_ext);
                const result = if (young_first) try env.unify(rows[1], rows[0]) else try env.unify(rows[0], rows[1]);
                try std.testing.expectEqual(.unified, result);
                try std.testing.expectEqual(old_rank, rankOf(&env, payload));
                try std.testing.expectEqual(old_rank, rankOf(&env, young_ext));
                try std.testing.expectEqual(old_rank, rankOf(&env, rows[1]));
            }
        }
    }
}

test "unify - a row created at generalized rank leaves a shared child at its own rank" {
    // A pattern meets a value alias's scheme directly. The row made for the
    // scheme's unshared entries is created at generalized rank, and a child
    // the scheme shares with its uses (a weak constant's numeral) keeps its
    // ordinary rank rather than becoming quantified (design.md "Def Checking
    // Order").
    for ([_]RowShape{ .tag_union, .record }) |shape| {
        for ([_]bool{ false, true }) |scheme_first| {
            var env = try TestEnv.init(std.testing.allocator);
            defer env.deinit();
            const store = &env.module_env.types;
            const shared_payload = try flexAt(&env, old_rank);
            const shared_value = try store.freshFromContentWithRank(.{ .structure = .empty_record }, .generalized);
            const scheme_ext = try flexAt(&env, .generalized);
            const pattern_ext = try flexAt(&env, old_rank);
            const scheme_content, const pattern_content = switch (shape) {
                .tag_union => blk: {
                    const shared = try env.mkTag("Shared", &.{shared_value});
                    break :blk .{
                        (try env.mkTagUnion(&.{ shared, try env.mkTag("Own", &.{shared_payload}) }, scheme_ext)).content,
                        (try env.mkTagUnion(&.{shared}, pattern_ext)).content,
                    };
                },
                .record => blk: {
                    const shared = try env.mkRecordField("shared", shared_value);
                    break :blk .{
                        (try env.mkRecord(&.{ shared, try env.mkRecordField("own", shared_payload) }, scheme_ext)).content,
                        (try env.mkRecord(&.{shared}, pattern_ext)).content,
                    };
                },
            };
            const scheme = try store.freshFromContentWithRank(scheme_content, .generalized);
            const pattern = try store.freshFromContentWithRank(pattern_content, old_rank);
            const result = if (scheme_first) try env.unify(scheme, pattern) else try env.unify(pattern, scheme);
            try std.testing.expectEqual(.unified, result);
            try std.testing.expectEqual(old_rank, rankOf(&env, shared_payload));
        }
    }
}

test "unify - a nested younger payload under a created row is reached through its lowered parent" {
    // Only the created row's direct children are lowered: a younger payload
    // nested inside one keeps its rank, and the generalization that visits
    // the lowered child lowers it in turn.
    for ([_]RowShape{ .tag_union, .record }) |shape| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const store = &env.module_env.types;
        const nested = try flexAt(&env, young_rank);
        const payload = try store.freshFromContentWithRank(try env.mkTuple(&.{nested}), young_rank);
        const young_ext = try flexAt(&env, young_rank);
        const rows = try mkRankedRows(&env, shape, .young_extends_old, payload, young_ext);
        try std.testing.expectEqual(.unified, try env.unify(rows[0], rows[1]));
        try std.testing.expectEqual(old_rank, rankOf(&env, payload));
        try std.testing.expectEqual(young_rank, rankOf(&env, nested));
    }
}

test "unify - a created row that joins an older class keeps the rank it was created at" {
    // Relating the two young rows creates a young row, which joins `tail`'s
    // class. The next pair makes that class old while the created row's
    // payload and extension stay young, so the young rank's generalization
    // has to visit the created row (design.md "Def Checking Order").
    for ([_]RowShape{ .tag_union, .record }) |shape| {
        for ([_]bool{ false, true }) |swapped| {
            var env = try TestEnv.init(std.testing.allocator);
            defer env.deinit();
            const store = &env.module_env.types;
            const shared_value = try store.freshFromContentWithRank(.{ .structure = .empty_record }, old_rank);
            const payload = try flexAt(&env, young_rank);
            const young_ext = try flexAt(&env, young_rank);
            const tail = try flexAt(&env, young_rank);
            const outer = try flexAt(&env, old_rank);
            const short_content, const long_content = switch (shape) {
                .tag_union => blk: {
                    const shared = try env.mkTag("Shared", &.{shared_value});
                    break :blk .{
                        (try env.mkTagUnion(&.{shared}, tail)).content,
                        (try env.mkTagUnion(&.{ shared, try env.mkTag("Young", &.{payload}) }, young_ext)).content,
                    };
                },
                .record => blk: {
                    const shared = try env.mkRecordField("shared", shared_value);
                    break :blk .{
                        (try env.mkRecord(&.{shared}, tail)).content,
                        (try env.mkRecord(&.{ shared, try env.mkRecordField("young", payload) }, young_ext)).content,
                    };
                },
            };
            const short = try store.freshFromContentWithRank(short_content, young_rank);
            const long = try store.freshFromContentWithRank(long_content, young_rank);
            const a = try store.freshFromContentWithRank(try env.mkTuple(&.{ short, tail }), young_rank);
            const b = try store.freshFromContentWithRank(try env.mkTuple(&.{ long, outer }), young_rank);
            try std.testing.expectEqual(.unified, if (swapped) try env.unify(b, a) else try env.unify(a, b));
            try std.testing.expectEqual(old_rank, rankOf(&env, tail));
            try std.testing.expectEqual(young_rank, rankOf(&env, payload));
            var created_young = false;
            for (env.scratch.fresh_vars.items()) |created| {
                if (store.sameClass(created.var_, tail) and created.rank == young_rank) created_young = true;
            }
            try std.testing.expect(created_young);
        }
    }
}

test "unify - a tag repeated along one row's chain relates its payloads" {
    for ([_]enum { related, conflicting, arity }{ .related, .conflicting, .arity }) |case| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const store = &env.module_env.types;
        const outer_payload = try store.freshFromContent(switch (case) {
            .related, .arity => .{ .flex = Flex.init() },
            .conflicting => .{ .structure = .empty_record },
        });
        const inner_payload = try store.freshFromContent(switch (case) {
            .related, .arity => .{ .flex = Flex.init() },
            .conflicting => .{ .structure = .empty_tag_union },
        });
        const inner_args: []const Var = if (case == .arity) &.{} else &.{inner_payload};
        const inner = try store.freshFromContent((try env.mkTagUnionOpen(&.{try env.mkTag("Oops", inner_args)})).content);
        const row = try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("Oops", &.{outer_payload})}, inner)).content);
        const other = try store.freshFromContent((try env.mkTagUnionOpen(&.{try env.mkTag("Other", &.{})})).content);
        const result = try env.unify(row, other);
        switch (case) {
            .related => {
                try std.testing.expectEqual(.unified, result);
                try std.testing.expectEqual(store.resolveVar(outer_payload).var_, store.resolveVar(inner_payload).var_);
            },
            .conflicting, .arity => try std.testing.expect(result.isProblem()),
        }
    }
}

/// Whether the first occurrence of `name` along `row`'s chain is pattern-only.
fn rowTagPatternOnly(env: *TestEnv, row: Var, name: []const u8) std.mem.Allocator.Error!bool {
    const ident = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text(name));
    const store = &env.module_env.types;
    var current = row;
    while (true) {
        const tag_union = store.resolveVar(current).desc.content.structure.tag_union;
        const tags = store.getTagsSlice(tag_union.tags);
        for (tags.items(.name), tags.items(.pattern_only)) |tag_name, pattern_only| {
            if (tag_name.eql(ident)) return pattern_only;
        }
        current = tag_union.ext;
    }
}

test "unify - a shared tag is pattern-only only when both rows' tags are" {
    for ([_][2]bool{ .{ true, true }, .{ true, false }, .{ false, true }, .{ false, false } }) |marks| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const store = &env.module_env.types;
        var shared_a = try env.mkTag("Shared", &.{});
        shared_a.pattern_only = marks[0];
        var shared_b = try env.mkTag("Shared", &.{});
        shared_b.pattern_only = marks[1];
        var only_a = try env.mkTag("OnlyA", &.{});
        only_a.pattern_only = true;
        const only_b = try env.mkTag("OnlyB", &.{});
        const a = try store.freshFromContent((try env.mkTagUnionOpen(&.{ shared_a, only_a })).content);
        const b = try store.freshFromContent((try env.mkTagUnionOpen(&.{ shared_b, only_b })).content);
        try std.testing.expectEqual(.unified, try env.unify(a, b));
        try std.testing.expectEqual(marks[0] and marks[1], try rowTagPatternOnly(&env, a, "Shared"));
        // A tag only one row holds keeps its own mark.
        try std.testing.expect(try rowTagPatternOnly(&env, a, "OnlyA"));
        try std.testing.expect(!try rowTagPatternOnly(&env, a, "OnlyB"));
    }
}

test "unify - records whose merged row is the second row's own fields keep that row's range" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    const a_info = try env.mkRecordOpen(&.{
        try env.mkRecordField("x", try store.fresh()),
        try env.mkRecordField("y", try store.fresh()),
    });
    const b_info = try env.mkRecordOpen(&.{
        try env.mkRecordField("x", try store.fresh()),
        try env.mkRecordField("y", try store.fresh()),
    });
    const a = try store.freshFromContent(a_info.content);
    const b = try store.freshFromContent(b_info.content);
    const fields_before = store.record_fields.len();

    try std.testing.expectEqual(.unified, try env.unify(a, b));

    const merged = try TestEnv.getRecordOrErr(store.resolveVar(a).desc);
    try std.testing.expectEqual(b_info.record.fields, merged.fields);
    try std.testing.expectEqual(fields_before, store.record_fields.len());
}

test "unify - a record merge whose merged presence matches neither row stores a new row" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    const a_field = try env.mkRecordField("x", try store.fresh());
    const b_field = try env.mkUnknownRecordField("x", try store.fresh(), try store.fresh());
    const a_info = try env.mkRecordOpen(&.{a_field});
    const b_info = try env.mkRecordOpen(&.{b_field});
    const a = try store.freshFromContent(a_info.content);
    const b = try store.freshFromContent(b_info.content);
    const fields_before = store.record_fields.len();

    try std.testing.expectEqual(.unified, try env.unify(a, b));

    const merged = try TestEnv.getRecordOrErr(store.resolveVar(a).desc);
    try std.testing.expect(!std.meta.eql(merged.fields, a_info.record.fields));
    try std.testing.expect(!std.meta.eql(merged.fields, b_info.record.fields));
    try std.testing.expectEqual(fields_before + 1, store.record_fields.len());
    // The rows the operands held are as they were.
    try std.testing.expectEqual(a_field, store.getRecordFieldAt(a_info.record.fields, 0));
    try std.testing.expectEqual(b_field, store.getRecordFieldAt(b_info.record.fields, 0));
}

test "unify - tag unions whose merged row is the second row's own tags keep that row's range" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    const a_info = try env.mkTagUnionOpen(&.{
        try env.mkTag("A", &.{try store.fresh()}),
        try env.mkTag("B", &.{}),
    });
    const b_info = try env.mkTagUnionOpen(&.{
        try env.mkTag("A", &.{try store.fresh()}),
        try env.mkTag("B", &.{}),
    });
    const a = try store.freshFromContent(a_info.content);
    const b = try store.freshFromContent(b_info.content);
    const tags_before = store.tags.len();

    try std.testing.expectEqual(.unified, try env.unify(a, b));

    const merged = try TestEnv.getTagUnionOrErr(store.resolveVar(a).desc);
    try std.testing.expectEqual(b_info.tag_union.tags, merged.tags);
    try std.testing.expectEqual(tags_before, store.tags.len());
}

test "unify - a merged row equal to the first row's own tags keeps the first row's range" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    // Neither tag has a payload, so the merged tag (the second row's payload,
    // unmarked because the first row's tag is) is the first row's tag.
    const a_tag = try env.mkTag("Shared", &.{});
    var b_tag = try env.mkTag("Shared", &.{});
    b_tag.pattern_only = true;
    const a_info = try env.mkTagUnionOpen(&.{a_tag});
    const b_info = try env.mkTagUnionOpen(&.{b_tag});
    const a = try store.freshFromContent(a_info.content);
    const b = try store.freshFromContent(b_info.content);
    const tags_before = store.tags.len();

    try std.testing.expectEqual(.unified, try env.unify(a, b));

    const merged = try TestEnv.getTagUnionOrErr(store.resolveVar(a).desc);
    try std.testing.expectEqual(a_info.tag_union.tags, merged.tags);
    try std.testing.expectEqual(tags_before, store.tags.len());
    try std.testing.expect(!try rowTagPatternOnly(&env, a, "Shared"));
    try std.testing.expect(store.getTagAt(b_info.tag_union.tags, 0).pattern_only);
}

test "unify - a shared tag that stops being pattern-only is stored in a new row, leaving the marked one as it was" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    // Distinct payload variables keep the merged tag, which takes the
    // second row's payload, from equaling the first row's tag.
    const a_tag = try env.mkTag("Shared", &.{try store.fresh()});
    var b_tag = try env.mkTag("Shared", &.{try store.fresh()});
    b_tag.pattern_only = true;
    const a_info = try env.mkTagUnionOpen(&.{a_tag});
    const b_info = try env.mkTagUnionOpen(&.{b_tag});
    const a = try store.freshFromContent(a_info.content);
    const b = try store.freshFromContent(b_info.content);
    const tags_before = store.tags.len();

    try std.testing.expectEqual(.unified, try env.unify(a, b));

    const merged = try TestEnv.getTagUnionOrErr(store.resolveVar(a).desc);
    try std.testing.expect(!std.meta.eql(merged.tags, b_info.tag_union.tags));
    try std.testing.expectEqual(tags_before + 1, store.tags.len());
    try std.testing.expect(!try rowTagPatternOnly(&env, a, "Shared"));
    try std.testing.expect(store.getTagAt(b_info.tag_union.tags, 0).pattern_only);
}

/// Whether the store journals `part` as keeping its own entry for the
/// pattern-only tag `name` that `root`'s row holds a copy of.
fn journalsPatternOnlyTagCopy(env: *TestEnv, part: Var, root: Var, name: []const u8) std.mem.Allocator.Error!bool {
    const ident = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text(name));
    const store = &env.module_env.types;
    for (store.pattern_only_tag_copies.items) |copy| {
        if (!copy.name.eql(ident)) continue;
        if (store.resolveVar(copy.part).var_ != store.resolveVar(part).var_) continue;
        if (store.resolveVar(copy.root).var_ == store.resolveVar(root).var_) return true;
    }
    return false;
}

test "issue 13105: a producer met through a shared row extension is journaled for the extension's own entry" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    var gone = try env.mkTag("Gone", &.{});
    gone.pattern_only = true;
    const errors = try store.freshFromContent((try env.mkTagUnionOpen(&.{gone})).content);
    const requirement = try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("Bad", &.{})}, errors)).content);
    const result = try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("Bad", &.{})}, errors)).content);
    const declared = try store.freshFromContent((try env.mkTagUnionOpen(&.{ try env.mkTag("Bad", &.{}), try env.mkTag("Gone", &.{}) })).content);

    try std.testing.expectEqual(.unified, try env.unify(requirement, declared));
    // The merged row holds a produced `Gone`. The extension `result` shares
    // keeps its own marked entry, journaled as the same tag.
    try std.testing.expect(!try rowTagPatternOnly(&env, requirement, "Gone"));
    try std.testing.expect(try rowTagPatternOnly(&env, result, "Gone"));
    try std.testing.expect(try journalsPatternOnlyTagCopy(&env, errors, requirement, "Gone"));
}

test "member demand - growing a row leaves its observed suffix intact" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    const initial = try env.mkTagUnionOpen(&.{try env.mkTag("Z", &.{})});
    const root = try store.freshFromContent(initial.content);
    const observed_tail = initial.tag_union.ext;
    for ([_][]const u8{ "D", "A", "C", "B" }) |label| {
        var tag = try env.mkTag(label, &.{});
        tag.pattern_only = true;
        const demand = try env.mkTagUnionOpen(&.{tag});
        const pattern = try store.freshFromContent(demand.content);
        try std.testing.expectEqual(.unified, try env.unifyWithOptions(root, pattern, .{ .member_tail = demand.tag_union.ext }));
        try std.testing.expectEqual(store.resolveDescIdx(root), store.resolveDescIdx(pattern));
    }
    const suffix = try env.mkTagUnionClosed(&.{
        try env.mkTag("A", &.{}), try env.mkTag("B", &.{}), try env.mkTag("C", &.{}), try env.mkTag("D", &.{}),
    });
    try std.testing.expectEqual(.unified, try env.unify(observed_tail, try store.freshFromContent(suffix.content)));
    const extra = try env.mkTagUnionOpen(&.{try env.mkTag("Extra", &.{})});
    try std.testing.expect((try env.unifyWithOptions(root, try store.freshFromContent(extra.content), .{ .member_tail = extra.tag_union.ext })).isProblem());
}

test "member demand - an observable tail gets the exact complement" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    const whole = try env.mkTagUnionClosed(&.{ try env.mkTag("A", &.{}), try env.mkTag("B", &.{}) });
    const open = try env.mkTagUnionOpen(&.{try env.mkTag("A", &.{})});
    // No private-tail evidence: a client of this relation can read `rest`.
    const rest = open.tag_union.ext;
    try std.testing.expectEqual(.unified, try env.unify(try store.freshFromContent(whole.content), try store.freshFromContent(open.content)));
    const just_b = try env.mkTagUnionClosed(&.{try env.mkTag("B", &.{})});
    try std.testing.expectEqual(.unified, try env.unify(rest, try store.freshFromContent(just_b.content)));
}

test "unify - both rows' unique pattern-only tags are journaled against the part each extension becomes" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    var gone = try env.mkTag("Gone", &.{});
    gone.pattern_only = true;
    const a_ext = try store.freshFromContent(.{ .flex = types_mod.Flex.init() });
    const b_ext = try store.freshFromContent(.{ .flex = types_mod.Flex.init() });
    const a = try store.freshFromContent((try env.mkTagUnion(&.{gone}, a_ext)).content);
    const b = try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("Bad", &.{})}, b_ext)).content);

    try std.testing.expectEqual(.unified, try env.unify(a, b));
    try std.testing.expect(try rowTagPatternOnly(&env, a, "Gone"));
    try std.testing.expect(try rowTagPatternOnly(&env, b_ext, "Gone"));
    try std.testing.expect(try journalsPatternOnlyTagCopy(&env, b_ext, a, "Gone"));
}

test "unify - a pattern-only tag meeting a produced tag in an extension journals no copy" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    const errors = try store.freshFromContent((try env.mkTagUnionOpen(&.{try env.mkTag("Gone", &.{})})).content);
    const requirement = try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("Bad", &.{})}, errors)).content);
    var marked_gone = try env.mkTag("Gone", &.{});
    marked_gone.pattern_only = true;
    const pattern = try store.freshFromContent((try env.mkTagUnionOpen(&.{marked_gone})).content);

    try std.testing.expectEqual(.unified, try env.unify(pattern, requirement));
    try std.testing.expect(!try rowTagPatternOnly(&env, pattern, "Gone"));
    try std.testing.expectEqual(0, store.pattern_only_tag_copies.items.len);
}

test "unify - a tag repeated along one row's chain is pattern-only only when every occurrence is" {
    for ([_][2]bool{ .{ true, true }, .{ true, false }, .{ false, true } }) |marks| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const store = &env.module_env.types;
        var inner_tag = try env.mkTag("Oops", &.{});
        inner_tag.pattern_only = marks[1];
        var outer_tag = try env.mkTag("Oops", &.{});
        outer_tag.pattern_only = marks[0];
        const inner = try store.freshFromContent((try env.mkTagUnionOpen(&.{inner_tag})).content);
        const row = try store.freshFromContent((try env.mkTagUnion(&.{outer_tag}, inner)).content);
        const other = try store.freshFromContent((try env.mkTagUnionOpen(&.{try env.mkTag("Other", &.{})})).content);
        try std.testing.expectEqual(.unified, try env.unify(row, other));
        try std.testing.expectEqual(marks[0] and marks[1], try rowTagPatternOnly(&env, row, "Oops"));
    }
}

test "unify - a field repeated along one row's chain is a conflict whatever its value and kind" {
    for ([_]enum { same_value, different_values, unknown_kind }{ .same_value, .different_values, .unknown_kind }) |case| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const store = &env.module_env.types;
        const outer_value = try store.freshFromContent(switch (case) {
            .same_value, .unknown_kind => .{ .flex = Flex.init() },
            .different_values => .{ .structure = .empty_record },
        });
        const inner_value = switch (case) {
            .same_value => outer_value,
            .unknown_kind => try store.fresh(),
            .different_values => try store.freshFromContent(.{ .structure = .empty_tag_union }),
        };
        const outer_field = if (case == .unknown_kind)
            try env.mkUnknownRecordField("name", try store.fresh(), outer_value)
        else
            try env.mkRecordField("name", outer_value);
        const inner = try store.freshFromContent((try env.mkRecordOpen(&.{try env.mkRecordField("name", inner_value)})).content);
        const row = try store.freshFromContent((try env.mkRecord(&.{outer_field}, inner)).content);
        const other = try store.freshFromContent((try env.mkRecordOpen(&.{try env.mkRecordField("other", try store.fresh())})).content);
        const result = try env.unify(row, other);
        try std.testing.expect(result.isProblem());
        if (case == .unknown_kind) try std.testing.expect(store.resolveVar(outer_value).var_ != store.resolveVar(inner_value).var_);
    }
}

test "unify - a record row naming a field never ends in itself" {
    for ([_]enum { fields, no_fields, tags }{ .fields, .no_fields, .tags }) |case| {
        for ([_]bool{ false, true }) |row_is_actual| {
            var env = try TestEnv.init(std.testing.allocator);
            defer env.deinit();
            const store = &env.module_env.types;
            const tail = try store.fresh();
            const middle = try store.freshFromContent((try env.mkRecord(&.{}, tail)).content);
            const row = try store.freshFromContent(switch (case) {
                .fields => (try env.mkRecord(&.{try env.mkRecordField("name", try store.fresh())}, middle)).content,
                .no_fields => (try env.mkRecord(&.{}, middle)).content,
                .tags => (try env.mkTagUnion(&.{try env.mkTag("Name", &.{})}, tail)).content,
            });
            const a, const b = if (row_is_actual) .{ tail, row } else .{ row, tail };
            const result = try env.unify(a, b);
            try std.testing.expectEqual(case == .fields, result.isProblem());
        }
    }
}

test "unify - tag rows ending in one open tail give it the tags of both" {
    for ([_]enum { distinct, one_shared }{ .distinct, .one_shared }) |case| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const store = &env.module_env.types;
        const tail = try store.fresh();
        const shared = try env.mkTag("Shared", &.{});
        const a_tags = [_]types_mod.Tag{ try env.mkTag("First", &.{}), shared };
        const b_tags = [_]types_mod.Tag{ try env.mkTag("Second", &.{}), shared };
        const kept: usize = if (case == .one_shared) 2 else 1;
        const a = try store.freshFromContent((try env.mkTagUnion(a_tags[0..kept], tail)).content);
        const b = try store.freshFromContent((try env.mkTagUnion(b_tags[0..kept], tail)).content);
        try std.testing.expectEqual(.unified, try env.unify(a, b));
        try std.testing.expectEqual(store.resolveVar(a).var_, store.resolveVar(b).var_);

        // The tail holds both tags and no other, and stays open.
        const one_tag = try store.freshFromContent((try env.mkTagUnionClosed(&.{try env.mkTag("First", &.{})})).content);
        try std.testing.expect((try env.unify(tail, one_tag)).isProblem());
    }
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    const tail = try store.fresh();
    const a = try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("First", &.{})}, tail)).content);
    const b = try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("Second", &.{})}, tail)).content);
    try std.testing.expectEqual(.unified, try env.unify(a, b));
    const three_tags = try store.freshFromContent((try env.mkTagUnionClosed(&.{
        try env.mkTag("First", &.{}), try env.mkTag("Second", &.{}), try env.mkTag("Third", &.{}),
    })).content);
    try std.testing.expectEqual(.unified, try env.unify(tail, three_tags));
}

test "unify - rows ending in one tail that takes no entry are a mismatch" {
    for ([_]enum { rigid_tag_tail, record_tail }{ .rigid_tag_tail, .record_tail }) |case| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const store = &env.module_env.types;
        const a, const b = switch (case) {
            .rigid_tag_tail => blk: {
                const tail = try store.freshFromContent(try env.mkRigidVar("e"));
                break :blk .{
                    try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("First", &.{})}, tail)).content),
                    try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("Second", &.{})}, tail)).content),
                };
            },
            .record_tail => blk: {
                const tail = try store.fresh();
                break :blk .{
                    try store.freshFromContent((try env.mkRecord(&.{try env.mkRecordField("first", try store.fresh())}, tail)).content),
                    try store.freshFromContent((try env.mkRecord(&.{try env.mkRecordField("second", try store.fresh())}, tail)).content),
                };
            },
        };
        try std.testing.expect((try env.unify(a, b)).isProblem());
    }
}

test "unify - a repeated label whose occurrences conflict is the repeating row's conflict" {
    for ([_]enum { tag_payload, tag_arity, field }{ .tag_payload, .tag_arity, .field }) |case| {
        for ([_]bool{ false, true }) |row_is_actual| {
            var env = try TestEnv.init(std.testing.allocator);
            defer env.deinit();
            const store = &env.module_env.types;
            const outer_payload = try store.freshFromContent(.{ .structure = .empty_record });
            const inner_payload = try store.freshFromContent(.{ .structure = .empty_tag_union });
            const row, const other = switch (case) {
                .tag_payload, .tag_arity => blk: {
                    const inner_args: []const Var = if (case == .tag_arity) &.{} else &.{inner_payload};
                    const inner = try store.freshFromContent((try env.mkTagUnionOpen(&.{try env.mkTag("Oops", inner_args)})).content);
                    break :blk .{
                        try store.freshFromContent((try env.mkTagUnion(&.{try env.mkTag("Oops", &.{outer_payload})}, inner)).content),
                        try store.freshFromContent((try env.mkTagUnionOpen(&.{try env.mkTag("Other", &.{})})).content),
                    };
                },
                .field => blk: {
                    const inner = try store.freshFromContent((try env.mkRecordOpen(&.{try env.mkRecordField("name", inner_payload)})).content);
                    break :blk .{
                        try store.freshFromContent((try env.mkRecord(&.{try env.mkRecordField("name", outer_payload)}, inner)).content),
                        try store.freshFromContent((try env.mkRecordOpen(&.{try env.mkRecordField("other", try store.fresh())})).content),
                    };
                },
            };
            const a, const b = if (row_is_actual) .{ other, row } else .{ row, other };
            const result = try env.unifyRepeatedLabelRows(a, b, .{}, .return_row);
            try std.testing.expectEqual(.mismatch, result);
            try std.testing.expectEqual(store.resolveVar(row).var_, store.resolveVar(env.scratch.repeatedLabelRow().?).var_);
            try std.testing.expectEqual(@as(usize, 0), env.problems.len());
            try std.testing.expect(store.resolveVar(row).desc.content != .err);
        }
    }
}

test "unify - identical" {
    const gpa = std.testing.allocator;

    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const a = try env.module_env.types.fresh();
    const desc = try env.getDescForRootVar(a);

    const result = try env.unify(a, a);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(desc, try env.getDescForRootVar(a));
}

test "unify - both flex vars" {
    const gpa = std.testing.allocator;

    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const a = try env.module_env.types.fresh();
    const b = try env.module_env.types.fresh();

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));
}

// unification - rigid //

test "rigid_var - unifies with flex_var" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const rigid = try env.mkRigidVar("a");
    const a = try env.module_env.types.freshFromContent(.{ .flex = Flex.init() });
    const b = try env.module_env.types.freshFromContent(rigid);

    const result = try env.unify(a, b);
    try std.testing.expectEqual(true, result.isAccepted());
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));
    try std.testing.expectEqual(rigid, (try env.getDescForRootVar(b)).content);
}

test "rigid_var - unifies with flex_var (other way)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const rigid = try env.mkRigidVar("a");
    const a = try env.module_env.types.freshFromContent(rigid);
    const b = try env.module_env.types.freshFromContent(.{ .flex = Flex.init() });

    const result = try env.unify(a, b);
    try std.testing.expectEqual(true, result.isAccepted());
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));
    try std.testing.expectEqual(rigid, (try env.getDescForRootVar(b)).content);
}

test "rigid_var - cannot unify with structure (fail)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const alias = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const rigid = try env.module_env.types.freshFromContent(try env.mkRigidVar("a"));

    const result = try env.unify(alias, rigid);
    try std.testing.expectEqual(false, result.isAccepted());
}

test "rigid_var - cannot unify with identical ident str (fail)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const rigid1 = try env.module_env.types.freshFromContent(try env.mkRigidVar("a"));
    const rigid2 = try env.module_env.types.freshFromContent(try env.mkRigidVar("a"));

    const result = try env.unify(rigid1, rigid2);
    try std.testing.expectEqual(false, result.isAccepted());
}

test "unifyWriteNoReport - keeps successful child unifications before a later mismatch" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const expected_child = try env.module_env.types.freshFromContent(.{ .flex = Flex.init() });
    const actual_child = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const expected_mismatch = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const actual_mismatch = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });

    const expected = try env.module_env.types.freshFromContent(try env.mkTuple(&.{ expected_child, expected_mismatch }));
    const actual = try env.module_env.types.freshFromContent(try env.mkTuple(&.{ actual_child, actual_mismatch }));

    const result = try env.unifyWriteNoReport(expected, actual);

    try std.testing.expectEqual(Result.mismatch, result);
    try std.testing.expectEqual(@as(usize, 0), env.problems.problems.items.len);

    // Tuple children are processed in order. The first pair committed before
    // the second pair rejected the relation, and write_no_report preserves it.
    const expected_child_resolved = env.module_env.types.resolveVar(expected_child);
    const actual_child_resolved = env.module_env.types.resolveVar(actual_child);
    try std.testing.expectEqual(expected_child_resolved.var_, actual_child_resolved.var_);
    try std.testing.expectEqual(Content{ .structure = .empty_record }, expected_child_resolved.desc.content);

    // The rejected tuple roots themselves remain distinct and unpoisoned.
    const expected_resolved = env.module_env.types.resolveVar(expected);
    const actual_resolved = env.module_env.types.resolveVar(actual);
    try std.testing.expect(expected_resolved.var_ != actual_resolved.var_);
    try std.testing.expect(expected_resolved.desc.content != .err);
    try std.testing.expect(actual_resolved.desc.content != .err);
}

// unification - aliases //

test "unify - aliases with different names but same backing" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    // Create alias `a` with its backing var and arg
    const a_backing_var = try env.module_env.types.freshFromContent(try env.mkTuple(&[_]Var{str}));
    const a_alias = try env.mkAlias("AliasA", a_backing_var, &[_]Var{str});
    const a = try env.module_env.types.freshFromContent(a_alias);

    // Create alias `b` with its backing var and arg
    const b_backing_var = try env.module_env.types.freshFromContent(try env.mkTuple(&[_]Var{str}));
    const b_alias = try env.mkAlias("AliasB", b_backing_var, &[_]Var{str});
    const b = try env.module_env.types.freshFromContent(b_alias);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(a_alias, (try env.getDescForRootVar(a)).content);
    try std.testing.expectEqual(b_alias, (try env.getDescForRootVar(b)).content);
}

test "unify - alias with concrete" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const a_backing_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const a_alias = try env.mkAlias("Alias", a_backing_var, &[_]Var{});

    const a = try env.module_env.types.freshFromContent(a_alias);
    const b = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);

    // The alias remains a transparent checked view; the concrete structure
    // constrains its backing var instead of redirecting to the alias root.
    const resolved_alias = env.module_env.types.resolveVar(a);
    try std.testing.expect(resolved_alias.desc.content == .alias);

    const resolved_backing = env.module_env.types.resolveVar(
        env.module_env.types.getAliasBackingVar(resolved_alias.desc.content.alias),
    );
    const resolved_concrete = env.module_env.types.resolveVar(b);
    try std.testing.expectEqual(Content{ .structure = .empty_record }, resolved_backing.desc.content);
    try std.testing.expectEqual(resolved_concrete.var_, resolved_backing.var_);
    try std.testing.expect(resolved_alias.var_ != resolved_backing.var_);

    const occurs_result = try occurs.occurs(&env.module_env.types, &env.occurs_scratch, a);
    try std.testing.expectEqual(.valid, occurs_result);
}

test "unify - alias with concrete other way" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const b_backing_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const b_alias = try env.mkAlias("Alias", b_backing_var, &[_]Var{});

    const a = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const b = try env.module_env.types.freshFromContent(b_alias);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);

    // The concrete root and alias backing unify; the alias root remains the
    // source-level checked view.
    const resolved_alias = env.module_env.types.resolveVar(b);
    try std.testing.expect(resolved_alias.desc.content == .alias);

    const resolved_backing = env.module_env.types.resolveVar(
        env.module_env.types.getAliasBackingVar(resolved_alias.desc.content.alias),
    );
    const resolved_concrete = env.module_env.types.resolveVar(a);
    try std.testing.expectEqual(Content{ .structure = .empty_record }, resolved_backing.desc.content);
    try std.testing.expectEqual(resolved_concrete.var_, resolved_backing.var_);
    try std.testing.expect(resolved_alias.var_ != resolved_backing.var_);

    const occurs_result = try occurs.occurs(&env.module_env.types, &env.occurs_scratch, b);
    try std.testing.expectEqual(.valid, occurs_result);
}

test "unify - alias with own backing structure" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const backing_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const alias_content = try env.mkAlias("Alias", backing_var, &[_]Var{});
    const alias_var = try env.module_env.types.freshFromContent(alias_content);

    const result = try env.unify(alias_var, backing_var);

    try std.testing.expectEqual(.unified, result);

    const resolved_alias = env.module_env.types.resolveVar(alias_var);
    try std.testing.expect(resolved_alias.desc.content == .alias);

    const resolved_backing = env.module_env.types.resolveVar(
        env.module_env.types.getAliasBackingVar(resolved_alias.desc.content.alias),
    );
    try std.testing.expectEqual(Content{ .structure = .empty_record }, resolved_backing.desc.content);
    try std.testing.expectEqual(env.module_env.types.resolveVar(backing_var).var_, resolved_backing.var_);
    try std.testing.expect(resolved_alias.var_ != resolved_backing.var_);

    const occurs_result = try occurs.occurs(&env.module_env.types, &env.occurs_scratch, alias_var);
    try std.testing.expectEqual(.valid, occurs_result);
}

test "unify - own backing structure with alias" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const backing_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const alias_content = try env.mkAlias("Alias", backing_var, &[_]Var{});
    const alias_var = try env.module_env.types.freshFromContent(alias_content);

    const result = try env.unify(backing_var, alias_var);

    try std.testing.expectEqual(.unified, result);

    const resolved_alias = env.module_env.types.resolveVar(alias_var);
    try std.testing.expect(resolved_alias.desc.content == .alias);

    const resolved_backing = env.module_env.types.resolveVar(
        env.module_env.types.getAliasBackingVar(resolved_alias.desc.content.alias),
    );
    try std.testing.expectEqual(Content{ .structure = .empty_record }, resolved_backing.desc.content);
    try std.testing.expectEqual(env.module_env.types.resolveVar(backing_var).var_, resolved_backing.var_);
    try std.testing.expect(resolved_alias.var_ != resolved_backing.var_);

    const occurs_result = try occurs.occurs(&env.module_env.types, &env.occurs_scratch, alias_var);
    try std.testing.expectEqual(.valid, occurs_result);
}

test "unify - alias (flex backing) with rigid" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Alias whose backing is a flex var - aliases are transparent, so this
    // should unify with a rigid by expanding to the backing.
    const backing = try env.module_env.types.fresh();
    const a = try env.module_env.types.freshFromContent(try env.mkAlias("Id", backing, &[_]Var{}));
    const rigid = try env.module_env.types.freshFromContent(try env.mkRigidVar("a"));

    const result = try env.unify(a, rigid);
    try std.testing.expectEqual(true, result.isAccepted());
}

test "unify - alias (flex backing) with rigid (other way)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Same as above but with the rigid as `a` - the result must match the
    // other order (unification is commutative).
    const backing = try env.module_env.types.fresh();
    const alias = try env.module_env.types.freshFromContent(try env.mkAlias("Id", backing, &[_]Var{}));
    const rigid = try env.module_env.types.freshFromContent(try env.mkRigidVar("a"));

    const result = try env.unify(rigid, alias);
    try std.testing.expectEqual(true, result.isAccepted());
}

test "unify - alias (concrete backing) with rigid (fail)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Alias whose backing is a concrete structure - expanding to the backing
    // gives structure-vs-rigid, which is a mismatch.
    const backing = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const a = try env.module_env.types.freshFromContent(try env.mkAlias("Alias", backing, &[_]Var{}));
    const rigid = try env.module_env.types.freshFromContent(try env.mkRigidVar("a"));

    const result = try env.unify(a, rigid);
    try std.testing.expectEqual(false, result.isAccepted());
}

test "unify - alias (concrete backing) with rigid (fail, other way)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const backing = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const alias = try env.module_env.types.freshFromContent(try env.mkAlias("Alias", backing, &[_]Var{}));
    const rigid = try env.module_env.types.freshFromContent(try env.mkRigidVar("a"));

    const result = try env.unify(rigid, alias);
    try std.testing.expectEqual(false, result.isAccepted());
}

test "unify - two uses of one alias whose arguments are one class merge into the second use" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const arg = try types.freshFromContent(Content{ .structure = .empty_record });

    const a_backing_var = try types.freshFromContent(try env.mkTuple(&[_]Var{arg}));
    const a_alias = try env.mkAlias("Alias", a_backing_var, &[_]Var{arg});
    const a = try types.freshFromContent(a_alias);

    const b_backing_var = try types.freshFromContent(try env.mkTuple(&[_]Var{arg}));
    const b_alias = try env.mkAlias("Alias", b_backing_var, &[_]Var{arg});
    const b = try types.freshFromContent(b_alias);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(b, types.resolveVar(a).var_);
    try std.testing.expectEqual(b_alias, types.resolveVar(b).desc.content);
    // The two backings are related as well.
    try std.testing.expectEqual(b_backing_var, types.resolveVar(a_backing_var).var_);
}

test "unify - two uses of one alias over one backing merge into the second use" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const backing_var = try types.freshFromContent(Content{ .structure = .empty_record });
    const a_alias = try env.mkAlias("Alias", backing_var, &[_]Var{});
    const a = try types.freshFromContent(a_alias);
    const b_alias = try env.mkAlias("Alias", backing_var, &[_]Var{});
    const b = try types.freshFromContent(b_alias);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(b, types.resolveVar(a).var_);
    try std.testing.expectEqual(b_alias, types.resolveVar(b).desc.content);
}

test "unify - two uses of one alias relate their arguments before they merge" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const a_arg = try types.fresh();
    const a_backing_var = try types.freshFromContent(try env.mkTuple(&[_]Var{a_arg}));
    const a_alias = try env.mkAlias("Alias", a_backing_var, &[_]Var{a_arg});
    const a = try types.freshFromContent(a_alias);

    const b_arg = try types.freshFromContent(Content{ .structure = .empty_record });
    const b_backing_var = try types.freshFromContent(try env.mkTuple(&[_]Var{b_arg}));
    const b_alias = try env.mkAlias("Alias", b_backing_var, &[_]Var{b_arg});
    const b = try types.freshFromContent(b_alias);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(b_arg, types.resolveVar(a_arg).var_);
    try std.testing.expectEqual(b, types.resolveVar(a).var_);
    try std.testing.expectEqual(b_alias, types.resolveVar(b).desc.content);
    try std.testing.expectEqual(b_backing_var, types.resolveVar(a_backing_var).var_);
}

test "unify - two uses of one alias with a mismatched argument do not unify" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const a_arg = try types.freshFromContent(Content{ .structure = .empty_record });
    const a_backing_var = try types.freshFromContent(try env.mkTuple(&[_]Var{a_arg}));
    const a = try types.freshFromContent(try env.mkAlias("Alias", a_backing_var, &[_]Var{a_arg}));

    const b_arg = try types.freshFromContent(try env.mkTuple(&[_]Var{a_arg}));
    const b_backing_var = try types.freshFromContent(try env.mkTuple(&[_]Var{b_arg}));
    const b = try types.freshFromContent(try env.mkAlias("Alias", b_backing_var, &[_]Var{b_arg}));

    const result = try env.unify(a, b);

    try std.testing.expectEqual(false, result.isAccepted());
}

test "unify - an alias of an alias relates to a structure through both backings" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const inner_backing_var = try types.fresh();
    const inner = try types.freshFromContent(try env.mkAlias("Inner", inner_backing_var, &[_]Var{}));
    const outer_alias = try env.mkAlias("Outer", inner, &[_]Var{});
    const a = try types.freshFromContent(outer_alias);
    const b = try types.freshFromContent(Content{ .structure = .empty_record });

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    // Both aliases stay as they are, and the innermost backing is the
    // structure's class.
    try std.testing.expectEqual(outer_alias, types.resolveVar(a).desc.content);
    try std.testing.expect(types.resolveVar(inner).desc.content == .alias);
    try std.testing.expectEqual(b, types.resolveVar(inner_backing_var).var_);
}

test "unify - an alias backed by itself relates to a structure without looping" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const a = try types.fresh();
    try types.setRootVarContent(a, try env.mkAlias("Loop", a, &[_]Var{}));
    const b = try types.freshFromContent(Content{ .structure = .empty_record });

    const result = try env.unify(a, b);

    // The alias leads only back to the pair already being related, so there
    // is nothing further to relate.
    try std.testing.expectEqual(.unified, result);
    try std.testing.expect(types.resolveVar(a).desc.content == .alias);
    try std.testing.expect(types.resolveVar(a).var_ != types.resolveVar(b).var_);
}

test "unify - an uncommitted record tail meeting an alias relates to the alias's backing" {
    for (0..2) |order| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const types = &env.module_env.types;

        const backing = try types.freshFromContent(Content{ .structure = .empty_record });
        const alias = try types.freshFromContent(try env.mkAlias("Unit", backing, &[_]Var{}));
        const tail = try types.fresh();
        try types.markUncommittedRecordTail(tail, false);

        const result = if (order == 0) try env.unify(tail, alias) else try env.unify(alias, tail);

        try std.testing.expectEqual(.unified, result);
        // The tail commits to the empty record the alias is backed by. It
        // does not become the alias.
        try std.testing.expectEqual(types.resolveVar(backing).var_, types.resolveVar(tail).var_);
        try std.testing.expectEqual(Content{ .structure = .empty_record }, types.resolveVar(tail).desc.content);
        try std.testing.expect(!types.resolveVar(tail).desc.flags.uncommitted_record_tail);
        try std.testing.expect(types.resolveVar(alias).desc.content == .alias);
    }
}

// unification - structure/flex_vars //

test "unify - a is builtin and b is flex_var" {
    const gpa = std.testing.allocator;

    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = Content{ .structure = .empty_record };

    const a = try env.module_env.types.freshFromContent(str);
    const b = try env.module_env.types.fresh();

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));
    try std.testing.expectEqual(str, (try env.getDescForRootVar(b)).content);
}

test "unify - a is flex_var and b is builtin" {
    const gpa = std.testing.allocator;

    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = Content{ .structure = .empty_record };

    const a = try env.module_env.types.fresh();
    const b = try env.module_env.types.freshFromContent(str);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));
    try std.testing.expectEqual(str, (try env.getDescForRootVar(b)).content);
}

test "unify - erroneous record field does not merge enclosing records" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const healthy_field = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const erroneous_field = try env.module_env.types.freshFromContent(.err);
    const healthy_record = try env.mkRecordClosed(&.{try env.mkRecordField("field", healthy_field)});
    const erroneous_record = try env.mkRecordClosed(&.{try env.mkRecordField("field", erroneous_field)});
    const healthy = try env.module_env.types.freshFromContent(healthy_record.content);
    const erroneous = try env.module_env.types.freshFromContent(erroneous_record.content);

    const result = try env.unify(healthy, erroneous);

    try std.testing.expectEqual(.suppressed_by_error, result);
    try std.testing.expect(result.isAccepted());
    try std.testing.expect(!result.isEstablished());
    try std.testing.expect(env.module_env.types.resolveVar(healthy).var_ != env.module_env.types.resolveVar(erroneous).var_);
    try std.testing.expectEqual(Content{ .structure = .empty_record }, env.module_env.types.resolveVar(healthy_field).desc.content);
    try std.testing.expectEqual(Content.err, env.module_env.types.resolveVar(erroneous_field).desc.content);
}

test "unify - erroneous type fills an unconstrained flex placeholder" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const placeholder = try env.module_env.types.fresh();
    const erroneous = try env.module_env.types.freshFromContent(.err);

    const result = try env.unify(placeholder, erroneous);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expect(result.isEstablished());
    try std.testing.expectEqual(env.module_env.types.resolveVar(placeholder).var_, env.module_env.types.resolveVar(erroneous).var_);
    try std.testing.expectEqual(Content.err, env.module_env.types.resolveVar(placeholder).desc.content);

    const other_placeholder = try env.module_env.types.fresh();
    const other_erroneous = try env.module_env.types.freshFromContent(.err);

    const other_result = try env.unify(other_erroneous, other_placeholder);

    try std.testing.expectEqual(.unified, other_result);
    try std.testing.expectEqual(env.module_env.types.resolveVar(other_placeholder).var_, env.module_env.types.resolveVar(other_erroneous).var_);
    try std.testing.expectEqual(Content.err, env.module_env.types.resolveVar(other_placeholder).desc.content);
}

test "unify - erroneous type does not overwrite a constrained flex" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const method_var = try env.module_env.types.fresh();
    const constraint = types_mod.StaticDispatchConstraint{
        .fn_name = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("method")),
        .fn_var = method_var,
        .origin = .{ .where_clause = .{} },
    };
    const constraints = try env.module_env.types.appendStaticDispatchConstraints(&.{constraint});

    const constrained = try env.module_env.types.freshFromContent(.{ .flex = .{ .name = null, .constraints = constraints } });
    const erroneous = try env.module_env.types.freshFromContent(.err);

    const result = try env.unify(constrained, erroneous);

    try std.testing.expectEqual(.suppressed_by_error, result);
    try std.testing.expect(result.isAccepted());
    try std.testing.expect(!result.isEstablished());
    try std.testing.expect(env.module_env.types.resolveVar(constrained).var_ != env.module_env.types.resolveVar(erroneous).var_);
    try std.testing.expectEqual(constraints, env.module_env.types.resolveVar(constrained).desc.content.flex.constraints);

    const other_constrained = try env.module_env.types.freshFromContent(.{ .flex = .{ .name = null, .constraints = constraints } });
    const other_erroneous = try env.module_env.types.freshFromContent(.err);

    const other_result = try env.unify(other_erroneous, other_constrained);

    try std.testing.expectEqual(.suppressed_by_error, other_result);
    try std.testing.expect(other_result.isAccepted());
    try std.testing.expect(!other_result.isEstablished());
    try std.testing.expect(env.module_env.types.resolveVar(other_constrained).var_ != env.module_env.types.resolveVar(other_erroneous).var_);
    try std.testing.expectEqual(constraints, env.module_env.types.resolveVar(other_constrained).desc.content.flex.constraints);
}

// unification - structure/structure - builtin //

test "unify - a & b are both str" {
    const gpa = std.testing.allocator;

    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = Content{ .structure = .empty_record };

    const a = try env.module_env.types.freshFromContent(str);
    const b = try env.module_env.types.freshFromContent(str);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));
    try std.testing.expectEqual(str, (try env.getDescForRootVar(b)).content);
}

test "unify - a & b box with same arg unify" {
    const gpa = std.testing.allocator;

    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = Content{ .structure = .empty_record };
    const str_var = try env.module_env.types.freshFromContent(str);

    const box_str = try env.mkBox(str_var);

    const a = try env.module_env.types.freshFromContent(box_str);
    const b = try env.module_env.types.freshFromContent(box_str);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));
    try std.testing.expectEqual(box_str, (try env.getDescForRootVar(b)).content);
}

// unification - structure/structure - tuple //
// unification - structure/structure - poly/compact_int //
// unification - structure/structure - poly/compact_frac //
// unification - structure/structure - poly/poly rigid //
// unification - structure/structure - poly/compact rigid //
// unification - structure/structure - func //

test "unify - first is flex, second is func" {
    const gpa = std.testing.allocator;

    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const tag_payload = try env.module_env.types.fresh();
    const tag = try env.mkTag("Some", &[_]Var{tag_payload});
    const backing_var = try env.module_env.types.freshFromContent((try env.mkTagUnionOpen(&[_]Tag{tag})).content);
    const nominal_type = try env.module_env.types.freshFromContent(try env.mkNominalType("List", backing_var, &[_]Var{}));
    const arg = try env.module_env.types.fresh();
    const func = try env.mkFuncUnbound(&[_]Var{arg}, nominal_type);

    const a = try env.module_env.types.fresh();
    const b = try env.module_env.types.freshFromContent(func);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(true, result.isAccepted());
}
// unification - structure/structure - nominal type //

// unification - nominal types with anonymous tag unions //

test "unify - anonymous tag union unifies with nominal tag union (nominal on left)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create nominal type: Foo := [A(Str), B]
    const str_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const tag_a = try env.mkTag("A", &[_]Var{str_var});
    const tag_b = try env.mkTag("B", &[_]Var{});
    const backing_tu = try env.mkTagUnionClosed(&[_]Tag{ tag_a, tag_b });
    const backing_var = try env.module_env.types.freshFromContent(backing_tu.content);
    const nominal_var = try env.module_env.types.freshFromContent(
        try env.mkNominalType("Foo", backing_var, &[_]Var{}),
    );

    // Create anonymous tag union: [A(Str)]
    const anon_tag_a = try env.mkTag("A", &[_]Var{str_var});
    const anon_tu = try env.mkTagUnionOpen(&[_]Tag{anon_tag_a});
    const anon_var = try env.module_env.types.freshFromContent(anon_tu.content);

    // Unify: Foo ~ [A(Str)]
    const result = try env.unify(nominal_var, anon_var);

    // Should succeed and merge to nominal type
    try std.testing.expectEqual(.unified, result);
    const resolved = env.module_env.types.resolveVar(anon_var);
    try std.testing.expect(resolved.desc.content == .structure);
    try std.testing.expect(resolved.desc.content.structure == .nominal_type);
}

test "unify - anonymous tag union unifies with nominal (nominal on right)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create nominal type: Foo := [A, B, C]
    const tag_a = try env.mkTag("A", &[_]Var{});
    const tag_b = try env.mkTag("B", &[_]Var{});
    const tag_c = try env.mkTag("C", &[_]Var{});
    const backing_tu = try env.mkTagUnionClosed(&[_]Tag{ tag_a, tag_b, tag_c });
    const backing_var = try env.module_env.types.freshFromContent(backing_tu.content);
    const nominal_var = try env.module_env.types.freshFromContent(
        try env.mkNominalType("Foo", backing_var, &[_]Var{}),
    );

    // Create anonymous tag union: [B]
    const anon_tag_b = try env.mkTag("B", &[_]Var{});
    const anon_tu = try env.mkTagUnionOpen(&[_]Tag{anon_tag_b});
    const anon_var = try env.module_env.types.freshFromContent(anon_tu.content);

    // Unify: [B] ~ Foo  (swapped order)
    const result = try env.unify(anon_var, nominal_var);

    // Should succeed and merge to nominal type
    try std.testing.expectEqual(.unified, result);
    const resolved = env.module_env.types.resolveVar(anon_var);
    try std.testing.expect(resolved.desc.content == .structure);
    try std.testing.expect(resolved.desc.content.structure == .nominal_type);
}

test "unify - anonymous tag union with wrong tag fails" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create nominal type: Foo := [A, B]
    const tag_a = try env.mkTag("A", &[_]Var{});
    const tag_b = try env.mkTag("B", &[_]Var{});
    const backing_tu = try env.mkTagUnionClosed(&[_]Tag{ tag_a, tag_b });
    const backing_var = try env.module_env.types.freshFromContent(backing_tu.content);
    const nominal_var = try env.module_env.types.freshFromContent(
        try env.mkNominalType("Foo", backing_var, &[_]Var{}),
    );

    // Create anonymous tag union: [D]  (D doesn't exist in Foo)
    const anon_tag_d = try env.mkTag("D", &[_]Var{});
    const anon_tu = try env.mkTagUnionOpen(&[_]Tag{anon_tag_d});
    const anon_var = try env.module_env.types.freshFromContent(anon_tu.content);

    // Unify: Foo ~ [D]  - should fail
    const result = try env.unify(nominal_var, anon_var);

    // Should fail
    try std.testing.expectEqual(false, result.isAccepted());
}

test "unify - anonymous tag union with multiple tags unifies" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create nominal type: Foo := [A, B, C]
    const tag_a = try env.mkTag("A", &[_]Var{});
    const tag_b = try env.mkTag("B", &[_]Var{});
    const tag_c = try env.mkTag("C", &[_]Var{});
    const backing_tu = try env.mkTagUnionClosed(&[_]Tag{ tag_a, tag_b, tag_c });
    const backing_var = try env.module_env.types.freshFromContent(backing_tu.content);
    const nominal_var = try env.module_env.types.freshFromContent(
        try env.mkNominalType("Foo", backing_var, &[_]Var{}),
    );

    // Create anonymous tag union: [A, B]
    const anon_tag_a = try env.mkTag("A", &[_]Var{});
    const anon_tag_b = try env.mkTag("B", &[_]Var{});
    const anon_tu = try env.mkTagUnionOpen(&[_]Tag{ anon_tag_a, anon_tag_b });
    const anon_var = try env.module_env.types.freshFromContent(anon_tu.content);

    // Unify: Foo ~ [A, B]
    const result = try env.unify(nominal_var, anon_var);

    // Should succeed
    try std.testing.expectEqual(.unified, result);
    const resolved = env.module_env.types.resolveVar(anon_var);
    try std.testing.expect(resolved.desc.content == .structure);
    try std.testing.expect(resolved.desc.content.structure == .nominal_type);
}

test "unify - issue 11024 - empty nominal row absorption respects field kinds and width in both orders" {
    const Kind = enum { optional, defaulted, required, unresolved };
    for ([_]Kind{ .optional, .defaulted, .required, .unresolved }) |kind| {
        for ([_]bool{ false, true }) |exact| {
            for (0..2) |order| {
                var env = try TestEnv.init(std.testing.allocator);
                defer env.deinit();
                const store = &env.module_env.types;
                const value = try store.freshFromContent(.{ .structure = .empty_record });
                const default_id = types_mod.DefaultId{
                    .origin_module = env.module_env.selfModuleIdentity(),
                    .expr_node = 123,
                };
                const presence = try store.freshFromContent(switch (kind) {
                    .optional => .{ .field_presence = .optional },
                    .defaulted => .{ .field_presence = .{ .defaulted = default_id } },
                    .required => .{ .field_presence = .required },
                    .unresolved => .{ .flex = Flex.init() },
                });
                const backing = try store.freshFromContent((try env.mkRecordClosed(&.{
                    try env.mkUnknownRecordField("field", presence, value),
                })).content);
                const nominal = try store.freshFromContent(try env.mkNominalType("Cfg", backing, &.{}));
                // A `{}` literal: no fields over an uncommitted tail.
                const tail = try store.fresh();
                try store.markUncommittedRecordTail(tail, false);
                const empty = try store.freshFromContent((try env.mkRecord(&.{}, tail)).content);
                const a = if (order == 0) nominal else empty;
                const b = if (order == 0) empty else nominal;
                const result = if (exact) try env.unifyExact(a, b) else try env.unifyWriteNoReport(a, b);
                const accepts = !exact and (kind == .optional or kind == .defaulted);
                try std.testing.expectEqual(@as(Result, if (accepts) .unified else .mismatch), result);
                if (accepts) {
                    try std.testing.expect(store.resolveVar(empty).desc.content.structure == .nominal_type);
                    try std.testing.expect(store.resolveVar(backing).desc.content.structure == .record);
                }
                const omissions = env.scratch.absorbed_record_defaults.items();
                try std.testing.expectEqual(@as(usize, if (accepts and kind == .defaulted) 1 else 0), omissions.len);
                if (omissions.len != 0) {
                    // Publication groups by the whole construction, not its
                    // internal extension or the nominal on the other side.
                    try std.testing.expectEqual(empty, omissions[0].record_var);
                    try std.testing.expectEqual(default_id, omissions[0].default);
                }

                // A committed empty record never lifts.
                const committed = try store.freshFromContent(.{ .structure = .empty_record });
                const committed_result = if (order == 0) try env.unifyWriteNoReport(nominal, committed) else try env.unifyWriteNoReport(committed, nominal);
                try std.testing.expectEqual(Result.mismatch, committed_result);
            }
        }
    }
}

test "unify - issue 11024 - zero-field nominal head still checks its required extension" {
    for (0..2) |order| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const store = &env.module_env.types;
        const value = try store.freshFromContent(.{ .structure = .empty_record });
        const tail = try store.freshFromContent((try env.mkRecordClosed(&.{
            try env.mkRecordField("required_tail", value),
        })).content);
        const backing = try store.freshFromContent((try env.mkRecord(&.{}, tail)).content);
        const nominal = try store.freshFromContent(try env.mkNominalType("Cfg", backing, &.{}));
        const empty = try store.freshFromContent(.{ .structure = .empty_record });
        const result = if (order == 0)
            try env.unifyWriteNoReport(nominal, empty)
        else
            try env.unifyWriteNoReport(empty, nominal);
        try std.testing.expectEqual(Result.mismatch, result);
        try std.testing.expectEqual(Content{ .structure = .empty_record }, store.resolveVar(empty).desc.content);
    }
}

test "unify - issue 11024 - zero-field nominal backing stays structural across constructions" {
    for (0..2) |order| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const store = &env.module_env.types;
        const backing = try store.freshFromContent((try env.mkRecordClosed(&.{})).content);
        const nominal = try store.freshFromContent(try env.mkNominalType("Cfg", backing, &.{}));
        for (0..2) |_| {
            const tail = try store.fresh();
            try store.markUncommittedRecordTail(tail, false);
            const empty = try store.freshFromContent((try env.mkRecord(&.{}, tail)).content);
            const result = if (order == 0)
                try env.unifyExact(nominal, empty)
            else
                try env.unifyExact(empty, nominal);
            try std.testing.expectEqual(Result.unified, result);
            const record = store.resolveVar(backing).desc.content.structure.record;
            try std.testing.expectEqual(Content{ .structure = .empty_record }, store.resolveVar(record.ext).desc.content);
        }
    }
}

// unification - empty nominal types //

test "unify - empty nominal type with empty tag union (nominal on left)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create nominal type: Empty := []
    const backing_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    const nominal_var = try env.module_env.types.freshFromContent(
        try env.mkNominalType("Empty", backing_var, &[_]Var{}),
    );

    // Create an empty tag union inference closed: []
    const empty_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    try env.module_env.types.markUncommittedTagTail(empty_var);
    const empty_union = try env.module_env.types.freshFromContent((try env.mkTagUnion(&.{}, empty_var)).content);

    // Unify: Empty ~ []
    const result = try env.unify(nominal_var, empty_union);

    // Should succeed and merge to nominal type
    try std.testing.expectEqual(.unified, result);
    const resolved = env.module_env.types.resolveVar(empty_union);
    try std.testing.expect(resolved.desc.content == .structure);
    try std.testing.expect(resolved.desc.content.structure == .nominal_type);

    // A committed empty tag union never lifts.
    const committed = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    try std.testing.expect((try env.unify(nominal_var, committed)).isProblem());
}

test "unify - empty tag union with empty nominal type (nominal on right)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create an empty tag union inference closed: []
    const empty_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    try env.module_env.types.markUncommittedTagTail(empty_var);
    const empty_union = try env.module_env.types.freshFromContent((try env.mkTagUnion(&.{}, empty_var)).content);

    // Create nominal type: Empty := []
    const backing_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    const nominal_var = try env.module_env.types.freshFromContent(
        try env.mkNominalType("Empty", backing_var, &[_]Var{}),
    );

    // Unify: [] ~ Empty
    const result = try env.unify(empty_union, nominal_var);

    // Should succeed and merge to nominal type
    try std.testing.expectEqual(.unified, result);
    const resolved = env.module_env.types.resolveVar(empty_union);
    try std.testing.expect(resolved.desc.content == .structure);
    try std.testing.expect(resolved.desc.content.structure == .nominal_type);
}

test "unify - two empty nominal types" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create nominal type: Empty1 := []
    const backing_var1 = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    const nominal_var1 = try env.module_env.types.freshFromContent(
        try env.mkNominalType("Empty1", backing_var1, &[_]Var{}),
    );

    // Create nominal type: Empty2 := []
    const backing_var2 = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    const nominal_var2 = try env.module_env.types.freshFromContent(
        try env.mkNominalType("Empty2", backing_var2, &[_]Var{}),
    );

    // Unify: Empty1 ~ Empty2 - should fail (different nominal types)
    const result = try env.unify(nominal_var1, nominal_var2);

    // Should fail because they're different nominal types
    try std.testing.expectEqual(false, result.isAccepted());
}

test "unify - two applications of one nominal whose arguments are one class merge into the second" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const arg = try types.freshFromContent(Content{ .structure = .empty_record });
    const backing_var = try types.freshFromContent(Content{ .structure = .empty_tag_union });
    const a = try types.freshFromContent(try env.mkNominalType("Wrapper", backing_var, &[_]Var{arg}));
    const b_nominal = try env.mkNominalType("Wrapper", backing_var, &[_]Var{arg});
    const b = try types.freshFromContent(b_nominal);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(b, types.resolveVar(a).var_);
    try std.testing.expectEqual(b_nominal, types.resolveVar(b).desc.content);
}

test "unify - two applications of one nominal relate their arguments before they merge" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const backing_var = try types.freshFromContent(Content{ .structure = .empty_tag_union });
    const a_arg = try types.fresh();
    const a = try types.freshFromContent(try env.mkNominalType("Wrapper", backing_var, &[_]Var{a_arg}));
    const b_arg = try types.freshFromContent(Content{ .structure = .empty_record });
    const b_nominal = try env.mkNominalType("Wrapper", backing_var, &[_]Var{b_arg});
    const b = try types.freshFromContent(b_nominal);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(b_arg, types.resolveVar(a_arg).var_);
    try std.testing.expectEqual(b, types.resolveVar(a).var_);
    try std.testing.expectEqual(b_nominal, types.resolveVar(b).desc.content);
}

test "unify - two applications of one nominal with a mismatched argument do not unify" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const backing_var = try types.freshFromContent(Content{ .structure = .empty_tag_union });
    const a_arg = try types.freshFromContent(Content{ .structure = .empty_record });
    const a = try types.freshFromContent(try env.mkNominalType("Wrapper", backing_var, &[_]Var{a_arg}));
    const b_arg = try types.freshFromContent(try env.mkTuple(&[_]Var{a_arg}));
    const b = try types.freshFromContent(try env.mkNominalType("Wrapper", backing_var, &[_]Var{b_arg}));

    const result = try env.unify(a, b);

    try std.testing.expectEqual(false, result.isAccepted());
}

test "unify - distinct concrete builtin numeric nominals never unify" {
    // Two concrete builtin numeric nominals with different identities
    // (origin + source decl) never unify: the unifier has no implicit numeric
    // widening or coercion.
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Builtin numeric nominals are opaque, builtin-origin, zero-arg, with an
    // empty tag union backing and a present source decl (see
    // `mkNumberTypeContent` in src/check/Check.zig). Mirror that shape for
    // U8 and I64 with distinct source decls.
    const origin_module = try env.module_env.internModuleIdentity(
        &(@as([32]u8, @splat(0x33))),
        Ident.Idx.NONE,
    );

    const u8_backing = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    _ = try env.module_env.types.registerNominalDecl(.{
        .ident = try env.mkTypeIdent("U8"),
        .origin_module = origin_module,
        .source = try types_mod.NominalType.Source.initChecked(
            try types_mod.SourceDecl.fromStatementWithBuiltinOriginChecked(1, true),
            true,
            true,
        ),
        .formals = types_mod.Var.SafeList.Range.empty(),
        .backing = u8_backing,
        .flags = .{ .valid = true },
    });
    const u8_var = try env.module_env.types.freshFromContent(
        try env.module_env.types.mkNominalWithSourceDeclAndBuiltinOrigin(
            try env.mkTypeIdent("U8"),
            &[_]Var{},
            origin_module,
            1, // source decl
            true, // opaque
            true, // builtin origin
        ),
    );

    const i64_backing = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    _ = try env.module_env.types.registerNominalDecl(.{
        .ident = try env.mkTypeIdent("I64"),
        .origin_module = origin_module,
        .source = try types_mod.NominalType.Source.initChecked(
            try types_mod.SourceDecl.fromStatementWithBuiltinOriginChecked(2, true),
            true,
            true,
        ),
        .formals = types_mod.Var.SafeList.Range.empty(),
        .backing = i64_backing,
        .flags = .{ .valid = true },
    });
    const i64_var = try env.module_env.types.freshFromContent(
        try env.module_env.types.mkNominalWithSourceDeclAndBuiltinOrigin(
            try env.mkTypeIdent("I64"),
            &[_]Var{},
            origin_module,
            2, // source decl
            true, // opaque
            true, // builtin origin
        ),
    );

    // Unify: U8 ~ I64 - must fail (no implicit numeric coercion)
    const result = try env.unify(u8_var, i64_var);
    try std.testing.expectEqual(false, result.isAccepted());
}

test "unify - empty nominal type with non-empty tag union fails" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create nominal type: Empty := []
    const backing_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_tag_union });
    const nominal_var = try env.module_env.types.freshFromContent(
        try env.mkNominalType("Empty", backing_var, &[_]Var{}),
    );

    // Create non-empty tag union: [A]
    const anon_tag_a = try env.mkTag("A", &[_]Var{});
    const anon_tu = try env.mkTagUnionOpen(&[_]Tag{anon_tag_a});
    const anon_var = try env.module_env.types.freshFromContent(anon_tu.content);

    // Unify: Empty ~ [A] - should fail
    const result = try env.unify(nominal_var, anon_var);

    // Should fail
    try std.testing.expectEqual(false, result.isAccepted());
}

// unification - opaque types with anonymous tag unions //
// These tests verify that opaque types (::) can unify with tag unions
// when we're in the same module where the opaque type is defined.

test "unify - anonymous tag union unifies with opaque type (same module)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create opaque type: Foo :: [A, B]
    const tag_a = try env.mkTag("A", &[_]Var{});
    const tag_b = try env.mkTag("B", &[_]Var{});
    const backing_tu = try env.mkTagUnionClosed(&[_]Tag{ tag_a, tag_b });
    const backing_var = try env.module_env.types.freshFromContent(backing_tu.content);
    const opaque_var = try env.module_env.types.freshFromContent(
        try env.mkOpaqueType("Foo", backing_var, &[_]Var{}),
    );

    // Create anonymous tag union: [A]
    const anon_tag_a = try env.mkTag("A", &[_]Var{});
    const anon_tu = try env.mkTagUnionOpen(&[_]Tag{anon_tag_a});
    const anon_var = try env.module_env.types.freshFromContent(anon_tu.content);

    // Unify: Foo ~ [A] - should succeed since we're in the same module
    const result = try env.unify(opaque_var, anon_var);

    // Should succeed and merge to opaque type
    try std.testing.expectEqual(.unified, result);
    const resolved = env.module_env.types.resolveVar(anon_var);
    try std.testing.expect(resolved.desc.content == .structure);
    try std.testing.expect(resolved.desc.content.structure == .nominal_type);
}

test "unify - anonymous tag union unifies with opaque type (tag union on left)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create opaque type: Bar :: [X, Y, Z]
    const tag_x = try env.mkTag("X", &[_]Var{});
    const tag_y = try env.mkTag("Y", &[_]Var{});
    const tag_z = try env.mkTag("Z", &[_]Var{});
    const backing_tu = try env.mkTagUnionClosed(&[_]Tag{ tag_x, tag_y, tag_z });
    const backing_var = try env.module_env.types.freshFromContent(backing_tu.content);
    const opaque_var = try env.module_env.types.freshFromContent(
        try env.mkOpaqueType("Bar", backing_var, &[_]Var{}),
    );

    // Create anonymous tag union: [Y]
    const anon_tag_y = try env.mkTag("Y", &[_]Var{});
    const anon_tu = try env.mkTagUnionOpen(&[_]Tag{anon_tag_y});
    const anon_var = try env.module_env.types.freshFromContent(anon_tu.content);

    // Unify: [Y] ~ Bar - should succeed since we're in the same module
    const result = try env.unify(anon_var, opaque_var);

    // Should succeed and merge to opaque type
    try std.testing.expectEqual(.unified, result);
    const resolved = env.module_env.types.resolveVar(anon_var);
    try std.testing.expect(resolved.desc.content == .structure);
    try std.testing.expect(resolved.desc.content.structure == .nominal_type);
}

// unification - records - partition fields //

test "partitionFields - same record" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const var_x = try env.module_env.types.fresh();
    const var_y = try env.module_env.types.fresh();
    const field_x = try env.mkRecordField("field_x", var_x);
    const field_y = try env.mkRecordField("field_y", var_y);

    const range = try env.scratch.appendSliceGathered(.record, &[_]RecordField{ field_x, field_y });

    const result = try unify_mod.partitionRow(
        .record,
        env.module_env.getIdentStoreConst(),
        env.module_env.selfModuleIdentity(),
        &env.module_env.types,
        &env.scratch,
        &env.occurs_scratch,
        range,
        range,
    );

    try std.testing.expectEqual(0, result.only_in_a.len());
    try std.testing.expectEqual(0, result.only_in_b.len());
    try std.testing.expectEqual(2, result.in_both.len());

    const both_slice = env.scratch.in_both_fields.sliceRange(result.in_both);
    try std.testing.expectEqual(field_x, both_slice[0].a);
    try std.testing.expectEqual(field_x, both_slice[0].b);
    try std.testing.expectEqual(field_y, both_slice[1].a);
    try std.testing.expectEqual(field_y, both_slice[1].b);
}

test "partitionFields - disjoint fields" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const var_a1 = try env.module_env.types.fresh();
    const var_a2 = try env.module_env.types.fresh();
    const var_b1 = try env.module_env.types.fresh();
    const a1 = try env.mkRecordField("a1", var_a1);
    const a2 = try env.mkRecordField("a2", var_a2);
    const b1 = try env.mkRecordField("b1", var_b1);

    const a_range = try env.scratch.appendSliceGathered(.record, &[_]RecordField{ a1, a2 });
    const b_range = try env.scratch.appendSliceGathered(.record, &[_]RecordField{b1});

    const result = try unify_mod.partitionRow(
        .record,
        env.module_env.getIdentStoreConst(),
        env.module_env.selfModuleIdentity(),
        &env.module_env.types,
        &env.scratch,
        &env.occurs_scratch,
        a_range,
        b_range,
    );

    try std.testing.expectEqual(2, result.only_in_a.len());
    try std.testing.expectEqual(1, result.only_in_b.len());
    try std.testing.expectEqual(0, result.in_both.len());

    const only_in_a_slice = env.scratch.only_in_a_fields.sliceRange(result.only_in_a);
    try std.testing.expectEqual(a1, only_in_a_slice[0]);
    try std.testing.expectEqual(a2, only_in_a_slice[1]);

    const only_in_b_slice = env.scratch.only_in_b_fields.sliceRange(result.only_in_b);
    try std.testing.expectEqual(b1, only_in_b_slice[0]);
}

test "partitionFields - overlapping fields" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const var_a1 = try env.module_env.types.fresh();
    const var_both = try env.module_env.types.fresh();
    const var_b1 = try env.module_env.types.fresh();
    const a1 = try env.mkRecordField("a1", var_a1);
    const both = try env.mkRecordField("both", var_both);
    const b1 = try env.mkRecordField("b1", var_b1);

    const a_range = try env.scratch.appendSliceGathered(.record, &[_]RecordField{ a1, both });
    const b_range = try env.scratch.appendSliceGathered(.record, &[_]RecordField{ b1, both });

    const result = try unify_mod.partitionRow(
        .record,
        env.module_env.getIdentStoreConst(),
        env.module_env.selfModuleIdentity(),
        &env.module_env.types,
        &env.scratch,
        &env.occurs_scratch,
        a_range,
        b_range,
    );

    try std.testing.expectEqual(1, result.only_in_a.len());
    try std.testing.expectEqual(1, result.only_in_b.len());
    try std.testing.expectEqual(1, result.in_both.len());

    const both_slice = env.scratch.in_both_fields.sliceRange(result.in_both);
    try std.testing.expectEqual(both, both_slice[0].a);
    try std.testing.expectEqual(both, both_slice[0].b);

    const only_in_a_slice = env.scratch.only_in_a_fields.sliceRange(result.only_in_a);
    try std.testing.expectEqual(a1, only_in_a_slice[0]);

    const only_in_b_slice = env.scratch.only_in_b_fields.sliceRange(result.only_in_b);
    try std.testing.expectEqual(b1, only_in_b_slice[0]);
}

test "partitionFields - reordering is normalized" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const var_f1 = try env.module_env.types.fresh();
    const var_f2 = try env.module_env.types.fresh();
    const var_f3 = try env.module_env.types.fresh();
    const f1 = try env.mkRecordField("f1", var_f1);
    const f2 = try env.mkRecordField("f2", var_f2);
    const f3 = try env.mkRecordField("f3", var_f3);

    const a_range = try env.scratch.appendSliceGathered(.record, &[_]RecordField{ f3, f1, f2 });
    const b_range = try env.scratch.appendSliceGathered(.record, &[_]RecordField{ f1, f2, f3 });

    const result = try unify_mod.partitionRow(
        .record,
        env.module_env.getIdentStoreConst(),
        env.module_env.selfModuleIdentity(),
        &env.module_env.types,
        &env.scratch,
        &env.occurs_scratch,
        a_range,
        b_range,
    );

    try std.testing.expectEqual(0, result.only_in_a.len());
    try std.testing.expectEqual(0, result.only_in_b.len());
    try std.testing.expectEqual(3, result.in_both.len());

    const both = env.scratch.in_both_fields.sliceRange(result.in_both);
    try std.testing.expectEqual(f1, both[0].a);
    try std.testing.expectEqual(f1, both[0].b);
    try std.testing.expectEqual(f2, both[1].a);
    try std.testing.expectEqual(f2, both[1].b);
    try std.testing.expectEqual(f3, both[2].a);
    try std.testing.expectEqual(f3, both[2].b);
}

// unification - structure/structure - records closed //

test "unify - identical closed records" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const fields = [_]RecordField{try env.mkRecordField("a", str)};
    const record_data = try env.mkRecordClosed(&fields);
    const record_data_fields = env.module_env.types.record_fields.sliceRange(record_data.record.fields);

    const a = try env.module_env.types.freshFromContent(record_data.content);
    const b = try env.module_env.types.freshFromContent(record_data.content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));

    const b_record = try TestEnv.getRecordOrErr(try env.getDescForRootVar(b));
    const b_record_fields = env.module_env.types.record_fields.sliceRange(b_record.fields);
    try std.testing.expectEqualSlices(Ident.Idx, record_data_fields.items(.name), b_record_fields.items(.name));
    try std.testing.expectEqualSlices(RecordField.Presence, record_data_fields.items(.presence), b_record_fields.items(.presence));
}

test "unify - closed record mismatch on diff fields (fail)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const field1 = try env.mkRecordField("field1", str);
    const field2 = try env.mkRecordField("field2", str);

    const a_record_data = try env.mkRecordClosed(&[_]RecordField{ field1, field2 });
    const a = try env.module_env.types.freshFromContent(a_record_data.content);

    const b_record_data = try env.mkRecordClosed(&[_]RecordField{field1});
    const b = try env.module_env.types.freshFromContent(b_record_data.content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(false, result.isAccepted());
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));

    const desc_b = try env.getDescForRootVar(b);
    try std.testing.expectEqual(Content.err, desc_b.content);
}

// unification - structure/structure - records open //

test "unify - identical open records" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const field_shared = try env.mkRecordField("x", str);

    const a_rec_data = try env.mkRecordOpen(&[_]RecordField{field_shared});
    const a = try env.module_env.types.freshFromContent(a_rec_data.content);
    const b_rec_data = try env.mkRecordOpen(&[_]RecordField{field_shared});
    const b = try env.module_env.types.freshFromContent(b_rec_data.content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));

    // check that the update var at b is correct

    const b_record = try TestEnv.getRecordOrErr(try env.getDescForRootVar(b));
    try std.testing.expectEqual(1, b_record.fields.len());
    const b_record_fields = env.module_env.types.getRecordFieldsSlice(b_record.fields);
    try std.testing.expectEqual(field_shared.name, b_record_fields.items(.name)[0]);
    try std.testing.expectEqual(field_shared.presence, b_record_fields.items(.presence)[0]);

    const b_ext = env.module_env.types.resolveVar(b_record.ext).desc.content;
    try std.testing.expectEqual(Content{ .flex = Flex.init() }, b_ext);

    // check that fresh vars are correct

    try std.testing.expectEqual(0, env.scratch.fresh_vars.len());
}

// unification - structure/structure - records open+closed //

test "unify - open record extends closed (fail)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const field_x = try env.mkRecordField("field_x", str);
    const field_y = try env.mkRecordField("field_y", str);

    const open = try env.module_env.types.freshFromContent((try env.mkRecordOpen(&[_]RecordField{ field_x, field_y })).content);
    const closed = try env.module_env.types.freshFromContent((try env.mkRecordClosed(&[_]RecordField{field_x})).content);

    const result = try env.unify(open, closed);

    try std.testing.expectEqual(false, result.isAccepted());
    try std.testing.expectEqual(Slot{ .redirect = closed }, env.module_env.types.getSlot(open));
    try std.testing.expectEqual(Content.err, (try env.getDescForRootVar(closed)).content);
}

test "unify - closed record extends open" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const field_x = try env.mkRecordField("field_x", str);
    const field_y = try env.mkRecordField("field_y", str);

    const open = try env.module_env.types.freshFromContent((try env.mkRecordOpen(&[_]RecordField{field_x})).content);
    const closed = try env.module_env.types.freshFromContent((try env.mkRecordClosed(&[_]RecordField{ field_x, field_y })).content);

    const result = try env.unify(open, closed);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = closed }, env.module_env.types.getSlot(open));
}

test "unify - width absorption validates the complete extension chain before mutation" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const value_ty = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const optional_kind = try env.module_env.types.freshFromContent(.{ .field_presence = .optional });
    const tail = try env.module_env.types.freshFromContent((try env.mkRecordClosed(&.{
        try env.mkRecordField("required_tail", value_ty),
    })).content);
    const head = try env.module_env.types.freshFromContent((try env.mkRecord(&.{
        try env.mkUnknownRecordField("optional_head", optional_kind, value_ty),
    }, tail)).content);
    const empty = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });

    const result = try env.unifyWriteNoReport(head, empty);
    try std.testing.expectEqual(Result.mismatch, result);
    try std.testing.expect(env.module_env.types.resolveVar(head).desc_idx != env.module_env.types.resolveVar(empty).desc_idx);
}

test "unify - exact zero-field closed row and empty record agree" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const closed_zero_field_row = try env.module_env.types.freshFromContent((try env.mkRecordClosed(&.{})).content);
    const empty = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });

    try std.testing.expectEqual(Result.unified, try env.unifyExact(closed_zero_field_row, empty));
}

// unification - structure/structure - records shared field presence //
//
// These exercise `unifySharedFieldPresence`: two closed records that share one
// field name, whose presences must be combined. `unifyOneFieldRecords` passes
// the first record as `a` and the second as `b`, so the pair below reads
// left-to-right as `a_presence ~ b_presence`.

test "unify - field presence - required and defaulted merge to required in both orders" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const default_id = types_mod.DefaultId{
        .origin_module = env.module_env.selfModuleIdentity(),
        .expr_node = 1,
    };

    for (0..2) |order| {
        const required = try env.module_env.types.freshFromContent(.{ .field_presence = .required });
        const defaulted = try env.module_env.types.freshFromContent(.{ .field_presence = .{ .defaulted = default_id } });
        const result = if (order == 0)
            try env.unify(required, defaulted)
        else
            try env.unify(defaulted, required);

        try std.testing.expectEqual(Result.unified, result);
        try std.testing.expectEqual(
            Content{ .field_presence = .required },
            env.module_env.types.resolveVar(required).desc.content,
        );
    }
}

test "unify - field presence - different default identities still mismatch" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const module_identity = env.module_env.selfModuleIdentity();
    const first = try env.module_env.types.freshFromContent(.{ .field_presence = .{ .defaulted = .{
        .origin_module = module_identity,
        .expr_node = 1,
    } } });
    const second = try env.module_env.types.freshFromContent(.{ .field_presence = .{ .defaulted = .{
        .origin_module = module_identity,
        .expr_node = 2,
    } } });

    try std.testing.expectEqual(Result.mismatch, try env.unifyWriteNoReport(first, second));
}

test "unify - shared field presence - present ~ present" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const ta = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const tb = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });

    const res = try env.unifyOneFieldRecords(
        try env.mkRecordField("x", ta),
        try env.mkRecordField("x", tb),
    );

    try std.testing.expectEqual(.unified, res.result);
    try std.testing.expectEqual(null, (try env.onlyFieldPresence(res.b)).presenceVar());
    // The two field types were unified.
    try std.testing.expectEqual(
        env.module_env.types.resolveVar(ta).desc_idx,
        env.module_env.types.resolveVar(tb).desc_idx,
    );
}

test "unify - shared field presence - present ~ unknown forces present" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const ta = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const tb = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const p = try env.module_env.types.freshFromContent(.{ .flex = Flex.init() });

    const res = try env.unifyOneFieldRecords(
        try env.mkRecordField("x", ta),
        try env.mkUnknownRecordField("x", p, tb),
    );

    try std.testing.expectEqual(.unified, res.result);
    // The merged field keeps referencing the presence var (load-bearing for
    // annotation sealing); the fact lives in π.
    const merged = try env.onlyFieldPresence(res.b);
    try std.testing.expect(merged.presenceVar() != null);
    // The undetermined presence var was forced to `present` and propagates.
    try std.testing.expectEqual(Content{ .field_presence = .required }, env.module_env.types.resolveVar(p).desc.content);
    try std.testing.expectEqual(Content{ .field_presence = .required }, env.module_env.types.resolveVar(merged.presenceVar().?).desc.content);
    // The types were unified.
    try std.testing.expectEqual(
        env.module_env.types.resolveVar(ta).desc_idx,
        env.module_env.types.resolveVar(tb).desc_idx,
    );
}

test "unify - shared field presence - unknown ~ present forces present" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const ta = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const tb = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const p = try env.module_env.types.freshFromContent(.{ .flex = Flex.init() });

    const res = try env.unifyOneFieldRecords(
        try env.mkUnknownRecordField("x", p, ta),
        try env.mkRecordField("x", tb),
    );

    try std.testing.expectEqual(.unified, res.result);
    // Mirrors `present ~ unknown`: the wrapper is kept, the fact lives in π.
    try std.testing.expect((try env.onlyFieldPresence(res.b)).presenceVar() != null);
    try std.testing.expectEqual(Content{ .field_presence = .required }, env.module_env.types.resolveVar(p).desc.content);
}

test "unify - shared field presence - unknown ~ unknown stays undetermined" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const ta = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const tb = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const pa = try env.module_env.types.freshFromContent(.{ .flex = Flex.init() });
    const pb = try env.module_env.types.freshFromContent(.{ .flex = Flex.init() });

    const res = try env.unifyOneFieldRecords(
        try env.mkUnknownRecordField("x", pa, ta),
        try env.mkUnknownRecordField("x", pb, tb),
    );

    try std.testing.expectEqual(.unified, res.result);
    try std.testing.expect((try env.onlyFieldPresence(res.b)).presenceVar() != null);
    // Neither side forced a fact, so the two presence vars unified and stay flex.
    try std.testing.expectEqual(
        env.module_env.types.resolveVar(pa).desc_idx,
        env.module_env.types.resolveVar(pb).desc_idx,
    );
    try std.testing.expectEqual(Content{ .flex = Flex.init() }, env.module_env.types.resolveVar(pa).desc.content);
}

test "unify - shared field presence - present ~ present with incompatible types (fail)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Confirms the type axis is scheduled: same presence, but the field types
    // cannot unify.
    const ta = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const tb = try env.module_env.types.freshFromContent(.{ .structure = .empty_tag_union });

    const res = try env.unifyOneFieldRecords(
        try env.mkRecordField("x", ta),
        try env.mkRecordField("x", tb),
    );

    try std.testing.expectEqual(false, res.result.isAccepted());
    try std.testing.expectEqual(Content.err, (try env.getDescForRootVar(res.b)).content);
}

test "unify - shared field presence - present ~ unknown pinned optional (fail)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Confirms the presence axis is scheduled: `a` demands present, but the
    // unknown's kind var is already pinned to `optional` (one value, one
    // layout—design.md "Field Kinds").
    const ta = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const tb = try env.module_env.types.freshFromContent(.{ .structure = .empty_record });
    const p = try env.module_env.types.freshFromContent(.{ .field_presence = .optional });

    const res = try env.unifyOneFieldRecords(
        try env.mkRecordField("x", ta),
        try env.mkUnknownRecordField("x", p, tb),
    );

    try std.testing.expectEqual(false, res.result.isAccepted());
    try std.testing.expectEqual(Content.err, (try env.getDescForRootVar(res.b)).content);
}

// unification - tag unions - partition tags //

test "partitionTags - same tags" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const var_x = try env.module_env.types.fresh();
    const var_y = try env.module_env.types.fresh();
    const tag_x = try env.mkTag("X", &[_]Var{var_x});
    const tag_y = try env.mkTag("Y", &[_]Var{var_y});

    const range = try env.scratch.appendSliceGathered(.tag_union, &[_]Tag{ tag_x, tag_y });

    const result = try unify_mod.partitionRow(
        .tag_union,
        env.module_env.getIdentStoreConst(),
        env.module_env.selfModuleIdentity(),
        &env.module_env.types,
        &env.scratch,
        &env.occurs_scratch,
        range,
        range,
    );

    try std.testing.expectEqual(0, result.only_in_a.len());
    try std.testing.expectEqual(0, result.only_in_b.len());
    try std.testing.expectEqual(2, result.in_both.len());

    const both_slice = env.scratch.in_both_tags.sliceRange(result.in_both);
    try std.testing.expectEqual(tag_x, both_slice[0].a);
    try std.testing.expectEqual(tag_x, both_slice[0].b);
    try std.testing.expectEqual(tag_y, both_slice[1].a);
    try std.testing.expectEqual(tag_y, both_slice[1].b);
}

test "partitionTags - disjoint fields" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const var_a1 = try env.module_env.types.fresh();
    const var_a2 = try env.module_env.types.fresh();
    const var_b1 = try env.module_env.types.fresh();
    const a1 = try env.mkTag("A1", &[_]Var{var_a1});
    const a2 = try env.mkTag("A2", &[_]Var{var_a2});
    const b1 = try env.mkTag("B1", &[_]Var{var_b1});

    const a_range = try env.scratch.appendSliceGathered(.tag_union, &[_]Tag{ a1, a2 });
    const b_range = try env.scratch.appendSliceGathered(.tag_union, &[_]Tag{b1});

    const result = try unify_mod.partitionRow(
        .tag_union,
        env.module_env.getIdentStoreConst(),
        env.module_env.selfModuleIdentity(),
        &env.module_env.types,
        &env.scratch,
        &env.occurs_scratch,
        a_range,
        b_range,
    );

    try std.testing.expectEqual(2, result.only_in_a.len());
    try std.testing.expectEqual(1, result.only_in_b.len());
    try std.testing.expectEqual(0, result.in_both.len());

    const only_in_a_slice = env.scratch.only_in_a_tags.sliceRange(result.only_in_a);
    try std.testing.expectEqual(a1, only_in_a_slice[0]);
    try std.testing.expectEqual(a2, only_in_a_slice[1]);

    const only_in_b_slice = env.scratch.only_in_b_tags.sliceRange(result.only_in_b);
    try std.testing.expectEqual(b1, only_in_b_slice[0]);
}

test "partitionTags - overlapping tags" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const var_a = try env.module_env.types.fresh();
    const var_both = try env.module_env.types.fresh();
    const var_b = try env.module_env.types.fresh();
    const a1 = try env.mkTag("A", &[_]Var{var_a});
    const both = try env.mkTag("Both", &[_]Var{var_both});
    const b1 = try env.mkTag("B", &[_]Var{var_b});

    const a_range = try env.scratch.appendSliceGathered(.tag_union, &[_]Tag{ a1, both });
    const b_range = try env.scratch.appendSliceGathered(.tag_union, &[_]Tag{ b1, both });

    const result = try unify_mod.partitionRow(
        .tag_union,
        env.module_env.getIdentStoreConst(),
        env.module_env.selfModuleIdentity(),
        &env.module_env.types,
        &env.scratch,
        &env.occurs_scratch,
        a_range,
        b_range,
    );

    try std.testing.expectEqual(1, result.only_in_a.len());
    try std.testing.expectEqual(1, result.only_in_b.len());
    try std.testing.expectEqual(1, result.in_both.len());

    const both_slice = env.scratch.in_both_tags.sliceRange(result.in_both);
    try std.testing.expectEqual(both, both_slice[0].a);
    try std.testing.expectEqual(both, both_slice[0].b);

    const only_in_a_slice = env.scratch.only_in_a_tags.sliceRange(result.only_in_a);
    try std.testing.expectEqual(a1, only_in_a_slice[0]);

    const only_in_b_slice = env.scratch.only_in_b_tags.sliceRange(result.only_in_b);
    try std.testing.expectEqual(b1, only_in_b_slice[0]);
}

test "partitionTags - reordering is normalized" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const var_f1 = try env.module_env.types.fresh();
    const var_f2 = try env.module_env.types.fresh();
    const var_f3 = try env.module_env.types.fresh();
    const f1 = try env.mkTag("F1", &[_]Var{var_f1});
    const f2 = try env.mkTag("F2", &[_]Var{var_f2});
    const f3 = try env.mkTag("F3", &[_]Var{var_f3});

    const a_range = try env.scratch.appendSliceGathered(.tag_union, &[_]Tag{ f3, f1, f2 });
    const b_range = try env.scratch.appendSliceGathered(.tag_union, &[_]Tag{ f1, f2, f3 });

    const result = try unify_mod.partitionRow(
        .tag_union,
        env.module_env.getIdentStoreConst(),
        env.module_env.selfModuleIdentity(),
        &env.module_env.types,
        &env.scratch,
        &env.occurs_scratch,
        a_range,
        b_range,
    );

    try std.testing.expectEqual(0, result.only_in_a.len());
    try std.testing.expectEqual(0, result.only_in_b.len());
    try std.testing.expectEqual(3, result.in_both.len());

    const both_slice = env.scratch.in_both_tags.sliceRange(result.in_both);
    try std.testing.expectEqual(f1, both_slice[0].a);
    try std.testing.expectEqual(f1, both_slice[0].b);
    try std.testing.expectEqual(f2, both_slice[1].a);
    try std.testing.expectEqual(f2, both_slice[1].b);
    try std.testing.expectEqual(f3, both_slice[2].a);
    try std.testing.expectEqual(f3, both_slice[2].b);
}

// unification - structure/structure - tag unions closed //

test "unify - identical closed tag_unions" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const tag = try env.mkTag("A", &[_]Var{str});
    const tags = [_]Tag{tag};
    const tag_union_data = try env.mkTagUnionClosed(&tags);

    const a = try env.module_env.types.freshFromContent(tag_union_data.content);
    const b = try env.module_env.types.freshFromContent(tag_union_data.content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));

    const b_tag_union = try TestEnv.getTagUnionOrErr(try env.getDescForRootVar(b));
    const b_tags = env.module_env.types.tags.sliceRange(b_tag_union.tags);
    const b_tags_names = b_tags.items(.name);
    const b_tags_args = b_tags.items(.args);
    try std.testing.expectEqual(1, b_tags.len);
    try std.testing.expectEqual(tag.name, b_tags_names[0]);
    try std.testing.expectEqual(tag.args, b_tags_args[0]);

    try std.testing.expectEqual(1, b_tags.len);

    const b_tag_args = env.module_env.types.vars.sliceRange(b_tags_args[0]);
    try std.testing.expectEqual(1, b_tag_args.len);
    try std.testing.expectEqual(str, b_tag_args[0]);
}

// unification - structure/structure - tag unions open //

test "unify - identical open tag unions" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const tag_shared = try env.mkTag("Shared", &[_]Var{ str, str });

    const tag_union_a = try env.mkTagUnionOpen(&[_]Tag{tag_shared});
    const a = try env.module_env.types.freshFromContent(tag_union_a.content);

    const tag_union_b = try env.mkTagUnionOpen(&[_]Tag{tag_shared});
    const b = try env.module_env.types.freshFromContent(tag_union_b.content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));

    // check that the update var at b is correct

    const b_tag_union = try TestEnv.getTagUnionOrErr(try env.getDescForRootVar(b));
    try std.testing.expectEqual(1, b_tag_union.tags.len());

    const b_tags = env.module_env.types.tags.sliceRange(b_tag_union.tags);
    const b_tags_names = b_tags.items(.name);
    const b_tags_args = b_tags.items(.args);
    try std.testing.expectEqual(1, b_tags.len);
    try std.testing.expectEqual(tag_shared.name, b_tags_names[0]);
    try std.testing.expectEqual(tag_shared.args, b_tags_args[0]);

    const b_ext = env.module_env.types.resolveVar(b_tag_union.ext).desc.content;
    try std.testing.expectEqual(Content{ .flex = Flex.init() }, b_ext);

    // check that fresh vars are correct

    try std.testing.expectEqual(0, env.scratch.fresh_vars.len());
}

// unification - structure/structure - records open+closed //

test "unify - open tag extends closed (fail)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const tag_shared = try env.mkTag("Shared", &[_]Var{str});
    const tag_a_only = try env.mkTag("A", &[_]Var{str});

    const a = try env.module_env.types.freshFromContent((try env.mkTagUnionOpen(&[_]Tag{ tag_shared, tag_a_only })).content);
    const b = try env.module_env.types.freshFromContent((try env.mkTagUnionClosed(&[_]Tag{tag_shared})).content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(false, result.isAccepted());
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));
    try std.testing.expectEqual(Content.err, (try env.getDescForRootVar(b)).content);
}

test "unify - tag unions with the same tags relate their payloads and merge" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const a_payload = try types.fresh();
    const a_row = try env.mkTagUnionClosed(&[_]Tag{ try env.mkTag("A", &[_]Var{a_payload}), try env.mkTag("B", &[_]Var{}) });
    const a = try types.freshFromContent(a_row.content);
    const b_payload = try types.freshFromContent(Content{ .structure = .empty_record });
    const b_row = try env.mkTagUnionClosed(&[_]Tag{ try env.mkTag("A", &[_]Var{b_payload}), try env.mkTag("B", &[_]Var{}) });
    const b = try types.freshFromContent(b_row.content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(b, types.resolveVar(a).var_);
    try std.testing.expectEqual(b_payload, types.resolveVar(a_payload).var_);
    try std.testing.expectEqual(types.resolveVar(b_row.tag_union.ext).var_, types.resolveVar(a_row.tag_union.ext).var_);
    const merged = types.resolveVar(b).desc.content.structure.tag_union;
    try std.testing.expectEqual(@as(u32, 2), merged.tags.count);
    try std.testing.expectEqualStrings("A", env.module_env.getIdentStore().getText(types.getTagAt(merged.tags, 0).name));
    try std.testing.expectEqualStrings("B", env.module_env.getIdentStore().getText(types.getTagAt(merged.tags, 1).name));
    try std.testing.expectEqual(b_payload, types.resolveVar(types.getVarAt(types.getTagAt(merged.tags, 0).args, 0)).var_);
}

test "unify - tag unions with the same tags over the same payloads and extension merge" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const payload = try types.freshFromContent(Content{ .structure = .empty_record });
    const ext = try types.freshFromContent(Content{ .structure = .empty_tag_union });
    const a_row = try env.mkTagUnion(&[_]Tag{ try env.mkTag("A", &[_]Var{payload}), try env.mkTag("B", &[_]Var{}) }, ext);
    const a = try types.freshFromContent(a_row.content);
    const b_row = try env.mkTagUnion(&[_]Tag{ try env.mkTag("A", &[_]Var{payload}), try env.mkTag("B", &[_]Var{}) }, ext);
    const b = try types.freshFromContent(b_row.content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(b, types.resolveVar(a).var_);
    const merged = types.resolveVar(b).desc.content.structure.tag_union;
    try std.testing.expectEqual(ext, merged.ext);
    try std.testing.expectEqual(@as(u32, 2), merged.tags.count);
    try std.testing.expectEqualStrings("A", env.module_env.getIdentStore().getText(types.getTagAt(merged.tags, 0).name));
    try std.testing.expectEqualStrings("B", env.module_env.getIdentStore().getText(types.getTagAt(merged.tags, 1).name));
    try std.testing.expectEqual(payload, types.getVarAt(types.getTagAt(merged.tags, 0).args, 0));
}

test "unify - tag unions that store the same tags out of name order merge into an ordered row" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const a_row = try env.mkTagUnionClosed(&[_]Tag{ try env.mkTag("B", &[_]Var{}), try env.mkTag("A", &[_]Var{}) });
    const a = try types.freshFromContent(a_row.content);
    const b_row = try env.mkTagUnionClosed(&[_]Tag{ try env.mkTag("B", &[_]Var{}), try env.mkTag("A", &[_]Var{}) });
    const b = try types.freshFromContent(b_row.content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(b, types.resolveVar(a).var_);
    const merged = types.resolveVar(b).desc.content.structure.tag_union;
    try std.testing.expectEqual(@as(u32, 2), merged.tags.count);
    try std.testing.expectEqualStrings("A", env.module_env.getIdentStore().getText(types.getTagAt(merged.tags, 0).name));
    try std.testing.expectEqualStrings("B", env.module_env.getIdentStore().getText(types.getTagAt(merged.tags, 1).name));
}

test "unify - tag unions that each hold a tag the other lacks merge into one row in name order" {
    // The merged row holds the shared tag and each side's own tags. Its order
    // is the tags' name order, whichever operand comes first and wherever each
    // side's own tags fall among the shared ones.
    for ([_]bool{ false, true }) |b_first| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const types = &env.module_env.types;

        const a_row = try env.mkTagUnionOpen(&[_]Tag{ try env.mkTag("B", &[_]Var{}), try env.mkTag("D", &[_]Var{}) });
        const a = try types.freshFromContent(a_row.content);
        const b_row = try env.mkTagUnionOpen(&[_]Tag{ try env.mkTag("A", &[_]Var{}), try env.mkTag("B", &[_]Var{}), try env.mkTag("C", &[_]Var{}) });
        const b = try types.freshFromContent(b_row.content);

        const result = if (b_first) try env.unify(b, a) else try env.unify(a, b);

        try std.testing.expectEqual(.unified, result);
        try std.testing.expectEqual(types.resolveVar(a).var_, types.resolveVar(b).var_);
        const merged = types.resolveVar(a).desc.content.structure.tag_union;
        const expected = [_][]const u8{ "A", "B", "C", "D" };
        try std.testing.expectEqual(@as(u32, expected.len), merged.tags.count);
        for (expected, 0..) |name, index| {
            try std.testing.expectEqualStrings(name, env.module_env.getIdentStore().getText(types.getTagAt(merged.tags, @intCast(index)).name));
        }
    }
}

test "unify - tag unions with the same tags commit an uncommitted tag tail that meets a committed one" {
    for (0..2) |order| {
        var env = try TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const types = &env.module_env.types;

        const committed_ext = try types.freshFromContent(Content{ .structure = .empty_tag_union });
        const committed = try types.freshFromContent((try env.mkTagUnion(&[_]Tag{try env.mkTag("A", &[_]Var{})}, committed_ext)).content);
        const uncommitted_ext = try types.freshFromContent(Content{ .structure = .empty_tag_union });
        try types.markUncommittedTagTail(uncommitted_ext);
        const uncommitted = try types.freshFromContent((try env.mkTagUnion(&[_]Tag{try env.mkTag("A", &[_]Var{})}, uncommitted_ext)).content);

        const result = if (order == 0) try env.unify(committed, uncommitted) else try env.unify(uncommitted, committed);

        try std.testing.expectEqual(.unified, result);
        try std.testing.expectEqual(types.resolveVar(committed).var_, types.resolveVar(uncommitted).var_);
        // The two tails are one class, and it is committed.
        try std.testing.expectEqual(types.resolveVar(committed_ext).var_, types.resolveVar(uncommitted_ext).var_);
        const merged = types.resolveVar(committed).desc.content.structure.tag_union;
        const merged_ext = types.resolveVar(merged.ext);
        try std.testing.expectEqual(Content{ .structure = .empty_tag_union }, merged_ext.desc.content);
        try std.testing.expect(!merged_ext.desc.flags.uncommitted_tag_tail);
    }
}

test "unify - tag unions with the same tags over two uncommitted tag tails keep an uncommitted tail" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const types = &env.module_env.types;

    const a_ext = try types.freshFromContent(Content{ .structure = .empty_tag_union });
    try types.markUncommittedTagTail(a_ext);
    const a = try types.freshFromContent((try env.mkTagUnion(&[_]Tag{try env.mkTag("A", &[_]Var{})}, a_ext)).content);
    const b_ext = try types.freshFromContent(Content{ .structure = .empty_tag_union });
    try types.markUncommittedTagTail(b_ext);
    const b = try types.freshFromContent((try env.mkTagUnion(&[_]Tag{try env.mkTag("A", &[_]Var{})}, b_ext)).content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    const merged = types.resolveVar(b).desc.content.structure.tag_union;
    try std.testing.expect(types.resolveVar(merged.ext).desc.flags.uncommitted_tag_tail);
}

test "unify - closed tag union extends open" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const tag_shared = try env.mkTag("Shared", &[_]Var{str});
    const tag_b_only = try env.mkTag("B", &[_]Var{str});

    const a = try env.module_env.types.freshFromContent((try env.mkTagUnionOpen(&[_]Tag{tag_shared})).content);
    const b = try env.module_env.types.freshFromContent((try env.mkTagUnionClosed(&[_]Tag{ tag_shared, tag_b_only })).content);

    const result = try env.unify(a, b);

    try std.testing.expectEqual(.unified, result);
    try std.testing.expectEqual(Slot{ .redirect = b }, env.module_env.types.getSlot(a));

    // check that the update var at b is correct

    const b_tag_union = try TestEnv.getTagUnionOrErr(try env.getDescForRootVar(b));
    try std.testing.expectEqual(1, b_tag_union.tags.len());

    const b_tags = env.module_env.types.tags.sliceRange(b_tag_union.tags);
    const b_tags_names = b_tags.items(.name);
    const b_tags_args = b_tags.items(.args);
    try std.testing.expectEqual(1, b_tags.len);
    try std.testing.expectEqual(tag_shared.name, b_tags_names[0]);
    try std.testing.expectEqual(tag_shared.args, b_tags_args[0]);

    const b_ext_tag_union = try TestEnv.getTagUnionOrErr(env.module_env.types.resolveVar(b_tag_union.ext).desc);
    try std.testing.expectEqual(1, b_ext_tag_union.tags.len());

    const b_ext_tags = env.module_env.types.tags.sliceRange(b_ext_tag_union.tags);
    const b_ext_tags_names = b_ext_tags.items(.name);
    const b_ext_tags_args = b_ext_tags.items(.args);
    try std.testing.expectEqual(1, b_ext_tags.len);
    try std.testing.expectEqual(tag_b_only.name, b_ext_tags_names[0]);
    try std.testing.expectEqual(tag_b_only.args, b_ext_tags_args[0]);

    const b_ext_ext = env.module_env.types.resolveVar(b_ext_tag_union.ext).desc.content;
    try std.testing.expectEqual(Content{ .structure = .empty_tag_union }, b_ext_ext);

    // check that fresh vars are correct

    try std.testing.expectEqual(1, env.scratch.fresh_vars.len());
    try std.testing.expectEqual(b_tag_union.ext, env.scratch.fresh_vars.items()[0].var_);
}

// unification - recursion //

test "unify - infinite type detected by occurs check" {
    // Unification succeeds but creates an infinite type.
    // The occurs check (run after definition solving, like Rust does) detects it.
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const a = try env.module_env.types.fresh();
    const a_elems_range = try env.module_env.types.appendVars(&[_]Var{ a, str_var });
    const a_tuple = types_mod.Tuple{ .elems = a_elems_range };
    try env.module_env.types.setRootVarContent(a, Content{ .structure = .{ .tuple = a_tuple } });

    const b = try env.module_env.types.fresh();
    const b_elems_range = try env.module_env.types.appendVars(&[_]Var{ b, str_var });
    const b_tuple = types_mod.Tuple{ .elems = b_elems_range };
    try env.module_env.types.setRootVarContent(b, Content{ .structure = .{ .tuple = b_tuple } });

    // Unification succeeds (doesn't fail during unification)
    const result = try env.unify(a, b);
    try std.testing.expectEqual(.unified, result);

    // But the occurs check (run after definition solving) detects the infinite type
    const occurs_result = try occurs.occurs(&env.module_env.types, &env.occurs_scratch, a);
    try std.testing.expectEqual(.infinite, occurs_result);
}

test "unify - anonymous recursion detected by occurs check" {
    // Unification succeeds but creates an anonymous recursive type.
    // The occurs check (run after definition solving, like Rust does) detects it.
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create self-referential tag unions: a = [A a], b = [A b]
    const tag_var_a = try env.module_env.types.fresh();
    const tag_a = try env.mkTag("A", &[_]Var{tag_var_a});
    const tag_union_a = try env.mkTagUnionClosed(&[_]Tag{tag_a});
    try env.module_env.types.setRootVarContent(tag_var_a, tag_union_a.content);

    const tag_var_b = try env.module_env.types.fresh();
    const tag_b = try env.mkTag("A", &[_]Var{tag_var_b});
    const tag_union_b = try env.mkTagUnionClosed(&[_]Tag{tag_b});
    try env.module_env.types.setRootVarContent(tag_var_b, tag_union_b.content);

    // Unification succeeds (doesn't fail during unification)
    const result = try env.unify(tag_var_a, tag_var_b);
    try std.testing.expectEqual(.unified, result);

    // But the occurs check (run after definition solving) detects the anonymous recursion
    const occurs_result = try occurs.occurs(&env.module_env.types, &env.occurs_scratch, tag_var_a);
    try std.testing.expectEqual(.recursive_anonymous, occurs_result);
}

test "unify - succeeds on nominal, tag union recursion" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    var types_store = &env.module_env.types;

    // Create vars in the required order for adjacency to work out
    const a = try types_store.fresh();
    const b = try types_store.fresh();
    const elem = try types_store.fresh();
    const ext = try types_store.fresh();

    // Create the tag union content that references type_a_nominal
    const a_cons_tag = try env.mkTag("Cons", &[_]Var{ elem, a });
    const a_nil_tag = try env.mkTag("Nil", &[_]Var{});
    const a_backing = try types_store.freshFromContent(try types_store.mkTagUnion(&.{ a_cons_tag, a_nil_tag }, ext));
    try types_store.setVarContent(a, try env.mkNominalType("TypeA", a_backing, &.{}));

    const b_cons_tag = try env.mkTag("Cons", &[_]Var{ elem, b });
    const b_nil_tag = try env.mkTag("Nil", &[_]Var{});
    const b_backing = try types_store.freshFromContent(try types_store.mkTagUnion(&.{ b_cons_tag, b_nil_tag }, ext));
    try types_store.setVarContent(b, try env.mkNominalType("TypeA", b_backing, &.{}));

    const result_nominal_type = try env.unify(a, b);
    try std.testing.expectEqual(.unified, result_nominal_type);

    const result_tag_union = try env.unify(a_backing, b_backing);
    try std.testing.expectEqual(.unified, result_tag_union);
}

test "unify - deeply nested tuples do not depend on native call stack" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const depth = 128;
    var a = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    var b = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    for (0..depth) |_| {
        a = try env.module_env.types.freshFromContent(try env.mkTuple(&.{a}));
        b = try env.module_env.types.freshFromContent(try env.mkTuple(&.{b}));
    }

    const result = try env.unify(a, b);
    try std.testing.expectEqual(.unified, result);
}

// static dispatch constraints //

test "unify - flex with no constraints unifies with flex with constraints" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create constraint: a.sort : List(a) -> List(a)
    const list_a = try env.module_env.types.fresh();
    const sort_fn = try env.module_env.types.freshFromContent(try env.mkFuncPure(&[_]Var{list_a}, list_a));
    const sort_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("sort")),
        .fn_var = sort_fn,
        .origin = .{ .where_clause = .{} },
    };

    const constraints_range = try env.module_env.types.appendStaticDispatchConstraints(&[_]types_mod.StaticDispatchConstraint{sort_constraint});

    const a = try env.module_env.types.freshFromContent(.{ .flex = Flex.init() });
    const b = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = constraints_range,
    } });

    const result = try env.unify(a, b);
    try std.testing.expectEqual(.unified, result);

    const resolved = env.module_env.types.resolveVar(a);
    try std.testing.expect(resolved.desc.content == .flex);
    try std.testing.expectEqual(constraints_range, resolved.desc.content.flex.constraints);
}

test "unify - flex with constraints unifies with flex with same constraints" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    // Create constraint: a.to_str : Str -> Str
    const to_str_fn = try env.module_env.types.freshFromContent(try env.mkFuncPure(&[_]Var{str}, str));
    const sort_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("to_str")),
        .fn_var = to_str_fn,
        .origin = .{ .where_clause = .{} },
    };

    const a_constraints = try env.module_env.types.appendStaticDispatchConstraints(&[_]types_mod.StaticDispatchConstraint{sort_constraint});
    const b_constraints = try env.module_env.types.appendStaticDispatchConstraints(&[_]types_mod.StaticDispatchConstraint{sort_constraint});

    const a = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = a_constraints,
    } });
    const b = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = b_constraints,
    } });

    const result = try env.unify(a, b);
    try std.testing.expectEqual(.unified, result);
}

test "unify - literal static dispatch representative survives repeated merges" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const method_name = try env.module_env.getIdentStore().insert(
        env.module_env.gpa,
        Ident.for_text("from_quote"),
    );
    const argument = try env.module_env.types.fresh();
    const result_var = try env.module_env.types.fresh();
    const declarative_fn = try env.module_env.types.freshFromContent(
        try env.mkFuncPure(&.{argument}, result_var),
    );
    const first_call_fn = try env.module_env.types.freshFromContent(
        try env.mkFuncPure(&.{argument}, result_var),
    );
    const second_call_fn = try env.module_env.types.freshFromContent(
        try env.mkFuncPure(&.{argument}, result_var),
    );

    const declarative_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = method_name,
        .fn_var = declarative_fn,
        .origin = .{ .from_literal = .quote },
    };
    const first_call_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = method_name,
        .fn_var = first_call_fn,
        .origin = .method_call,
    };
    const second_call_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = method_name,
        .fn_var = second_call_fn,
        .origin = .method_call,
    };

    const declarative_range = try env.module_env.types.appendStaticDispatchConstraints(
        &.{declarative_constraint},
    );
    const first_call_range = try env.module_env.types.appendStaticDispatchConstraints(
        &.{first_call_constraint},
    );
    const second_call_range = try env.module_env.types.appendStaticDispatchConstraints(
        &.{second_call_constraint},
    );

    const receiver = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = declarative_range,
    } });
    const first_call_receiver = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = first_call_range,
    } });
    const second_call_receiver = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = second_call_range,
    } });

    try std.testing.expectEqual(.unified, try env.unify(receiver, first_call_receiver));
    try std.testing.expectEqual(.unified, try env.unify(receiver, second_call_receiver));

    const resolved = env.module_env.types.resolveVar(receiver);
    try std.testing.expect(resolved.desc.content == .flex);
    const retained = env.module_env.types.sliceStaticDispatchConstraints(
        resolved.desc.content.flex.constraints,
    );
    try std.testing.expectEqual(@as(usize, 1), retained.len);
    try std.testing.expect(retained[0].origin.literalKind() == .quote);
}

test "unify - numeral literal with unchanged facts keeps the receiver's requirement list" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const types = &env.module_env.types;

    const from_numeral = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("from_numeral"));
    const is_eq = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("is_eq"));
    const argument = try types.fresh();
    const result_var = try types.fresh();
    const facts = types_mod.NumeralInfo.testOnlyInt(0, false, base.Region.zero());

    const retained_numeral = types_mod.StaticDispatchConstraint{
        .fn_name = from_numeral,
        .fn_var = try types.freshFromContent(try env.mkFuncPure(&.{argument}, result_var)),
        .origin = .{ .from_literal = .numeral },
        .extra = .ofNumeral(try types.appendNumeralInfo(facts)),
    };
    const comparison = types_mod.StaticDispatchConstraint{
        .fn_name = is_eq,
        .fn_var = try types.freshFromContent(try env.mkFuncPure(&.{ argument, argument }, result_var)),
        .origin = .{ .desugared_binop = .{ .negated = false } },
    };
    const later_numeral = types_mod.StaticDispatchConstraint{
        .fn_name = from_numeral,
        .fn_var = try types.freshFromContent(try env.mkFuncPure(&.{argument}, result_var)),
        .origin = .{ .from_literal = .numeral },
        .extra = .ofNumeral(try types.appendNumeralInfo(facts)),
    };

    const receiver_range = try types.appendStaticDispatchConstraints(&.{ retained_numeral, comparison });
    const receiver = try types.freshFromContent(.{ .flex = .{ .name = null, .constraints = receiver_range } });
    const literal = try types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = try types.appendStaticDispatchConstraints(&.{later_numeral}),
    } });

    const recorded_before = types.numeral_infos.len();
    try std.testing.expectEqual(.unified, try env.unify(receiver, literal));

    // Folding in a literal whose facts change nothing reuses the receiver's
    // list as it is: no copy of the list and no newly recorded facts, so a
    // receiver compared against many equal literals stays linear.
    const resolved = types.resolveVar(receiver);
    try std.testing.expect(resolved.desc.content == .flex);
    try std.testing.expectEqual(receiver_range, resolved.desc.content.flex.constraints);
    try std.testing.expectEqual(recorded_before, types.numeral_infos.len());
}

test "unify - indexed literal fold keeps independent requirements and records the exact representative" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const store = &env.module_env.types;
    const names = env.module_env.getIdentStore();
    const other = try names.insert(env.module_env.gpa, Ident.for_text("z"));
    const conversion = try names.insert(env.module_env.gpa, Ident.for_text("from_quote"));
    const arg = try store.fresh();
    const signature = try env.mkFuncPure(&.{arg}, arg);
    var held: [32]types_mod.StaticDispatchConstraint = undefined;
    for (&held) |*slot| slot.* = .{ .fn_name = other, .fn_var = try store.freshFromContent(signature), .origin = .method_call };
    held[17].fn_name = conversion;
    held[17].origin = .{ .from_literal = .quote };
    const range = try store.appendStaticDispatchConstraints(&held);
    const receiver = try store.freshFromContent(.{ .flex = Flex.init().withConstraints(range) });
    const call = try store.freshFromContent(signature);
    const calls = try store.appendStaticDispatchConstraints(&.{.{ .fn_name = conversion, .fn_var = call, .origin = .method_call }});
    const other_receiver = try store.freshFromContent(.{ .flex = Flex.init().withConstraints(calls) });

    try std.testing.expectEqual(.unified, try env.unify(other_receiver, receiver));
    try std.testing.expectEqual(range, store.resolveVar(receiver).desc.content.flex.constraints);
    try std.testing.expectEqual(store.resolveDescIdx(call), store.resolveDescIdx(held[17].fn_var));
    const merges = store.static_dispatch_relation_merges.items;
    try std.testing.expectEqual(1, merges.len);
    try std.testing.expectEqual(call, merges[0].dropped_fn_var);
    try std.testing.expectEqual(held[17].fn_var, merges[0].retained_fn_var);
}

test "unify - operator and dot call requirements stay separate until generalization" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const method_name = try env.module_env.getIdentStore().insert(
        env.module_env.gpa,
        Ident.for_text("combine"),
    );
    const argument = try env.module_env.types.fresh();
    const result_var = try env.module_env.types.fresh();
    const declarative_fn = try env.module_env.types.freshFromContent(
        try env.mkFuncPure(&.{argument}, result_var),
    );
    const first_call_fn = try env.module_env.types.freshFromContent(
        try env.mkFuncPure(&.{argument}, result_var),
    );
    const second_call_fn = try env.module_env.types.freshFromContent(
        try env.mkFuncPure(&.{argument}, result_var),
    );

    const declarative_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = method_name,
        .fn_var = declarative_fn,
        .origin = .{ .desugared_binop = .{ .negated = true } },
    };
    const first_call_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = method_name,
        .fn_var = first_call_fn,
        .origin = .method_call,
    };
    const second_call_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = method_name,
        .fn_var = second_call_fn,
        .origin = .method_call,
    };

    const declarative_range = try env.module_env.types.appendStaticDispatchConstraints(
        &.{declarative_constraint},
    );
    const first_call_range = try env.module_env.types.appendStaticDispatchConstraints(
        &.{first_call_constraint},
    );
    const second_call_range = try env.module_env.types.appendStaticDispatchConstraints(
        &.{second_call_constraint},
    );

    const receiver = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = declarative_range,
    } });
    const first_call_receiver = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = first_call_range,
    } });
    const second_call_receiver = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = second_call_range,
    } });

    try std.testing.expectEqual(.unified, try env.unify(receiver, first_call_receiver));
    try std.testing.expectEqual(.unified, try env.unify(receiver, second_call_receiver));

    const resolved = env.module_env.types.resolveVar(receiver);
    try std.testing.expect(resolved.desc.content == .flex);
    const retained = env.module_env.types.sliceStaticDispatchConstraints(
        resolved.desc.content.flex.constraints,
    );
    try std.testing.expectEqual(@as(usize, 3), retained.len);
}

test "unify - static dispatch method ordering ignores ident interning order" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Deliberately intern and produce zeta first. Partitioning must still use
    // lexical method order because Ident.Idx values are remapped by imports.
    const zeta = try env.module_env.getIdentStore().insert(
        env.module_env.gpa,
        Ident.for_text("zeta"),
    );
    const alpha = try env.module_env.getIdentStore().insert(
        env.module_env.gpa,
        Ident.for_text("alpha"),
    );
    try std.testing.expect(zeta.idx < alpha.idx);

    const argument = try env.module_env.types.fresh();
    const result_var = try env.module_env.types.fresh();
    const fn_var = try env.module_env.types.freshFromContent(
        try env.mkFuncPure(&.{argument}, result_var),
    );
    const zeta_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = zeta,
        .fn_var = fn_var,
        .origin = .method_call,
    };
    const alpha_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = alpha,
        .fn_var = fn_var,
        .origin = .method_call,
    };
    const first_range = try env.module_env.types.appendStaticDispatchConstraints(
        &.{ zeta_constraint, alpha_constraint },
    );
    const second_range = try env.module_env.types.appendStaticDispatchConstraints(
        &.{ zeta_constraint, alpha_constraint },
    );
    const first = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = first_range,
    } });
    const second = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = second_range,
    } });

    try std.testing.expectEqual(.unified, try env.unify(first, second));
    const resolved = env.module_env.types.resolveVar(first);
    try std.testing.expect(resolved.desc.content == .flex);
    const retained = env.module_env.types.sliceStaticDispatchConstraints(
        resolved.desc.content.flex.constraints,
    );
    try std.testing.expectEqual(@as(usize, 4), retained.len);
    try std.testing.expect(retained[0].fn_name.eql(alpha));
    try std.testing.expect(retained[1].fn_name.eql(zeta));
    try std.testing.expect(retained[2].fn_name.eql(alpha));
    try std.testing.expect(retained[3].fn_name.eql(zeta));
}

// capture constraints

test "unify - flex with constraints vs structure captures deferred check" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    // Create constraint: a.to_str : Str -> Str
    const to_str_fn = try env.module_env.types.freshFromContent(try env.mkFuncPure(&[_]Var{str}, str));
    const to_str_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("to_str")),
        .fn_var = to_str_fn,
        .origin = .{ .where_clause = .{} },
    };
    const constraints = try env.module_env.types.appendStaticDispatchConstraints(&[_]types_mod.StaticDispatchConstraint{to_str_constraint});

    const flex_var = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = constraints,
    } });
    const structure_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const result = try env.unify(flex_var, structure_var);
    try std.testing.expectEqual(.unified, result);

    // Check that constraint was captured
    try std.testing.expectEqual(1, env.scratch.deferred_constraints.len());
    const deferred = env.scratch.deferred_constraints.items()[0];
    try std.testing.expectEqual(
        env.module_env.types.resolveVar(structure_var).var_,
        env.module_env.types.resolveVar(deferred.var_).var_,
    );
    try std.testing.expectEqual(constraints, deferred.constraints);
}

test "unify - structure vs flex with constraints captures deferred check (reversed)" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    // Create constraint: a.to_str : Str -> Str
    const to_str_fn = try env.module_env.types.freshFromContent(try env.mkFuncPure(&[_]Var{str}, str));
    const to_str_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("to_str")),
        .fn_var = to_str_fn,
        .origin = .{ .where_clause = .{} },
    };
    const constraints = try env.module_env.types.appendStaticDispatchConstraints(&[_]types_mod.StaticDispatchConstraint{to_str_constraint});

    const structure_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const flex_var = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = constraints,
    } });

    const result = try env.unify(structure_var, flex_var);
    try std.testing.expectEqual(.unified, result);

    // Check that constraint was captured (note: vars might be swapped due to merge order)
    try std.testing.expectEqual(1, env.scratch.deferred_constraints.len());
    const deferred = env.scratch.deferred_constraints.items()[0];
    try std.testing.expectEqual(
        env.module_env.types.resolveVar(flex_var).var_,
        env.module_env.types.resolveVar(deferred.var_).var_,
    );
    try std.testing.expectEqual(constraints, deferred.constraints);
}

test "unify - flex with no constraints vs structure does not capture" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const flex_var = try env.module_env.types.freshFromContent(.{ .flex = Flex.init() });
    const structure_var = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });

    const result = try env.unify(flex_var, structure_var);
    try std.testing.expectEqual(.unified, result);

    // Check that NO constraint was captured
    try std.testing.expectEqual(0, env.scratch.deferred_constraints.len());
}

test "unify - rigid with from_numeral flex retains constraints on resolved rigid" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const to_str_fn = try env.module_env.types.freshFromContent(try env.mkFuncPure(&[_]Var{str}, str));
    const to_str_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("to_str")),
        .fn_var = to_str_fn,
        .origin = .{ .from_literal = .numeral },
        .extra = .ofNumeral(try env.module_env.types.appendNumeralInfo(types_mod.NumeralInfo.testOnlyInt(12345, false, base.Region.zero()))),
    };
    const constraints = try env.module_env.types.appendStaticDispatchConstraints(&[_]types_mod.StaticDispatchConstraint{to_str_constraint});

    const rigid_ident = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("a"));
    const rigid_var = try env.module_env.types.freshFromContent(.{ .rigid = Rigid.init(rigid_ident) });
    const flex_var = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = constraints,
    } });

    const result = try env.unify(rigid_var, flex_var);
    try std.testing.expectEqual(.unified, result);

    const resolved = env.module_env.types.resolveVar(rigid_var);
    try std.testing.expect(resolved.desc.content == .rigid);
    const retained_constraints = env.module_env.types.sliceStaticDispatchConstraints(resolved.desc.content.rigid.constraints);
    try std.testing.expectEqual(@as(usize, 0), retained_constraints.len);
    try std.testing.expectEqual(1, env.scratch.deferred_constraints.len());
    try std.testing.expectEqual(constraints, env.scratch.deferred_constraints.items()[0].constraints);
}

test "unify - non-numeric flex with rigid keeps constraints deferred-only" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const str = try env.module_env.types.freshFromContent(Content{ .structure = .empty_record });
    const to_str_fn = try env.module_env.types.freshFromContent(try env.mkFuncPure(&[_]Var{str}, str));
    const to_str_constraint = types_mod.StaticDispatchConstraint{
        .fn_name = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("to_str")),
        .fn_var = to_str_fn,
        .origin = .method_call,
    };
    const constraints = try env.module_env.types.appendStaticDispatchConstraints(&[_]types_mod.StaticDispatchConstraint{to_str_constraint});

    const flex_var = try env.module_env.types.freshFromContent(.{ .flex = .{
        .name = null,
        .constraints = constraints,
    } });
    const rigid_ident = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("a"));
    const rigid_var = try env.module_env.types.freshFromContent(.{ .rigid = Rigid.init(rigid_ident) });

    const result = try env.unify(flex_var, rigid_var);
    try std.testing.expectEqual(.unified, result);

    const resolved = env.module_env.types.resolveVar(rigid_var);
    try std.testing.expect(resolved.desc.content == .rigid);
    try std.testing.expectEqual(types_mod.StaticDispatchConstraint.SafeList.Range.empty(), resolved.desc.content.rigid.constraints);
    try std.testing.expectEqual(1, env.scratch.deferred_constraints.len());
    try std.testing.expectEqual(constraints, env.scratch.deferred_constraints.items()[0].constraints);
}

test "unify order - resulting type is order-independent for recursive types" {
    // The *resulting type* of unification does not depend on operand order, even
    // for recursive types. Unifying a self-referential type E = [Node(E)] with
    // B = [Node(r)] binds the embedded flex `r` to the recursive structure
    // regardless of order.
    const gpa = std.testing.allocator;
    const Helper = struct {
        fn run(e_first: bool) UnifyTestError!bool {
            var env = try TestEnv.init(gpa);
            defer env.deinit();
            const ts = &env.module_env.types;

            // E = [Node(E)]  (self-referential tag union)
            const e = try ts.fresh();
            const e_tag = try env.mkTag("Node", &[_]Var{e});
            const e_tu = try env.mkTagUnionClosed(&[_]Tag{e_tag});
            try ts.setRootVarContent(e, e_tu.content);

            // B = [Node(r)]  (r is a fresh flex "return var")
            const r = try ts.fresh();
            const b_tag = try env.mkTag("Node", &[_]Var{r});
            const b_tu = try env.mkTagUnionClosed(&[_]Tag{b_tag});
            const b = try ts.freshFromContent(b_tu.content);

            const result = if (e_first) try env.unify(e, b) else try env.unify(b, e);
            try std.testing.expectEqual(true, result.isAccepted());
            return ts.resolveVar(r).desc.content == .structure;
        }
    };
    try std.testing.expectEqual(true, try Helper.run(true));
    try std.testing.expectEqual(true, try Helper.run(false));
}

test "unify order - deferred constraint origin var depends on operand order" {
    // While the resulting *type* is order-independent, two artifacts are NOT:
    //   1. union_ makes the SECOND operand the checked representative, while
    //      selecting its private storage root independently (store.zig).
    //   2. a deferred static-dispatch constraint is attached to `b`, the second
    //      operand (unify.zig recordDeferredConstraint / unresolved_b).
    // So unifying a constrained flex with a concrete type in opposite orders
    // attaches the deferred constraint to different surviving root vars. This
    // operand-order sensitivity is why `store.union_`'s survivor choice is
    // load-bearing—see the documented reliance on it in
    // `Check.checkBranchBodyAgainstExpected`.
    const gpa = std.testing.allocator;
    const Helper = struct {
        // Resolved root var-id that the deferred constraint is attached to.
        fn run(flex_first: bool) UnifyTestError!u32 {
            var env = try TestEnv.init(gpa);
            defer env.deinit();
            const ts = &env.module_env.types;

            const str = try ts.freshFromContent(Content{ .structure = .empty_record });
            const fn_var = try ts.freshFromContent(try env.mkFuncPure(&[_]Var{str}, str));
            const constraint = types_mod.StaticDispatchConstraint{
                .fn_name = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("m")),
                .fn_var = fn_var,
                .origin = .method_call,
            };
            const constraints = try ts.appendStaticDispatchConstraints(&[_]types_mod.StaticDispatchConstraint{constraint});
            const flex = try ts.freshFromContent(.{ .flex = .{ .name = null, .constraints = constraints } });
            const rigid_ident = try env.module_env.getIdentStore().insert(env.module_env.gpa, Ident.for_text("a"));
            const rigid = try ts.freshFromContent(.{ .rigid = Rigid.init(rigid_ident) });

            const result = if (flex_first) try env.unify(flex, rigid) else try env.unify(rigid, flex);
            try std.testing.expectEqual(.unified, result);
            try std.testing.expectEqual(@as(usize, 1), env.scratch.deferred_constraints.len());
            const origin = env.scratch.deferred_constraints.items()[0].var_;
            return @backingInt(ts.resolveVar(origin).var_);
        }
    };
    // The constraint lands on a different surviving root depending on order.
    try std.testing.expect((try Helper.run(true)) != (try Helper.run(false)));
}

// content-based nominal identity //

const copy_import = @import("../copy_import.zig");

/// Build a standalone "declaring module" env whose content identity is
/// finalized from (module_name, source, no imports), holding one nominal
/// type declaration-shaped var: `Value := {}` with a present source decl.
const DeclaringModule = struct {
    env: *ModuleEnv,
    owned_source: []u8,

    fn init(gpa: std.mem.Allocator, module_name: []const u8, source: []const u8) std.mem.Allocator.Error!DeclaringModule {
        const owned_source = try gpa.dupe(u8, source);
        errdefer gpa.free(owned_source);
        const env = try gpa.create(ModuleEnv);
        env.* = try ModuleEnv.init(gpa, owned_source);
        try env.initCIRFields(module_name);
        try env.ensureContentIdentity(&.{});
        return .{ .env = env, .owned_source = owned_source };
    }

    fn deinit(self: *DeclaringModule) void {
        const gpa = self.env.gpa;
        self.env.deinit();
        gpa.destroy(self.env);
        gpa.free(self.owned_source);
    }

    /// A nominal type var as its declaring module would produce it, including
    /// the declaration-table entry the checker registers for every local
    /// nominal declaration.
    fn mkNominalVar(self: *DeclaringModule, type_name: []const u8, source_decl: u32) std.mem.Allocator.Error!Var {
        const ident = try self.env.insertIdent(Ident.for_text(type_name));
        const backing = try self.env.types.freshFromContent(Content{ .structure = .empty_record });
        const content = try self.env.types.mkNominalWithSourceDecl(
            .{ .ident_idx = ident },
            &.{},
            self.env.selfModuleIdentity(),
            source_decl,
            false,
        );
        _ = try self.env.types.registerNominalDecl(.{
            .ident = .{ .ident_idx = ident },
            .origin_module = self.env.selfModuleIdentity(),
            .source = try types_mod.NominalType.Source.initChecked(
                try types_mod.SourceDecl.fromStatementChecked(source_decl),
                false,
                false,
            ),
            .formals = Var.SafeList.Range.empty(),
            .backing = backing,
            .flags = .{ .valid = true },
        });
        return try self.env.types.freshFromContent(content);
    }
};

fn copyIntoConsumer(consumer: *TestEnv, source: *DeclaringModule, var_: Var) std.mem.Allocator.Error!Var {
    var var_mapping = @import("collections").EpochMap(Var, Var).init(consumer.module_env.gpa);
    defer var_mapping.deinit();
    return try copy_import.copyVar(
        &source.env.types,
        &consumer.module_env.types,
        var_,
        &var_mapping,
        null,
        null,
        .of(source.env),
        .of(consumer.module_env),
        consumer.module_env.gpa,
        .quantify,
    );
}

test "cross-module copy substitutes exact source vars without conflating equal rigid names" {
    const gpa = std.testing.allocator;
    var source = try TestEnv.init(gpa);
    defer source.deinit();
    var consumer = try TestEnv.init(gpa);
    defer consumer.deinit();

    const rigid_name = try source.module_env.insertIdent(Ident.for_text("shared"));
    const substituted_source = try source.module_env.types.freshFromContent(.{ .rigid = Rigid.init(rigid_name) });
    const copied_source = try source.module_env.types.freshFromContent(.{ .rigid = Rigid.init(rigid_name) });
    const source_tuple = try source.module_env.types.freshFromContent(try source.mkTuple(&.{ substituted_source, copied_source }));

    const replacement = try consumer.module_env.types.freshFromContent(.{ .structure = .empty_record });
    var var_mapping = @import("collections").EpochMap(Var, Var).init(gpa);
    defer var_mapping.deinit();
    try var_mapping.put(substituted_source, replacement);

    const copied_tuple_root = try copy_import.copyVar(
        &source.module_env.types,
        &consumer.module_env.types,
        source_tuple,
        &var_mapping,
        null,
        null,
        .of(source.module_env),
        .of(consumer.module_env),
        gpa,
        .quantify,
    );
    const copied_content = consumer.module_env.types.resolveVar(copied_tuple_root).desc.content;
    if (copied_content != .structure) return error.TestUnexpectedResult;
    const copied_flat_type = copied_content.structure;
    if (copied_flat_type != .tuple) return error.TestUnexpectedResult;
    const copied_tuple = copied_flat_type.tuple;
    const copied_elems = consumer.module_env.types.sliceVars(copied_tuple.elems);

    try std.testing.expectEqual(
        consumer.module_env.types.resolveVar(replacement).var_,
        consumer.module_env.types.resolveVar(copied_elems[0]).var_,
    );
    try std.testing.expect(
        consumer.module_env.types.resolveVar(replacement).var_ !=
            consumer.module_env.types.resolveVar(copied_elems[1]).var_,
    );
    try std.testing.expect(consumer.module_env.types.resolveVar(copied_elems[1]).desc.content == .rigid);
}

test "cross-module copy substitutes every application of an explicit alias declaration" {
    const gpa = std.testing.allocator;
    var source = try TestEnv.init(gpa);
    defer source.deinit();
    var consumer = try TestEnv.init(gpa);
    defer consumer.deinit();

    const alias_ident = try source.module_env.insertIdent(Ident.for_text("State"));
    const backing = try source.module_env.types.freshFromContent(.{ .rigid = Rigid.init(alias_ident) });
    const arg = try source.module_env.types.freshFromContent(.{ .rigid = Rigid.init(alias_ident) });
    const source_decl: u32 = 42;
    const application = try source.module_env.types.freshFromContent(
        try source.module_env.types.mkAliasWithSourceDecl(
            .{ .ident_idx = alias_ident },
            backing,
            &.{arg},
            source.module_env.selfModuleIdentity(),
            source_decl,
        ),
    );
    const other_origin = try source.module_env.internModuleIdentity(&(@as([32]u8, @splat(0xA5))), Ident.Idx.NONE);
    const unrelated_application = try source.module_env.types.freshFromContent(
        try source.module_env.types.mkAliasWithSourceDecl(
            .{ .ident_idx = alias_ident },
            backing,
            &.{arg},
            other_origin,
            source_decl,
        ),
    );

    const replacement = try consumer.module_env.types.freshFromContent(.{ .structure = .empty_record });
    var var_mapping = @import("collections").EpochMap(Var, Var).init(gpa);
    defer var_mapping.deinit();
    var alias_source_mapping = std.AutoHashMap(copy_import.AliasSource, Var).init(gpa);
    defer alias_source_mapping.deinit();
    try alias_source_mapping.put(.{
        .origin_module = source.module_env.selfModuleIdentity(),
        .source_decl = source_decl,
    }, replacement);

    const copied = try copy_import.copyVar(
        &source.module_env.types,
        &consumer.module_env.types,
        application,
        &var_mapping,
        &alias_source_mapping,
        null,
        .of(source.module_env),
        .of(consumer.module_env),
        gpa,
        .quantify,
    );

    try std.testing.expectEqual(replacement, copied);
    try std.testing.expectEqual(replacement, var_mapping.get(application).?);
    try std.testing.expect(var_mapping.contains(backing));
    try std.testing.expect(var_mapping.contains(arg));

    const unrelated_copy = try copy_import.copyVar(
        &source.module_env.types,
        &consumer.module_env.types,
        unrelated_application,
        &var_mapping,
        &alias_source_mapping,
        null,
        .of(source.module_env),
        .of(consumer.module_env),
        gpa,
        .quantify,
    );
    try std.testing.expect(unrelated_copy != replacement);
    try std.testing.expect(consumer.module_env.types.resolveVar(unrelated_copy).desc.content == .alias);
}

test "content identity: same module content reached as two envs unifies (two URLs / mirrors / vendored copies)" {
    const gpa = std.testing.allocator;
    var consumer = try TestEnv.init(gpa);
    defer consumer.deinit();

    // The same package content fetched twice (e.g. via two different URLs)
    // loads as two distinct envs with byte-identical name + source.
    var json_a = try DeclaringModule.init(gpa, "Json", "Value := {}");
    defer json_a.deinit();
    var json_b = try DeclaringModule.init(gpa, "Json", "Value := {}");
    defer json_b.deinit();

    const from_a = try copyIntoConsumer(&consumer, &json_a, try json_a.mkNominalVar("Value", 7));
    const from_b = try copyIntoConsumer(&consumer, &json_b, try json_b.mkNominalVar("Value", 7));

    const result = try consumer.unify(from_a, from_b);
    try std.testing.expectEqual(.unified, result);
}

test "content identity: changed module content does not unify (version coexistence)" {
    const gpa = std.testing.allocator;
    var consumer = try TestEnv.init(gpa);
    defer consumer.deinit();

    // Two majors of a package coexist in one build: the changed module's
    // types must stay distinct even though every name matches.
    var json_v1 = try DeclaringModule.init(gpa, "Json", "Value := {}");
    defer json_v1.deinit();
    var json_v2 = try DeclaringModule.init(gpa, "Json", "Value := {}\nextra = 1");
    defer json_v2.deinit();

    const from_v1 = try copyIntoConsumer(&consumer, &json_v1, try json_v1.mkNominalVar("Value", 7));
    const from_v2 = try copyIntoConsumer(&consumer, &json_v2, try json_v2.mkNominalVar("Value", 7));

    const result = try consumer.unify(from_v1, from_v2);
    try std.testing.expect(result.isProblem());
}

test "content identity: module name participates in identity" {
    const gpa = std.testing.allocator;
    var consumer = try TestEnv.init(gpa);
    defer consumer.deinit();

    // A type module's main type takes its name from the module's file name,
    // so source bytes alone underdetermine meaning (design.md Cache Boundary).
    var json = try DeclaringModule.init(gpa, "Json", "Value := {}");
    defer json.deinit();
    var toml = try DeclaringModule.init(gpa, "Toml", "Value := {}");
    defer toml.deinit();

    const from_json = try copyIntoConsumer(&consumer, &json, try json.mkNominalVar("Value", 7));
    const from_toml = try copyIntoConsumer(&consumer, &toml, try toml.mkNominalVar("Value", 7));

    const result = try consumer.unify(from_json, from_toml);
    try std.testing.expect(result.isProblem());
}

test "content identity: declaration reordering changes no identity except via the module's own source hash" {
    const gpa = std.testing.allocator;

    // Reordering declarations changes the module's source bytes, hence its
    // deep hash—and nothing else: an unrelated module's identity is
    // untouched, and the reordered module's identity changes wholesale.
    var ordered = try DeclaringModule.init(gpa, "M", "A := {}\nB := {}");
    defer ordered.deinit();
    var reordered = try DeclaringModule.init(gpa, "M", "B := {}\nA := {}");
    defer reordered.deinit();
    var unrelated_1 = try DeclaringModule.init(gpa, "Other", "C := {}");
    defer unrelated_1.deinit();
    var unrelated_2 = try DeclaringModule.init(gpa, "Other", "C := {}");
    defer unrelated_2.deinit();

    try std.testing.expect(!std.mem.eql(
        u8,
        ordered.env.contentIdentityHash().?,
        reordered.env.contentIdentityHash().?,
    ));
    try std.testing.expectEqualSlices(
        u8,
        unrelated_1.env.contentIdentityHash().?,
        unrelated_2.env.contentIdentityHash().?,
    );
}

// existential witness identity //

test "content identity: deep hash covers transitive imports (byte-identical modules over different deps stay distinct)" {
    const gpa = std.testing.allocator;

    var dep_v1 = try DeclaringModule.init(gpa, "Dep", "X := {}");
    defer dep_v1.deinit();
    var dep_v2 = try DeclaringModule.init(gpa, "Dep", "X := {}\nchanged = 1");
    defer dep_v2.deinit();

    // Two byte-identical modules whose transitive dependencies differ must
    // not share identity: their field layouts could differ.
    var over_v1 = try DeclaringModule.init(gpa, "Api", "T := { x : Dep.X }");
    defer over_v1.deinit();
    over_v1.env.self_module_identity = .none;
    try over_v1.env.ensureContentIdentity(&.{@as(*const ModuleEnv, dep_v1.env)});

    var over_v2 = try DeclaringModule.init(gpa, "Api", "T := { x : Dep.X }");
    defer over_v2.deinit();
    over_v2.env.self_module_identity = .none;
    try over_v2.env.ensureContentIdentity(&.{@as(*const ModuleEnv, dep_v2.env)});

    try std.testing.expect(!std.mem.eql(
        u8,
        over_v1.env.contentIdentityHash().?,
        over_v2.env.contentIdentityHash().?,
    ));
}
