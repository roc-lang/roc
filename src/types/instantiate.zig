//! Type instantiation for Hindley-Milner type inference.
//!
//! This module provides functionality to instantiate polymorphic types with fresh
//! type variables while preserving type aliases and structure. This is a critical
//! component for proper handling of annotated functions in the type system.

const std = @import("std");
const base = @import("base");
const types_store = @import("store.zig");
const types_mod = @import("types.zig");
const collections = @import("collections");
const DenseMap = collections.DenseMap;
const DenseMapPool = @import("collections").DenseMapPool;

const TypesStore = types_store.Store;
const Var = types_mod.Var;
const Flex = types_mod.Flex;
const StaticDispatchConstraint = types_mod.StaticDispatchConstraint;
const InterpolationPartMetadata = types_mod.InterpolationPartMetadata;
const Rigid = types_mod.Rigid;
const Content = types_mod.Content;
const FlatType = types_mod.FlatType;
const Alias = types_mod.Alias;
const Func = types_mod.Func;
const Record = types_mod.Record;
const TagUnion = types_mod.TagUnion;
const RecordField = types_mod.RecordField;
const Tag = types_mod.Tag;
const NominalType = types_mod.NominalType;
const Tuple = types_mod.Tuple;
const Rank = types_mod.Rank;
const Polarity = types_mod.Polarity;
const Ident = base.Ident;

/// Where a position sits relative to the result row a where-method use may
/// widen: the signature's direct result row
/// (design.md "Closed Result Rows At Template Boundaries"). The checker's
/// annotation walk makes this decision for rows written inline in a signature;
/// this axis makes the same decision for rows a referenced type declaration
/// contributes, so the set of positions a use may WIDEN stays within the row
/// coercion's reach no matter how the row was spelled.
pub const AdapterReachPosition = enum {
    /// The entire method signature, whose function return is reachable.
    signature,
    /// The instantiation root's own row: the position the referencing
    /// annotation put this declaration in, when that is the signature's direct
    /// result.
    result,
    /// Every other position: inside a record field, a tuple, a tag payload, a
    /// function, or an argument of a named type.
    nested,
};

/// A requirement callable an instantiation deferred copying, and the
/// placeholder its copied requirements name instead.
pub const DeferredCallable = struct {
    placeholder: Var,
    /// The callable's resolved variable in the instantiated scheme.
    source: Var,
    /// Whether the instantiation would have copied the callable's root even
    /// where it is not generalized (an explicit scheme requirement's).
    force_root_copy: bool,
};

/// The explicit declaration-backed opening operation (issue #9983): make a
/// fresh copy of `decl`'s backing template with the application's actual
/// `args` substituted for the declaration's formals, positionally.
///
/// `var_map` is caller-provided scratch; it is cleared, seeded with
/// (resolved formal root -> actual arg), and afterwards holds every mapping
/// the instantiation created. Callers own follow-up bookkeeping for the
/// freshly minted vars (regions, rank pools), exactly as with any other
/// instantiation; freshly minted vars are those `var_map` values not equal to
/// a seeded arg.
///
/// The declaration must be valid and its arity must match `args`—callers
/// check `NominalDecl.isValid` (and poison to err) before opening.
pub fn instantiateNominalBacking(
    store: *TypesStore,
    idents: *const base.Ident.Store,
    var_map: *collections.EpochMap(Var, Var),
    decl: types_mod.NominalDecl,
    args: []const Var,
    current_rank: Rank,
    purpose: Instantiator.Purpose,
) std.mem.Allocator.Error!Var {
    return (try walkNominalBacking(store, idents, var_map, decl, args, current_rank, purpose)).opened;
}

/// What one walk of a declaration's backing template made.
const BackingWalk = struct {
    opened: Var,
    /// Whether the copy names a variable of the template itself, one the walk
    /// shared rather than copied.
    shared_any: bool,
};

fn walkNominalBacking(
    store: *TypesStore,
    idents: *const base.Ident.Store,
    var_map: *collections.EpochMap(Var, Var),
    decl: types_mod.NominalDecl,
    args: []const Var,
    current_rank: Rank,
    purpose: Instantiator.Purpose,
) std.mem.Allocator.Error!BackingWalk {
    const formals = store.sliceVars(decl.formals);
    std.debug.assert(formals.len == args.len);

    // Formals substitute both by variable root AND by rigid name. The name
    // route matters for associated type references inside the template: an
    // associated alias/nominal instance embedded there can carry rigids that
    // resolve to different roots than the declaration's formal vars while
    // still NAMING the same formals (the annotation-application path has
    // always rebound such rigids by name, and the opening operation must
    // agree with it).
    var_map.clearRetainingCapacity();
    // Declarations have a handful of formals; their names are searched
    // linearly, from a stack buffer when they fit.
    var inline_rigid_subs: [16]Instantiator.RigidSub = undefined;
    const rigid_sub_buffer = if (formals.len <= inline_rigid_subs.len)
        inline_rigid_subs[0..formals.len]
    else
        try store.gpa.alloc(Instantiator.RigidSub, formals.len);
    defer if (formals.len > inline_rigid_subs.len) store.gpa.free(rigid_sub_buffer);
    var rigid_sub_count: usize = 0;
    for (formals, args) |formal, arg| {
        const formal_resolved = store.resolveVar(formal);
        try var_map.put(formal_resolved.var_, arg);
        // A malformed header arg (underscore/malformed anno) is err, not
        // rigid; the template cannot reference it by name.
        switch (formal_resolved.desc.content) {
            .rigid => |rigid| {
                rigid_sub_buffer[rigid_sub_count] = .{ .name = rigid.name, .var_ = arg };
                rigid_sub_count += 1;
            },
            .flex, .alias, .field_presence, .structure, .err => {},
        }
    }

    var instantiator = Instantiator{
        .store = store,
        .idents = idents,
        .var_map = var_map,
        .current_rank = current_rank,
        .purpose = purpose,
        // Rigids naming a formal take that formal's arg; any other rigid
        // (impossible in a well-formed template) stays rigid rather than
        // silently flexing.
        .rigid_behavior = .{ .substitute_rigids_fresh = rigid_sub_buffer[0..rigid_sub_count] },
    };
    const minted_start: u32 = @intCast(store.len());
    const opened = try instantiator.instantiateVar(decl.backing);
    try store.markNominalBackingStructure(opened, minted_start, @intCast(store.len()));
    return .{ .opened = opened, .shared_any = instantiator.shared_any };
}

/// One opening of a nominal declaration's backing for unification.
pub const BackingOpening = struct {
    opened: Var,
    /// Whether every variable the opening minted holds structure, so none
    /// carries a binding of its own.
    structure_only: bool,
};

/// Open `decl`'s backing for an application with args `application_args`,
/// exactly as `instantiateNominalBacking` does with purpose `.instantiation`,
/// through the openings `store` has recorded (`BackingOpenings`).
pub fn openNominalBackingRecorded(
    store: *TypesStore,
    idents: *const base.Ident.Store,
    var_map: *collections.EpochMap(Var, Var),
    decl_idx: types_mod.NominalDecl.Idx,
    decl: types_mod.NominalDecl,
    application_args: []const Var,
    current_rank: Rank,
) std.mem.Allocator.Error!BackingOpening {
    const openings = &store.backing_openings;
    // The args are read after the opening appends to the store's pools,
    // which may move the pool an application's args are a slice of.
    openings.args.clearRetainingCapacity();
    try openings.args.appendSlice(store.gpa, application_args);
    const args = openings.args.items;
    const known = openings.recordings.get(decl_idx);
    if (known) |recording| {
        if (recording.replayable and recording.recordsDecl(decl) and openings.templateUnchanged(store, recording)) {
            return .{ .opened = try openings.replay(store, recording, args, current_rank), .structure_only = true };
        }
    }

    const start: BackingOpenings.PoolLens = .of(store);
    const ground_epoch = store.groundEpoch();
    const walk = try walkNominalBacking(store, idents, var_map, decl, args, current_rank, .instantiation);
    const structure_only = structureOnly(store, start.vars);
    if (known) |recording| {
        if (!recording.replayable and recording.recordsDecl(decl)) return .{ .opened = walk.opened, .structure_only = structure_only };
    }
    try openings.record(store, var_map, decl_idx, decl, args, walk, structure_only, start, store.groundEpoch() -% ground_epoch);
    return .{ .opened = walk.opened, .structure_only = structure_only };
}

/// Whether every variable minted from `minted_start` on holds structure.
fn structureOnly(store: *const TypesStore, minted_start: u32) bool {
    const end: u32 = @intCast(store.len());
    var minted = minted_start;
    while (minted < end) : (minted += 1) {
        switch (store.resolveVar(@fromBackingInt(minted)).desc.content) {
            .flex, .rigid => return false,
            .alias, .structure, .field_presence, .err => {},
        }
    }
    return true;
}

/// The openings of nominal declaration backings a type store has recorded
/// for replay (`openNominalBackingRecorded`).
///
/// An opening walks a declaration's backing template, substituting the
/// application's args for the declaration's formals without reading them,
/// and gives every variable it mints the same rank. When the variables an
/// opening mints hold structure alone and name nothing but each other and
/// the args, the opening is a fixed run of writes to the store: descriptors
/// minted in order, and runs of vars-pool entries, record fields and tags.
/// Every opening of the same declaration makes that run with the minted
/// variables, pool positions, args and rank renamed, as long as every
/// template variable the walk read still has the root and descriptor it
/// read. A template's variable-free classes are shared with the uses of the
/// declarations they apply, so unification can merge one with an equal
/// class after an opening was recorded, which changes what a walk reads.
/// Such an opening of a declaration is recorded with every variable named
/// by its place among the minted variables or the args and every pool range
/// by its place in the run, together with the template variables it read
/// and their descriptors; each later opening replays the record, writing
/// what the walk would write, in the order it would write it, while those
/// template variables are unchanged, and otherwise walks the template and
/// records that walk in its place.
pub const BackingOpenings = struct {
    recordings: std.AutoHashMapUnmanaged(types_mod.NominalDecl.Idx, Recording) = .empty,
    /// Every recording's minted descriptors, in minting order.
    rows: std.ArrayListUnmanaged(types_mod.Descriptor.Row) = .empty,
    /// Every recording's run of vars-pool entries.
    pool: std.ArrayListUnmanaged(Var) = .empty,
    fields: std.ArrayListUnmanaged(RecordField) = .empty,
    tags: std.ArrayListUnmanaged(Tag) = .empty,
    /// Each recording's template variables and the rows they held when it
    /// was made: a recording is replayed only while all of them are
    /// unchanged.
    pinned: std.ArrayListUnmanaged(Pinned) = .empty,
    /// One replay's renamed runs, before they are appended to the store.
    replay_pool: std.ArrayListUnmanaged(Var) = .empty,
    replay_fields: std.ArrayListUnmanaged(RecordField) = .empty,
    replay_tags: std.ArrayListUnmanaged(Tag) = .empty,
    replay_rows: std.ArrayListUnmanaged(types_mod.Descriptor.Row) = .empty,
    /// The args of the opening in progress.
    args: std.ArrayListUnmanaged(Var) = .empty,

    /// A recorded variable reference: the index of a minted variable, or
    /// `arg_ref` with the index of an application arg.
    const Ref = u32;
    const arg_ref: Ref = 1 << 30;

    const Recording = struct {
        /// The declaration's template and formals when it was recorded.
        backing: Var,
        formals: Var.SafeList.Range,
        /// False for a declaration whose openings mint a variable that holds
        /// no structure or name a template variable: they are walked.
        replayable: bool,
        rows_start: u32 = 0,
        minted: u32 = 0,
        pool_start: u32 = 0,
        pool_len: u32 = 0,
        fields_start: u32 = 0,
        fields_len: u32 = 0,
        tags_start: u32 = 0,
        tags_len: u32 = 0,
        pinned_start: u32 = 0,
        pinned_len: u32 = 0,
        opened: Ref = 0,
        /// How far the opening advanced the store's ground epoch.
        ground_epoch_advance: u64 = 0,

        fn recordsDecl(self: Recording, decl: types_mod.NominalDecl) bool {
            return self.backing == decl.backing and
                self.formals.start == decl.formals.start and self.formals.count == decl.formals.count;
        }
    };

    const Pinned = struct {
        var_: Var,
        row: types_mod.Descriptor.Row,
    };

    /// The lengths of the pools an opening appends to.
    const PoolLens = struct {
        vars: u32,
        pool: u32,
        fields: u32,
        tags: u32,

        fn of(store: *const TypesStore) PoolLens {
            return .{
                .vars = @intCast(store.len()),
                .pool = store.varsPoolLen(),
                .fields = store.record_fields.len(),
                .tags = store.tags.len(),
            };
        }
    };

    pub fn deinit(self: *BackingOpenings, gpa: std.mem.Allocator) void {
        self.recordings.deinit(gpa);
        self.rows.deinit(gpa);
        self.pool.deinit(gpa);
        self.fields.deinit(gpa);
        self.tags.deinit(gpa);
        self.pinned.deinit(gpa);
        self.replay_pool.deinit(gpa);
        self.replay_fields.deinit(gpa);
        self.replay_tags.deinit(gpa);
        self.replay_rows.deinit(gpa);
        self.args.deinit(gpa);
    }

    /// Record the opening `walk` just made from `start` on, when it can be
    /// replayed. An opening whose args repeat a variable is not recorded:
    /// its references to that variable do not say which arg they stand for.
    fn record(
        self: *BackingOpenings,
        store: *TypesStore,
        var_map: *collections.EpochMap(Var, Var),
        decl_idx: types_mod.NominalDecl.Idx,
        decl: types_mod.NominalDecl,
        args: []const Var,
        walk: BackingWalk,
        structure_only: bool,
        start: PoolLens,
        ground_epoch_advance: u64,
    ) std.mem.Allocator.Error!void {
        const gpa = store.gpa;
        for (args, 0..) |arg, index| {
            for (args[index + 1 ..]) |other| if (arg == other) return;
        }
        const unreplayable: Recording = .{ .backing = decl.backing, .formals = decl.formals, .replayable = false };
        if (!structure_only or walk.shared_any) {
            try self.recordings.put(gpa, decl_idx, unreplayable);
            return;
        }
        const end = PoolLens.of(store);
        std.debug.assert(end.vars - start.vars < arg_ref);
        const renamer: Renamer = .{ .start = start, .end = end, .args = args };

        var recording: Recording = .{
            .backing = decl.backing,
            .formals = decl.formals,
            .replayable = true,
            .rows_start = @intCast(self.rows.items.len),
            .minted = end.vars - start.vars,
            .pool_start = @intCast(self.pool.items.len),
            .pool_len = end.pool - start.pool,
            .fields_start = @intCast(self.fields.items.len),
            .fields_len = end.fields - start.fields,
            .tags_start = @intCast(self.tags.items.len),
            .tags_len = end.tags - start.tags,
            .opened = renamer.ref(walk.opened),
            .ground_epoch_advance = ground_epoch_advance,
        };

        try self.rows.ensureUnusedCapacity(gpa, recording.minted);
        var minted = start.vars;
        while (minted < end.vars) : (minted += 1) {
            const resolved = store.resolveVar(@fromBackingInt(minted));
            std.debug.assert(@backingInt(resolved.var_) == minted);
            self.rows.appendAssumeCapacity(renamer.recordRow(store.rowAt(resolved.desc_idx)));
        }
        try self.pool.ensureUnusedCapacity(gpa, recording.pool_len);
        for (store.vars.items[start.pool..end.pool]) |entry| {
            self.pool.appendAssumeCapacity(if (TypesStore.isVarsPoolLengthSlot(entry)) entry else @fromBackingInt(renamer.ref(entry)));
        }
        try self.fields.ensureUnusedCapacity(gpa, recording.fields_len);
        var field_idx = start.fields;
        while (field_idx < end.fields) : (field_idx += 1) {
            var field = store.record_fields.get(@fromBackingInt(field_idx));
            field.presence.var_ = @fromBackingInt(renamer.ref(field.presence.var_));
            if (field.presence.presenceVar()) |presence_var| field.presence.presence_var = .some(@fromBackingInt(renamer.ref(presence_var)));
            self.fields.appendAssumeCapacity(field);
        }
        try self.tags.ensureUnusedCapacity(gpa, recording.tags_len);
        var tag_idx = start.tags;
        while (tag_idx < end.tags) : (tag_idx += 1) {
            var tag = store.tags.get(@fromBackingInt(tag_idx));
            tag.args.start = @fromBackingInt(renamer.poolOffset(@backingInt(tag.args.start)));
            self.tags.appendAssumeCapacity(tag);
        }
        recording.pinned_start = @intCast(self.pinned.items.len);
        try self.pinned.ensureUnusedCapacity(gpa, var_map.count());
        var mapped = var_map.iterator();
        while (mapped.next()) |entry| {
            const resolved = store.resolveVar(entry.key_ptr.*);
            self.pinned.appendAssumeCapacity(.{ .var_ = resolved.var_, .row = store.rowAt(resolved.desc_idx) });
        }
        recording.pinned_len = @as(u32, @intCast(self.pinned.items.len)) - recording.pinned_start;
        try self.recordings.put(gpa, decl_idx, recording);
    }

    /// Whether every template variable `recording`'s walk read is still the
    /// root of its class and holds the descriptor the walk read, so a walk
    /// would make the run the recording records.
    fn templateUnchanged(self: *const BackingOpenings, store: *const TypesStore, recording: Recording) bool {
        for (self.pinned.items[recording.pinned_start..][0..recording.pinned_len]) |pinned| {
            const resolved = store.resolveVar(pinned.var_);
            if (!resolved.isRootedAt(pinned.var_) or !std.meta.eql(store.rowAt(resolved.desc_idx), pinned.row)) return false;
        }
        return true;
    }

    /// Make the opening `recording` records for args `args` at rank `rank`.
    fn replay(
        self: *BackingOpenings,
        store: *TypesStore,
        recording: Recording,
        args: []const Var,
        rank: Rank,
    ) std.mem.Allocator.Error!Var {
        const gpa = store.gpa;
        const start = PoolLens.of(store);
        const renamer: Renamer = .{ .start = start, .end = undefined, .args = args };

        if (recording.pool_len != 0) {
            self.replay_pool.clearRetainingCapacity();
            try self.replay_pool.ensureUnusedCapacity(gpa, recording.pool_len);
            for (self.pool.items[recording.pool_start..][0..recording.pool_len]) |entry| {
                self.replay_pool.appendAssumeCapacity(if (TypesStore.isVarsPoolLengthSlot(entry)) entry else renamer.varOf(@backingInt(entry)));
            }
            const pool_start = try store.appendVarsPoolEntries(self.replay_pool.items);
            std.debug.assert(pool_start == start.pool);
        }
        if (recording.fields_len != 0) {
            self.replay_fields.clearRetainingCapacity();
            try self.replay_fields.ensureUnusedCapacity(gpa, recording.fields_len);
            for (self.fields.items[recording.fields_start..][0..recording.fields_len]) |recorded| {
                var field = recorded;
                field.presence.var_ = renamer.varOf(@backingInt(field.presence.var_));
                if (field.presence.presenceVar()) |presence_var| field.presence.presence_var = .some(renamer.varOf(@backingInt(presence_var)));
                self.replay_fields.appendAssumeCapacity(field);
            }
            const fields = try store.appendRecordFields(self.replay_fields.items);
            std.debug.assert(@backingInt(fields.start) == start.fields);
        }
        if (recording.tags_len != 0) {
            self.replay_tags.clearRetainingCapacity();
            try self.replay_tags.ensureUnusedCapacity(gpa, recording.tags_len);
            for (self.tags.items[recording.tags_start..][0..recording.tags_len]) |recorded| {
                var tag = recorded;
                tag.args.start = @fromBackingInt(renamer.poolIndex(@backingInt(tag.args.start)));
                self.replay_tags.appendAssumeCapacity(tag);
            }
            const tags = try store.appendTags(self.replay_tags.items);
            std.debug.assert(@backingInt(tags.start) == start.tags);
        }
        self.replay_rows.clearRetainingCapacity();
        try self.replay_rows.ensureUnusedCapacity(gpa, recording.minted);
        for (self.rows.items[recording.rows_start..][0..recording.minted]) |recorded| {
            var row = renamer.replayRow(recorded);
            row.word.rank = rank;
            self.replay_rows.appendAssumeCapacity(row);
        }
        try store.registerEncodedRows(self.replay_rows.items);
        std.debug.assert(store.len() == start.vars + recording.minted);
        store.advanceGroundEpoch(recording.ground_epoch_advance);
        return renamer.varOf(recording.opened);
    }

    /// Names variables and pool positions of one opening: the variables it
    /// mints and the pool runs it appends start at `start`.
    const Renamer = struct {
        start: PoolLens,
        end: PoolLens,
        args: []const Var,

        /// No opening's pool run starts at offset zero (`poolOffset` names a
        /// range after the run's first slot), so the stored empty range keeps
        /// its value in both numberings.
        const empty_vars_start: u32 = TypesStore.stored_empty_var_range;

        /// The reference a recorded opening makes to `var_`, which is one
        /// it minted or one of its args.
        fn ref(self: Renamer, var_: Var) Ref {
            const raw: u32 = @backingInt(var_);
            if (raw >= self.start.vars and raw < self.end.vars) return raw - self.start.vars;
            for (self.args, 0..) |arg, index| {
                if (arg == var_) return arg_ref | @as(u32, @intCast(index));
            }
            base.invariant("an opening of a nominal backing that shared no template variable named a variable it neither minted nor took as an arg", .{});
        }

        /// The variable `ref` names in a replay.
        fn varOf(self: Renamer, ref_: Ref) Var {
            if (ref_ & arg_ref != 0) return self.args[ref_ & ~arg_ref];
            return @fromBackingInt(self.start.vars + ref_);
        }

        /// A stored vars-range start as its place in the opening's pool run.
        fn poolOffset(self: Renamer, stored: u32) u32 {
            if (stored == empty_vars_start) return stored;
            std.debug.assert(stored > self.start.pool and stored <= self.end.pool);
            return stored - self.start.pool;
        }

        /// The stored vars-range start a place in the pool run names in a
        /// replay.
        fn poolIndex(self: Renamer, offset: u32) u32 {
            if (offset == empty_vars_start) return offset;
            return self.start.pool + offset;
        }

        /// A range of fields or tags as its place in the opening's run. A
        /// range holding nothing names no run.
        fn runOffset(payload: *types_mod.Descriptor.Payload, run_start: u32, run_end: u32) void {
            if (payload[1] == 0) return;
            std.debug.assert(payload[0] >= run_start and payload[0] + payload[1] <= run_end);
            payload[0] -= run_start;
        }

        fn recordRow(self: Renamer, stored: types_mod.Descriptor.Row) types_mod.Descriptor.Row {
            var row = stored;
            switch (row.word.kind) {
                .alias, .nominal_type => row.payload[1] = self.poolOffset(row.payload[1]),
                .tuple => row.payload[0] = self.poolOffset(row.payload[0]),
                .fn_pure, .fn_effectful, .fn_unbound => {
                    row.payload[0] = self.poolOffset(row.payload[0]);
                    row.payload[1] = self.ref(@fromBackingInt(row.payload[1]));
                    row.payload[2] = self.poolOffset(row.payload[2]);
                },
                .record => {
                    runOffset(&row.payload, self.start.fields, self.end.fields);
                    row.payload[2] = self.ref(@fromBackingInt(row.payload[2]));
                },
                .tag_union => {
                    runOffset(&row.payload, self.start.tags, self.end.tags);
                    row.payload[2] = self.ref(@fromBackingInt(row.payload[2]));
                },
                .empty_record, .empty_tag_union, .field_presence, .err => {},
                .flex, .rigid => unreachable, // a recorded opening mints structure only
            }
            return row;
        }

        fn replayRow(self: Renamer, recorded: types_mod.Descriptor.Row) types_mod.Descriptor.Row {
            var row = recorded;
            switch (row.word.kind) {
                .alias, .nominal_type => row.payload[1] = self.poolIndex(row.payload[1]),
                .tuple => row.payload[0] = self.poolIndex(row.payload[0]),
                .fn_pure, .fn_effectful, .fn_unbound => {
                    row.payload[0] = self.poolIndex(row.payload[0]);
                    row.payload[1] = @backingInt(self.varOf(row.payload[1]));
                    row.payload[2] = self.poolIndex(row.payload[2]);
                },
                .record => {
                    if (row.payload[1] != 0) row.payload[0] += self.start.fields;
                    row.payload[2] = @backingInt(self.varOf(row.payload[2]));
                },
                .tag_union => {
                    if (row.payload[1] != 0) row.payload[0] += self.start.tags;
                    row.payload[2] = @backingInt(self.varOf(row.payload[2]));
                },
                .empty_record, .empty_tag_union, .field_presence, .err => {},
                .flex, .rigid => unreachable, // a recorded opening mints structure only
            }
            return row;
        }
    };
};

/// Reusable heap buffers backing `Instantiator`'s explicit worklist. Owned by
/// the `TypesStore` so every instantiation against a store reuses the same
/// capacity. Between top-level instantiation calls every list is back at its
/// entry length; the buffers carry no meaning across calls.
pub const Scratch = struct {
    frames: std.ArrayListUnmanaged(Frame) = .empty,
    value_stack: std.ArrayListUnmanaged(Var) = .empty,
    pending_tags: std.ArrayListUnmanaged(Tag) = .empty,
    pending_fields: std.ArrayListUnmanaged(RecordField) = .empty,
    pending_parts: std.ArrayListUnmanaged(InterpolationPartMetadata) = .empty,
    /// Buffers for the scheme pre-walk that decides which monomorphic nodes a
    /// scheme instantiation copies. `reach_state` maps every visited root to
    /// whether a generalized variable is reachable from it; `reach_heads`
    /// maps a child root to its first incoming edge in `reach_edges`. Both are
    /// direct-indexed so that clearing and scanning them costs what the last
    /// walk visited, not the largest scheme any walk has visited. They are
    /// created with the store's allocator on first use.
    reach_edges: std.ArrayListUnmanaged(ReachEdge) = .empty,
    reach_heads: ?DenseMap(Var, u32) = null,
    reach_stack: std.ArrayListUnmanaged(Var) = .empty,
    reach_state: ?DenseMap(Var, bool) = null,
    /// Buffers for the marker pre-walk (`collectMarkerChoices`): its
    /// worklist, the declaration binders it collects, and a pool of visited
    /// sets holding one bit per polarity/reach pair for each visited root.
    /// A walk takes the lists out of the scratch while it runs, so a nested
    /// instantiation reached through a placement provider starts from empty
    /// buffers of its own and the outer walk's contents are untouched.
    marker_pending: std.ArrayListUnmanaged(MarkerItem) = .empty,
    marker_binders: std.ArrayListUnmanaged(Var) = .empty,
    marker_visited: ?DenseMapPool(Var, u8) = null,

    pub fn deinit(self: *Scratch, gpa: std.mem.Allocator) void {
        self.frames.deinit(gpa);
        self.value_stack.deinit(gpa);
        self.pending_tags.deinit(gpa);
        self.pending_fields.deinit(gpa);
        self.pending_parts.deinit(gpa);
        self.reach_edges.deinit(gpa);
        if (self.reach_heads) |*heads| heads.deinit();
        self.reach_stack.deinit(gpa);
        if (self.reach_state) |*state| state.deinit();
        self.marker_pending.deinit(gpa);
        self.marker_binders.deinit(gpa);
        if (self.marker_visited) |*pool| pool.deinit();
    }

    fn markerVisited(self: *Scratch, gpa: std.mem.Allocator) *DenseMapPool(Var, u8) {
        if (self.marker_visited == null) self.marker_visited = .init(gpa);
        return &self.marker_visited.?;
    }

    fn reachHeads(self: *Scratch, gpa: std.mem.Allocator) *DenseMap(Var, u32) {
        if (self.reach_heads == null) self.reach_heads = .init(gpa);
        return &self.reach_heads.?;
    }

    fn reachState(self: *Scratch, gpa: std.mem.Allocator) *DenseMap(Var, bool) {
        if (self.reach_state == null) self.reach_state = .init(gpa);
        return &self.reach_state.?;
    }
};

/// One pending occurrence of the marker pre-walk: a var together with the
/// polarity and adapter reach it is reached at.
const MarkerItem = struct { var_: Var, polarity: Polarity, reach: AdapterReachPosition };

/// One incoming edge of a type-graph node, recorded by the scheme pre-walk so
/// reachability of a generalized variable can be propagated from a child to
/// its parents. Edges with the same child form a list through `next`.
const ReachEdge = struct {
    parent: Var,
    next: collections.OptionalU32,
};

/// One suspended copy step on the explicit instantiation worklist. Every
/// frame owns a freshly minted placeholder var (already registered in
/// `var_map`, so cycles in the source graph resolve to it) and fills that
/// placeholder's descriptor once all of its child copies are on the value
/// stack.
const Frame = union(enum) {
    flex_like: FlexLikeFrame,
    alias: AliasFrame,
    tuple: TupleFrame,
    nominal: NominalFrame,
    func: FuncFrame,
    record: RecordFrame,
    tag_union: TagUnionFrame,
};

/// State shared by every frame: the placeholder to fill and the descriptor
/// flag carried over from the source var.
const FillCommon = struct {
    fresh_var: Var,
    flags: types_mod.DescriptorFlags,
};

/// Copies a flex var, or a rigid var that keeps a fresh identity, by copying
/// its static-dispatch constraint list one constraint at a time.
const FlexLikeFrame = struct {
    common: FillCommon,
    result: enum { flex, rigid },
    name: ?Ident.Idx,
    /// Raw base index of the source constraint run in the store.
    cons_start: u32,
    cons_len: u32,
    cons_idx: u32 = 0,
    /// Raw base index of the fresh constraint run in the store: a copy of the
    /// source run, appended when the frame starts, whose callables (and
    /// interpolation metadata) are rewritten in place as their copies finish.
    fresh_start: u32,
    fresh_fn_var: Var = undefined,
    /// Base of the current constraint's collected interpolation parts in
    /// `Scratch.pending_parts`.
    parts_base: u32 = 0,
    part_idx: u32 = 0,
    /// Whether a collected constraint names a deferred callable.
    has_deferred: bool = false,
    stage: Stage = .dispatch_fn,

    const Stage = enum {
        dispatch_fn,
        await_fn,
        await_value,
        dispatch_part_or_item,
        await_part,
        await_item,
    };
};

const AliasFrame = struct {
    common: FillCommon,
    alias: Alias,
    /// The identity row the source alias names, which its copy names too.
    identity_row: u32,
    /// Raw base index of the alias's arg run (backing var excluded).
    args_start: u32,
    args_count: u32,
    /// Base of this frame's child results in `Scratch.value_stack`.
    vars_base: u32,
    /// The adapter reach surrounding this alias. An alias is transparent, so
    /// its backing keeps the reach; its type arguments are nested positions.
    saved_reach: AdapterReachPosition,
};

const TupleFrame = struct {
    common: FillCommon,
    elems_start: u32,
    elems_count: u32,
    vars_base: u32,
};

const NominalFrame = struct {
    saved_polarity: Polarity,
    common: FillCommon,
    nominal: NominalType,
    /// The identity row the source application names, which its copy names
    /// too.
    identity_row: u32,
    args_start: u32,
    args_count: u32,
    vars_base: u32,
    /// The adapter reach surrounding this nominal application, restored once
    /// its arguments, which are all nested positions, are instantiated.
    saved_reach: AdapterReachPosition,
};

const FuncFrame = struct {
    common: FillCommon,
    func: Func,
    kind: enum { pure, effectful, unbound },
    vars_base: u32,
    /// The polarity surrounding this function, restored when it completes.
    saved_polarity: Polarity,
    saved_reach: AdapterReachPosition,
};

/// Source runs are held as whole ranges, never as an unpacked start index:
/// an empty range's `start` addresses no row, so `start` may only be read
/// under a `count` guard, which the step functions below apply.
const RecordFrame = struct {
    common: FillCommon,
    source_fields: RecordField.SafeMultiList.Range,
    ext: Var,
    vars_base: u32,
    field_idx: u32 = 0,
    field_axis: enum { type_var, presence_var } = .type_var,
    fields_range: RecordField.SafeMultiList.Range = undefined,
    stage: enum { fields, await_ext } = .fields,
};

const TagUnionFrame = struct {
    common: FillCommon,
    source_tags: Tag.SafeMultiList.Range,
    ext: Var,
    tag_idx: u32 = 0,
    /// Base of the current tag's copied payload vars in `Scratch.value_stack`.
    vars_base: u32,
    /// Base of this frame's collected tags in `Scratch.pending_tags`.
    tags_base: u32,
    tags_range: Tag.SafeMultiList.Range = undefined,
    stage: enum { tags, await_ext } = .tags,
    /// The adapter reach surrounding this union. Its EXT is the position a
    /// polarity marker occupies, so the ext keeps the reach; tag payloads are
    /// nested positions.
    saved_reach: AdapterReachPosition,
};

/// Rigid variable name -> the var each occurrence of that rigid becomes.
pub const RigidSubstitutions = @import("collections").DenseMapUnmanaged(Ident.Idx, Var);

/// Type to manage instantiation.
///
/// Entry point is `instantiateVar`
///
/// The graph copy runs on an explicit heap worklist (`TypesStore`'s
/// `Scratch`), so copy depth is bounded only by available heap memory, never
/// by the native stack. Cycles in the source graph terminate through
/// `var_map`: every frame registers its placeholder before any child copy
/// starts, so a child that re-reaches the frame's source var resolves to the
/// placeholder instead of recursing.
///
/// This type does not own any of it's fields – it's a convenience wrapper to
/// making threading it's field through all the copy steps easier
pub const Instantiator = struct {
    // not owned
    store: *TypesStore,
    idents: *const base.Ident.Store,
    var_map: *collections.EpochMap(Var, Var),

    current_rank: Rank,
    rigid_behavior: RigidBehavior,
    rank_behavior: RankBehavior = .respect_rank,
    purpose: Purpose = .instantiation,
    /// Faithful definition copies retain annotation closure authority; fresh
    /// scheme uses start with ordinary inferred openness.
    preserve_annotation_tag_ext: bool = false,
    /// Copy each bounded row extension (`DescriptorFlags.bounded_row_ext`,
    /// an annotated definition's implicitly opened row) as the closed row the
    /// annotation wrote, rather than as a fresh extension a use may widen:
    /// the copy stands for the annotation itself, which the definition's
    /// body must fit (design.md "Polarity").
    close_bounded_row_exts: bool = false,
    /// When set, each closed tag row is copied with a fresh extension, which
    /// is recorded here with the closed extension it replaces: an
    /// expected-shape copy guides construction, and a row it meets can hold
    /// a residual tail that repeats a tag the row lists (design.md "Expected
    /// Shape Context").
    opened_closed_exts: ?*std.ArrayListUnmanaged(OpenedClosedExt) = null,

    /// A rank-1 scheme can contain quantified leaves below monomorphic
    /// structural nodes. While instantiating such a scheme, copy exactly the
    /// monomorphic nodes from which a generalized variable is reachable (as
    /// recorded in `Scratch.reach_state`) so the walk reaches every
    /// generalized descendant. Every other monomorphic node stays shared: it
    /// is not quantified, so each use must see the same node, including a
    /// function node's effect kind and effect dependencies.
    copy_scheme_structure: bool = false,
    /// What the last `instantiateTypeScheme` copied for its root's effects.
    effect_copies: EffectCopies = .{},
    /// The frame that copies the root of the scheme being instantiated.
    scheme_root_frame: ?usize = null,
    /// Set by a caller that knows the next scheme root it instantiates has no
    /// monomorphic structural node from which a generalized variable is
    /// reachable, so that root's reachability walk can be skipped. It
    /// applies to that one root only.
    skip_generalized_reachability: bool = false,
    /// Whether the reachability of the scheme root being instantiated was
    /// skipped, so no monomorphic node is copied for it.
    reach_known_empty: bool = false,
    /// After `instantiateTypeScheme` walked a root's reachability: whether a
    /// monomorphic structural node reaches a generalized variable, or could
    /// under a node `var_map` held, which the walk does not enter.
    monomorphic_reach: bool = false,
    /// When set, a copied requirement whose callable is generalized and not
    /// yet copied keeps naming the scheme's callable instead of a copy, and
    /// the store index of that copied requirement is recorded here; nothing
    /// reachable only through the callable is copied. The caller names each
    /// recorded requirement's callable afterwards (`DeferredCallable`).
    /// Requirements with interpolation parts are always copied.
    deferred_slots: ?*std.ArrayListUnmanaged(u32) = null,
    /// Source vars this instantiation must SHARE rather than copy, mapped to
    /// themselves in `var_map` before the walk starts. Used by a predeclared
    /// scheme for an annotation with `_` inference holes: a hole's type is
    /// inferred from the body, so the scheme's copy must keep the live hole
    /// variables—every use constrains the same var the body's annotation
    /// regeneration constrains—instead of an independent unconstrained copy.
    share_vars: []const Var = &.{},
    /// Source vars this instantiation maps to given vars: each source var
    /// maps to its copy in `var_map` before the walk starts. Either a
    /// subtree read from an earlier copy, sound only for a subtree whose
    /// copy is a ground type identical to what a fresh copy would produce
    /// (see `Check.instantiateVarPolarized`), or a variable substituted by
    /// variable (`Check.openNominalBackingFromTemplate`).
    shared_subtrees: []const SharedSubtree = &.{},
    /// Copy frozen classes like any other. Set when the caller marks the copy
    /// with something the frozen type does not record.
    copy_frozen: bool = false,
    /// Share every leaf (flex, rigid, field presence, error) whatever its
    /// rank, copying only structure and resolving polarity markers. This is
    /// the shape of a where-method signature's per-use instantiation: the
    /// signature's other variables belong to the enclosing scheme (live
    /// during the body check, generalized at a later requirement re-check)
    /// and must stay the same variables; only the deferred rows are fresh.
    share_leaves: bool = false,
    /// A row variable `var_map` substitutes that every record or tag union
    /// ending in it keeps as its row: restating a row variable's requirement
    /// on a value it ends (`Check.stateRowVariableRequirementsOnTheirValues`)
    /// makes the variable standing alone in the method's type that value,
    /// while `{ id : Str, ..r }` in that type stays a record ending in `r`.
    kept_row_tail: ?Var = null,

    /// The `Ident.Idx` of `types.polarity_var_text` in `idents`, when the
    /// caller wants polarity-deferred tag union extensions recognized. Rigids
    /// with this name never reach `rigid_behavior`; they are resolved per
    /// `polarity_var_behavior`. When null, polarity vars are treated as
    /// ordinary rigids (only sound for stores that cannot contain them).
    polarity_var_ident: ?Ident.Idx = null,
    /// The `Ident.Idx` of the anonymous open extension rigid (`#others`, what
    /// a written `..` produces in an input position). Exempt from
    /// `.substitute_rigids`' unknown-rigid assertion: an anonymous extension
    /// is never a declaration parameter, so it is never in a substitution map
    /// and copies as a fresh rigid there.
    anonymous_ext_ident: ?Ident.Idx = null,
    /// When set, every polarity var this instantiation resolves OPEN (a fresh
    /// flex ext) is appended here, so the caller can record it for the
    /// post-body audit of implicitly opened rows (`Check.auditImplicitOpenExts`).
    /// An entry learns the tags of the union it extends when that union's
    /// copy is finished (`OpenedMarkerExt.listed_tags`).
    opened_marker_exts: ?*std.ArrayListUnmanaged(OpenedMarkerExt) = null,
    /// When set, the resolved fresh copy of every row extension whose source
    /// is a constrained flex or rigid is added here: the copy stands in a row's
    /// tail position, where the row default closes it to the empty row
    /// (design.md "Methods On Open Rows").
    constrained_row_tail_copies: ?*DenseMap(Var, void) = null,
    /// When set, the fresh copy of every record field kind whose source is
    /// a flex variable (an undetermined kind, design.md "Field Kinds") is
    /// appended here, so the checker's finalize sweep can commit a copy
    /// nothing pins (`Check.defaultLiteralFieldKinds`).
    field_kind_copies: ?*std.ArrayListUnmanaged(Var) = null,
    /// How to resolve polarity vars (see `PolarityVarBehavior`). `.close`
    /// reproduces the written (closed) row and is the safe default.
    polarity_var_behavior: PolarityVarBehavior = .close,
    /// Hidden parameters copied while constructing an enclosing alias.
    preserved_marker_exts: ?*std.ArrayListUnmanaged(Var) = null,
    /// Exact declaration positions supplied by the checker for nominal actuals.
    /// Null explicitly reports a rejected declaration; no position is chosen.
    nominal_argument_position: ?struct {
        context: *anyopaque,
        resolve: *const fn (*anyopaque, NominalType, u32, Polarity) std.mem.Allocator.Error!?NominalArgumentPosition,
    } = null,
    /// Null explicitly reports a rejected declaration, never a phantom formal.
    alias_argument_unused: ?struct {
        context: *anyopaque,
        resolve: *const fn (*anyopaque, Alias, u32) std.mem.Allocator.Error!?bool,
    } = null,
    /// Each marker's choice for the copy in progress: true opens it (or, for
    /// `.preserve_one_sided`, keeps it deferred). Set by
    /// `instantiateVarHelp` for the whole copy, so it is null only between
    /// instantiations.
    marker_choices: ?*std.AutoHashMapUnmanaged(Var, bool) = null,
    /// The marker pre-walk (`collectMarkerChoices`) outcome of the next root
    /// this instantiator copies with a behavior that walks
    /// (`.resolve_by_polarity`, `.preserve_one_sided`, `.defer_open`): read
    /// from it when an earlier instantiation of the same root at the same
    /// behavior, polarity and reach recorded one, written to it otherwise.
    /// That root copy consumes it.
    marker_choices_memo: ?*MarkerChoicesMemo = null,
    /// The polarity of the position currently being instantiated. Starts at
    /// the polarity of the instantiation root (callers using
    /// `.resolve_by_polarity` set it). Function argument positions flip it
    /// and returns keep it; each func frame saves the surrounding polarity
    /// and re-asserts the stage-appropriate value before every child it
    /// requests.
    current_polarity: Polarity = .pos,
    /// Where the position currently being instantiated sits relative to the
    /// rows a where-method use may widen. Starts at the reach of the
    /// instantiation ROOT (callers using `.defer_open` set it) and demotes to
    /// `.nested` under every constructor except the signature's own function
    /// result. Only consulted by `.defer_open`.
    current_reach: AdapterReachPosition = .nested,
    /// Set when the walk shared a source variable instead of copying it, so
    /// the copy names a variable of the source graph.
    shared_any: bool = false,

    pub const SharedSubtree = struct {
        source: Var,
        copy: Var,
    };

    /// One polarity marker's choice: true opens it (or, for
    /// `.preserve_one_sided`, keeps it deferred).
    pub const MarkerChoice = struct { marker: Var, chosen: bool };

    /// What the marker pre-walk decided for one root: the copy is rejected
    /// (a placement provider reported a rejected declaration), or it copies
    /// with exactly these marker choices, keyed by resolved marker var.
    pub const MarkerChoicesOutcome = union(enum) {
        rejected,
        chosen: []const MarkerChoice,
    };

    /// A root copy's pre-walk outcome, owned by the caller (see
    /// `marker_choices_memo`).
    pub const MarkerChoicesMemo = struct {
        /// The outcome an earlier instantiation recorded; the copy reads it
        /// instead of walking, before anything can append to `sink`.
        known: ?MarkerChoicesOutcome = null,
        /// Where a copy that walks appends its marker choices.
        sink: *std.ArrayListUnmanaged(MarkerChoice),
        /// Set when the copy walked: `rejected` is its verdict, and an
        /// accepted copy's choices are `sink.items[start..][0..len]`.
        walked: bool = false,
        rejected: bool = false,
        start: u32 = 0,
        len: u32 = 0,
    };

    /// Re-exported so callers name one enum: `Instantiator.AdapterReach`.
    pub const AdapterReach = AdapterReachPosition;

    /// Expected shape is structural context, not another use of a constrained
    /// value. Its source keeps every dispatch obligation; the shape copy must
    /// neither duplicate those obligations nor traverse their callable graphs.
    pub const Purpose = enum { instantiation, expected_shape };

    /// Controls whether to respect rank when deciding what to instantiate
    pub const RankBehavior = enum {
        /// Only instantiate generalized types (type checker semantics)
        respect_rank,
        /// Instantiate all types regardless of rank (runtime semantics)
        ignore_rank,
    };

    /// A formal's rigid name and the argument it stands for.
    pub const RigidSub = struct { name: Ident.Idx, var_: Var };

    /// The argument for `name`; a later entry for the same name wins.
    fn rigidSub(subs: []const RigidSub, name: Ident.Idx) ?Var {
        var index = subs.len;
        while (index > 0) {
            index -= 1;
            if (subs[index].name == name) return subs[index].var_;
        }
        return null;
    }

    /// The mode to use when instantiating rigids
    pub const RigidBehavior = union(enum) {
        /// In this mode, all rigids are instantiated as new flex vars
        /// Note that the the rigid var structure will be preserved.
        /// E.g. `a -> a`, `a` will reference the same new rigid var
        fresh_flex,

        /// In this mode, all rigids are instantiated as new rigid variables
        /// Note that the the rigid var structure will be preserved.
        /// E.g. `a -> a`, `a` will reference the same new flex var
        fresh_rigid,

        /// In this mode, all rigids  we be substituted with values in the provided map.
        /// If a rigid var is not in the map, then that variable will be set to
        /// `.err` & in debug mode it will error
        substitute_rigids: *RigidSubstitutions,

        /// In this mode, rigids present in the provided map are substituted,
        /// and any other rigids are instantiated as fresh rigid variables.
        substitute_rigids_fresh: []const RigidSub,

        /// Expected shape context substitutes declaration parameters with
        /// owned context copies while flexing other rigid leaves.
        substitute_rigids_flex: []const RigidSub,
    };

    /// Where a nominal application's argument stands, from the declaration's
    /// placement of the formal it is substituted for.
    pub const NominalArgumentPosition = union(enum) {
        /// Every occurrence of the formal stands at this polarity.
        at: Polarity,
        /// The formal occurs on both sides, so every position in the argument
        /// does too, at any depth.
        both,
    };

    /// How to instantiate polarity vars: the marker rigids (named
    /// `types.polarity_var_text`) that alias declarations store as the ext of
    /// extensionless tag unions to defer the open-vs-closed decision to the
    /// use site (see the doc comment on `types.polarity_var_text`).
    pub const PolarityVarBehavior = enum {
        /// Resolve every polarity var to a closed (`[]`) extension: the
        /// written meaning of an extensionless tag union, and the behavior
        /// for positions with no meaningful polarity (eg nominal declaration
        /// bodies, numeric suffix targets).
        close,
        /// Copy each polarity var as a fresh rigid with the same name, keeping
        /// the decision deferred. Used when the copy is itself a declaration
        /// template (eg an orphan scheme copy), where the use-site polarity is
        /// still unknown.
        preserve,
        /// Alias construction: keep each polarity var deferred when all of its
        /// occurrences stand at one polarity relative to the copy's root, so
        /// the enclosing alias's own uses decide it, and close one that
        /// stands at both (one row cannot be open on the output side and
        /// closed on the input side).
        preserve_one_sided,
        /// Resolve each polarity var by the polarity of the position it
        /// occupies: open (a fresh unnamed flex, exactly what an implicitly
        /// opened output-position union gets) in positive/output positions,
        /// closed (`[]`) in negative/input positions. The walk starts at
        /// `current_polarity` and flips through the argument positions of
        /// functions embedded in an alias body, so a callback's result in an
        /// input position closes while the callback's argument opens.
        resolve_by_polarity,
        /// Like `resolve_by_polarity` for negative positions (closed), but a
        /// marker in a positive position a where-method use may widen is
        /// copied as a fresh marker: the copy is itself a
        /// deferred signature whose own uses decide (a where-alias
        /// declaration's method signature copied into a referencing
        /// annotation, or an alias body embedded in one).
        ///
        /// A marker reached under any other constructor closes. Deferring it
        /// would reopen, per use, a row Monotype cannot adapt—an alias
        /// declaration mints a marker for every extensionless tag union at any
        /// depth, so `Statuses : List([Ok(Str), Err(Str)])` as a where-method
        /// result would otherwise let a use widen the row inside the `List`.
        /// The set of positions a use may WIDEN is kept within the row
        /// coercion's reach (design.md "Closed Result Rows At Template
        /// Boundaries").
        defer_open,
    };

    /// The variables an instantiation of a type scheme created while it copied
    /// the effect dependencies of the scheme's own function type: those from
    /// `start` up to `end`. The scheme's arguments and result were copied
    /// before them.
    pub const EffectCopies = struct {
        start: ?u32 = null,
        end: u32 = 0,

        pub fn contains(self: EffectCopies, var_: Var) bool {
            const start = self.start orelse return false;
            const raw = @backingInt(var_);
            return raw >= start and raw < self.end;
        }
    };

    /// A closed tag row's extension that a copy replaced with `fresh`
    /// (`opened_closed_exts`).
    pub const OpenedClosedExt = struct {
        fresh: Var,
        closed: Var,
    };

    /// A polarity marker this instantiation resolved open: the fresh flex
    /// ext it became, and the tags the copied union lists next to it. The
    /// tags are attached when the union's copy is finished, the one point
    /// where the ext and the union's tags meet; a marker is always a union's
    /// ext, so `listed_tags` is null only for a copy that never reached one.
    pub const OpenedMarkerExt = struct {
        ext: Var,
        listed_tags: ?Tag.SafeMultiList.Range = null,
        /// The copied union this marker became the extension of. Unification
        /// can leave `ext` referenced by nothing once the row is solved, so a
        /// consumer that needs to find the solved row again has to hold the
        /// union rather than its extension.
        union_var: ?Var = null,
    };

    const Self = @This();

    fn getIdentText(self: *const Self, idx: Ident.Idx) []const u8 {
        return self.idents.getText(idx);
    }

    fn scratch(self: *Self) *Scratch {
        return &self.store.instantiate_scratch;
    }

    // instantiation //

    /// Instantiate a variable
    pub fn instantiateVar(
        self: *Self,
        initial_var: Var,
    ) std.mem.Allocator.Error!Var {
        return self.instantiateVarHelp(initial_var, false);
    }

    /// Instantiate a binding that the checker explicitly classified as a
    /// rank-1 type scheme. A scheme may be partially generalized: its
    /// structural root can be monomorphic while descendants are quantified.
    /// Force-copying the root enters that structure so the ordinary rank-aware
    /// walk can freshen exactly those generalized descendants.
    pub fn instantiateTypeScheme(
        self: *Self,
        initial_var: Var,
    ) std.mem.Allocator.Error!Var {
        if (self.skip_generalized_reachability) {
            self.skip_generalized_reachability = false;
            self.reach_known_empty = true;
        } else {
            try self.computeCopyReachability(&.{initial_var});
            self.reach_known_empty = false;
        }
        const previous = self.copy_scheme_structure;
        self.copy_scheme_structure = true;
        defer self.copy_scheme_structure = previous;
        self.effect_copies = .{};
        self.scheme_root_frame = self.scratch().frames.items.len;
        defer self.scheme_root_frame = null;
        const copy = try self.instantiateVarHelp(initial_var, true);
        if (self.effect_copies.start != null) self.effect_copies.end = @intCast(self.store.len());
        return copy;
    }

    /// The receiver and the constraint of one relation, copied together.
    pub const RelationCopy = struct {
        receiver_var: Var,
        constraint: StaticDispatchConstraint,
    };

    /// Copy a relation a scheme holds beside its root under this
    /// instantiator's `var_map`. Its receiver and its callable name the same
    /// variables, so every node of either from which a variable the copy
    /// replaces is reachable is copied, whatever its rank: a scheme's own
    /// relation is copied before its definition generalizes when a member of
    /// the same recursive group uses the definition at other types.
    ///
    /// `force_receiver_copy` copies the receiver's root even when the copy
    /// replaces nothing it reaches. The callable's root always is.
    pub fn instantiateRelation(
        self: *Self,
        receiver_var: Var,
        constraint: StaticDispatchConstraint,
        force_receiver_copy: bool,
    ) std.mem.Allocator.Error!RelationCopy {
        try self.computeCopyReachability(&.{ receiver_var, constraint.fn_var });
        self.reach_known_empty = false;
        const previous = self.copy_scheme_structure;
        self.copy_scheme_structure = true;
        defer self.copy_scheme_structure = previous;
        const receiver_copy = try self.instantiateVarHelp(receiver_var, force_receiver_copy);
        return .{
            .receiver_var = receiver_copy,
            .constraint = try self.instantiateStaticDispatchConstraint(constraint, true),
        };
    }

    /// Copy a requirement callable that an instantiation of a type scheme
    /// deferred (`deferred_callables`), continuing that instantiation: this
    /// instantiator's `var_map` holds what it copied, and the scheme's
    /// reachability is known to be empty.
    pub fn instantiateDeferredCallable(
        self: *Self,
        deferred: DeferredCallable,
    ) std.mem.Allocator.Error!Var {
        self.reach_known_empty = true;
        self.current_reach = .nested;
        const previous = self.copy_scheme_structure;
        self.copy_scheme_structure = true;
        defer self.copy_scheme_structure = previous;
        return self.instantiateVarHelp(deferred.source, deferred.force_root_copy);
    }

    /// Fill `Scratch.reach_state` for every node reachable from `roots`: true
    /// when a node the copy replaces is reachable from that node, which is a
    /// generalized variable or one `var_map` already gives another variable.
    /// The walk follows exactly the child edges the copy follows, stops at
    /// monomorphic flex and rigid leaves (shared, so their constraints are
    /// shared too) and at nodes in `var_map`, and records every edge by its
    /// child. Reachability then propagates from each replaced node to its
    /// parents along those edges with a worklist, which visits every node and
    /// edge at most once whatever the sharing or recursion in the graph.
    fn computeCopyReachability(self: *Self, roots: []const Var) std.mem.Allocator.Error!void {
        const machine = self.scratch();
        const reach_heads = machine.reachHeads(self.store.gpa);
        const reach_state = machine.reachState(self.store.gpa);
        machine.reach_edges.clearRetainingCapacity();
        reach_heads.clearRetainingCapacity();
        machine.reach_stack.clearRetainingCapacity();
        reach_state.clearRetainingCapacity();

        self.monomorphic_reach = false;
        for (roots) |root| try self.enterReachNode(self.store.resolveVarWord(root));

        while (machine.reach_stack.pop()) |parent| {
            const resolved = self.store.resolveVar(parent);
            switch (resolved.desc.content) {
                inline .flex, .rigid => |flex| {
                    if (resolved.desc.rank != .generalized) continue;
                    try self.visitReachConstraints(parent, flex.constraints);
                },
                .alias => |alias| {
                    var arg_span = alias.vars.nonempty;
                    arg_span.dropFirstElem();
                    var i: u32 = 0;
                    while (i < arg_span.count) : (i += 1) {
                        try self.visitReachChild(parent, self.store.vars.items[@backingInt(arg_span.start) + i]);
                    }
                    try self.visitReachChild(parent, self.store.getAliasBackingVar(alias));
                },
                .structure => |flat_type| switch (flat_type) {
                    .empty_record, .empty_tag_union => {},
                    .tuple => |tuple| try self.visitReachVars(parent, tuple.elems),
                    .nominal_type => |nominal| try self.visitReachVars(parent, TypesStore.getNominalArgsRange(nominal)),
                    .fn_pure, .fn_effectful, .fn_unbound => |func| {
                        try self.visitReachVars(parent, func.args);
                        try self.visitReachChild(parent, func.ret);
                        try self.visitReachVars(parent, func.effect_deps);
                    },
                    .record => |record| {
                        try self.visitReachFields(parent, record.fields);
                        try self.visitReachChild(parent, record.ext);
                    },
                    .tag_union => |tag_union| {
                        var i: u32 = 0;
                        while (i < tag_union.tags.count) : (i += 1) {
                            const tag = self.store.tags.get(@fromBackingInt(@intCast(@backingInt(tag_union.tags.start) + i)));
                            try self.visitReachVars(parent, tag.args);
                        }
                        try self.visitReachChild(parent, tag_union.ext);
                    },
                },
                .field_presence, .err => {},
            }
        }

        var seeds = reach_state.iterator();
        while (seeds.next()) |entry| {
            if (entry.value_ptr.*) try machine.reach_stack.append(self.store.gpa, entry.key_ptr.*);
        }
        while (machine.reach_stack.pop()) |child| {
            var next_edge: collections.OptionalU32 = .some(reach_heads.get(child) orelse continue);
            while (next_edge.get()) |edge_idx| {
                const edge = machine.reach_edges.items[edge_idx];
                const parent_state = reach_state.getPtr(edge.parent).?;
                if (!parent_state.*) {
                    parent_state.* = true;
                    try machine.reach_stack.append(self.store.gpa, edge.parent);
                }
                next_edge = edge.next;
            }
        }

        if (self.monomorphic_reach) return;
        var reached = reach_state.iterator();
        while (reached.next()) |entry| {
            if (!entry.value_ptr.*) continue;
            const resolved = self.store.resolveVar(entry.key_ptr.*);
            if (resolved.desc.rank == .generalized) continue;
            switch (resolved.desc.content) {
                .alias, .structure => {
                    self.monomorphic_reach = true;
                    break;
                },
                .flex, .rigid, .field_presence, .err => {},
            }
        }
    }

    fn visitReachVars(self: *Self, parent: Var, vars: Var.SafeList.Range) std.mem.Allocator.Error!void {
        var i: u32 = 0;
        while (i < vars.count) : (i += 1) {
            try self.visitReachChild(parent, self.store.vars.items[@backingInt(vars.start) + i]);
        }
    }

    fn visitReachFields(self: *Self, parent: Var, fields: RecordField.SafeMultiList.Range) std.mem.Allocator.Error!void {
        var i: u32 = 0;
        while (i < fields.count) : (i += 1) {
            const field = self.store.record_fields.get(@fromBackingInt(@intCast(@backingInt(fields.start) + i)));
            try self.visitReachChild(parent, field.presence.typeVar());
            if (field.presence.presenceVar()) |presence_var| {
                try self.visitReachChild(parent, presence_var);
            }
        }
    }

    fn visitReachConstraints(self: *Self, parent: Var, constraints: StaticDispatchConstraint.SafeList.Range) std.mem.Allocator.Error!void {
        var i: u32 = 0;
        while (i < constraints.len()) : (i += 1) {
            const constraint = self.store.static_dispatch_constraints.items()[@backingInt(constraints.start) + i];
            try self.visitReachChild(parent, constraint.fn_var);
            if (constraint.openRowValue()) |value| try self.visitReachChild(parent, value);
            if (constraint.interpolationIdx() != .none) {
                const metadata = self.store.getInterpolationMetadata(constraint.interpolationIdx());
                var part_idx: u32 = 0;
                while (part_idx < metadata.interpolated_parts.len()) : (part_idx += 1) {
                    try self.visitReachChild(parent, self.store.getInterpolationPartAt(metadata.interpolated_parts, part_idx).var_);
                }
                try self.visitReachChild(parent, metadata.item_var);
            }
        }
    }

    /// Record the edge to `child` and schedule the child's own children once.
    fn visitReachChild(self: *Self, parent: Var, child: Var) std.mem.Allocator.Error!void {
        const machine = self.scratch();
        const resolved = self.store.resolveVarWord(child);
        const edge_idx: u32 = @intCast(machine.reach_edges.items.len);
        const head = try machine.reach_heads.?.getOrPut(resolved.var_);
        try machine.reach_edges.append(self.store.gpa, .{
            .parent = parent,
            .next = if (head.found_existing) .some(head.value_ptr.*) else .none,
        });
        head.value_ptr.* = edge_idx;
        try self.enterReachNode(resolved);
    }

    /// Give a node its own state on its first visit, and schedule its children
    /// unless the copy never enters it.
    fn enterReachNode(self: *Self, resolved: TypesStore.ResolvedVarWord) std.mem.Allocator.Error!void {
        const machine = self.scratch();
        const entry = try machine.reach_state.?.getOrPut(resolved.var_);
        if (entry.found_existing) return;
        if (self.var_map.count() > 0) {
            if (self.var_map.get(resolved.var_)) |copy| {
                entry.value_ptr.* = copy != resolved.var_;
                self.monomorphic_reach = true;
                return;
            }
        }
        entry.value_ptr.* = schemeCopiesNode(resolved.word);
        try machine.reach_stack.append(self.store.gpa, resolved.var_);
    }

    /// Whether every instantiation of a scheme copies this node itself: a
    /// generalized variable.
    fn schemeCopiesNode(word: types_mod.Descriptor.Word) bool {
        return word.rank == .generalized;
    }

    /// Resolve shared declaration binders before copying. Every semantic
    /// occurrence contributes; argument storage is not another occurrence.
    fn collectMarkerChoices(self: *Self, root: Var, choices: *std.AutoHashMapUnmanaged(Var, bool)) std.mem.Allocator.Error!bool {
        const marker_ident = self.polarity_var_ident orelse return true;
        const Item = MarkerItem;
        const allocator = self.store.gpa;
        const buffers = self.scratch();
        var pending = buffers.marker_pending;
        buffers.marker_pending = .empty;
        defer {
            pending.clearRetainingCapacity();
            buffers.marker_pending.deinit(allocator);
            buffers.marker_pending = pending;
        }
        var binders = buffers.marker_binders;
        buffers.marker_binders = .empty;
        defer {
            binders.clearRetainingCapacity();
            buffers.marker_binders.deinit(allocator);
            buffers.marker_binders = binders;
        }
        var visited = buffers.markerVisited(allocator).acquire();
        defer buffers.markerVisited(allocator).release(&visited);
        // Which sides each marker's occurrences stand on. For
        // `.preserve_one_sided` the sides are the two polarities; otherwise
        // `first` is an occurrence that permits opening and `second` one
        // that does not.
        const Sides = struct { first: bool = false, second: bool = false };
        var sides: std.AutoHashMapUnmanaged(Var, Sides) = .empty;
        defer sides.deinit(allocator);
        try pending.append(allocator, .{ .var_ = root, .polarity = self.current_polarity, .reach = self.current_reach });
        while (pending.pop()) |item| {
            const resolved = self.store.resolveVar(item.var_);
            const visit_bit: u8 = @as(u8, 1) << (@as(u3, @backingInt(item.polarity)) * 4 + @as(u3, @backingInt(item.reach)));
            const visit = try visited.getOrPut(resolved.var_);
            if (!visit.found_existing) visit.value_ptr.* = 0;
            if (visit.value_ptr.* & visit_bit != 0) continue;
            visit.value_ptr.* |= visit_bit;
            switch (resolved.desc.content) {
                .rigid => |rigid| if (rigid.name.eql(marker_ident)) {
                    const entry = try sides.getOrPut(allocator, resolved.var_);
                    if (!entry.found_existing) entry.value_ptr.* = .{};
                    const first = switch (self.polarity_var_behavior) {
                        .preserve_one_sided => item.polarity == .pos,
                        .resolve_by_polarity, .defer_open => item.polarity == .pos and (self.polarity_var_behavior != .defer_open or item.reach != .nested),
                        .close, .preserve => unreachable, // instantiateVarHelp calls collectMarkerChoices only for the per-occurrence behaviors
                    };
                    if (first) entry.value_ptr.first = true else entry.value_ptr.second = true;
                } else {
                    try self.pushConstraintChoiceItems(Item, &pending, rigid.constraints, item.polarity);
                },
                // The copy walk descends into static-dispatch constraints
                // (`stepFlexLike`), so the markers of their signatures are
                // occurrences too.
                .flex => |flex| try self.pushConstraintChoiceItems(Item, &pending, flex.constraints, item.polarity),
                .alias => |alias| {
                    try binders.appendSlice(allocator, self.store.sliceAliasHiddenArgs(alias));
                    try pending.append(allocator, .{ .var_ = self.store.getAliasBackingVar(alias), .polarity = item.polarity, .reach = item.reach });
                    for (self.store.sliceAliasArgs(alias), 0..) |arg, index| {
                        // A phantom actual is retained in source argument
                        // storage, with inherited polarity and no adapter reach.
                        const unused = if (self.alias_argument_unused) |provider| (try provider.resolve(provider.context, alias, @intCast(index))) orelse return false else blk: {
                            // Raw compiler aliases without a source declaration
                            // retain their arguments as abstract bookkeeping.
                            std.debug.assert(alias.source_decl.toOptional() == null);
                            break :blk true;
                        };
                        if (unused) try pending.append(allocator, .{ .var_ = arg, .polarity = item.polarity, .reach = .nested });
                    }
                },
                .structure => |flat| switch (flat) {
                    .fn_pure, .fn_effectful, .fn_unbound => |func| {
                        for (self.store.sliceVars(func.args)) |arg| try pending.append(allocator, .{ .var_ = arg, .polarity = item.polarity.flip(), .reach = .nested });
                        try pending.append(allocator, .{ .var_ = func.ret, .polarity = item.polarity, .reach = base.annotation_positions.functionReturnReach(item.reach) });
                        for (self.store.sliceVars(func.effect_deps)) |dep| try pending.append(allocator, .{ .var_ = dep, .polarity = item.polarity, .reach = .nested });
                    },
                    .nominal_type => |nominal| for (self.store.sliceNominalArgs(nominal), 0..) |arg, index| {
                        const position: NominalArgumentPosition = if (self.nominal_argument_position) |provider| (try provider.resolve(provider.context, nominal, @intCast(index), item.polarity)) orelse return false else blk: {
                            // A source declaration requires the checker's exact
                            // placement provider; primitives have no body.
                            std.debug.assert(nominal.sourceDeclOptional() == null);
                            break :blk .{ .at = item.polarity };
                        };
                        switch (position) {
                            .at => |polarity| try pending.append(allocator, .{ .var_ = arg, .polarity = polarity, .reach = .nested }),
                            // Visiting the argument at both polarities makes
                            // every marker in it stand on both sides.
                            .both => for ([_]Polarity{ .pos, .neg }) |polarity| {
                                try pending.append(allocator, .{ .var_ = arg, .polarity = polarity, .reach = .nested });
                            },
                        }
                    },
                    .tuple => |tuple| for (self.store.sliceVars(tuple.elems)) |arg| {
                        try pending.append(allocator, .{ .var_ = arg, .polarity = item.polarity, .reach = .nested });
                    },
                    .record => |record| {
                        for (0..record.fields.count) |index| {
                            const presence = self.store.getRecordFieldAt(record.fields, @intCast(index)).presence;
                            try pending.append(allocator, .{ .var_ = presence.typeVar(), .polarity = item.polarity, .reach = .nested });
                            if (presence.presenceVar()) |presence_var| try pending.append(allocator, .{ .var_ = presence_var, .polarity = item.polarity, .reach = .nested });
                        }
                        try pending.append(allocator, .{ .var_ = record.ext, .polarity = item.polarity, .reach = .nested });
                    },
                    .tag_union => |union_| {
                        for (0..union_.tags.count) |index| {
                            const tag = self.store.getTagAt(union_.tags, @intCast(index));
                            for (self.store.sliceVars(tag.args)) |arg| try pending.append(allocator, .{ .var_ = arg, .polarity = item.polarity, .reach = .nested });
                        }
                        try pending.append(allocator, .{ .var_ = union_.ext, .polarity = item.polarity, .reach = item.reach });
                    },
                    .empty_record, .empty_tag_union => {},
                },
                .field_presence, .err => {},
            }
        }
        var marker_sides = sides.iterator();
        while (marker_sides.next()) |entry| {
            const seen = entry.value_ptr.*;
            try choices.put(allocator, entry.key_ptr.*, switch (self.polarity_var_behavior) {
                .preserve_one_sided => !(seen.first and seen.second),
                .resolve_by_polarity, .defer_open => seen.first and !seen.second,
                .close, .preserve => unreachable, // instantiateVarHelp calls collectMarkerChoices only for the per-occurrence behaviors
            });
        }
        // Checked only in safe builds: in an unchecked build the assertion
        // would let the optimizer assume the lookup succeeds and read the
        // map's storage even when no choice was ever recorded.
        if (std.debug.runtime_safety) {
            for (binders.items) |binder| {
                const resolved = self.store.resolveVar(binder);
                if (resolved.desc.content == .rigid and resolved.desc.content.rigid.name.eql(marker_ident)) std.debug.assert(choices.contains(resolved.var_));
            }
        }
        return true;
    }

    /// Schedule the vars of static-dispatch constraints for
    /// `collectMarkerChoices`, at the polarity and reach `stepFlexLike` copies
    /// them with.
    fn pushConstraintChoiceItems(self: *Self, comptime Item: type, pending: *std.ArrayList(Item), constraints: StaticDispatchConstraint.SafeList.Range, polarity: Polarity) std.mem.Allocator.Error!void {
        const allocator = self.store.gpa;
        var i: u32 = 0;
        while (i < constraints.len()) : (i += 1) {
            const constraint = self.store.static_dispatch_constraints.items()[@backingInt(constraints.start) + i];
            // A method signature is its own annotation root, generated at the
            // output polarity whatever position its dispatcher occupies.
            try pending.append(allocator, .{ .var_ = constraint.fn_var, .polarity = .pos, .reach = .nested });
            if (constraint.openRowValue()) |value| try pending.append(allocator, .{ .var_ = value, .polarity = polarity, .reach = .nested });
            if (constraint.interpolationIdx() != .none) {
                const metadata = self.store.getInterpolationMetadata(constraint.interpolationIdx());
                var part_idx: u32 = 0;
                while (part_idx < metadata.interpolated_parts.len()) : (part_idx += 1) {
                    try pending.append(allocator, .{ .var_ = self.store.getInterpolationPartAt(metadata.interpolated_parts, part_idx).var_, .polarity = polarity, .reach = .nested });
                }
                try pending.append(allocator, .{ .var_ = metadata.item_var, .polarity = polarity, .reach = .nested });
            }
        }
    }

    /// A recorded pre-walk outcome stands for a walk this instantiation does
    /// not run, so it must be exactly what that walk would decide: checked
    /// against the walk itself in builds with runtime safety. `known` is
    /// null for a recorded rejection, and otherwise the recorded choices.
    fn debugAssertKnownMarkerChoices(self: *Self, root: Var, known: ?*const std.AutoHashMapUnmanaged(Var, bool)) std.mem.Allocator.Error!void {
        if (!std.debug.runtime_safety) return;
        var walked: std.AutoHashMapUnmanaged(Var, bool) = .empty;
        defer walked.deinit(self.store.gpa);
        const accepted = try self.collectMarkerChoices(root, &walked);
        const choices = known orelse {
            if (accepted) base.invariant("a recorded marker pre-walk rejected a root whose walk accepts it", .{});
            return;
        };
        if (!accepted) base.invariant("a recorded marker pre-walk accepted a root whose walk rejects it", .{});
        if (walked.count() != choices.count()) base.invariant("a recorded marker pre-walk has {d} marker choices, the walk {d}", .{ choices.count(), walked.count() });
        var entries = choices.iterator();
        while (entries.next()) |entry| {
            const chosen = walked.get(entry.key_ptr.*) orelse base.invariant("a recorded marker pre-walk names a marker the walk does not reach", .{});
            if (chosen != entry.value_ptr.*) base.invariant("a recorded marker pre-walk chose differently from the walk", .{});
        }
    }

    fn instantiateVarHelp(
        self: *Self,
        initial_var: Var,
        force_root_copy: bool,
    ) std.mem.Allocator.Error!Var {
        var marker_choices: std.AutoHashMapUnmanaged(Var, bool) = .empty;
        defer marker_choices.deinit(self.store.gpa);
        const previous_choices = self.marker_choices;
        self.marker_choices = &marker_choices;
        defer self.marker_choices = previous_choices;
        switch (self.polarity_var_behavior) {
            .resolve_by_polarity, .preserve_one_sided, .defer_open => {
                const memo = self.marker_choices_memo;
                self.marker_choices_memo = null;
                const known = if (memo) |entry| entry.known else null;
                const accepted = if (known) |outcome| accepted: {
                    switch (outcome) {
                        .rejected => {
                            try self.debugAssertKnownMarkerChoices(initial_var, null);
                            break :accepted false;
                        },
                        .chosen => |choices| {
                            // The recorded slice is read before the debug
                            // walk, whose placement providers may record
                            // other outcomes and move it.
                            try marker_choices.ensureTotalCapacity(self.store.gpa, @intCast(choices.len));
                            for (choices) |choice| marker_choices.putAssumeCapacityNoClobber(choice.marker, choice.chosen);
                            try self.debugAssertKnownMarkerChoices(initial_var, &marker_choices);
                            break :accepted true;
                        },
                    }
                } else accepted: {
                    const walked = try self.collectMarkerChoices(initial_var, &marker_choices);
                    if (memo) |entry| {
                        entry.walked = true;
                        entry.rejected = !walked;
                        if (walked) {
                            const sink = entry.sink;
                            try sink.ensureUnusedCapacity(self.store.gpa, marker_choices.count());
                            entry.start = @intCast(sink.items.len);
                            entry.len = marker_choices.count();
                            var entries = marker_choices.iterator();
                            while (entries.next()) |choice| sink.appendAssumeCapacity(.{ .marker = choice.key_ptr.*, .chosen = choice.value_ptr.* });
                        }
                    }
                    break :accepted walked;
                };
                if (!accepted) {
                    const rejected = try self.store.freshFromContentWithRank(.err, self.current_rank);
                    try self.var_map.put(self.store.resolveVar(initial_var).var_, rejected);
                    return rejected;
                }
            },
            .close, .preserve => {},
        }
        // An instantiation's root belongs to the use that asked for it, which
        // may reject or poison it. A frozen class admits neither, so the use
        // gets an occurrence of its own.
        if (!force_root_copy and !self.copy_frozen and self.opened_closed_exts == null) {
            const root = self.store.resolveVarWord(initial_var);
            if (root.word.flags().frozen and !self.var_map.contains(root.var_)) {
                const occurrence = try self.store.freshFrozenOccurrence(root.var_);
                try self.var_map.put(root.var_, occurrence);
                self.shared_any = true;
                return occurrence;
            }
        }
        const machine = self.scratch();
        const frames_base = machine.frames.items.len;
        const values_base = machine.value_stack.items.len;
        // A completed walk drains every buffer back to its entry length:
        // frames as each one finishes, the value stack as each frame consumes
        // its children, and every pending run as the step that collected it
        // appends the run to the store. An allocation failure mid-copy can
        // leave entries behind on buffers the `TypesStore` keeps for the next
        // instantiation, so unwind them here and preserve `Scratch`'s
        // entry-length invariant on both exit paths.
        const tags_base = machine.pending_tags.items.len;
        const fields_base = machine.pending_fields.items.len;
        const parts_base = machine.pending_parts.items.len;
        errdefer {
            machine.frames.items.len = frames_base;
            machine.value_stack.items.len = values_base;
            machine.pending_tags.items.len = tags_base;
            machine.pending_fields.items.len = fields_base;
            machine.pending_parts.items.len = parts_base;
        }

        if (!try self.requestVar(initial_var, force_root_copy)) {
            while (machine.frames.items.len > frames_base) {
                const top = &machine.frames.items[machine.frames.items.len - 1];
                // A step either suspends after pushing exactly one child
                // frame (having already written its own resume state), or
                // finishes without pushing anything—so popping on finish
                // always removes the frame the step ran for.
                const finished = switch (top.*) {
                    .flex_like => |*frame| try self.stepFlexLike(frame),
                    .alias => |*frame| try self.stepAlias(frame),
                    .tuple => |*frame| try self.stepTuple(frame),
                    .nominal => |*frame| try self.stepNominal(frame),
                    .func => |*frame| try self.stepFunc(frame),
                    .record => |*frame| try self.stepRecord(frame),
                    .tag_union => |*frame| try self.stepTagUnion(frame),
                };
                if (finished) {
                    machine.frames.items.len -= 1;
                }
            }
        }

        std.debug.assert(machine.value_stack.items.len == values_base + 1);
        return machine.value_stack.pop().?;
    }

    /// Request the copy of a record's or tag union's row `ext`, which is
    /// `kept_row_tail` itself when it is that variable.
    fn requestRowExt(self: *Self, ext: Var) std.mem.Allocator.Error!bool {
        if (self.kept_row_tail) |row| {
            if (self.store.sameVariable(ext, row)) {
                try self.scratch().value_stack.append(self.store.gpa, row);
                return true;
            }
        }
        return self.requestVar(ext, false);
    }

    /// Copy the head of one var: resolve it, reuse an existing substitution,
    /// share it when rank says so, and otherwise mint + register the
    /// placeholder and either fill it immediately (contents with no children)
    /// or push the frame that will fill it. Returns true when the result var
    /// is already on the value stack; false when a frame was pushed.
    fn requestVar(
        self: *Self,
        initial_var: Var,
        force_root_copy: bool,
    ) std.mem.Allocator.Error!bool {
        const machine = self.scratch();
        const resolved = self.store.resolveVarWord(initial_var);
        const resolved_var = resolved.var_;
        const desc_idx = resolved.desc_idx;

        // The root and its explicit scheme requirements use one substitution.
        // An established copy takes precedence over ordinary rank-based sharing.
        if (self.var_map.count() > 0) {
            if (self.var_map.get(resolved_var)) |fresh_var| {
                try machine.value_stack.append(self.store.gpa, fresh_var);
                return true;
            }
        }

        // Every copy of a frozen class would be the same ground type, and no
        // write reaches it through another occurrence, so the class itself
        // stands for the copy whatever the copy's rank behavior, named by its
        // anchor. A copy that opens closed rows is not the same type, and
        // neither is one the caller is about to mark (`copy_frozen`).
        if (!force_root_copy and !self.copy_frozen and resolved.word.flags().frozen and self.opened_closed_exts == null) {
            self.shared_any = true;
            try machine.value_stack.append(self.store.gpa, resolved_var);
            return true;
        }

        // Ordinary instantiation shares every non-generalized var. A binding
        // explicitly classified as a scheme instead copies the non-generalized
        // structural nodes from which a generalized leaf is reachable, so
        // generalized leaves at arbitrary depth remain reachable while every
        // monomorphic node and leaf keeps its identity. A polarity marker is
        // never shared: it stands for "decided by this instantiation" whatever
        // its rank (a where-method signature is instantiated per body use
        // before the enclosing scheme generalizes).
        const is_polarity_marker = self.polarity_var_ident != null and
            resolved.word.kind == .rigid and
            self.store.rigidAt(desc_idx).name.eql(self.polarity_var_ident.?);
        const is_leaf = switch (resolved.word.kind) {
            .alias, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .tag_union, .empty_tag_union => false,
            .flex, .rigid, .field_presence, .err => true,
        };
        if (!force_root_copy and self.share_leaves and is_leaf and !is_polarity_marker) {
            self.shared_any = true;
            try machine.value_stack.append(self.store.gpa, resolved_var);
            return true;
        }
        const copies_frozen = self.copy_frozen and resolved.word.flags().frozen;
        if (!force_root_copy and !copies_frozen and self.rank_behavior == .respect_rank and resolved.word.rank != .generalized) {
            const copy_structure = self.copy_scheme_structure and !is_leaf and
                !self.reach_known_empty and (machine.reach_state.?.get(resolved_var) orelse false);
            if (!copy_structure and !is_polarity_marker) {
                self.shared_any = true;
                try machine.value_stack.append(self.store.gpa, resolved_var);
                return true;
            }
        }

        var flags = resolved.word.flags().copied();
        flags.annotation_tag_ext = self.preserve_annotation_tag_ext and resolved.word.flags().annotation_tag_ext;
        // A copy of an uncommitted record tail absorbs optional fields only
        // (design.md "Uncommitted Record Tails").
        if (flags.uncommitted_record_tail) flags.uncommitted_copy = true;
        switch (resolved.word.kind) {
            .rigid => {
                const rigid = self.store.rigidAt(desc_idx);
                // Polarity vars (the deferred open-vs-closed tag union
                // extensions of alias declaration bodies) are resolved before
                // any rigid behavior applies: they are compiler-internal and
                // must never be substituted, flexed, or kept rigid by the
                // caller's rigid policy.
                if (self.polarity_var_ident) |polarity_ident| {
                    if (rigid.name.eql(polarity_ident)) {
                        // Only the behaviors that decide per occurrence read a
                        // choice; `instantiateVarHelp` made one, via
                        // `collectMarkerChoices`, for every marker the copy
                        // can reach. `.close` and `.preserve` decide
                        // independently of position.
                        const chosen = switch (self.polarity_var_behavior) {
                            .close, .preserve => false,
                            .resolve_by_polarity, .preserve_one_sided, .defer_open => self.marker_choices.?.get(resolved_var) orelse
                                base.invariant("compiler invariant violated: polarity marker reached by instantiation has no marker choice", .{}),
                        };
                        const opened = self.polarity_var_behavior == .resolve_by_polarity and chosen;
                        const marker_content: Content = switch (self.polarity_var_behavior) {
                            .close => .{ .structure = .empty_tag_union },
                            .preserve => .{ .rigid = Rigid.init(rigid.name) },
                            .preserve_one_sided => if (chosen)
                                .{ .rigid = Rigid.init(rigid.name) }
                            else
                                .{ .structure = .empty_tag_union },
                            .resolve_by_polarity => if (chosen) .{ .flex = Flex.init() } else .{ .structure = .empty_tag_union },
                            .defer_open => if (chosen and self.current_reach != .nested)
                                .{ .rigid = Rigid.init(rigid.name) }
                            else
                                .{ .structure = .empty_tag_union },
                        };
                        const marker_var = try self.store.freshFromContentWithRank(marker_content, self.current_rank);
                        if (marker_content == .rigid) {
                            if (self.preserved_marker_exts) |sink| try sink.append(self.store.gpa, marker_var);
                        }
                        if (opened) {
                            if (self.opened_marker_exts) |sink| try sink.append(self.store.gpa, .{ .ext = marker_var });
                        }
                        try self.var_map.put(resolved_var, marker_var);
                        try machine.value_stack.append(self.store.gpa, marker_var);
                        return true;
                    }
                }

                // If this var is rigid, then create a new var depending on the
                // provided behavior
                const fresh_type: enum { flex, rigid } = blk: {
                    switch (self.rigid_behavior) {
                        .fresh_rigid => {
                            break :blk .rigid;
                        },
                        .fresh_flex => {
                            break :blk .flex;
                        },
                        .substitute_rigids => |rigid_subs| {
                            // An anonymous open extension (`..`, written or
                            // implicit) is never a declaration parameter, so
                            // it is never in the substitution map: copy it as
                            // a fresh rigid, like `.substitute_rigids_fresh`.
                            if (self.anonymous_ext_ident) |ext_ident| {
                                if (rigid.name.eql(ext_ident)) break :blk .rigid;
                            }

                            // If this is a var that we're substituting, then we
                            // we just return it.

                            const existing_var = inner_blk: {
                                if (rigid_subs.get(rigid.name)) |existing_flex| {
                                    break :inner_blk existing_flex;
                                } else {
                                    std.debug.assert(false);
                                    break :inner_blk try self.store.freshFromContentWithRank(
                                        .err,
                                        self.current_rank,
                                    );
                                }
                            };

                            // Remember this substitution for recursive references
                            try self.var_map.put(resolved_var, existing_var);

                            try machine.value_stack.append(self.store.gpa, existing_var);
                            return true;
                        },
                        .substitute_rigids_fresh => |rigid_subs| {
                            if (rigidSub(rigid_subs, rigid.name)) |existing_var| {
                                try self.var_map.put(resolved_var, existing_var);
                                try machine.value_stack.append(self.store.gpa, existing_var);
                                return true;
                            }
                            break :blk .rigid;
                        },
                        .substitute_rigids_flex => |rigid_subs| {
                            if (rigidSub(rigid_subs, rigid.name)) |existing_var| {
                                try self.var_map.put(resolved_var, existing_var);
                                try machine.value_stack.append(self.store.gpa, existing_var);
                                return true;
                            }
                            break :blk .flex;
                        },
                    }
                };

                if (self.purpose == .expected_shape or rigid.constraints.len() == 0) {
                    const fresh_content = switch (fresh_type) {
                        .flex => Content{ .flex = Flex{ .name = rigid.name, .constraints = StaticDispatchConstraint.SafeList.Range.empty() } },
                        .rigid => Content{ .rigid = Rigid{ .name = rigid.name, .constraints = StaticDispatchConstraint.SafeList.Range.empty() } },
                    };
                    return self.pushLeafCopy(resolved_var, fresh_content, flags);
                }

                // Remember this substitution for recursive references
                // IMPORTANT: This has to be registered _before_ any child copy runs
                const fresh_var = try self.store.freshFromContentWithRank(.{ .flex = Flex.init() }, self.current_rank);
                try self.var_map.put(resolved_var, fresh_var);

                try machine.frames.append(self.store.gpa, .{ .flex_like = .{
                    .common = .{
                        .fresh_var = fresh_var,
                        .flags = flags,
                    },
                    .result = switch (fresh_type) {
                        .flex => .flex,
                        .rigid => .rigid,
                    },
                    .name = rigid.name,
                    .cons_start = @backingInt(rigid.constraints.start),
                    .cons_len = @intCast(rigid.constraints.len()),
                    .fresh_start = try self.appendConstraintRunCopy(rigid.constraints),
                } });
                return false;
            },
            .flex => {
                const flex = self.store.flexAt(desc_idx);
                if (self.close_bounded_row_exts and resolved.word.flags().bounded_row_ext) {
                    return self.pushLeafCopy(resolved_var, .{ .structure = .empty_tag_union }, flags.forKind(.empty_tag_union));
                }
                if (self.purpose == .expected_shape or flex.constraints.len() == 0) {
                    const fresh_content = Content{ .flex = Flex{ .name = flex.name, .constraints = StaticDispatchConstraint.SafeList.Range.empty() } };
                    return self.pushLeafCopy(resolved_var, fresh_content, flags);
                }

                // Remember this substitution for recursive references
                // IMPORTANT: This has to be registered _before_ any child copy runs
                const fresh_var = try self.store.fresh();
                try self.var_map.put(resolved_var, fresh_var);

                try machine.frames.append(self.store.gpa, .{ .flex_like = .{
                    .common = .{
                        .fresh_var = fresh_var,
                        .flags = flags,
                    },
                    .result = .flex,
                    .name = flex.name,
                    .cons_start = @backingInt(flex.constraints.start),
                    .cons_len = @intCast(flex.constraints.len()),
                    .fresh_start = try self.appendConstraintRunCopy(flex.constraints),
                } });
                return false;
            },
            .alias => {
                const alias = self.store.aliasAt(desc_idx);
                const fresh_var = try self.store.fresh();
                try self.var_map.put(resolved_var, fresh_var);

                var arg_span = alias.vars.nonempty;
                arg_span.dropFirstElem();
                try machine.frames.append(self.store.gpa, .{ .alias = .{
                    .common = .{
                        .fresh_var = fresh_var,
                        .flags = flags,
                    },
                    .alias = alias,
                    .identity_row = self.store.aliasIdentityRowAt(desc_idx),
                    .args_start = @backingInt(arg_span.start),
                    .args_count = arg_span.count,
                    .vars_base = @intCast(machine.value_stack.items.len),
                    .saved_reach = self.current_reach,
                } });
                return false;
            },
            .field_presence => {
                const field_presence = self.store.fieldPresenceAt(desc_idx);
                // A resolved presence fact carries no inner variables. It is
                // still copied to a fresh var so an instantiated field-kind
                // axis has the same identity semantics as every other axis.
                return self.pushLeafCopy(resolved_var, .{ .field_presence = field_presence }, flags);
            },
            .empty_record => return self.pushLeafCopy(resolved_var, Content{ .structure = FlatType.empty_record }, flags),
            .empty_tag_union => {
                const copied = try self.pushLeafCopy(resolved_var, Content{ .structure = FlatType.empty_tag_union }, flags);
                // A copy of a tail a match closed carries that closing.
                if (flags.uncommitted_tag_tail) try self.store.carryTagTailClosing(resolved_var, self.scratch().value_stack.getLast());
                // A copy of an unlisted-tags tail is one too, whose
                // declaration no relation has named yet.
                if (resolved.word.unlistedTagsTail()) try self.store.markUnlistedTagsTail(self.scratch().value_stack.getLast());
                return copied;
            },
            .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .tag_union => {
                const fresh_var = try self.store.fresh();
                try self.var_map.put(resolved_var, fresh_var);

                switch (resolved.word.kind) {
                    .flex, .rigid, .alias, .field_presence, .err, .empty_record, .empty_tag_union => unreachable, // the outer switch takes these kinds
                    .tuple => {
                        const tuple = self.store.tupleAt(desc_idx);
                        try machine.frames.append(self.store.gpa, .{ .tuple = .{
                            .common = .{
                                .fresh_var = fresh_var,
                                .flags = flags,
                            },
                            .elems_start = @backingInt(tuple.elems.start),
                            .elems_count = tuple.elems.count,
                            .vars_base = @intCast(machine.value_stack.items.len),
                        } });
                        return false;
                    },
                    .nominal_type => {
                        const nominal = self.store.nominalAt(desc_idx);
                        // A nominal application instantiates its actual args
                        // only. The declaration's backing template is never
                        // touched here; it is instantiated exclusively by
                        // `instantiateNominalBacking` at the explicit opening
                        // operations.
                        const arg_span = TypesStore.getNominalArgsRange(nominal);
                        try machine.frames.append(self.store.gpa, .{ .nominal = .{
                            .common = .{
                                .fresh_var = fresh_var,
                                .flags = flags,
                            },
                            .nominal = nominal,
                            .identity_row = self.store.nominalIdentityRowAt(desc_idx),
                            .args_start = @backingInt(arg_span.start),
                            .args_count = arg_span.count,
                            .vars_base = @intCast(machine.value_stack.items.len),
                            .saved_reach = self.current_reach,
                            .saved_polarity = self.current_polarity,
                        } });
                        return false;
                    },
                    .fn_pure => {
                        const func = self.store.funcAt(desc_idx);
                        try machine.frames.append(self.store.gpa, .{ .func = .{
                            .common = .{
                                .fresh_var = fresh_var,
                                .flags = flags,
                            },
                            .func = func,
                            .kind = .pure,
                            .vars_base = @intCast(machine.value_stack.items.len),
                            .saved_polarity = self.current_polarity,
                            .saved_reach = self.current_reach,
                        } });
                        return false;
                    },
                    .fn_effectful => {
                        const func = self.store.funcAt(desc_idx);
                        try machine.frames.append(self.store.gpa, .{ .func = .{
                            .common = .{
                                .fresh_var = fresh_var,
                                .flags = flags,
                            },
                            .func = func,
                            .kind = .effectful,
                            .vars_base = @intCast(machine.value_stack.items.len),
                            .saved_polarity = self.current_polarity,
                            .saved_reach = self.current_reach,
                        } });
                        return false;
                    },
                    .fn_unbound => {
                        const func = self.store.funcAt(desc_idx);
                        try machine.frames.append(self.store.gpa, .{ .func = .{
                            .common = .{
                                .fresh_var = fresh_var,
                                .flags = flags,
                            },
                            .func = func,
                            .kind = .unbound,
                            .vars_base = @intCast(machine.value_stack.items.len),
                            .saved_polarity = self.current_polarity,
                            .saved_reach = self.current_reach,
                        } });
                        return false;
                    },
                    .record => {
                        const record = self.store.recordAt(desc_idx);
                        try machine.frames.append(self.store.gpa, .{ .record = .{
                            .common = .{
                                .fresh_var = fresh_var,
                                .flags = flags,
                            },
                            .source_fields = record.fields,
                            .ext = record.ext,
                            .vars_base = @intCast(machine.value_stack.items.len),
                        } });
                        return false;
                    },
                    .tag_union => {
                        const tag_union = self.store.tagUnionAt(desc_idx);
                        try machine.frames.append(self.store.gpa, .{ .tag_union = .{
                            .common = .{
                                .fresh_var = fresh_var,
                                .flags = flags,
                            },
                            .source_tags = tag_union.tags,
                            .ext = tag_union.ext,
                            .vars_base = @intCast(machine.value_stack.items.len),
                            .tags_base = @intCast(machine.pending_tags.items.len),
                            .saved_reach = self.current_reach,
                        } });
                        return false;
                    },
                }
            },
            .err => return self.pushLeafCopy(resolved_var, Content.err, flags),
        }
    }

    /// Copy a var whose content has no children: its copy is complete when
    /// it is created, so it is created with that content.
    fn pushLeafCopy(
        self: *Self,
        resolved_var: Var,
        content: Content,
        flags: types_mod.DescriptorFlags,
    ) std.mem.Allocator.Error!bool {
        const fresh_var = try self.store.register(.{
            .content = content,
            .rank = self.current_rank,
            .flags = flags,
        });
        try self.var_map.put(resolved_var, fresh_var);
        try self.scratch().value_stack.append(self.store.gpa, fresh_var);
        return true;
    }

    /// Update the placeholder fresh var with its real content.
    inline fn fillPlaceholder(
        self: *Self,
        fresh_var: Var,
        content: Content,
        flags: types_mod.DescriptorFlags,
    ) std.mem.Allocator.Error!void {
        try self.store.fillFreshPlaceholder(fresh_var, .{
            .content = content,
            .rank = self.current_rank,
            .flags = flags,
        });
    }

    /// Fill `common`'s placeholder and publish it as this frame's result.
    inline fn finishFrame(
        self: *Self,
        common: FillCommon,
        content: Content,
    ) std.mem.Allocator.Error!void {
        try self.fillPlaceholder(common.fresh_var, content, common.flags);
        try self.scratch().value_stack.append(self.store.gpa, common.fresh_var);
    }

    /// `finishFrame` for a copied nominal type or alias, whose identity is
    /// row `identity` of the store, the row its source names.
    inline fn finishFrameWithIdentity(
        self: *Self,
        common: FillCommon,
        content: Content,
        identity: u32,
    ) std.mem.Allocator.Error!void {
        try self.store.fillFreshPlaceholderWithIdentity(common.fresh_var, .{
            .content = content,
            .rank = self.current_rank,
            .flags = common.flags,
        }, identity);
        try self.scratch().value_stack.append(self.store.gpa, common.fresh_var);
    }

    // IMPORTANT for every step function below: source runs (vars, record
    // fields, tags, constraints, interpolation parts) must be re-fetched by
    // raw index on each visit, never held as slices. Child copies append to
    // the same backing arrays, which may reallocate and invalidate any held
    // slice. Source entries are append-only, so index-based re-fetching
    // always sees the original values.

    /// Append a copy of the constraint run `source` for a flex-like frame to
    /// rewrite in place, returning its raw base index.
    fn appendConstraintRunCopy(self: *Self, source: StaticDispatchConstraint.SafeList.Range) std.mem.Allocator.Error!u32 {
        const constraints = &self.store.static_dispatch_constraints;
        const fresh_start = std.math.cast(u32, constraints.items().len) orelse return error.OutOfMemory;
        try constraints.ensureUnusedCapacity(self.store.gpa, source.count);
        // The source run lives in the same list, so it is sliced only once
        // the list can no longer move.
        const source_start: usize = @backingInt(source.start);
        _ = constraints.appendSliceAssumeCapacity(constraints.items()[source_start..][0..source.count]);
        return fresh_start;
    }

    /// The fresh copy of the frame's current constraint. Re-fetched on every
    /// use, since child copies append to the same list.
    fn freshConstraint(self: *Self, frame: *const FlexLikeFrame) *StaticDispatchConstraint {
        return &self.store.static_dispatch_constraints.items()[frame.fresh_start + frame.cons_idx];
    }

    /// Whether `var_` resolves to a type constructor rather than a leaf.
    ///
    /// A copied requirement is a new obligation of the copied receiver, and
    /// dispatch resolves each obligation at its own callable. So a structural
    /// callable root is always copied, even when nothing below it is
    /// generalized (`d.config : {} -> Str`); its children follow ordinary
    /// sharing. A leaf callable that is not generalized is a variable of an
    /// enclosing scope, which every copy must keep naming.
    fn isStructuralVar(self: *const Self, var_: Var) bool {
        return switch (self.store.resolveVarWord(var_).word.kind) {
            .alias, .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record, .tag_union, .empty_tag_union => true,
            .flex, .rigid, .field_presence, .err => false,
        };
    }

    fn stepFlexLike(self: *Self, frame: *FlexLikeFrame) std.mem.Allocator.Error!bool {
        const machine = self.scratch();
        while (true) {
            switch (frame.stage) {
                .dispatch_fn => {
                    if (frame.cons_idx == frame.cons_len) {
                        const fresh_range: StaticDispatchConstraint.SafeList.Range = .{
                            .start = @fromBackingInt(frame.fresh_start),
                            .count = frame.cons_len,
                        };
                        if (frame.has_deferred) try self.recordDeferredSlots(fresh_range);
                        const fresh_content = switch (frame.result) {
                            .flex => Content{ .flex = Flex{ .name = frame.name, .constraints = fresh_range } },
                            .rigid => Content{ .rigid = Rigid{ .name = frame.name.?, .constraints = fresh_range } },
                        };
                        try self.finishFrame(frame.common, fresh_content);
                        return true;
                    }
                    const constraint = self.store.static_dispatch_constraints.items()[frame.cons_start + frame.cons_idx];
                    frame.stage = .await_fn;
                    if (self.deferredCallable(constraint)) |source| {
                        frame.has_deferred = true;
                        try machine.value_stack.append(self.store.gpa, source);
                        continue;
                    }
                    if (std.debug.runtime_safety and self.store.resolveVar(constraint.fn_var).desc.flags.deferred_callable) {
                        base.invariant("an instantiation reached a deferred requirement callable before its use linked it", .{});
                    }
                    self.current_reach = .nested;
                    if (!try self.requestVar(constraint.fn_var, self.isStructuralVar(constraint.fn_var))) return false;
                },
                .await_fn => {
                    frame.fresh_fn_var = machine.value_stack.pop().?;
                    const constraint = self.store.static_dispatch_constraints.items()[frame.cons_start + frame.cons_idx];
                    try self.carryDerivedMapPlan(constraint.fn_var, frame.fresh_fn_var);
                    if (constraint.openRowValue()) |value| {
                        self.freshConstraint(frame).fn_var = frame.fresh_fn_var;
                        frame.stage = .await_value;
                        self.current_reach = .nested;
                        if (!try self.requestVar(value, false)) return false;
                    } else if (constraint.interpolationIdx() == .none) {
                        self.freshConstraint(frame).fn_var = frame.fresh_fn_var;
                        frame.cons_idx += 1;
                        frame.stage = .dispatch_fn;
                    } else {
                        frame.parts_base = @intCast(machine.pending_parts.items.len);
                        frame.part_idx = 0;
                        frame.stage = .dispatch_part_or_item;
                    }
                },
                .await_value => {
                    self.freshConstraint(frame).extra = .ofOpenRowValue(machine.value_stack.pop().?);
                    frame.cons_idx += 1;
                    frame.stage = .dispatch_fn;
                },
                .dispatch_part_or_item => {
                    const constraint = self.store.static_dispatch_constraints.items()[frame.cons_start + frame.cons_idx];
                    const metadata = self.store.getInterpolationMetadata(constraint.interpolationIdx());
                    self.current_reach = .nested;
                    if (frame.part_idx == metadata.interpolated_parts.len()) {
                        frame.stage = .await_item;
                        if (!try self.requestVar(metadata.item_var, false)) return false;
                    } else {
                        const part = self.store.getInterpolationPartAt(metadata.interpolated_parts, frame.part_idx);
                        frame.stage = .await_part;
                        if (!try self.requestVar(part.var_, false)) return false;
                    }
                },
                .await_part => {
                    const fresh_part_var = machine.value_stack.pop().?;
                    const constraint = self.store.static_dispatch_constraints.items()[frame.cons_start + frame.cons_idx];
                    const part = self.store.getInterpolationPartAt(self.store.getInterpolationMetadata(constraint.interpolationIdx()).interpolated_parts, frame.part_idx);
                    try machine.pending_parts.append(self.store.gpa, .{
                        .var_ = fresh_part_var,
                        .region = part.region,
                    });
                    frame.part_idx += 1;
                    frame.stage = .dispatch_part_or_item;
                },
                .await_item => {
                    const fresh_item_var = machine.value_stack.pop().?;
                    const fresh_parts_range = try self.store.appendInterpolationParts(
                        machine.pending_parts.items[frame.parts_base..],
                    );
                    machine.pending_parts.items.len = frame.parts_base;
                    const metadata = self.store.getInterpolationMetadata(self.freshConstraint(frame).interpolationIdx());
                    const fresh_interpolation = try self.store.appendInterpolationMetadata(.{
                        .expr_region = metadata.expr_region,
                        .item_var = fresh_item_var,
                        .interpolated_parts = fresh_parts_range,
                        .regions = metadata.regions,
                    });
                    const fresh_constraint = self.freshConstraint(frame);
                    fresh_constraint.fn_var = frame.fresh_fn_var;
                    fresh_constraint.extra = .ofInterpolation(fresh_interpolation);
                    frame.cons_idx += 1;
                    frame.stage = .dispatch_fn;
                },
            }
        }
    }

    /// The scheme's callable a copy of `constraint` keeps naming, when its
    /// copy is deferred: deferral is on, the callable is generalized, and
    /// this instantiation has not copied it.
    fn deferredCallable(self: *Self, constraint: StaticDispatchConstraint) ?Var {
        if (self.deferred_slots == null or constraint.interpolationIdx() != .none) return null;
        const resolved = self.store.resolveVar(constraint.fn_var);
        if (resolved.desc.rank != .generalized) return null;
        if (self.var_map.contains(resolved.var_)) return null;
        return resolved.var_;
    }

    /// Record the store index of every requirement in a just-copied run
    /// whose callable is deferred: it still names a generalized variable.
    fn recordDeferredSlots(self: *Self, range: StaticDispatchConstraint.SafeList.Range) std.mem.Allocator.Error!void {
        const slots = self.deferred_slots.?;
        const start: u32 = @backingInt(range.start);
        for (self.store.sliceStaticDispatchConstraints(range), 0..) |constraint, offset| {
            if (self.store.resolveVar(constraint.fn_var).desc.rank != .generalized) continue;
            try slots.append(self.store.gpa, start + @as(u32, @intCast(offset)));
        }
    }

    fn stepAlias(self: *Self, frame: *AliasFrame) std.mem.Allocator.Error!bool {
        const machine = self.scratch();
        while (true) {
            const arrived: u32 = @intCast(machine.value_stack.items.len - frame.vars_base);
            if (arrived == 0) {
                // Semantic structure chooses row polarity and adapter reach.
                // Argument entries subsequently reuse these exact copies.
                self.current_reach = frame.saved_reach;
                if (!try self.requestVar(self.store.getAliasBackingVar(frame.alias), false)) return false;
                continue;
            }
            if (arrived <= frame.args_count) {
                const arg_var = self.store.vars.items[frame.args_start + arrived - 1];
                self.current_reach = .nested;
                if (!try self.requestVar(arg_var, false)) return false;
                continue;
            }
            const values = machine.value_stack.items;
            const fresh_backing_var = values[frame.vars_base];
            const fresh_args = values[frame.vars_base + 1 ..][0..frame.args_count];
            const fresh_content = try self.store.mkAliasWithPackedSourceDecl(
                frame.alias.ident,
                fresh_backing_var,
                fresh_args,
                frame.alias.source_arg_count,
                frame.alias.origin_module,
                frame.alias.source_decl,
            );
            machine.value_stack.items.len = frame.vars_base;
            try self.finishFrameWithIdentity(frame.common, fresh_content, frame.identity_row);
            return true;
        }
    }

    fn stepTuple(self: *Self, frame: *TupleFrame) std.mem.Allocator.Error!bool {
        const machine = self.scratch();
        while (true) {
            const arrived: u32 = @intCast(machine.value_stack.items.len - frame.vars_base);
            if (arrived < frame.elems_count) {
                const elem_var = self.store.vars.items[frame.elems_start + arrived];
                self.current_reach = .nested;
                if (!try self.requestVar(elem_var, false)) return false;
                continue;
            }
            const fresh_elems_range = try self.store.appendVars(
                machine.value_stack.items[frame.vars_base..][0..frame.elems_count],
            );
            machine.value_stack.items.len = frame.vars_base;
            try self.finishFrame(frame.common, Content{ .structure = FlatType{ .tuple = Tuple{ .elems = fresh_elems_range } } });
            return true;
        }
    }

    fn stepNominal(self: *Self, frame: *NominalFrame) std.mem.Allocator.Error!bool {
        const machine = self.scratch();
        while (true) {
            const arrived: u32 = @intCast(machine.value_stack.items.len - frame.vars_base);
            if (arrived < frame.args_count) {
                const arg_var = self.store.vars.items[frame.args_start + arrived];
                const position: NominalArgumentPosition = if (self.nominal_argument_position) |provider|
                    (try provider.resolve(provider.context, frame.nominal, arrived, frame.saved_polarity)) orelse {
                        machine.value_stack.items.len = frame.vars_base;
                        self.current_polarity = frame.saved_polarity;
                        self.current_reach = frame.saved_reach;
                        try self.finishFrame(frame.common, .err);
                        return true;
                    }
                else
                    .{ .at = frame.saved_polarity };
                self.current_polarity = switch (position) {
                    .at => |polarity| polarity,
                    .both => .neg,
                };
                // An argument of a named type is a nested position.
                self.current_reach = .nested;
                if (!try self.requestVar(arg_var, false)) return false;
                continue;
            }
            self.current_polarity = frame.saved_polarity;
            var fresh_nominal = frame.nominal;
            fresh_nominal.args = try self.store.appendVars(machine.value_stack.items[frame.vars_base..][0..frame.args_count]);
            machine.value_stack.items.len = frame.vars_base;
            try self.finishFrameWithIdentity(frame.common, .{ .structure = .{ .nominal_type = fresh_nominal } }, frame.identity_row);
            return true;
        }
    }

    fn stepFunc(self: *Self, frame: *FuncFrame) std.mem.Allocator.Error!bool {
        const machine = self.scratch();
        const args_count = frame.func.args.count;
        const deps_count = frame.func.effect_deps.count;
        while (true) {
            const arrived: u32 = @intCast(machine.value_stack.items.len - frame.vars_base);
            if (arrived < args_count) {
                const arg_var = self.store.vars.items[@backingInt(frame.func.args.start) + arrived];
                // Argument positions flip the surrounding polarity, and no
                // row inside an argument is one a use may widen: a use widens
                // the result, never a row inside a function that result
                // contains.
                self.current_polarity = frame.saved_polarity.flip();
                self.current_reach = .nested;
                if (!try self.requestVar(arg_var, false)) return false;
                continue;
            }
            if (arrived == args_count) {
                // The return position keeps the surrounding polarity.
                self.current_polarity = frame.saved_polarity;
                self.current_reach = base.annotation_positions.functionReturnReach(frame.saved_reach);
                if (!try self.requestVar(frame.func.ret, false)) return false;
                continue;
            }
            if (arrived < args_count + 1 + deps_count) {
                if (arrived == args_count + 1 and self.scheme_root_frame == machine.frames.items.len - 1) {
                    self.effect_copies.start = @intCast(self.store.len());
                }
                const dep_var = self.store.vars.items[@backingInt(frame.func.effect_deps.start) + (arrived - args_count - 1)];
                self.current_polarity = frame.saved_polarity;
                self.current_reach = .nested;
                if (!try self.requestVar(dep_var, false)) return false;
                continue;
            }
            const values = machine.value_stack.items;
            const fresh_ret = values[frame.vars_base + args_count];
            const fresh_args_range = try self.store.appendVars(values[frame.vars_base..][0..args_count]);
            const fresh_effect_deps_range = try self.store.appendVars(
                values[frame.vars_base + args_count + 1 ..][0..deps_count],
            );
            machine.value_stack.items.len = frame.vars_base;
            const fresh_func = Func{
                .args = fresh_args_range,
                .ret = fresh_ret,
                .effect_deps = fresh_effect_deps_range,
            };
            const fresh_content = Content{ .structure = switch (frame.kind) {
                .pure => FlatType{ .fn_pure = fresh_func },
                .effectful => FlatType{ .fn_effectful = fresh_func },
                .unbound => FlatType{ .fn_unbound = fresh_func },
            } };
            self.current_polarity = frame.saved_polarity;
            self.current_reach = frame.saved_reach;
            try self.finishFrame(frame.common, fresh_content);
            return true;
        }
    }

    fn stepRecord(self: *Self, frame: *RecordFrame) std.mem.Allocator.Error!bool {
        const machine = self.scratch();
        while (true) {
            switch (frame.stage) {
                .fields => {
                    if (frame.field_idx < frame.source_fields.count) {
                        // Indexing through the run's start only happens when
                        // the record has fields; an empty run's start
                        // addresses no row.
                        const field = self.store.record_fields.get(@fromBackingInt(@intCast(@backingInt(frame.source_fields.start) + frame.field_idx)));
                        const child_var = switch (frame.field_axis) {
                            .type_var => blk: {
                                if (field.presence.presenceVar() != null) {
                                    frame.field_axis = .presence_var;
                                } else {
                                    frame.field_idx += 1;
                                }
                                break :blk field.presence.typeVar();
                            },
                            .presence_var => blk: {
                                frame.field_idx += 1;
                                frame.field_axis = .type_var;
                                break :blk field.presence.presenceVar().?;
                            },
                        };
                        self.current_reach = .nested;
                        if (!try self.requestVar(child_var, false)) return false;
                        continue;
                    }
                    frame.fields_range = try self.appendFreshRecordFields(frame.source_fields, frame.vars_base);
                    machine.value_stack.items.len = frame.vars_base;
                    frame.stage = .await_ext;
                    self.current_reach = .nested;
                    if (!try self.requestRowExt(frame.ext)) return false;
                },
                .await_ext => {
                    const fresh_ext = machine.value_stack.pop().?;
                    try self.recordConstrainedRowTailCopy(frame.ext, fresh_ext);
                    try self.finishFrame(frame.common, Content{ .structure = FlatType{ .record = Record{
                        .fields = frame.fields_range,
                        .ext = fresh_ext,
                    } } });
                    return true;
                },
            }
        }
    }

    fn recordFieldKindCopy(self: *Self, source_kind: Var, fresh_kind: Var) std.mem.Allocator.Error!void {
        const sink = self.field_kind_copies orelse return;
        const source = self.store.resolveVar(source_kind);
        if (source.desc.content != .flex) return;
        const fresh = self.store.resolveVar(fresh_kind);
        if (self.store.sameVariable(source_kind, fresh_kind)) return;
        try sink.append(self.store.gpa, fresh.var_);
    }

    fn recordConstrainedRowTailCopy(self: *Self, source_ext: Var, fresh_ext: Var) std.mem.Allocator.Error!void {
        const sink = self.constrained_row_tail_copies orelse return;
        const constraints = switch (self.store.resolveVar(source_ext).desc.content) {
            .flex => |flex| flex.constraints,
            .rigid => |rigid| rigid.constraints,
            .alias, .structure, .err, .field_presence => return,
        };
        if (constraints.len() == 0) return;
        try sink.put(self.store.resolveVar(fresh_ext).var_, {});
    }

    /// Pair each copied field axis on the value stack with its re-fetched
    /// source field and append the run to the store.
    fn appendFreshRecordFields(
        self: *Self,
        source_fields: RecordField.SafeMultiList.Range,
        vars_base: u32,
    ) std.mem.Allocator.Error!RecordField.SafeMultiList.Range {
        const machine = self.scratch();
        const pending_base = machine.pending_fields.items.len;
        var vars_idx: usize = vars_base;
        for (0..source_fields.count) |i| {
            // The loop body runs only for a non-empty run, so reading the
            // run's start here never reads an empty range's start.
            const field = self.store.record_fields.get(@fromBackingInt(@intCast(@backingInt(source_fields.start) + i)));
            const fresh_type_var = machine.value_stack.items[vars_idx];
            vars_idx += 1;
            const fresh_presence = if (field.presence.presenceVar()) |source_presence_var| blk: {
                const fresh_presence_var = machine.value_stack.items[vars_idx];
                vars_idx += 1;
                try self.recordFieldKindCopy(source_presence_var, fresh_presence_var);
                break :blk RecordField.Presence.unknown(fresh_presence_var, fresh_type_var);
            } else RecordField.Presence.required(fresh_type_var);
            try machine.pending_fields.append(self.store.gpa, RecordField{
                .name = field.name,
                .presence = fresh_presence,
            });
        }
        const fresh_fields_range = try self.store.appendRecordFields(machine.pending_fields.items[pending_base..]);
        machine.pending_fields.items.len = pending_base;
        return fresh_fields_range;
    }

    fn stepTagUnion(self: *Self, frame: *TagUnionFrame) std.mem.Allocator.Error!bool {
        const machine = self.scratch();
        while (true) {
            switch (frame.stage) {
                .tags => {
                    if (frame.tag_idx == frame.source_tags.count) {
                        // The source's own tags are in name order, and the
                        // copy keeps their order.
                        frame.tags_range = try self.store.appendTags(machine.pending_tags.items[frame.tags_base..]);
                        machine.pending_tags.items.len = frame.tags_base;
                        frame.stage = .await_ext;
                        if (self.opened_closed_exts) |sink| {
                            if (self.store.resolveVarWord(frame.ext).word.kind == .empty_tag_union) {
                                const fresh_ext = try self.store.freshFromContentWithRank(.{ .flex = Flex.init() }, self.current_rank);
                                try sink.append(self.store.gpa, .{ .fresh = fresh_ext, .closed = frame.ext });
                                try machine.value_stack.append(self.store.gpa, fresh_ext);
                                continue;
                            }
                        }
                        // The ext is the position a polarity marker occupies,
                        // so it keeps this union's own reach.
                        self.current_reach = frame.saved_reach;
                        if (!try self.requestRowExt(frame.ext)) return false;
                        continue;
                    }
                    // Indexing through the run's start only happens when the
                    // union has tags; an empty run's start addresses no row.
                    const tag = self.store.tags.get(@fromBackingInt(@intCast(@backingInt(frame.source_tags.start) + frame.tag_idx)));
                    const arrived: u32 = @intCast(machine.value_stack.items.len - frame.vars_base);
                    if (arrived < tag.args.count) {
                        // Indexing through tag.args.start only happens when the
                        // tag has payloads; an empty run's start addresses no row.
                        const arg_var = self.store.vars.items[@backingInt(tag.args.start) + arrived];
                        self.current_reach = .nested;
                        if (!try self.requestVar(arg_var, false)) return false;
                        continue;
                    }
                    const fresh_args_range = try self.store.appendVars(
                        machine.value_stack.items[frame.vars_base..][0..tag.args.count],
                    );
                    machine.value_stack.items.len = frame.vars_base;
                    try machine.pending_tags.append(self.store.gpa, Tag{
                        .name = tag.name,
                        .args = fresh_args_range,
                    });
                    frame.tag_idx += 1;
                },
                .await_ext => {
                    const fresh_ext = machine.value_stack.pop().?;
                    try self.recordConstrainedRowTailCopy(frame.ext, fresh_ext);
                    // A marker resolved open is this union's ext: hand the
                    // post-body audit the tags it sits next to, so its report
                    // can suggest a listed tag for an unlisted near-miss, and
                    // the union itself, which is the only handle on this row
                    // that survives solving.
                    if (self.opened_marker_exts) |sink| {
                        for (sink.items) |*opened| {
                            if (opened.ext == fresh_ext and opened.listed_tags == null) {
                                opened.listed_tags = frame.tags_range;
                                opened.union_var = frame.common.fresh_var;
                                break;
                            }
                        }
                    }
                    try self.finishFrame(frame.common, Content{ .structure = FlatType{ .tag_union = TagUnion{
                        .tags = frame.tags_range,
                        .ext = fresh_ext,
                    } } });
                    return true;
                },
            }
        }
    }

    pub fn getIdent(self: *const Self, idx: Ident.Idx) []const u8 {
        return self.getIdentText(idx);
    }

    /// Instantiate every variable-bearing field of a static-dispatch
    /// constraint. `force_root_copy` is used by explicit scheme requirements:
    /// their callable root is anchored below generalized rank by a shared outer
    /// receiver, but the generalized variables below it still need a fresh copy.
    pub fn instantiateStaticDispatchConstraint(
        self: *Self,
        constraint: StaticDispatchConstraint,
        force_root_copy: bool,
    ) std.mem.Allocator.Error!StaticDispatchConstraint {
        var result = constraint;
        if (self.deferredCallable(constraint)) |source| {
            result.fn_var = source;
            return result;
        }
        result.fn_var = try self.instantiateVarHelp(constraint.fn_var, force_root_copy);
        try self.carryDerivedMapPlan(constraint.fn_var, result.fn_var);
        if (constraint.openRowValue()) |value| {
            result.extra = .ofOpenRowValue(try self.instantiateVarHelp(value, false));
        } else if (constraint.origin.literalKind() == .interpolation) {
            result.extra = .ofInterpolation(try self.instantiateInterpolationMetadata(constraint.interpolationIdx()));
        }
        return result;
    }

    /// A copy of a derived `map`/`map!` relation's callable joins the
    /// relation: its class selects the same payload.
    fn carryDerivedMapPlan(self: *Self, source_fn_var: Var, fresh_fn_var: Var) std.mem.Allocator.Error!void {
        const plan = self.store.derivedMapPlan(source_fn_var) orelse return;
        try self.store.setDerivedMapPlan(fresh_fn_var, plan);
    }

    fn instantiateInterpolationMetadata(
        self: *Self,
        source: StaticDispatchConstraint.InterpolationMetadata.OptIdx,
    ) std.mem.Allocator.Error!StaticDispatchConstraint.InterpolationMetadata.OptIdx {
        if (source == .none) return source;
        const metadata = self.store.getInterpolationMetadata(source);

        const machine = self.scratch();
        const parts_len = metadata.interpolated_parts.len();
        const parts_base = machine.pending_parts.items.len;
        // The store-owned buffer outlives this call, so a failure part-way
        // through the run must not leave the collected parts on it.
        errdefer machine.pending_parts.items.len = parts_base;
        for (0..parts_len) |i| {
            const part = self.store.getInterpolationPartAt(metadata.interpolated_parts, @intCast(i));
            const fresh_part_var = try self.instantiateVarHelp(part.var_, false);
            try machine.pending_parts.append(self.store.gpa, .{
                .var_ = fresh_part_var,
                .region = part.region,
            });
        }

        const fresh_item_var = try self.instantiateVarHelp(metadata.item_var, false);
        const fresh_parts_range = try self.store.appendInterpolationParts(machine.pending_parts.items[parts_base..]);
        machine.pending_parts.items.len = parts_base;
        return try self.store.appendInterpolationMetadata(.{
            .expr_region = metadata.expr_region,
            .item_var = fresh_item_var,
            .interpolated_parts = fresh_parts_range,
            .regions = metadata.regions,
        });
    }
};
