//! Type serialization utilities for writing type information as S-expressions.
//!
//! This module provides functionality to serialize type store contents and
//! individual types into S-expression format for debugging, inspection, and
//! external tool integration. The serialized output helps visualize the
//! compiler's internal type representations.

const std = @import("std");
const base = @import("base");
const collections_mod = @import("collections");
const types_mod = @import("types.zig");
const import_mapping_mod = @import("import_mapping.zig");

const TypesStore = @import("store.zig").Store;
const ResolvedVarDesc = @import("store.zig").ResolvedVarDesc;
const ModuleIdentity = base.ModuleIdentity;
const Allocator = std.mem.Allocator;
const Var = types_mod.Var;
const Content = types_mod.Content;
const RecordField = types_mod.RecordField;
const TagUnion = types_mod.TagUnion;
const Tag = types_mod.Tag;
const Alias = types_mod.Alias;
const FlatType = types_mod.FlatType;
const NominalType = types_mod.NominalType;
const Record = types_mod.Record;
const Tuple = types_mod.Tuple;
const Func = types_mod.Func;

// const SExpr = base.SExpr;
const Ident = base.Ident;

const TypeContext = enum {
    General,
    RecordExtension,
    TagUnionExtension,
    RecordFieldContent,
    TupleFieldContent,
    FunctionArgument,
    FunctionReturn,
};

/// Helper that accepts a `Var` and write it as a nice string.
/// Entry point is `writeVar`
const TypeWriter = @This();

types: *const TypesStore,
effects: @import("effect_solver.zig").Solver,
idents: *const Ident.Store,
buf: std.array_list.Managed(u8),
/// The vars enclosing the node being rendered, innermost last. A var already
/// on this stack renders as `<RecursiveType>` instead of descending again.
seen: std.array_list.Managed(Var),
/// Membership half of `seen`. The stack keeps the order pops need; this
/// answers "is it enclosing?" without a scan, which a spine deep enough to
/// need frames also needs.
seen_set: collections_mod.DenseMap(Var, void),
/// Suspended steps of the rendering walk, innermost last. The walk descends
/// on this heap stack rather than the native one, so render depth is bounded
/// only by available memory.
frames: std.array_list.Managed(Frame),
seen_count_var_occurrences: std.array_list.Managed(Var),
/// Membership half of `seen_count_var_occurrences`.
seen_count_set: collections_mod.DenseMap(Var, void),
/// Suspended steps of the occurrence-counting walk, innermost last.
count_frames: std.array_list.Managed(CountFrame),
/// Occurrence counts of every var reachable from `occurrence_counts_root`,
/// from one counting walk. Naming asks about many vars of one root, so each
/// root is counted once per write.
occurrence_counts: collections_mod.DenseMap(Var, u32),
occurrence_counts_root: ?Var = null,
/// Children collected for the occurrence-counting frames in flight, one
/// contiguous run per frame.
count_pending: std.array_list.Managed(Var),
/// While a requirement a row variable holds is written, the record or tag
/// union it is about, written as the row variable's name (design.md "Methods
/// On Open Rows").
row_value_display: ?struct { value: Var, row: Var } = null,
/// Extension vars already reached by the row collection currently running.
/// Row collection runs to completion without rendering anything, so one
/// buffer serves every row node.
ext_seen: collections_mod.DenseMap(Var, void),
next_name_index: u32,
name_counters: std.EnumMap(TypeContext, u32),
flex_var_names_map: collections_mod.DenseMap(Var, FlexVarNameRange),
flex_var_names: std.array_list.Managed(u8),
used_names: std.HashMapUnmanaged(FlexVarNameRange, void, NameContext, 80) = .empty,
static_dispatch_constraints: std.array_list.Managed(ConstraintWithDispatcher),
static_dispatch_constraints_tmp: std.array_list.Managed(StaticDispatchTmp),
/// A receiver contributes its complete requirement list once per rendering,
/// even when every method signature refers back to that receiver.
collected_dispatchers: collections_mod.DenseMap(Var, void),
/// The variables in this rendering that are the type of a literal whose
/// conversion requirement no constraint records yet (`Flex.literal`). Each
/// prints the requirement its constraint will state.
literal_dispatchers: std.array_list.Managed(LiteralDispatcher),
constraint_keys: std.HashMapUnmanaged(u64, void, ConstraintKeyContext, 80) = .empty,
constraint_texts: std.StringHashMapUnmanaged(void) = .empty,
buf_tmp: std.array_list.Managed(u8),
name_tmp: std.array_list.Managed(u8),
scratch_record_fields: std.array_list.Managed(types_mod.RecordField),
scratch_tags: std.array_list.Managed(types_mod.Tag),
/// Mapping from fully-qualified type identifiers to their display names based on top-level imports.
/// This allows error messages to show "Str" instead of "Builtin.Str" for auto-imported types,
/// "Bar" instead of "Foo.Bar" for nested imports, and aliases like "Baz" instead of "Foo".
import_mapping: ?*const import_mapping_mod.ImportMapping,
/// Optional resolver for rendering a defaulted field's source expression.
mb_default_source: ?DefaultSourceFn = null,
default_source_ctx: *const anyopaque = undefined,
/// The polarity of the position currently being written: `.pos` at the root,
/// flipped through function argument positions and kept through returns.
/// Tag unions in output positions are implicitly open, so an anonymous
/// extension there (the rigid `..` produces, or its instantiated flex) is not displayed (openness is
/// meaningful—and shown—in input positions and for shared, constrained,
/// or named extensions). Maintained by the func frame: each `FuncFrame` saves
/// the surrounding polarity and re-asserts the stage-appropriate value before
/// every child it requests.
polarity: types_mod.Polarity,
/// Leave `from_literal` requirements out of where clauses. Set only while
/// rendering a type as the program wrote it before a default was chosen: a
/// literal's own conversion is the literal, not a requirement on its type.
omit_literal_conversion_constraints: bool = false,
/// Leave this variable's own requirements out of where clauses. Set only
/// while writing one of its method types, whose conflict with another of its
/// requirements is what is being shown.
omitted_dispatcher: ?Var = null,
/// Diagnostic captures retain the naming scope in which they were taken.
/// Identifiers introduced afterward must not rename their anonymous variables.
visible_identifier_count: ?u32 = null,
/// Cumulative duplicate-constraint comparisons, for deterministic work bounds
/// in checker regression tests. Absent from production writers.
test_constraint_comparisons: if (@import("builtin").is_test) usize else void = if (@import("builtin").is_test) 0 else {},
/// Rendering and occurrence-counting visits, including requirement collection.
test_work: if (@import("builtin").is_test) usize else void = if (@import("builtin").is_test) 0 else {},
/// Set while rendering a type as an annotation a program can contain
/// (`writeAnnotation`), rather than as text for a reader.
annotation_source: ?AnnotationSource = null,
/// The allocator used to create owned fields
gpa: std.mem.Allocator,

/// The declaration of a nominal type or type alias.
pub const TypeDecl = struct {
    /// The declaring module, in the rendered type store's identity table.
    origin_module: ModuleIdentity.Idx,
    /// The declaration's statement in that module.
    statement: u32,
};

/// What the source around an annotation lets it say.
pub const AnnotationSource = struct {
    ctx: *anyopaque,
    /// The text that names a declaration there, or null when none does. The
    /// text outlives the rendering.
    typeName: *const fn (ctx: *anyopaque, decl: TypeDecl) std.mem.Allocator.Error!?[]const u8,
    /// Whether every generalized variable of the type is one the annotated
    /// definition quantifies. Inside a function body it may instead belong to
    /// a definition around it, and an annotation cannot name that one.
    quantifies: bool,
};

/// Resolves a defaulted field identity to source text for display.
pub const DefaultSourceFn = *const fn (ctx: *const anyopaque, id: types_mod.DefaultId) ?[]const u8;

/// Install the source resolver used when rendering defaulted record fields.
pub fn setDefaultSourceResolver(self: *TypeWriter, ctx: *const anyopaque, resolver: DefaultSourceFn) void {
    self.default_source_ctx = ctx;
    self.mb_default_source = resolver;
}

const ByteWrite = std.Io.Writer;

const FlexVarNameRange = struct { start: usize, end: usize };

// Keys are offsets, not slices: appending the next spelling can relocate
// the backing buffer while names from earlier in this render remain live.
const NameContext = struct {
    bytes: []const u8,
    pub fn hash(ctx: NameContext, range: FlexVarNameRange) u64 {
        return std.hash.Wyhash.hash(0, ctx.bytes[range.start..range.end]);
    }
    pub fn eql(ctx: NameContext, a: FlexVarNameRange, b: FlexVarNameRange) bool {
        return std.mem.eql(u8, ctx.bytes[a.start..a.end], ctx.bytes[b.start..b.end]);
    }
};

const StaticDispatchTmp = struct {
    fn_name: Ident.Idx,

    /// Start of the type name in buf_tmp
    type_name_start: usize,
    /// End of the type name in buf_tmp
    type_name_end: usize,

    start: usize,
    len: usize,

    /// Ctx to be provided to sort function
    const SortCtx = struct {
        buf_tmp: *const std.array_list.Managed(u8),
        idents: *const Ident.Store,
    };

    /// A function to be passed into std.mem.sort to sort fields by name
    fn sort(ctx: SortCtx, a: StaticDispatchTmp, b: StaticDispatchTmp) bool {
        const a_type_name = ctx.buf_tmp.items[a.type_name_start..a.type_name_end];
        const b_type_name = ctx.buf_tmp.items[b.type_name_start..b.type_name_end];
        const type_ord = std.mem.order(u8, a_type_name, b_type_name);
        if (type_ord == .eq) {
            return std.mem.order(
                u8,
                ctx.idents.getText(a.fn_name),
                ctx.idents.getText(b.fn_name),
            ) == .lt;
        }
        return type_ord == .lt;
    }
};

/// A deferred literal's type and which literals it is the type of.
const LiteralDispatcher = struct {
    var_: Var,
    literal: types_mod.Flex.Literal,
};

/// A constraint paired with its dispatcher variable (the type that has the constraint)
const ConstraintWithDispatcher = struct {
    dispatcher_var: Var,
    constraint: types_mod.StaticDispatchConstraint,
};

const ConstraintKeyContext = struct {
    writer: *TypeWriter,

    pub fn hash(_: @This(), key: u64) u64 {
        return std.hash.Wyhash.hash(0, std.mem.asBytes(&key));
    }

    pub fn eql(ctx: @This(), a: u64, b: u64) bool {
        if (@import("builtin").is_test) ctx.writer.test_constraint_comparisons += 1;
        return a == b;
    }
};

/// The tail a record row ends on, once every field its extension chain
/// contributes has been collected.
const RecordExt = union(enum) {
    flex: struct { var_: Var, payload: types_mod.Flex },
    rigid: types_mod.Rigid,
    empty_record,
    invalid,
};

/// The tail a tag-union row ends on, once every tag its extension chain
/// contributes has been collected.
const TagUnionExt = union(enum) {
    flex: struct { var_: Var, payload: types_mod.Flex },
    rigid: types_mod.Rigid,
    empty_tag_union,
    err,
    invalid,
};

/// One suspended step of the rendering walk. A frame is created only after
/// its node's leading bytes are already in the output, so byte order is the
/// recursion's: the frame then renders children one at a time and emits
/// whatever trailing bytes follow them. Child runs are held as store ranges
/// rather than slices, and every child is fetched through the store by index,
/// so a run parked across an unbounded number of nested renders cannot be
/// invalidated by growth of the store it points into.
const Frame = union(enum) {
    args: ArgsFrame,
    func: FuncFrame,
    record: RecordFrame,
    tag_union: TagUnionFrame,
    tag: TagFrame,
};

/// A parenthesised, comma-separated run of child vars: alias arguments,
/// nominal arguments, and tuple elements. Every var in the run renders in the
/// same context, and the frame owns the `seen` entry its node pushed.
const ArgsFrame = struct {
    vars: Var.SafeList.Range,
    context: TypeContext,
    idx: u32 = 0,
};

/// A function type: its arguments, then its arrow, then its return type. The
/// parentheses a function wears in argument or return position close after
/// the return type, so the frame carries that decision rather than the caller.
const FuncFrame = struct {
    args: Var.SafeList.Range,
    ret: Var,
    arrow: []const u8,
    wrap_in_parens: bool,
    /// The polarity surrounding this function. Argument positions flip it;
    /// the return position keeps it. Re-asserted before every child request
    /// and restored on completion.
    saved_polarity: types_mod.Polarity,
    idx: u32 = 0,
    stage: enum { args, ret, done } = .args,
};

/// A normalized record row. The row's fields are collected and sorted into
/// `scratch_record_fields` before the frame exists, so the frame carries the
/// base of its own run and re-reads entries by index: a nested row appends
/// above this run and truncates back to its own base when it finishes. Both
/// extension occurrence counts are taken before the row's first byte is
/// written, which is where the naming they drive expects them.
const RecordFrame = struct {
    fields_base: u32,
    fields_count: u32,
    ext: RecordExt,
    /// The row's own extension var, which a rigid tail uses as the dispatcher
    /// its constraints are recorded against.
    ext_var: Var,
    flex_ext_occurrences: usize,
    idx: u32 = 0,
    stage: enum { fields, after_field, ext } = .fields,
};

/// A normalized tag-union row, holding the position within the row. Its tags
/// are collected and sorted into `scratch_tags` on the same base-relative
/// terms as a record's fields.
const TagUnionFrame = struct {
    tags_base: u32,
    tags_count: u32,
    ext: TagUnionExt,
    /// The row's own extension var, which a rigid tail uses as the dispatcher
    /// its constraints are recorded against.
    ext_var: Var,
    idx: u32 = 0,
    stage: enum { tags, ext, done } = .tags,
};

/// One tag's payload run. A tag is not a var of its own, so this frame owns
/// no `seen` entry.
const TagFrame = struct {
    args: Var.SafeList.Range,
    idx: u32 = 0,
};

/// One suspended step of the occurrence-counting walk. Counting visits vars
/// only, so a frame is just the run of children its node contributes, held as
/// a base-relative range of `count_pending`.
const CountFrame = struct {
    base: u32,
    count: u32,
    idx: u32 = 0,
};

pub fn initFromParts(
    gpa: std.mem.Allocator,
    types_store: *const TypesStore,
    idents: *const Ident.Store,
    import_mapping: ?*const import_mapping_mod.ImportMapping,
) std.mem.Allocator.Error!TypeWriter {
    return .{
        .types = types_store,
        .effects = .init(gpa),
        .idents = idents,
        .buf = try std.array_list.Managed(u8).initCapacity(gpa, 32),
        .seen = try std.array_list.Managed(Var).initCapacity(gpa, 16),
        .seen_set = .init(gpa),
        .frames = try std.array_list.Managed(Frame).initCapacity(gpa, 16),
        .seen_count_var_occurrences = try std.array_list.Managed(Var).initCapacity(gpa, 16),
        .seen_count_set = .init(gpa),
        .count_frames = try std.array_list.Managed(CountFrame).initCapacity(gpa, 16),
        .occurrence_counts = .init(gpa),
        .count_pending = try std.array_list.Managed(Var).initCapacity(gpa, 16),
        .ext_seen = .init(gpa),
        .next_name_index = 0,
        .name_counters = std.EnumMap(TypeContext, u32).init(.{}),
        .flex_var_names_map = .init(gpa),
        .flex_var_names = try std.array_list.Managed(u8).initCapacity(gpa, 32),
        .static_dispatch_constraints = try std.array_list.Managed(ConstraintWithDispatcher).initCapacity(gpa, 32),
        .static_dispatch_constraints_tmp = try std.array_list.Managed(StaticDispatchTmp).initCapacity(gpa, 32),
        .collected_dispatchers = .init(gpa),
        .literal_dispatchers = std.array_list.Managed(LiteralDispatcher).init(gpa),
        .buf_tmp = try std.array_list.Managed(u8).initCapacity(gpa, 32),
        .name_tmp = try std.array_list.Managed(u8).initCapacity(gpa, 32),
        .scratch_record_fields = try std.array_list.Managed(types_mod.RecordField).initCapacity(gpa, 32),
        .scratch_tags = try std.array_list.Managed(types_mod.Tag).initCapacity(gpa, 32),
        .import_mapping = import_mapping,
        .mb_default_source = null,
        .default_source_ctx = undefined,
        .polarity = .pos,
        .gpa = gpa,
    };
}

/// Deinit type writer
pub fn deinit(self: *TypeWriter) void {
    self.effects.deinit();
    self.buf.deinit();
    self.seen.deinit();
    self.seen_set.deinit();
    self.frames.deinit();
    self.seen_count_var_occurrences.deinit();
    self.seen_count_set.deinit();
    self.count_frames.deinit();
    self.occurrence_counts.deinit();
    self.count_pending.deinit();
    self.ext_seen.deinit();
    self.flex_var_names_map.deinit();
    self.flex_var_names.deinit();
    self.used_names.deinit(self.gpa);
    self.static_dispatch_constraints.deinit();
    self.static_dispatch_constraints_tmp.deinit();
    self.collected_dispatchers.deinit();
    self.literal_dispatchers.deinit();
    self.constraint_keys.deinit(self.gpa);
    self.constraint_texts.deinit(self.gpa);
    self.buf_tmp.deinit();
    self.name_tmp.deinit();
    self.scratch_record_fields.deinit();
    self.scratch_tags.deinit();
    // import_mapping is borrowed, not owned, so don't deinit it
}

/// Update the import_mapping pointer. This is needed when the owning struct
/// is returned by value, which invalidates the original pointer.
pub fn setImportMapping(self: *TypeWriter, import_mapping: ?*const import_mapping_mod.ImportMapping) void {
    self.import_mapping = import_mapping;
}

/// Reset type writer state
pub fn reset(self: *TypeWriter) void {
    self.effects.reset();
    self.polarity = .pos;
    self.buf.clearRetainingCapacity();
    self.seen.clearRetainingCapacity();
    self.frames.clearRetainingCapacity();
    self.seen_count_var_occurrences.clearRetainingCapacity();
    self.count_frames.clearRetainingCapacity();
    self.count_pending.clearRetainingCapacity();
    self.seen_set.clearRetainingCapacity();
    self.seen_count_set.clearRetainingCapacity();
    self.occurrence_counts.clearRetainingCapacity();
    self.occurrence_counts_root = null;
    self.ext_seen.clearRetainingCapacity();
    self.flex_var_names_map.clearRetainingCapacity();
    self.flex_var_names.clearRetainingCapacity();
    self.used_names.clearRetainingCapacity();
    self.static_dispatch_constraints.clearRetainingCapacity();
    self.static_dispatch_constraints_tmp.clearRetainingCapacity();
    self.collected_dispatchers.clearRetainingCapacity();
    self.literal_dispatchers.clearRetainingCapacity();
    self.constraint_keys.clearRetainingCapacity();
    self.constraint_texts.clearRetainingCapacity();
    self.buf_tmp.clearRetainingCapacity();
    self.name_tmp.clearRetainingCapacity();
    self.scratch_record_fields.clearRetainingCapacity();
    self.scratch_tags.clearRetainingCapacity();

    self.next_name_index = 0;
    self.name_counters = std.EnumMap(TypeContext, u32).init(.{});
}

/// The var at `idx` within `range`, fetched through the store on every
/// access. Frames park ranges rather than slices of them, so a run held
/// across an unbounded number of nested renders never carries a pointer that
/// growth of the store could invalidate.
fn varAt(self: *const TypeWriter, range: Var.SafeList.Range, idx: u32) Var {
    return self.types.vars.get(@fromBackingInt(@intCast(@backingInt(range.start) + idx))).*;
}

fn hasSeenVar(self: *const TypeWriter, var_: Var) bool {
    return self.seen_set.contains(var_);
}

/// Mark `var_` as enclosing the node about to render. `seen` never holds a
/// var twice, because a var already on it renders as `<RecursiveType>`
/// instead of being pushed.
fn pushSeen(self: *TypeWriter, var_: Var) std.mem.Allocator.Error!void {
    try self.seen.ensureUnusedCapacity(1);
    try self.seen_set.put(var_, {});
    self.seen.appendAssumeCapacity(var_);
}

fn popSeen(self: *TypeWriter) void {
    const var_ = self.seen.pop().?;
    _ = self.seen_set.remove(var_);
}

const Format = enum { one_line, wrap };

/// Whether a rendering ends with its where clause.
pub const WhereClause = enum { shown, omitted };

/// A name that text the reader already has gave to a variable.
pub const TakenName = struct {
    /// The variable, or null when the type being written does not hold it.
    var_: ?Var,
    /// Text outside this writer's own buffers.
    name: []const u8,
};

/// Writes the current var into the the writers buffer and returns a bytes slice
pub fn writeGet(self: *TypeWriter, var_: Var, format: Format) error{ OutOfMemory, WriteFailed }![]const u8 {
    try self.write(var_, format);
    return self.get();
}

/// Returns the current contents of the type writer's buffer as a slice.
/// This contains the formatted type representation built up by write operations.
pub fn get(self: *const TypeWriter) []const u8 {
    return self.buf.items;
}

/// Writes a type variable to the buffer, formatting it as a human-readable string.
/// This clears any existing content in the buffer before writing.
pub fn write(self: *TypeWriter, var_: Var, format: Format) error{ OutOfMemory, WriteFailed }!void {
    self.reset();

    var aw = collections_mod.managedWriter(&self.buf);
    try self.writeVar(&aw.writer, var_, var_);

    if (self.hasWhereClause()) {
        collections_mod.managedWriterFinish(&aw, &self.buf);
        aw = collections_mod.managedWriter(&self.buf);
        try self.writeWhereClause(&aw.writer, var_, self.buf.items.len, format);
    }
    collections_mod.managedWriterFinish(&aw, &self.buf);
}

/// Writes a type variable to the provided buffer, formatting it as a human-readable string,
/// starting the polarity walk at `polarity` (the polarity of the position `var_` occupies).
/// This APPENDS to the provided buffer. Internal TypeWriter state is reset before processing.
pub fn writeIntoAtPolarity(self: *TypeWriter, into: *std.array_list.Managed(u8), var_: Var, format: Format, polarity: types_mod.Polarity) error{ OutOfMemory, WriteFailed }!void {
    self.reset();
    self.polarity = polarity;

    try self.writeRoot(into, var_, format, .shown);
}

/// Appends `var_` to `into`, naming its variables after those already named.
fn writeRoot(self: *TypeWriter, into: *std.array_list.Managed(u8), var_: Var, format: Format, where_clause: WhereClause) error{ OutOfMemory, WriteFailed }!void {
    var aw = collections_mod.managedWriter(into);

    const into_start = into.items.len;
    try self.writeVar(&aw.writer, var_, var_);
    collections_mod.managedWriterFinish(&aw, into);
    const into_end = into.items.len;

    switch (where_clause) {
        .omitted => {},
        .shown => if (self.hasWhereClause()) {
            aw = collections_mod.managedWriter(into);
            try self.writeWhereClause(&aw.writer, var_, into_end - into_start, format);
            collections_mod.managedWriterFinish(&aw, into);
        },
    }
}

/// Writes a type to the buffer for a reader who already has the text that
/// `taken` names variables in. A variable written there keeps its name here,
/// and no other variable is given one of those names.
pub fn writeWithTakenNames(
    self: *TypeWriter,
    var_: Var,
    where_clause: WhereClause,
    polarity: types_mod.Polarity,
    taken: []const TakenName,
) error{ OutOfMemory, WriteFailed }!void {
    self.reset();
    self.polarity = polarity;
    for (taken) |entry| {
        const start = self.flex_var_names.items.len;
        try self.flex_var_names.appendSlice(entry.name);
        const range: FlexVarNameRange = .{ .start = start, .end = self.flex_var_names.items.len };
        try self.used_names.putContext(self.gpa, range, {}, .{ .bytes = self.flex_var_names.items });
        if (entry.var_) |named| try self.flex_var_names_map.put(self.types.resolveVar(named).var_, range);
    }
    try self.writeRoot(&self.buf, var_, .wrap, where_clause);
}

/// The name the latest rendering gave a variable, or null when it wrote none.
/// Valid until the next rendering.
pub fn writtenName(self: *const TypeWriter, var_: Var) ?[]const u8 {
    const range = self.flex_var_names_map.get(self.types.resolveVar(var_).var_) orelse return null;
    return self.flex_var_names.items[range.start..range.end];
}

/// Renders the type a definition was inferred to have as an annotation for
/// that definition, or returns null when an annotation could say nothing.
///
/// Writing the annotation must change nothing about the program. A part that
/// the source cannot spell, or that says less when it is written than it does
/// when it is inferred, is therefore written `_`, which leaves exactly that
/// part to inference (`annotationCanSay`).
pub fn writeAnnotation(self: *TypeWriter, var_: Var, source: AnnotationSource) error{ OutOfMemory, WriteFailed }!?[]const u8 {
    self.annotation_source = source;
    defer self.annotation_source = null;
    try self.write(var_, .one_line);
    const text = self.get();
    return if (std.mem.eql(u8, text, "_")) null else text;
}

/// Whether an annotation written where `source` describes can state this node
/// of a type and mean exactly what inference found. The node's children are
/// asked for themselves.
fn annotationCanSay(self: *TypeWriter, source: AnnotationSource, resolved: ResolvedVarDesc, root_var: Var) std.mem.Allocator.Error!bool {
    // An annotation cannot refer back to a type it is in the middle of.
    if (self.hasSeenVar(resolved.var_)) return false;
    const flags = resolved.desc.flags;
    switch (resolved.desc.content) {
        .err, .field_presence => return false,
        // Only an enclosing annotation introduces a rigid variable, and its
        // names are in scope in the body it annotates. One without a name is
        // that annotation's anonymous `..`.
        .rigid => |rigid| return isSourceName(self.getIdent(rigid.name)),
        .flex => |flex| {
            if (!source.quantifies or resolved.desc.rank != .generalized) return false;
            // The rest of a record or tag union is spelled only as that
            // row's `..`, and the row it ends is left to inference.
            if (flags.requires_record_row or flags.requires_tag_row or self.holdsOpenRowValue(resolved.var_)) return false;
            // A literal's own requirement is not on its type yet.
            return flex.literal == .none;
        },
        .alias => |alias| {
            const statement = alias.source_decl.toOptional() orelse return false;
            return try source.typeName(source.ctx, .{ .origin_module = alias.origin_module, .statement = statement }) != null;
        },
        .structure => |flat| switch (flat) {
            .nominal_type => |nominal| return try source.typeName(source.ctx, .{ .origin_module = nominal.origin_module, .statement = nominal.statement() }) != null,
            .tuple, .fn_pure, .fn_effectful => return true,
            .fn_unbound => |func| return self.annotationCanSayEffect(func, resolved.var_, root_var),
            // Written out, a record or tag union is plain: no use can make it
            // a nominal type any more (design.md "Uncommitted Record Tails").
            .empty_record, .empty_tag_union => return self.types.rowLift(resolved) == .committed,
            .record => |record| {
                if (self.types.rowLift(resolved) != .committed) return false;
                return self.annotationCanSayRecordRow(record);
            },
            .tag_union => |tag_union| {
                if (self.types.rowLift(resolved) != .committed) return false;
                return self.annotationCanSayTagRow(source, tag_union, root_var);
            },
        },
    }
}

/// Whether an annotation can write the arrow of a function whose effect
/// follows from its dependencies. Each arrow decides the effect, so it can be
/// written only where no use still chooses it.
fn annotationCanSayEffect(self: *TypeWriter, func: Func, var_: Var, root_var: Var) std.mem.Allocator.Error!bool {
    if (try self.effects.resolve(self.types, var_) != .unresolved) return true;
    if (self.isPureMethodRequirement(func, var_)) return true;
    const deps = self.types.sliceVars(func.effect_deps);
    if (deps.len == 0) {
        // A function defined with no dependency performs no effect. One the
        // definition was handed has none either, and is its caller's choice.
        return self.polarity == .pos and try self.countVarOccurrences(var_, root_var) <= 1;
    }
    for (deps) |dep| {
        if (try self.effects.resolve(self.types, dep) == .pure) continue;
        const resolved = self.types.resolveVar(dep);
        switch (resolved.desc.content) {
            .structure => |flat| switch (flat) {
                .fn_unbound => |method| if (!self.isPureMethodRequirement(method, resolved.var_)) return false,
                .fn_pure, .fn_effectful, .record, .tuple, .nominal_type, .empty_record, .tag_union, .empty_tag_union => return false,
            },
            .flex, .rigid, .alias, .field_presence, .err => return false,
        }
    }
    return true;
}

/// Whether `method_var` is the type of a method required of a variable in its
/// own signature, under a name without the `!` that an effectful function's
/// name has to end in.
fn isPureMethodRequirement(self: *const TypeWriter, func: Func, method_var: Var) bool {
    for (self.types.sliceVars(func.args)) |arg| {
        if (self.requiresPureMethod(arg, method_var)) return true;
    }
    return self.requiresPureMethod(func.ret, method_var);
}

fn requiresPureMethod(self: *const TypeWriter, dispatcher: Var, method_var: Var) bool {
    const constraints = switch (self.types.resolveVar(dispatcher).desc.content) {
        .flex => |flex| flex.constraints,
        .rigid => |rigid| rigid.constraints,
        .alias, .structure, .field_presence, .err => return false,
    };
    for (self.types.sliceStaticDispatchConstraints(constraints)) |constraint| {
        if (!self.types.callableHasRoot(constraint.fn_var, method_var)) continue;
        if (!std.mem.endsWith(u8, self.getIdent(constraint.fn_name), "!")) return true;
    }
    return false;
}

/// Whether a committed record row can be written in full: it is closed, and
/// no field has a default, which only a nominal type's declaration can give.
fn annotationCanSayRecordRow(self: *TypeWriter, record: Record) bool {
    var row = record;
    while (true) {
        for (self.types.getRecordFieldsSlice(row.fields).items(.presence)) |presence| {
            const presence_var = presence.presenceVar() orelse continue;
            switch (self.types.resolveVar(presence_var).desc.content) {
                .field_presence => |kind| switch (kind) {
                    .required, .optional => {},
                    .defaulted => return false,
                },
                .flex, .rigid, .alias, .structure, .err => return false,
            }
        }
        var ext = self.types.resolveVar(row.ext).desc.content;
        while (ext == .alias) ext = self.types.resolveVar(self.types.getAliasBackingVar(ext.alias)).desc.content;
        switch (ext) {
            .structure => |flat| switch (flat) {
                .empty_record => return true,
                .record => |next| row = next,
                .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .tag_union, .empty_tag_union => return false,
            },
            .flex, .rigid, .alias, .field_presence, .err => return false,
        }
    }
}

/// Whether a committed tag row's end can be written: it is closed, or it is
/// open and nothing else in the type shares or constrains what it is open to.
fn annotationCanSayTagRow(self: *TypeWriter, source: AnnotationSource, tag_union: TagUnion, root_var: Var) std.mem.Allocator.Error!bool {
    var ext_var = tag_union.ext;
    while (true) {
        const ext = self.types.resolveVar(ext_var);
        switch (ext.desc.content) {
            .alias => |alias| ext_var = self.types.getAliasBackingVar(alias),
            .structure => |flat| switch (flat) {
                .empty_tag_union => return true,
                .tag_union => |next| ext_var = next.ext,
                .record, .tuple, .nominal_type, .fn_pure, .fn_effectful, .fn_unbound, .empty_record => return false,
            },
            .flex => |flex| {
                if (flex.constraints.len() > 0 or try self.countVarOccurrences(ext.var_, root_var) > 1) return false;
                // An output position is open without saying so. An input
                // position says `..`, which the definition must quantify.
                return switch (self.polarity) {
                    .pos => true,
                    .neg => source.quantifies and ext.desc.rank == .generalized,
                };
            },
            .rigid, .field_presence, .err => return false,
        }
    }
}

/// Whether a variable's name is one the source wrote, rather than one the
/// compiler made for a variable the source left anonymous.
fn isSourceName(name: []const u8) bool {
    return name.len > 0 and name[0] != '#';
}

/// Writes `method_var`, a method type `receiver` is required to have, with a
/// where clause for every requirement it mentions except `receiver`'s own.
pub fn writeMethodType(self: *TypeWriter, method_var: Var, receiver: Var) error{ OutOfMemory, WriteFailed }!void {
    self.omitted_dispatcher = self.types.resolveVar(receiver).var_;
    defer self.omitted_dispatcher = null;
    try self.write(method_var, .wrap);
}

/// Writes a type variable to the buffer WITHOUT the where clause.
/// Use this for nested types (function arguments, record fields, etc.) where the
/// where clause should only appear at the top level of the complete type, and
/// for a type named inside a sentence. The polarity walk starts at `polarity`,
/// the polarity of the position `var_` occupies.
pub fn writeWithoutConstraints(self: *TypeWriter, var_: Var, polarity: types_mod.Polarity) error{ OutOfMemory, WriteFailed }!void {
    self.reset();
    self.polarity = polarity;
    try self.writeRoot(&self.buf, var_, .wrap, .omitted);
}

/// Writes the where clause containing static dispatch constraints to the buffer.
/// Formats constraints in one of three styles based on line length:
/// 1. All on same line: "where [a.plus : a -> a, b.minus : b -> b]"
/// 2. All on next line: "\n  where [a.plus : a -> a, b.minus : b -> b]"
/// 3. One per line: "\n  where [\n    a.plus : a -> a,\n    b.minus : b -> b,\n  ]"
fn writeWhereClause(self: *TypeWriter, writer: *ByteWrite, root_var: Var, var_len: usize, format: Format) error{ OutOfMemory, WriteFailed }!void {
    // Ensure we have enough temp storage to collect dispatch constraints
    try self.static_dispatch_constraints_tmp.ensureUnusedCapacity(
        self.static_dispatch_constraints.items.len + 2 * self.literal_dispatchers.items.len + 2,
    );

    // Pre-allocate buffer space for constraint strings BEFORE creating the
    // managedWriter, because ensureUnusedCapacity on buf_tmp can reallocate,
    // invalidating the writer's buffer pointer.
    try self.buf_tmp.ensureUnusedCapacity(
        60 + (self.static_dispatch_constraints.items.len + 2 * self.literal_dispatchers.items.len) * 30,
    );

    // Iterate over static dispatch constraints, generating their string representations
    // into a tmp buffer. We don't write directly to the main buffer because we need to
    // sort them alphabetically first and decide on formatting.
    //
    // Use a while loop with index instead of for loop over slice, because
    // writeVar may collect additional constraints into this local display list
    // while printing existing ones. This is NOT unification - we're just reading
    // existing constraint data from nested types and gathering them for display.
    // (e.g., `!=` desugars to `is_eq().not()` - when printing the `is_eq` constraint's
    // return type `f`, we find that `f` has a `not` constraint which we also need to display)
    var total_constraint_len: usize = 0;
    {
        // Use a block scope so the defer syncs buf_tmp before the sort/formatting below.
        // While the writer is active, use tmp_aw.writer.end (not self.buf_tmp.items.len)
        // to track positions, since writes go through the writer's internal state.
        var tmp_aw = collections_mod.managedWriter(&self.buf_tmp);
        defer collections_mod.managedWriterFinish(&tmp_aw, &self.buf_tmp);
        var tmp_writer: *ByteWrite = &tmp_aw.writer;

        var i: usize = 0;
        while (i < self.static_dispatch_constraints.items.len) : (i += 1) {
            const item = self.static_dispatch_constraints.items[i];

            const start = tmp_aw.writer.end;
            if (item.constraint.receiver == .open_row_value) {
                try self.writeRowName(tmp_writer, item.dispatcher_var, root_var);
            } else {
                try self.writeVar(tmp_writer, item.dispatcher_var, root_var);
            }
            const type_name_end = tmp_aw.writer.end;

            try tmp_writer.writeAll(".");
            try tmp_writer.writeAll(self.idents.getText(item.constraint.fn_name));
            try tmp_writer.writeAll(" : ");

            // A where-method signature is its own annotation root, generated
            // at the output polarity: its arguments are inputs and its return
            // an output, whatever position the constrained variable occupies.
            const saved_polarity = self.polarity;
            self.polarity = .pos;
            const saved_display = self.row_value_display;
            self.row_value_display = if (item.constraint.receiver == .open_row_value) if (self.openRowValueOf(item.constraint)) |value| .{
                .value = value,
                .row = self.types.resolveVar(item.dispatcher_var).var_,
            } else null else null;
            try self.writeVar(tmp_writer, item.constraint.fn_var, root_var);
            self.row_value_display = saved_display;
            self.polarity = saved_polarity;

            const constraint_len = tmp_aw.writer.end - start;
            total_constraint_len += constraint_len;

            try self.static_dispatch_constraints_tmp.append(.{
                .fn_name = item.constraint.fn_name,
                .type_name_start = start,
                .type_name_end = type_name_end,
                .start = start,
                .len = constraint_len,
            });
        }

        // A literal's type whose conversion is not a constraint yet prints
        // the requirement that constraint states. One that also has the
        // constraint prints the same text, which shows once.
        for (self.literal_dispatchers.items) |dispatcher| {
            const requirements = [_]struct { present: bool, method: []const u8, before: []const u8, after: []const u8 }{
                .{ .present = dispatcher.literal.hasNumeral(), .method = "from_numeral", .before = " : Numeral -> Try(", .after = ", [InvalidNumeral(Str)])" },
                .{ .present = dispatcher.literal.hasQuote(), .method = "from_quote", .before = " : Str -> Try(", .after = ", [BadQuotedBytes(Str)])" },
            };
            for (requirements) |requirement| {
                if (!requirement.present) continue;
                const fn_name = self.idents.findByString(requirement.method) orelse continue;
                const start = tmp_aw.writer.end;
                try self.writeVar(tmp_writer, dispatcher.var_, root_var);
                const type_name_end = tmp_aw.writer.end;

                try tmp_writer.writeAll(".");
                try tmp_writer.writeAll(requirement.method);
                try tmp_writer.writeAll(requirement.before);
                try self.writeVar(tmp_writer, dispatcher.var_, root_var);
                try tmp_writer.writeAll(requirement.after);

                const constraint_len = tmp_aw.writer.end - start;
                total_constraint_len += constraint_len;

                try self.static_dispatch_constraints_tmp.append(.{
                    .fn_name = fn_name,
                    .type_name_start = start,
                    .type_name_end = type_name_end,
                    .start = start,
                    .len = constraint_len,
                });
            }
        }
    }
    if (self.static_dispatch_constraints_tmp.items.len == 0) return;

    // Sort constraints alphabetically by type name first, then by function name
    std.mem.sort(
        StaticDispatchTmp,
        self.static_dispatch_constraints_tmp.items,
        StaticDispatchTmp.SortCtx{
            .buf_tmp = &self.buf_tmp,
            .idents = self.idents,
        },
        StaticDispatchTmp.sort,
    );

    // Requirements that print identically show once: a type still being
    // checked can hold several uses of one method at the same type.
    var kept: usize = 0;
    for (self.static_dispatch_constraints_tmp.items) |constraint| {
        const text = self.buf_tmp.items[constraint.start..][0..constraint.len];
        if ((try self.constraint_texts.getOrPut(self.gpa, text)).found_existing) {
            total_constraint_len -= constraint.len;
            continue;
        }
        self.static_dispatch_constraints_tmp.items[kept] = constraint;
        kept += 1;
    }
    self.static_dispatch_constraints_tmp.shrinkRetainingCapacity(kept);

    // Calculate line lengths for different formatting options

    // Length of all ", " between constraints
    const separator_len = (self.static_dispatch_constraints_tmp.items.len - 1) * 2; // ", " between each

    // Length of all constraints, separators, plus open/closing brackets
    const constraints_len_if_on_same_line = total_constraint_len + separator_len + 2; // extra two the open/closing []

    const line_len_if_all_on_same_line = var_len + 7 + constraints_len_if_on_same_line; // " where " = 7 charts
    const line_len_if_all_on_next_line = 8 + constraints_len_if_on_same_line; // "  where " = 8 chars

    // Choose formatting style based on line length
    if (line_len_if_all_on_same_line <= 80 or format == .one_line) {
        // All constraints fit on the same line as the type
        // Example: MyType where [plus : a, a -> a, minus : a, a -> a]
        try writer.writeAll(" where [");
        for (self.static_dispatch_constraints_tmp.items, 0..) |constraint, j| {
            if (j > 0) try writer.writeAll(", ");
            try writer.writeAll(self.buf_tmp.items[constraint.start..][0..constraint.len]);
        }
        try writer.writeAll("]");
    } else if (line_len_if_all_on_next_line <= 80) {
        // All constraints fit on the next line
        // Example:
        //   where [plus : a, a -> a, minus : a, a -> a]
        try writer.writeAll("\n  where [");
        for (self.static_dispatch_constraints_tmp.items, 0..) |constraint, j| {
            if (j > 0) try writer.writeAll("\n     , ");
            try writer.writeAll(self.buf_tmp.items[constraint.start..][0..constraint.len]);
        }
        try writer.writeAll("]");
    } else {
        // Each constraint on its own line
        // Example:
        //   where [
        //     plus : a, a -> a,
        //     minus : a, a -> a,
        //   ]
        try writer.writeAll("\n  where [\n    ");
        for (self.static_dispatch_constraints_tmp.items, 0..) |constraint, j| {
            if (j > 0) try writer.writeAll(",\n    ");
            try writer.writeAll(self.buf_tmp.items[constraint.start..][0..constraint.len]);
        }
        try writer.writeAll(",\n  ]");
    }
}

/// Convert a var to a type string, driving the walk to completion on the
/// frame stack.
fn writeVarWithContext(self: *TypeWriter, writer: *ByteWrite, var_: Var, context: TypeContext, root_var: Var) error{ OutOfMemory, WriteFailed }!void {
    const frames_base = self.frames.items.len;
    const seen_base = self.seen.items.len;
    const fields_base = self.scratch_record_fields.items.len;
    const tags_base = self.scratch_tags.items.len;
    // A completed walk drains every buffer back to its entry length. A write
    // or allocation failure mid-walk can leave entries behind, so unwind them
    // here and keep the writer's buffers consistent on both exit paths.
    errdefer {
        while (self.seen.items.len > seen_base) self.popSeen();
        self.frames.items.len = frames_base;
        self.scratch_record_fields.shrinkRetainingCapacity(fields_base);
        self.scratch_tags.shrinkRetainingCapacity(tags_base);
    }

    if (!try self.requestVar(writer, var_, context, root_var)) {
        try self.driveFrames(writer, frames_base, root_var);
    }

    std.debug.assert(self.seen.items.len == seen_base);
}

/// Run suspended steps until the frame stack is back down to `frames_base`.
/// A step either suspends after requesting exactly one child (having already
/// written its own resume state), or finishes without requesting anything—so
/// popping on finish always removes the frame the step ran for.
fn driveFrames(self: *TypeWriter, writer: *ByteWrite, frames_base: usize, root_var: Var) error{ OutOfMemory, WriteFailed }!void {
    while (self.frames.items.len > frames_base) {
        const top = &self.frames.items[self.frames.items.len - 1];
        const finished = switch (top.*) {
            .args => |*frame| try self.stepArgs(writer, frame, root_var),
            .func => |*frame| try self.stepFunc(writer, frame, root_var),
            .record => |*frame| try self.stepRecord(writer, frame, root_var),
            .tag_union => |*frame| try self.stepTagUnion(writer, frame, root_var),
            .tag => |*frame| try self.stepTag(writer, frame, root_var),
        };
        if (finished) {
            self.frames.items.len -= 1;
        }
    }
}

/// Render one var's head: write every byte that precedes its children and
/// either finish it outright (returning true) or push the frame that will
/// render its children (returning false).
fn requestVar(self: *TypeWriter, writer: *ByteWrite, var_: Var, context: TypeContext, root_var: Var) error{ OutOfMemory, WriteFailed }!bool {
    if (@import("builtin").is_test) self.test_work += 1;
    if (@backingInt(var_) >= self.types.len()) {
        // Variable is out of bounds - this can happen with corrupted type data
        try writer.writeAll("Error");
        return true;
    }

    const resolved = self.types.resolveVar(var_);

    if (@backingInt(resolved.var_) >= self.types.len()) {
        // Variable is out of bounds - this can happen with corrupted type data
        try writer.writeAll("Error");
        return true;
    }

    if (self.annotation_source) |source| {
        if (!try self.annotationCanSay(source, resolved, root_var)) {
            try writer.writeAll("_");
            return true;
        }
    }

    // Check if resolution returned an error descriptor - bail immediately
    if (resolved.desc.content == .err) {
        try writer.writeAll("Error");
        return true;
    }

    if (self.row_value_display) |display| {
        if (resolved.isRootedAt(display.value)) {
            try self.writeRowName(writer, display.row, root_var);
            return true;
        }
    }

    if (self.hasSeenVar(resolved.var_)) {
        try writer.writeAll("<RecursiveType>");
        return true;
    }

    try self.pushSeen(resolved.var_);
    if (try self.writeContentHead(writer, resolved.desc.content, var_, resolved.var_, context, root_var)) {
        return false;
    }
    self.popSeen();
    return true;
}

/// Write `content`'s leading bytes with its var already on `seen`. Returns
/// true when a frame was pushed to render children, false when the content
/// had none and the caller must pop `seen` itself.
fn writeContentHead(
    self: *TypeWriter,
    writer: *ByteWrite,
    content: Content,
    var_: Var,
    resolved_var: Var,
    context: TypeContext,
    root_var: Var,
) error{ OutOfMemory, WriteFailed }!bool {
    switch (content) {
        .flex => |flex| {
            const constraints = self.types.sliceStaticDispatchConstraints(flex.constraints);

            try self.writeFlexVarName(writer, var_, context, root_var);

            try self.collectDispatchConstraints(var_, resolved_var, constraints);
            if (flex.literal != .none) try self.collectLiteralDispatcher(resolved_var, flex.literal);
            return false;
        },
        .rigid => |rigid| {
            // The annotation that introduces the variable states what it
            // requires, so an annotation below it only names it.
            if (self.annotation_source != null) {
                try writer.writeAll(self.getIdent(rigid.name));
                return false;
            }
            try self.writeFlexVarName(writer, var_, context, root_var);

            // Useful in debugging to see if a var is rigid or not
            // _ = try writer.print("[r-{}]", .{var_});

            try self.collectDispatchConstraints(var_, resolved_var, self.types.sliceStaticDispatchConstraints(rigid.constraints));
            return false;
        },
        .alias => |alias| return try self.startAlias(writer, alias),
        .field_presence => |field_presence| {
            try writer.writeAll(switch (field_presence) {
                .required => "present",
                .optional => "optional",
                .defaulted => "defaulted",
            });
            return false;
        },
        .structure => |flat_type| {
            // A function type in a tuple needs its own parens as well:
            // `(a, b -> c)` is the type of a function with two arguments.
            const should_wrap_in_parens = ((context == .FunctionArgument or context == .FunctionReturn or context == .TupleFieldContent) and (flat_type == .fn_effectful or flat_type == .fn_pure or flat_type == .fn_unbound));
            if (should_wrap_in_parens) {
                try writer.writeAll("(");
            }

            const pushed = try self.startFlatType(writer, flat_type, resolved_var, root_var, should_wrap_in_parens);
            // Only function content ever wraps, and a function always suspends
            // on the frame that closes the paren after its return type.
            std.debug.assert(pushed or !should_wrap_in_parens);
            return pushed;
        },
        .err => {
            try writer.writeAll("Error");
            return false;
        },
    }
}

fn writeVar(self: *TypeWriter, writer: *ByteWrite, var_: Var, root_var: Var) error{ OutOfMemory, WriteFailed }!void {
    try self.writeVarWithContext(writer, var_, .General, root_var);
}

/// Write an alias type's name, and push the frame for its arguments when it
/// has any.
fn startAlias(self: *TypeWriter, writer: *ByteWrite, alias: Alias) error{ OutOfMemory, WriteFailed }!bool {
    if (self.annotation_source) |source| {
        // Null was answered before this node was reached.
        try writer.writeAll((try source.typeName(source.ctx, .{ .origin_module = alias.origin_module, .statement = alias.source_decl.statement })).?);
    } else {
        try writer.writeAll(self.getDisplayName(alias.ident.ident_idx));
    }
    // An alias stores its backing var as the first element of its span, so
    // its arguments are the span with that element dropped.
    var args = alias.vars.nonempty;
    args.dropFirstElem();
    args.count = alias.source_arg_count;
    if (args.len() == 0) return false;
    try writer.writeAll("(");
    try self.frames.append(.{ .args = .{ .vars = args, .context = .General } });
    return true;
}

/// Write a flat type's leading bytes, returning true when a frame was pushed.
fn startFlatType(
    self: *TypeWriter,
    writer: *ByteWrite,
    flat_type: FlatType,
    flat_type_var: Var,
    root_var: Var,
    wrap_in_parens: bool,
) error{ OutOfMemory, WriteFailed }!bool {
    switch (flat_type) {
        .tuple => |tuple| return try self.startTuple(writer, tuple),
        .nominal_type => |nominal_type| return try self.startNominalType(writer, nominal_type),
        .fn_pure => |func| return try self.startFunc(writer, func, " -> ", wrap_in_parens),
        .fn_effectful => |func| return try self.startFunc(writer, func, " => ", wrap_in_parens),
        .fn_unbound => |func| {
            const state = try self.effects.resolve(self.types, flat_type_var);
            return self.startFunc(writer, func, if (state == .effectful) " => " else " -> ", wrap_in_parens);
        },
        .record => |record| return try self.startRecord(writer, record, flat_type_var, root_var),
        .empty_record => {
            try writer.writeAll("{}");
            return false;
        },
        .tag_union => |tag_union| return try self.startTagUnion(writer, tag_union, flat_type_var),
        .empty_tag_union => {
            try writer.writeAll("[]");
            return false;
        },
    }
}

/// Write a tuple type's opening paren, and push the frame for its elements.
fn startTuple(self: *TypeWriter, writer: *ByteWrite, tuple: Tuple) error{ OutOfMemory, WriteFailed }!bool {
    try writer.writeAll("(");
    try self.frames.append(.{ .args = .{ .vars = tuple.elems, .context = .TupleFieldContent } });
    return true;
}

/// Write a nominal type's name, and push the frame for its arguments when it
/// has any.
fn startNominalType(self: *TypeWriter, writer: *ByteWrite, nominal_type: NominalType) error{ OutOfMemory, WriteFailed }!bool {
    if (self.annotation_source) |source| {
        // Null was answered before this node was reached.
        try writer.writeAll((try source.typeName(source.ctx, .{ .origin_module = nominal_type.origin_module, .statement = nominal_type.statement() })).?);
    } else {
        try writer.writeAll(self.getDisplayName(nominal_type.ident.ident_idx));
    }
    const args = self.displayedNominalArgs(nominal_type);
    if (args.len() == 0) return false;
    try writer.writeAll("(");
    try self.frames.append(.{ .args = .{ .vars = args, .context = .General } });
    return true;
}

/// The arguments a nominal application shows: its declared ones. A
/// declaration in a function body's trailing context arguments (design.md
/// "Body-Local Type Context") are never written.
fn displayedNominalArgs(self: *const TypeWriter, nominal_type: NominalType) Var.SafeList.Range {
    var args = nominal_type.args;
    args.count = @intCast(self.types.nominalDeclaredArgs(nominal_type).len);
    return args;
}

/// Write a function type's leading bytes and push the frame that renders its
/// arguments, arrow, and return type.
fn startFunc(
    self: *TypeWriter,
    writer: *ByteWrite,
    func: Func,
    arrow: []const u8,
    wrap_in_parens: bool,
) error{ OutOfMemory, WriteFailed }!bool {
    if (func.args.len() == 0) {
        try writer.writeAll("()");
    }
    try self.frames.append(.{ .func = .{
        .args = func.args,
        .ret = func.ret,
        .arrow = arrow,
        .wrap_in_parens = wrap_in_parens,
        .saved_polarity = self.polarity,
    } });
    return true;
}

/// Collect and sort a record row, write its opening bytes, and push the frame
/// that renders its fields and extension. A row that turns out to be closed
/// and empty renders as `{}` with no frame at all.
fn startRecord(
    self: *TypeWriter,
    writer: *ByteWrite,
    record: Record,
    row_var: Var,
    root_var: Var,
) error{ OutOfMemory, WriteFailed }!bool {
    const fields_base: u32 = @intCast(self.scratch_record_fields.items.len);

    const ext = try self.gatherRow(.record, record.fields, record.ext, row_var);
    const gathered_fields = self.scratch_record_fields.items[fields_base..];
    const num_fields = gathered_fields.len;

    std.mem.sort(types_mod.RecordField, gathered_fields, self.idents, comptime types_mod.RecordField.sortByNameAsc);

    // A nameless flex tail is named exactly when the row it stands for is
    // shared with another position of the rendered type.
    const flex_ext_occurrences: usize = switch (ext) {
        .flex => |flex| if (flex.payload.name == null)
            try self.countVarOccurrences(flex.var_, root_var)
        else
            0,
        .rigid, .invalid, .empty_record => 0,
    };

    if (num_fields == 0) {
        const has_ext = switch (ext) {
            .flex => |flex| flex.payload.name != null or flex_ext_occurrences > 1,
            .rigid => true,
            .invalid, .empty_record => false,
        };
        if (!has_ext) {
            self.scratch_record_fields.shrinkRetainingCapacity(fields_base);
            try writer.writeAll("{}");
            return false;
        }
    }

    try writer.writeAll("{ ");
    try self.frames.append(.{ .record = .{
        .fields_base = fields_base,
        .fields_count = @intCast(num_fields),
        .ext = ext,
        .ext_var = record.ext,
        .flex_ext_occurrences = flex_ext_occurrences,
    } });
    return true;
}

/// Collect and sort a tag-union row, write its opening bracket, and push the
/// frame that renders its tags and extension.
fn startTagUnion(
    self: *TypeWriter,
    writer: *ByteWrite,
    tag_union: TagUnion,
    row_var: Var,
) error{ OutOfMemory, WriteFailed }!bool {
    // Bounds check the tags range before iterating. A range holding no tags
    // addresses no row, so only a range with tags can reach past the column.
    const tags_start_idx = @backingInt(tag_union.tags.start);
    const tags_len = self.types.tags.len();
    if (tag_union.tags.count != 0 and (tags_start_idx >= tags_len or tags_start_idx + tag_union.tags.count > tags_len)) {
        try writer.writeAll("[Error]");
        return false;
    }

    const tags_base: u32 = @intCast(self.scratch_tags.items.len);

    const ext = try self.gatherRow(.tag_union, tag_union.tags, tag_union.ext, row_var);
    const gathered_tags = self.scratch_tags.items[tags_base..];
    const num_tags = gathered_tags.len;

    std.mem.sort(types_mod.Tag, gathered_tags, self.idents, comptime types_mod.Tag.sortByNameAsc);

    try writer.writeAll("[");
    try self.frames.append(.{ .tag_union = .{
        .tags_base = tags_base,
        .tags_count = @intCast(num_tags),
        .ext = ext,
        .ext_var = tag_union.ext,
    } });
    return true;
}

/// Write a single tag's name, and push the frame for its payload when it has
/// one.
fn requestTag(self: *TypeWriter, writer: *ByteWrite, tag: Tag) error{ OutOfMemory, WriteFailed }!bool {
    try writer.writeAll(self.getIdent(tag.name));
    if (tag.args.len() == 0) return true;
    try writer.writeAll("(");
    try self.frames.append(.{ .tag = .{ .args = tag.args } });
    return false;
}

fn stepArgs(self: *TypeWriter, writer: *ByteWrite, frame: *ArgsFrame, root_var: Var) error{ OutOfMemory, WriteFailed }!bool {
    while (true) {
        if (frame.idx < frame.vars.len()) {
            if (frame.idx > 0) try writer.writeAll(", ");
            const child = self.varAt(frame.vars, frame.idx);
            const context = frame.context;
            frame.idx += 1;
            if (!try self.requestVar(writer, child, context, root_var)) return false;
            continue;
        }
        try writer.writeAll(")");
        self.popSeen();
        return true;
    }
}

fn stepFunc(self: *TypeWriter, writer: *ByteWrite, frame: *FuncFrame, root_var: Var) error{ OutOfMemory, WriteFailed }!bool {
    while (true) {
        switch (frame.stage) {
            .args => {
                if (frame.idx < frame.args.len()) {
                    if (frame.idx > 0) try writer.writeAll(", ");
                    const arg = self.varAt(frame.args, frame.idx);
                    frame.idx += 1;
                    // Argument positions flip the surrounding polarity.
                    self.polarity = frame.saved_polarity.flip();
                    if (!try self.requestVar(writer, arg, .FunctionArgument, root_var)) return false;
                    continue;
                }
                try writer.writeAll(frame.arrow);
                self.polarity = frame.saved_polarity;
                frame.stage = .ret;
            },
            .ret => {
                const ret = frame.ret;
                frame.stage = .done;
                // The return position keeps the surrounding polarity.
                self.polarity = frame.saved_polarity;
                if (!try self.requestVar(writer, ret, .FunctionReturn, root_var)) return false;
            },
            .done => {
                if (frame.wrap_in_parens) try writer.writeAll(")");
                self.polarity = frame.saved_polarity;
                self.popSeen();
                return true;
            },
        }
    }
}

fn writeRecordFieldSeparator(self: *TypeWriter, writer: *ByteWrite, presence: RecordField.Presence) error{WriteFailed}!void {
    try writer.writeAll(switch (presence.decode()) {
        .required => ": ",
        .unknown => |unknown| switch (self.types.resolveVar(unknown.presence).desc.content) {
            .field_presence => |resolved| switch (resolved) {
                .required, .defaulted => ": ",
                .optional => " ?: ",
            },
            .flex, .rigid, .alias, .structure, .err => ": ",
        },
    });
}

fn writeFieldDefaultSuffix(self: *TypeWriter, writer: *ByteWrite, presence: RecordField.Presence) error{WriteFailed}!void {
    const unknown = switch (presence.decode()) {
        .required => return,
        .unknown => |value| value,
    };
    const id = switch (self.types.resolveVar(unknown.presence).desc.content) {
        .field_presence => |resolved| switch (resolved) {
            .defaulted => |id| id,
            .required, .optional => return,
        },
        .flex, .rigid, .alias, .structure, .err => return,
    };
    try writer.writeAll(" ?? ");
    if (self.mb_default_source) |resolve| {
        if (resolve(self.default_source_ctx, id)) |snippet| {
            try writer.writeAll(snippet);
            return;
        }
    }
    try writer.writeAll("…");
}

fn stepRecord(self: *TypeWriter, writer: *ByteWrite, frame: *RecordFrame, root_var: Var) error{ OutOfMemory, WriteFailed }!bool {
    while (true) {
        switch (frame.stage) {
            .fields => {
                if (frame.idx < frame.fields_count) {
                    if (frame.idx > 0) try writer.writeAll(", ");
                    // Re-read from the scratch list every iteration: rendering
                    // a field's type can append to (and reallocate)
                    // scratch_record_fields, which invalidates any slice held
                    // across iterations.
                    const field = self.scratch_record_fields.items[frame.fields_base + frame.idx];
                    try writer.writeAll(self.getIdent(field.name));
                    try self.writeRecordFieldSeparator(writer, field.presence);
                    frame.stage = .after_field;
                    if (!try self.requestVar(writer, field.presence.typeVar(), .RecordFieldContent, root_var)) return false;
                    continue;
                }
                self.scratch_record_fields.shrinkRetainingCapacity(frame.fields_base);
                frame.stage = .ext;
            },
            .after_field => {
                const field = self.scratch_record_fields.items[frame.fields_base + frame.idx];
                try self.writeFieldDefaultSuffix(writer, field.presence);
                frame.idx += 1;
                frame.stage = .fields;
            },
            .ext => {
                switch (frame.ext) {
                    .flex => |flex| {
                        if (frame.fields_count > 0) try writer.writeAll(", ");
                        try writer.writeAll("..");

                        if (self.holdsOpenRowValue(flex.var_)) {
                            try self.writeRowName(writer, flex.var_, root_var);
                        } else if (flex.payload.name) |ident_idx| {
                            const name = self.getIdent(ident_idx);
                            // Suppress internal names (e.g. #open_ext_0 from anonymous `..`)
                            if (name.len > 0 and name[0] != '#') {
                                try self.writeFlexVarName(writer, flex.var_, .RecordExtension, root_var);
                            }
                        } else {
                            if (frame.flex_ext_occurrences > 1) {
                                try self.writeFlexVarName(writer, flex.var_, .RecordExtension, root_var);
                            }
                        }

                        // Since don't recurse above, we must capture the static dispatch
                        // constraints directly
                        try self.collectDispatchConstraints(flex.var_, flex.var_, self.types.sliceStaticDispatchConstraints(flex.payload.constraints));
                    },
                    .rigid => |rigid| {
                        if (frame.fields_count > 0) try writer.writeAll(", ");
                        try writer.writeAll("..");
                        const name = self.getIdent(rigid.name);
                        // Suppress internal names (e.g. #open_ext_0 from anonymous `..`)
                        if (name.len == 0 or name[0] != '#') {
                            try self.writeFlexVarName(writer, frame.ext_var, .RecordExtension, root_var);
                        }

                        // Since don't recurse above, we must capture the static dispatch
                        // constraints directly
                        try self.collectDispatchConstraints(frame.ext_var, self.types.resolveVar(frame.ext_var).var_, self.types.sliceStaticDispatchConstraints(rigid.constraints));
                    },
                    .invalid, .empty_record => {},
                }

                try writer.writeAll(" }");
                self.popSeen();
                return true;
            },
        }
    }
}

fn stepTagUnion(self: *TypeWriter, writer: *ByteWrite, frame: *TagUnionFrame, root_var: Var) error{ OutOfMemory, WriteFailed }!bool {
    while (true) {
        switch (frame.stage) {
            .tags => {
                if (frame.idx < frame.tags_count) {
                    if (frame.idx > 0) try writer.writeAll(", ");
                    // Re-read from the scratch list every iteration: rendering
                    // a tag's payload can append to (and reallocate)
                    // scratch_tags, which invalidates any slice held across
                    // iterations.
                    const tag = self.scratch_tags.items[frame.tags_base + frame.idx];
                    frame.idx += 1;
                    if (!try self.requestTag(writer, tag)) return false;
                    continue;
                }
                self.scratch_tags.shrinkRetainingCapacity(frame.tags_base);
                frame.stage = .ext;
            },
            .ext => {
                frame.stage = .done;
                switch (frame.ext) {
                    .flex => |flex| {
                        // An unshared, unconstrained flex ext in an output
                        // position is that position's implicit openness (an
                        // instantiated `..`)—hide it, named or not. Openness is
                        // still shown in input positions, and when the ext var is
                        // shared or constrained elsewhere in the type (where it
                        // carries real information).
                        const display: enum { hidden, anonymous, source_name, generated_name, row_name } = blk: {
                            if (self.holdsOpenRowValue(flex.var_)) break :blk .row_name;
                            const implicit_openness = self.polarity == .pos and flex.payload.constraints.len() == 0;
                            if (flex.payload.name) |ident_idx| {
                                const name = self.getIdent(ident_idx);
                                if (name.len > 0 and name[0] != '#') {
                                    // A name says nothing an anonymous
                                    // extension here would not: hide it too.
                                    if (implicit_openness and (try self.countVarOccurrences(flex.var_, root_var)) <= 1) break :blk .hidden;
                                    break :blk .source_name;
                                }
                                // A compiler-internal name (#others from `..`)
                                // is suppressed; the `..` itself is kept in
                                // input positions.
                                if (implicit_openness and (try self.countVarOccurrences(flex.var_, root_var)) <= 1) break :blk .hidden;
                                break :blk .anonymous;
                            }
                            if (implicit_openness and (try self.countVarOccurrences(flex.var_, root_var)) <= 1) break :blk .hidden;
                            // A shown tail's constraints name it in the
                            // `where` clause, so it is named here too.
                            if ((try self.countVarOccurrences(flex.var_, root_var)) > 1) break :blk .generated_name;
                            break :blk .anonymous;
                        };

                        if (display != .hidden) {
                            if (frame.tags_count > 0) try writer.writeAll(", ");
                            try writer.writeAll("..");
                            switch (display) {
                                .hidden, .anonymous => {},
                                .row_name => try self.writeRowName(writer, flex.var_, root_var),
                                .source_name, .generated_name => try self.writeFlexVarName(writer, flex.var_, .TagUnionExtension, root_var),
                            }
                        }

                        if (display != .hidden) {
                            try self.collectDispatchConstraints(flex.var_, flex.var_, self.types.sliceStaticDispatchConstraints(flex.payload.constraints));
                        }
                    },
                    .rigid => |rigid| {
                        const name = self.getIdent(rigid.name);
                        // A polarity marker (an alias declaration body's
                        // deferred extension) is written closed, so it displays
                        // closed. Every other rigid ext is real openness the
                        // author wrote (`..` in an input position, or a named
                        // extension) and is shown; its internal name (#others
                        // from an anonymous `..`) is suppressed.
                        if (!std.mem.eql(u8, name, types_mod.polarity_var_text)) {
                            if (frame.tags_count > 0) try writer.writeAll(", ");
                            try writer.writeAll("..");
                            if (name.len > 0 and name[0] != '#') try self.writeFlexVarName(writer, frame.ext_var, .TagUnionExtension, root_var);

                            try self.collectDispatchConstraints(frame.ext_var, self.types.resolveVar(frame.ext_var).var_, self.types.sliceStaticDispatchConstraints(rigid.constraints));
                        }
                    },
                    .empty_tag_union, .err, .invalid => {},
                }
            },
            .done => {
                try writer.writeAll("]");
                self.popSeen();
                return true;
            },
        }
    }
}

fn stepTag(self: *TypeWriter, writer: *ByteWrite, frame: *TagFrame, root_var: Var) error{ OutOfMemory, WriteFailed }!bool {
    while (true) {
        if (frame.idx < frame.args.len()) {
            if (frame.idx > 0) try writer.writeAll(", ");
            const arg = self.varAt(frame.args, frame.idx);
            frame.idx += 1;
            if (!try self.requestVar(writer, arg, .General, root_var)) return false;
            continue;
        }
        try writer.writeAll(")");
        return true;
    }
}

const RowKind = enum { record, tag_union };

fn RowEntries(comptime kind: RowKind) type {
    return switch (kind) {
        .record => RecordField.SafeMultiList.Range,
        .tag_union => Tag.SafeMultiList.Range,
    };
}

fn RowTail(comptime kind: RowKind) type {
    return switch (kind) {
        .record => RecordExt,
        .tag_union => TagUnionExt,
    };
}

/// Append one row part's entries to the row gathered from `row_start`. A label
/// already gathered from an outer part names the same field or tag (design.md
/// "Row Union Normalization"), and the row means what it would mean with only
/// the innermost occurrence, so that occurrence replaces the outer one.
fn appendRowEntries(self: *TypeWriter, comptime kind: RowKind, entries: RowEntries(kind), row_start: usize) std.mem.Allocator.Error!void {
    const scratch = switch (kind) {
        .record => &self.scratch_record_fields,
        .tag_union => &self.scratch_tags,
    };
    const slice = switch (kind) {
        .record => self.types.getRecordFieldsSlice(entries),
        .tag_union => self.types.getTagsSlice(entries),
    };
    const outer_end = scratch.items.len;
    try scratch.ensureUnusedCapacity(slice.len);
    for (0..slice.len) |index| {
        const entry = slice.get(index);
        for (scratch.items[row_start..outer_end]) |*outer| {
            if (outer.name.eql(entry.name)) {
                outer.* = entry;
                break;
            }
        } else scratch.appendAssumeCapacity(entry);
    }
}

/// Collect a row's entries and every entry its extension chain contributes,
/// following aliases, into the kind's scratch list.
fn gatherRow(
    self: *TypeWriter,
    comptime kind: RowKind,
    entries: RowEntries(kind),
    initial_ext: Var,
    row_var: Var,
) std.mem.Allocator.Error!RowTail(kind) {
    const row_start = switch (kind) {
        .record => self.scratch_record_fields.items.len,
        .tag_union => self.scratch_tags.items.len,
    };
    try self.appendRowEntries(kind, entries, row_start);

    var ext = initial_ext;
    self.ext_seen.clearRetainingCapacity();
    // The row whose entries were just collected counts as reached, so a chain
    // that loops back through the starting row stops there instead of
    // collecting that row's own entries a second time.
    try self.ext_seen.put(row_var, {});
    while (true) {
        const resolved = self.types.resolveVar(ext);
        // An extension chain that returns to a row it already collected has
        // contributed every entry it can, and would otherwise contribute them
        // forever. Terminating on the revisit is what bounds this collection
        // for a cyclic row; a row that terminates on its own never revisits.
        if ((try self.ext_seen.getOrPut(resolved.var_)).found_existing) return .invalid;
        switch (resolved.desc.content) {
            .flex => |flex| {
                // An uncommitted record tail stands for no field a program
                // can read, so it renders as the closed row it reads as
                // (design.md "Uncommitted Record Tails").
                if (kind == .record and resolved.desc.flags.uncommitted_record_tail) return .empty_record;
                return .{ .flex = .{ .var_ = resolved.var_, .payload = flex } };
            },
            .rigid => |rigid| return .{ .rigid = rigid },
            .alias => |alias| ext = self.types.getAliasBackingVar(alias),
            .structure => |flat_type| switch (kind) {
                .record => switch (flat_type) {
                    .record => |ext_record| {
                        try self.appendRowEntries(.record, ext_record.fields, row_start);
                        ext = ext_record.ext;
                    },
                    .empty_record => return .empty_record,
                    .tuple,
                    .nominal_type,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .tag_union,
                    .empty_tag_union,
                    => return .invalid,
                },
                .tag_union => switch (flat_type) {
                    .tag_union => |ext_tag_union| {
                        try self.appendRowEntries(.tag_union, ext_tag_union.tags, row_start);
                        ext = ext_tag_union.ext;
                    },
                    .empty_tag_union => return .empty_tag_union,
                    .record,
                    .tuple,
                    .nominal_type,
                    .fn_pure,
                    .fn_effectful,
                    .fn_unbound,
                    .empty_record,
                    => return .invalid,
                },
            },
            .field_presence => return .invalid,
            .err => return switch (kind) {
                .record => .invalid,
                .tag_union => .err,
            },
        }
    }
}

/// Write a single tag, driving the walk to completion on the frame stack.
fn writeTag(self: *TypeWriter, writer: *ByteWrite, tag: Tag, root_var: Var) error{ OutOfMemory, WriteFailed }!void {
    const frames_base = self.frames.items.len;
    const seen_base = self.seen.items.len;
    const fields_base = self.scratch_record_fields.items.len;
    const tags_base = self.scratch_tags.items.len;
    errdefer {
        while (self.seen.items.len > seen_base) self.popSeen();
        self.frames.items.len = frames_base;
        self.scratch_record_fields.shrinkRetainingCapacity(fields_base);
        self.scratch_tags.shrinkRetainingCapacity(tags_base);
    }

    if (!try self.requestTag(writer, tag)) {
        try self.driveFrames(writer, frames_base, root_var);
    }

    std.debug.assert(self.seen.items.len == seen_base);
}

/// Format a single tag and return the result as a string slice.
/// The returned slice is only valid until the next call to any write method.
pub fn writeTagGet(self: *TypeWriter, tag: Tag, root_var: Var) error{ OutOfMemory, WriteFailed }![]const u8 {
    self.reset();
    var aw = collections_mod.managedWriter(&self.buf);
    try self.writeTag(&aw.writer, tag, root_var);
    collections_mod.managedWriterFinish(&aw, &self.buf);
    return self.get();
}

/// Record a literal's type whose conversion requirement is not a constraint
/// yet, once per rendering.
fn collectLiteralDispatcher(self: *TypeWriter, root: Var, literal: types_mod.Flex.Literal) error{OutOfMemory}!void {
    if (self.omit_literal_conversion_constraints or self.omitted_dispatcher == root) return;
    for (self.literal_dispatchers.items) |existing| {
        if (types_mod.sameOccurrence(existing.var_, root)) return;
    }
    try self.literal_dispatchers.append(.{ .var_ = root, .literal = literal });
}

/// Whether this rendering has requirements to print after the type.
fn hasWhereClause(self: *const TypeWriter) bool {
    return self.static_dispatch_constraints.items.len > 0 or self.literal_dispatchers.items.len > 0;
}

/// Append a constraint with its dispatcher var to the list, if it doesn't already exist
fn collectDispatchConstraints(self: *TypeWriter, dispatcher_var: Var, root: Var, constraints: []const types_mod.StaticDispatchConstraint) error{ OutOfMemory, WriteFailed }!void {
    if (constraints.len == 0 or self.omitted_dispatcher == root) return;
    if ((try self.collected_dispatchers.getOrPut(root)).found_existing) return;
    for (constraints) |constraint| try self.appendStaticDispatchConstraint(dispatcher_var, constraint);
}

fn appendStaticDispatchConstraint(self: *TypeWriter, dispatcher_var: Var, constraint_to_add: types_mod.StaticDispatchConstraint) error{ OutOfMemory, WriteFailed }!void {
    if (@import("builtin").is_test) self.test_work += 1;
    if (self.omit_literal_conversion_constraints and constraint_to_add.origin == .from_literal) return;
    if (self.omitted_dispatcher) |omitted| {
        if (self.types.classHasRoot(dispatcher_var, omitted)) return;
    }
    const key = (@as(u64, @as(u32, @bitCast(constraint_to_add.fn_name))) << 32) | @backingInt(constraint_to_add.fn_var);
    if ((try self.constraint_keys.getOrPutContext(self.gpa, key, .{ .writer = self })).found_existing) return;
    try self.static_dispatch_constraints.append(.{
        .dispatcher_var = dispatcher_var,
        .constraint = constraint_to_add,
    });
}

/// Generate a name for a flex var that may appear multiple times in the type
pub fn writeFlexVarName(self: *TypeWriter, writer: *ByteWrite, var_: Var, context: TypeContext, root_var: Var) error{ OutOfMemory, WriteFailed }!void {
    const resolved = self.types.resolveVar(var_);
    const resolved_var = resolved.var_;

    // If resolved var is out of bounds, it's corrupted - just write a simple name
    if (@backingInt(resolved_var) >= self.types.len()) {
        try writer.writeAll("_");
        try self.generateContextualName(writer, context);
        return;
    }
    // Check if we've seen this flex var before.
    if (self.flex_var_names_map.get(resolved_var)) |range| {
        // If so, then use that name
        try writer.writeAll(
            self.flex_var_names.items[range.start..range.end],
        );
        return;
    }
    // A variable that is written once is marked with an underscore. One with a
    // requirement is written again in the `where` clause, which accepts no
    // such name.
    const singleton = resolved.desc.content == .flex and
        (try self.countVarOccurrences(resolved_var, root_var)) <= 1 and !self.showsRequirement(resolved_var, resolved.desc.content.flex);
    const source_id: ?Ident.Idx = switch (resolved.desc.content) {
        .flex => |flex| flex.name,
        .rigid => |rigid| rigid.name,
        .alias, .field_presence, .structure, .err => null,
    };
    const start = self.flex_var_names.items.len;
    var preferred = if (source_id) |id| self.getIdent(id) else "";
    if (!singleton and resolved.desc.content == .flex) preferred = withoutUnderscore(preferred);
    while (true) {
        var aw = collections_mod.managedWriter(&self.flex_var_names);
        if (singleton and !std.mem.startsWith(u8, preferred, "_")) try aw.writer.writeAll("_");
        if (preferred.len != 0 and preferred[0] != '#') {
            try aw.writer.writeAll(preferred);
        } else {
            try self.generateContextualName(&aw.writer, if (singleton) context else .General);
        }
        collections_mod.managedWriterFinish(&aw, &self.flex_var_names);
        const range: FlexVarNameRange = .{ .start = start, .end = self.flex_var_names.items.len };
        if (!(try self.used_names.getOrPutContext(self.gpa, range, .{ .bytes = self.flex_var_names.items })).found_existing) {
            try self.flex_var_names_map.put(resolved_var, range);
            return writer.writeAll(self.flex_var_names.items[start..]);
        }
        self.flex_var_names.shrinkRetainingCapacity(start);
        preferred = "";
    }
}

/// Whether this rendering's `where` clause has a requirement on `flex`.
fn showsRequirement(self: *const TypeWriter, resolved_var: Var, flex: types_mod.Flex) bool {
    if (self.omitted_dispatcher == resolved_var) return false;
    for (self.types.sliceStaticDispatchConstraints(flex.constraints)) |constraint| {
        if (!(self.omit_literal_conversion_constraints and constraint.origin == .from_literal)) return true;
    }
    return false;
}

/// The name a variable goes by where it is written more than once: a source
/// name loses the underscore that marks it as written once. What is left may
/// be no name at all (`_1`, `_if`), and then the variable has none.
fn withoutUnderscore(name: []const u8) []const u8 {
    const bare = std.mem.trimStart(u8, name, "_");
    if (bare.len == name.len) return name;
    if (bare.len == 0 or !std.ascii.isLower(bare[0]) or base.Ident.isReservedWord(bare)) return "";
    return bare;
}

/// Count how many times a variable appears in a type. One walk of `root_var`
/// counts every var it reaches, and later questions about the same root read
/// those counts.
fn countVarOccurrences(self: *TypeWriter, search_var: Var, root_var: Var) std.mem.Allocator.Error!usize {
    if (self.occurrence_counts_root != root_var) {
        self.occurrence_counts_root = null;
        self.occurrence_counts.clearRetainingCapacity();
        try self.countAllOccurrences(root_var);
        self.occurrence_counts_root = root_var;
    }
    return self.occurrence_counts.get(search_var) orelse 0;
}

/// Count every var's occurrences in `root_var`, driving the count on the
/// frame stack rather than the native one.
///
/// The seen set is a PATH set, not a global visited set: a var is recorded
/// while its own subtree is being counted and released when that subtree
/// finishes, so a node reachable by several distinct paths is counted once
/// per path. That is what makes the count an occurrence count rather than a
/// node count, and it is what the naming decisions here read.
fn countAllOccurrences(self: *TypeWriter, root_var: Var) std.mem.Allocator.Error!void {
    self.seen_count_var_occurrences.clearRetainingCapacity();
    self.count_frames.clearRetainingCapacity();
    self.count_pending.clearRetainingCapacity();
    self.seen_count_set.clearRetainingCapacity();

    // An aborted count leaves its own sets behind; draining them here keeps
    // the entry above free for every later naming decision.
    errdefer {
        self.seen_count_var_occurrences.clearRetainingCapacity();
        self.count_frames.clearRetainingCapacity();
        self.count_pending.clearRetainingCapacity();
        self.seen_count_set.clearRetainingCapacity();
    }

    if (!try self.countRequest(root_var)) {
        while (self.count_frames.items.len > 0) {
            const frame = &self.count_frames.items[self.count_frames.items.len - 1];
            if (frame.idx < frame.count) {
                const child = self.count_pending.items[frame.base + frame.idx];
                frame.idx += 1;
                _ = try self.countRequest(child);
                continue;
            }
            self.count_pending.shrinkRetainingCapacity(frame.base);
            self.popSeenCount();
            self.count_frames.items.len -= 1;
        }
    }
}

/// Visit one var of the occurrence count: tally it, then either finish it
/// outright (returning true) or push the frame that will visit its children
/// (returning false).
fn countRequest(self: *TypeWriter, current_var: Var) std.mem.Allocator.Error!bool {
    if (@import("builtin").is_test) self.test_work += 1;
    if (@backingInt(current_var) >= self.types.len()) return true;

    const resolved = self.types.resolveVar(current_var);

    // If resolution returned an error descriptor, stop traversing
    if (resolved.desc.content == .err) {
        return true;
    }

    const occurrences = try self.occurrence_counts.getOrPut(resolved.var_);
    occurrences.value_ptr.* = if (occurrences.found_existing) occurrences.value_ptr.* + 1 else 1;
    // A deferred literal's type also occurs in the conversion requirement it
    // prints with, so it is named like any variable that occurs twice.
    switch (resolved.desc.content) {
        .flex => |flex| if (flex.literal != .none and !occurrences.found_existing) {
            occurrences.value_ptr.* += 1;
        },
        .rigid, .alias, .structure, .field_presence, .err => {},
    }

    // Check if we've already seen this var on the path we are on
    // This avoids infinite recursion
    if (self.seen_count_set.contains(resolved.var_)) return true;

    // Record that we've seen this var
    try self.pushSeenCount(resolved.var_);

    const children_base: u32 = @intCast(self.count_pending.items.len);
    try self.collectCountChildren(resolved.desc.content);
    const child_count = self.count_pending.items.len - children_base;
    if (child_count == 0) {
        self.popSeenCount();
        return true;
    }
    try self.count_frames.append(.{ .base = children_base, .count = @intCast(child_count) });
    return false;
}

fn pushSeenCount(self: *TypeWriter, var_: Var) std.mem.Allocator.Error!void {
    try self.seen_count_var_occurrences.ensureUnusedCapacity(1);
    try self.seen_count_set.put(var_, {});
    self.seen_count_var_occurrences.appendAssumeCapacity(var_);
}

fn popSeenCount(self: *TypeWriter) void {
    const var_ = self.seen_count_var_occurrences.pop().?;
    _ = self.seen_count_set.remove(var_);
}

/// Append every child the occurrence count visits from `content`, in the
/// order the count visits them, onto the pending run.
fn collectCountChildren(self: *TypeWriter, content: Content) std.mem.Allocator.Error!void {
    switch (content) {
        inline .flex, .rigid => |flex| {
            const constraints = self.types.sliceStaticDispatchConstraints(flex.constraints);
            for (constraints) |constraint| {
                try self.count_pending.append(constraint.fn_var);
            }
        },
        .alias => |alias| {
            // For aliases, we only count occurrences in the type arguments
            var args_iter = self.types.iterAliasArgs(alias);
            while (args_iter.next()) |arg_var| {
                try self.count_pending.append(arg_var);
            }
        },
        .structure => |flat_type| {
            try self.collectCountChildrenInFlatType(flat_type);
        },
        .field_presence => {},
        .err => {},
    }
}

fn collectCountChildrenInFlatType(self: *TypeWriter, flat_type: FlatType) std.mem.Allocator.Error!void {
    switch (flat_type) {
        .empty_record, .empty_tag_union => {},
        .tuple => |tuple| {
            try self.count_pending.appendSlice(self.types.sliceVars(tuple.elems));
        },
        .nominal_type => |nominal_type| {
            try self.count_pending.appendSlice(self.types.sliceVars(self.displayedNominalArgs(nominal_type)));
        },
        .fn_pure, .fn_effectful, .fn_unbound => |func| {
            try self.count_pending.appendSlice(self.types.sliceVars(func.args));
            try self.count_pending.append(func.ret);
        },
        .record => |record| {
            const fields = self.types.getRecordFieldsSlice(record.fields);
            for (fields.items(.presence)) |presence| {
                try self.count_pending.append(presence.typeVar());
                if (presence.presenceVar()) |presence_var| try self.count_pending.append(presence_var);
            }
            try self.count_pending.append(record.ext);
        },
        .tag_union => |tag_union| {
            // Bounds check the tags range before iterating
            const tags_start_idx = @backingInt(tag_union.tags.start);
            const tags_len = self.types.tags.len();
            if (tag_union.tags.count != 0 and (tags_start_idx >= tags_len or tags_start_idx + tag_union.tags.count > tags_len)) {
                // Tags range is out of bounds - skip counting in corrupted data
                return;
            }

            var iter = tag_union.tags.iterIndices();
            while (iter.next()) |tag_idx| {
                const tag = self.types.tags.get(tag_idx);
                try self.count_pending.appendSlice(self.types.sliceVars(tag.args));
            }
            try self.count_pending.append(tag_union.ext);
        },
    }
}

/// Whether `var_` is a row variable holding a requirement for the record or
/// tag union it ends (design.md "Methods On Open Rows").
fn holdsOpenRowValue(self: *const TypeWriter, var_: Var) bool {
    const resolved = self.types.resolveVar(var_);
    const range = switch (resolved.desc.content) {
        .flex => |flex| flex.constraints,
        .rigid => |rigid| rigid.constraints,
        .alias, .structure, .err, .field_presence => return false,
    };
    for (self.types.sliceStaticDispatchConstraints(range)) |constraint| {
        if (constraint.receiver == .open_row_value) return true;
    }
    return false;
}

/// The record or tag union a requirement a row variable holds is about.
fn openRowValueOf(self: *const TypeWriter, constraint: types_mod.StaticDispatchConstraint) ?Var {
    return self.types.resolveVar(constraint.openRowValue() orelse return null).var_;
}

/// Write the name of a row variable that holds requirements: the name an
/// annotation gave it, or one generated for it, never an anonymous `..`.
fn writeRowName(self: *TypeWriter, writer: *ByteWrite, row: Var, root_var: Var) error{ OutOfMemory, WriteFailed }!void {
    try self.writeFlexVarName(writer, row, .General, root_var);
}

/// Retrieves the text representation of an identifier by its index.
/// This is used when formatting types that reference named identifiers.
pub fn getIdent(self: *const TypeWriter, idx: Ident.Idx) []const u8 {
    return self.idents.getText(idx);
}

/// Gets the display name for a type identifier, accounting for import mappings.
/// If the identifier is in the import_mapping, returns the mapped name.
/// Otherwise, returns the original identifier text.
fn getDisplayName(self: *const TypeWriter, idx: Ident.Idx) []const u8 {
    if (self.import_mapping) |mapping| {
        if (mapping.get(idx)) |display_idx| {
            return self.idents.getText(display_idx);
        }
    }

    return stripBuiltinQualification(self.idents.getText(idx));
}

/// Strip the implementation-detail `Builtin.` / `Num.` qualification from a
/// type name for user-facing display: "Builtin.Try" -> "Try",
/// "Builtin.Num.Dec" -> "Dec", "Num.U8" -> "U8".
pub fn stripBuiltinQualification(name: []const u8) []const u8 {
    if (std.mem.startsWith(u8, name, "Builtin.")) {
        const without_builtin = name[8..];
        if (std.mem.startsWith(u8, without_builtin, "Num.")) {
            return without_builtin[4..];
        }
        return without_builtin;
    }
    if (std.mem.startsWith(u8, name, "Num.")) {
        return name[4..];
    }
    return name;
}

fn generateContextualName(self: *TypeWriter, writer: *ByteWrite, context: TypeContext) error{ OutOfMemory, WriteFailed }!void {
    const base_name = switch (context) {
        .RecordExtension => "others",
        .TagUnionExtension => "others",
        .RecordFieldContent => "field",
        .TupleFieldContent => "field",
        .FunctionArgument => "arg",
        .FunctionReturn => "ret",
        .General => {
            // Fall back to generic name generation
            try self.generateNextName(writer);
            return;
        },
    };

    // Try to generate a name with increasing counters until we find one that doesn't collide
    var counter = self.name_counters.get(context) orelse 0;
    var found = false;

    // We need at most as many attempts as there are existing identifiers
    const max_attempts = self.visible_identifier_count orelse self.idents.interner.entry_count;
    var attempts: usize = 0;
    while (!found and attempts < max_attempts) : (attempts += 1) {
        const candidate_name = if (counter == 0)
            base_name
        else blk: {
            self.name_tmp.clearRetainingCapacity();
            const len = std.fmt.count("{s}{}", .{ base_name, counter + 1 });
            try self.name_tmp.resize(len);
            _ = std.fmt.bufPrint(self.name_tmp.items, "{s}{}", .{ base_name, counter + 1 }) catch unreachable; // name_tmp was resized to exactly the formatted length
            break :blk self.name_tmp.items;
        };

        // Check if this name already exists in the identifier store
        const exists = self.nameAlreadyExists(candidate_name);

        if (!exists) {
            // This name is available, write it to the buffer
            try writer.writeAll(candidate_name);
            found = true;
        } else {
            // Try next counter
            counter += 1;
        }
    }

    // If we couldn't find a unique contextual name, fall back to generic names
    if (!found) {
        try self.generateNextName(writer);
        return;
    }

    self.name_counters.put(context, counter + 1);
}

fn generateNextName(self: *TypeWriter, writer: *ByteWrite) error{ OutOfMemory, WriteFailed }!void {
    // Generate name: a, b, ..., z, aa, ab, ..., az, ba, ...
    // Skip any names that already exist in the identifier store
    // We need at most one more name than the number of existing identifiers
    const max_attempts = (self.visible_identifier_count orelse self.idents.interner.entry_count) + 1;
    var attempts: usize = 0;
    while (attempts < max_attempts) : (attempts += 1) {
        var n = self.next_name_index;
        self.next_name_index += 1;

        self.name_tmp.clearRetainingCapacity();

        // Generate name in base-26: a, b, ..., z, aa, ab, ..., az, ba, ...
        while (true) {
            try self.name_tmp.append(@intCast('a' + (n % 26)));
            n = n / 26;
            if (n == 0) break;
            n -= 1;
        }

        // Names are generated in reverse order, so reverse the buffer
        std.mem.reverse(u8, self.name_tmp.items);

        // Check if this name already exists in the identifier store
        const candidate_name = self.name_tmp.items;
        const exists = self.nameAlreadyExists(candidate_name);

        if (!exists) {
            // This name is available, use it
            try writer.writeAll(candidate_name);
            break;
        }
        // Name already exists, try the next one
    }

    // This should never happen in practice, but let's handle it gracefully
    if (attempts >= max_attempts) {
        try writer.writeAll("var");
        try writer.print("{}", .{self.next_name_index});
    }
}

fn nameAlreadyExists(self: *const TypeWriter, name: []const u8) bool {
    const id = self.idents.interner.lookup(name) orelse return false;
    return @backingInt(id) <= (self.visible_identifier_count orelse self.idents.interner.entry_count);
}

const testing = std.testing;

/// A hand-built type store plus the writer that renders it.
const TestEnv = struct {
    gpa: std.mem.Allocator,
    idents: Ident.Store,
    types: TypesStore,
    writer: TypeWriter,

    fn init(gpa: std.mem.Allocator, root_capacity: usize) std.mem.Allocator.Error!*TestEnv {
        const self = try gpa.create(TestEnv);
        self.* = .{
            .gpa = gpa,
            .idents = try Ident.Store.initCapacity(gpa, 16),
            .types = try TypesStore.initCapacity(gpa, root_capacity, 16),
            .writer = undefined,
        };
        self.writer = try TypeWriter.initFromParts(gpa, &self.types, &self.idents, null);
        return self;
    }

    fn deinit(self: *TestEnv) void {
        const gpa = self.gpa;
        self.writer.deinit();
        self.types.deinit();
        self.idents.deinit(gpa);
        gpa.destroy(self);
    }

    fn ident(self: *TestEnv, text: []const u8) std.mem.Allocator.Error!Ident.Idx {
        return try self.idents.insert(self.gpa, Ident.for_text(text));
    }

    fn tuple(self: *TestEnv, elems: []const Var) std.mem.Allocator.Error!Var {
        const range = try self.types.appendVars(elems);
        return try self.types.freshFromContent(.{ .structure = .{ .tuple = .{ .elems = range } } });
    }

    fn record(self: *TestEnv, fields: []const RecordField, ext: Var) std.mem.Allocator.Error!Var {
        const range = try self.types.appendRecordFields(fields);
        return try self.types.freshFromContent(.{ .structure = .{ .record = .{ .fields = range, .ext = ext } } });
    }

    fn expectRender(self: *TestEnv, var_: Var, expected: []const u8) TestEnvError!void {
        try testing.expectEqualStrings(expected, try self.writer.writeGet(var_, .wrap));
    }
};

const TestEnvError = Allocator.Error || error{ WriteFailed, TestExpectedEqual };

fn testRecordFields(
    gpa: Allocator,
    store: *TypesStore,
    idents: *Ident.Store,
) std.mem.Allocator.Error!RecordField.SafeMultiList.Range {
    const required_name = try idents.insert(gpa, Ident.for_text("a_required"));
    const optional_name = try idents.insert(gpa, Ident.for_text("b_optional"));
    const value_var = try store.freshFromContent(.{ .structure = .empty_record });
    const optional_presence = try store.freshFromContent(.{ .field_presence = .optional });
    return store.appendRecordFields(&.{
        .{ .name = required_name, .presence = .required(value_var) },
        .{ .name = optional_name, .presence = .unknown(optional_presence, value_var) },
    });
}

test "TypeWriter renders required and optional fields in closed records" {
    const gpa = std.testing.allocator;
    var store = try TypesStore.initCapacity(gpa, 8, 4);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 4);
    defer idents.deinit(gpa);

    const fields = try testRecordFields(gpa, &store, &idents);
    const ext = try store.freshFromContent(.{ .structure = .empty_record });
    const record_var = try store.freshFromContent(.{ .structure = .{ .record = .{
        .fields = fields,
        .ext = ext,
    } } });

    var type_writer = try TypeWriter.initFromParts(gpa, &store, &idents, null);
    defer type_writer.deinit();
    try std.testing.expectEqualStrings(
        "{ a_required: {}, b_optional ?: {} }",
        try type_writer.writeGet(record_var, .one_line),
    );
}

test "TypeWriter renders required and optional fields in records with a flex extension" {
    const gpa = std.testing.allocator;
    var store = try TypesStore.initCapacity(gpa, 8, 4);
    defer store.deinit();
    var idents = try Ident.Store.initCapacity(gpa, 4);
    defer idents.deinit(gpa);

    const fields = try testRecordFields(gpa, &store, &idents);
    const record_var = try store.freshFromContent(.{ .structure = .{ .record = .{
        .fields = fields,
        .ext = try store.fresh(),
    } } });

    var type_writer = try TypeWriter.initFromParts(gpa, &store, &idents, null);
    defer type_writer.deinit();
    try std.testing.expectEqualStrings(
        "{ a_required: {}, b_optional ?: {}, .. }",
        try type_writer.writeGet(record_var, .one_line),
    );
}

test "TypeWriter renders zero-argument functions distinctly from empty-record arguments" {
    var env = try TestEnv.init(testing.allocator, 32);
    defer env.deinit();

    const empty_record = try env.types.freshFromContent(.{ .structure = .empty_record });
    const pure = try env.types.freshFromContent(try env.types.mkFuncPure(&.{}, empty_record));
    const effectful = try env.types.freshFromContent(try env.types.mkFuncEffectful(&.{}, empty_record));
    const unbound = try env.types.freshFromContent(try env.types.mkFuncUnbound(&.{}, empty_record));

    try env.expectRender(pure, "() -> {}");
    try env.expectRender(effectful, "() => {}");
    try env.expectRender(unbound, "() -> {}");
    try env.expectRender(
        try env.types.freshFromContent(try env.types.mkFuncPure(&.{empty_record}, empty_record)),
        "{} -> {}",
    );
    try env.expectRender(
        try env.types.freshFromContent(try env.types.mkFuncPure(&.{pure}, effectful)),
        "(() -> {}) -> (() => {})",
    );
}

test "TypeWriter renders a function with a known effectful dependency as effectful" {
    var env = try TestEnv.init(testing.allocator, 16);
    defer env.deinit();

    const result = try env.types.freshFromContent(.{ .structure = .empty_record });
    const callee = try env.types.freshFromContent(try env.types.mkFuncEffectful(&.{}, result));
    const caller = try env.types.freshFromContent(try env.types.mkFuncUnboundWithEffectDeps(&.{}, result, &.{callee}));
    try env.expectRender(caller, "() => {}");
}

test "TypeWriter renders every shape the walk descends through" {
    var env = try TestEnv.init(testing.allocator, 128);
    defer env.deinit();

    const empty_record = try env.types.freshFromContent(.{ .structure = .empty_record });
    const empty_tag_union = try env.types.freshFromContent(.{ .structure = .empty_tag_union });

    try env.expectRender(empty_record, "{}");
    try env.expectRender(empty_tag_union, "[]");
    // A row with no tags of its own is written the same as its extension,
    // even when the store holds no tag rows past the range's start.
    try env.expectRender(try env.types.freshFromContent(try env.types.mkTagUnion(&.{}, empty_tag_union)), "[]");
    try env.expectRender(try env.types.freshFromContent(.err), "Error");

    // Tuples keep their element order; nesting parenthesises.
    const pair = try env.tuple(&.{ empty_record, empty_tag_union });
    try env.expectRender(pair, "({}, [])");
    try env.expectRender(try env.tuple(&.{try env.tuple(&.{pair})}), "((({}, [])))");

    // Records sort their fields by name and flatten their extension chain.
    const b_field = try env.ident("b");
    const a_field = try env.ident("a");
    const closed = try env.record(&.{
        .{ .name = b_field, .presence = .required(empty_tag_union) },
        .{ .name = a_field, .presence = .required(empty_record) },
    }, empty_record);
    try env.expectRender(closed, "{ a: {}, b: [] }");

    const tail = try env.record(&.{.{ .name = a_field, .presence = .required(empty_record) }}, empty_record);
    const chained = try env.record(&.{.{ .name = b_field, .presence = .required(empty_tag_union) }}, tail);
    try env.expectRender(chained, "{ a: {}, b: [] }");

    const rigid_name = try env.ident("row");
    const rigid_ext = try env.types.freshFromContent(.{ .rigid = types_mod.Rigid.init(rigid_name) });
    const open = try env.record(&.{.{ .name = a_field, .presence = .required(empty_record) }}, rigid_ext);
    try env.expectRender(open, "{ a: {}, ..row }");

    const flex_open = try env.record(&.{.{ .name = a_field, .presence = .required(empty_record) }}, try env.types.fresh());
    try env.expectRender(flex_open, "{ a: {}, .. }");

    // Tag unions sort their tags and parenthesise payloads.
    const tag_z = try env.ident("Z");
    const tag_a = try env.ident("A");
    const tags = try env.types.appendTags(&.{
        .{ .name = tag_z, .args = try env.types.appendVars(&.{ empty_record, empty_tag_union }) },
        .{ .name = tag_a, .args = try env.types.appendVars(&.{}) },
    });
    const tag_union = try env.types.freshFromContent(.{ .structure = .{ .tag_union = .{ .tags = tags, .ext = empty_tag_union } } });
    try env.expectRender(tag_union, "[A, Z({}, [])]");

    // Functions wrap in parens exactly in argument, return and tuple item
    // position.
    const inner_fn = try env.types.freshFromContent(try env.types.mkFuncPure(&.{empty_record}, empty_tag_union));
    try env.expectRender(inner_fn, "{} -> []");
    try env.expectRender(
        try env.types.freshFromContent(try env.types.mkFuncPure(&.{inner_fn}, inner_fn)),
        "({} -> []) -> ({} -> [])",
    );
    try env.expectRender(
        try env.types.freshFromContent(try env.types.mkFuncEffectful(&.{}, empty_record)),
        "() => {}",
    );
    try env.expectRender(try env.tuple(&.{ inner_fn, empty_record }), "(({} -> []), {})");
    try env.expectRender(try env.tuple(&.{ empty_record, inner_fn }), "({}, ({} -> []))");
    try env.expectRender(
        try env.types.freshFromContent(.{ .structure = .{ .tag_union = .{
            .tags = try env.types.appendTags(&.{.{ .name = tag_z, .args = try env.types.appendVars(&.{ empty_record, inner_fn }) }}),
            .ext = empty_tag_union,
        } } }),
        "[Z({}, {} -> [])]",
    );

    // Aliases and nominals render their name plus their arguments.
    const alias_name = try env.ident("Al");
    const alias = try env.types.freshFromContent(try env.types.mkAlias(
        .{ .ident_idx = alias_name },
        closed,
        &.{ empty_record, empty_tag_union },
        @as(base.ModuleIdentity.Idx, @fromBackingInt(1)),
    ));
    try env.expectRender(alias, "Al({}, [])");
    const nominal_name = try env.ident("Builtin.Str");
    try env.expectRender(
        try env.types.freshFromContent(try env.types.mkNominal(
            .{ .ident_idx = nominal_name },
            &.{},
            @as(base.ModuleIdentity.Idx, @fromBackingInt(1)),
            false,
        )),
        "Str",
    );

    // A var that encloses itself stops at the recursion marker.
    const cyclic = try env.types.fresh();
    const cyclic_elems = try env.types.appendVars(&.{cyclic});
    try env.types.setVarContent(cyclic, .{ .structure = .{ .tuple = .{ .elems = cyclic_elems } } });
    try env.expectRender(cyclic, "(<RecursiveType>)");
}

test "TypeWriter names a flex var consistently once it occurs more than once" {
    var env = try TestEnv.init(testing.allocator, 32);
    defer env.deinit();

    // Positional names are drawn from the identifier store's own vocabulary,
    // so an empty store leaves only the base-26 generator to name with.
    _ = try env.ident("x");

    const shared = try env.types.freshFromContent(.{ .flex = types_mod.Flex.init() });
    const solo = try env.types.freshFromContent(.{ .flex = types_mod.Flex.init() });

    // A var that occurs once takes a positional name; one that occurs twice
    // takes a name it keeps at every occurrence.
    try env.expectRender(try env.tuple(&.{ shared, shared, solo }), "(a, a, _field)");
}

test "TypeWriter distinguishes flex variables with the same source name" {
    var env = try TestEnv.init(testing.allocator, 16);
    defer env.deinit();

    const named: types_mod.Content = .{ .flex = .{ .name = try env.ident("ok"), .constraints = .empty() } };
    const shared = try env.types.freshFromContent(named);
    const solo = try env.types.freshFromContent(named);
    const rendered = try env.writer.writeGet(try env.tuple(&.{ shared, solo, shared }), .one_line);
    errdefer std.debug.print("rendered tuple: {s}\n", .{rendered});

    // The spelling of a fresh name is not significant; the sharing is.
    var names = std.mem.tokenizeAny(u8, rendered, "(), ");
    const first = names.next() orelse return error.TestExpectedEqual;
    const second = names.next() orelse return error.TestExpectedEqual;
    try testing.expectEqualStrings(first, names.next() orelse return error.TestExpectedEqual);
    try testing.expect(names.next() == null);
    try testing.expect(!std.mem.eql(u8, first, second));
    try testing.expect(!std.mem.startsWith(u8, first, "_") and std.mem.startsWith(u8, second, "_"));
}

test "TypeWriter renders a where clause for the constraints it collects" {
    var env = try TestEnv.init(testing.allocator, 32);
    defer env.deinit();

    const empty_record = try env.types.freshFromContent(.{ .structure = .empty_record });
    const method = try env.ident("plus");
    const fn_var = try env.types.freshFromContent(try env.types.mkFuncPure(&.{empty_record}, empty_record));
    const constraints = try env.types.appendStaticDispatchConstraints(&.{.{
        .fn_name = method,
        .fn_var = fn_var,
        .origin = .{ .from_literal = .quote },
    }});
    const constrained = try env.types.freshFromContent(.{
        .flex = types_mod.Flex.init().withConstraints(constraints),
    });

    try env.expectRender(constrained, "a where [a.plus : {} -> {}]");
}

// A row whose extension chain returns to a row it already collected has
// contributed every field it can. Collection terminates on the revisit, so a
// cyclic row renders rather than collecting fields forever. The starting row
// carries fields of its own here: a chain that loops back through it must not
// collect those fields a second time, and the exact bytes are asserted so a
// duplicate cannot pass.
test "TypeWriter terminates on a record row whose extension chain cycles" {
    var env = try TestEnv.init(testing.allocator, 32);
    defer env.deinit();

    const f = try env.ident("f");
    const g = try env.ident("g");
    const empty_record = try env.types.freshFromContent(.{ .structure = .empty_record });

    // outer = { g: {} } ..inner, inner = { f: {} } ..outer
    const outer = try env.types.fresh();
    const inner_fields = try env.types.appendRecordFields(&.{.{ .name = f, .presence = .required(empty_record) }});
    const inner = try env.types.freshFromContent(.{ .structure = .{ .record = .{
        .fields = inner_fields,
        .ext = outer,
    } } });
    const outer_fields = try env.types.appendRecordFields(&.{.{ .name = g, .presence = .required(empty_record) }});
    try env.types.setVarContent(outer, .{ .structure = .{ .record = .{
        .fields = outer_fields,
        .ext = inner,
    } } });

    try env.expectRender(outer, "{ f: {}, g: {} }");
    try env.expectRender(inner, "{ f: {}, g: {} }");
}

// The tag-union row collector has the same shape as the record one, and the
// same duplicate is possible when a chain loops back through the starting row.
test "TypeWriter terminates on a tag union row whose extension chain cycles" {
    var env = try TestEnv.init(testing.allocator, 32);
    defer env.deinit();

    const tag_a = try env.ident("A");
    const tag_b = try env.ident("B");

    // outer = [B, ..inner], inner = [A, ..outer]
    const outer = try env.types.fresh();
    const inner_tags = try env.types.appendTags(&.{
        .{ .name = tag_a, .args = try env.types.appendVars(&.{}) },
    });
    const inner = try env.types.freshFromContent(.{ .structure = .{ .tag_union = .{
        .tags = inner_tags,
        .ext = outer,
    } } });
    const outer_tags = try env.types.appendTags(&.{
        .{ .name = tag_b, .args = try env.types.appendVars(&.{}) },
    });
    try env.types.setVarContent(outer, .{ .structure = .{ .tag_union = .{
        .tags = outer_tags,
        .ext = inner,
    } } });

    try env.expectRender(outer, "[A, B]");
    try env.expectRender(inner, "[A, B]");
}

// A row whose extension is the row itself is the shortest cycle there is, and
// must contribute its fields exactly once.
test "TypeWriter terminates on a row whose extension is the row itself" {
    var env = try TestEnv.init(testing.allocator, 32);
    defer env.deinit();

    const f = try env.ident("f");
    const tag_a = try env.ident("A");
    const empty_record = try env.types.freshFromContent(.{ .structure = .empty_record });

    const self_record = try env.types.fresh();
    const self_fields = try env.types.appendRecordFields(&.{.{ .name = f, .presence = .required(empty_record) }});
    try env.types.setVarContent(self_record, .{ .structure = .{ .record = .{
        .fields = self_fields,
        .ext = self_record,
    } } });
    try env.expectRender(self_record, "{ f: {} }");

    const self_tags_union = try env.types.fresh();
    const self_tags = try env.types.appendTags(&.{
        .{ .name = tag_a, .args = try env.types.appendVars(&.{}) },
    });
    try env.types.setVarContent(self_tags_union, .{ .structure = .{ .tag_union = .{
        .tags = self_tags,
        .ext = self_tags_union,
    } } });
    try env.expectRender(self_tags_union, "[A]");
}

// Depth pins for the rendering walk. The type instantiator builds graphs whose
// depth is bounded only by heap, the error snapshotter renders one string per
// node it snapshots, and `report.zig` renders a type for every diagnostic it
// formats—so any type deep enough to build is deep enough to reach here. The
// recursive walk these replaced segfaulted on a 40,000-node tuple spine while
// it survived 20,000, and on a 10,000-node record spine while it survived
// 5,000: a record level costs more native frames than a tuple level, and a
// flex leaf adds the occurrence count's own descent on top.

test "TypeWriter renders a tuple spine deeper than any native-stack budget" {
    const depth: u32 = 40000;
    var env = try TestEnv.init(testing.allocator, depth + 16);
    defer env.deinit();

    var current = try env.types.freshFromContent(.{ .structure = .empty_record });
    for (0..depth) |_| {
        current = try env.tuple(&.{current});
    }

    var into = std.array_list.Managed(u8).init(testing.allocator);
    defer into.deinit();
    try env.writer.writeIntoAtPolarity(&into, current, .wrap, .pos);

    // `depth` open parens, `{}`, then `depth` close parens.
    try testing.expectEqual(@as(usize, depth * 2 + 2), into.items.len);
}

test "TypeWriter renders a record spine deeper than any native-stack budget" {
    const depth: u32 = 20000;
    var env = try TestEnv.init(testing.allocator, depth * 2 + 16);
    defer env.deinit();

    const field = try env.ident("f");
    // A flex leaf makes the walk drive the occurrence count as well: naming it
    // counts its occurrences from the root, so that walk sees the whole spine.
    var current = try env.types.freshFromContent(.{ .flex = types_mod.Flex.init() });
    for (0..depth) |_| {
        const ext = try env.types.freshFromContent(.{ .structure = .empty_record });
        current = try env.record(&.{.{ .name = field, .presence = .required(current) }}, ext);
    }

    const rendered = try env.writer.writeGet(current, .wrap);
    // `{ f: ` and ` }` per level, then the leaf's positional name.
    try testing.expectEqual(@as(usize, depth * 7 + "_field".len), rendered.len);
}

test "TypeWriter renders a function spine deeper than any native-stack budget" {
    const depth: u32 = 20000;
    var env = try TestEnv.init(testing.allocator, depth * 2 + 16);
    defer env.deinit();

    const empty_record = try env.types.freshFromContent(.{ .structure = .empty_record });
    var current = empty_record;
    for (0..depth) |_| {
        current = try env.types.freshFromContent(try env.types.mkFuncPure(&.{empty_record}, current));
    }

    const rendered = try env.writer.writeGet(current, .wrap);
    // Every level but the outermost sits in return position, so it wears a
    // pair of parens on top of its `{} -> `.
    try testing.expectEqual(@as(usize, depth * 6 + (depth - 1) * 2 + 2), rendered.len);
}

test "TypeWriter counts occurrences across a spine deeper than any native-stack budget" {
    const depth: u32 = 40000;
    var env = try TestEnv.init(testing.allocator, depth + 16);
    defer env.deinit();

    // The leaf occurs twice, so naming it runs the occurrence count over the
    // whole spine before the first name is written.
    const leaf = try env.types.freshFromContent(.{ .flex = types_mod.Flex.init() });
    var current = try env.tuple(&.{ leaf, leaf });
    for (0..depth) |_| {
        current = try env.tuple(&.{current});
    }

    const rendered = try env.writer.writeGet(current, .wrap);
    try testing.expectEqual(@as(usize, depth * 2 + "(a, a)".len), rendered.len);
}

test "TypeWriter polarity flips through function arguments and restores sibling positions" {
    var env = try TestEnv.init(testing.allocator, 32);
    defer env.deinit();
    const unit = try env.types.freshFromContent(.{ .structure = .empty_record });
    var rows: [3]Var = undefined;
    for ([_][]const u8{ "Input", "Output", "Sibling" }, &rows) |name, *row| {
        const tags = try env.types.appendTags(&.{.{
            .name = try env.ident(name),
            .args = try env.types.appendVars(&.{}),
        }});
        const ext = try env.types.fresh();
        row.* = try env.types.freshFromContent(.{ .structure = .{ .tag_union = .{ .tags = tags, .ext = ext } } });
    }
    const callback = try env.types.freshFromContent(try env.types.mkFuncPure(&.{rows[0]}, rows[1]));
    for ([_][2]Var{ .{ callback, rows[2] }, .{ rows[2], callback } }) |elems| {
        const tuple = try env.tuple(&elems);
        const root = try env.types.freshFromContent(try env.types.mkFuncPure(&.{tuple}, unit));
        const rendered = try env.writer.writeGet(root, .wrap);
        // The callback stands in an input position, so its argument is an
        // output (its anonymous extension hidden) and its result an input.
        try testing.expect(std.mem.find(u8, rendered, "[Input]") != null);
        try testing.expect(std.mem.find(u8, rendered, "[Output, ..]") != null);
        try testing.expect(std.mem.find(u8, rendered, "[Sibling, ..]") != null);
    }
}
