//! The common state for a module: any data useful over the full lifetime of its compilation that lives beyond individual IR's.
//!
//! Stores all interned data like idents, strings, and problems.
//!
//! This reduces the size of this module's IRs as they can store references to this
//! interned (and deduplicated) data instead of storing the values themselves.

const std = @import("std");
const Allocator = std.mem.Allocator;
const builtin = @import("builtin");
const types_mod = @import("types");
const collections = @import("collections");
const base = @import("base");
const reporting = @import("reporting");

const Node = @import("Node.zig");
const NodeStore = @import("NodeStore.zig");
const CIR = @import("CIR.zig");
const HoistRoots = @import("hoist_roots.zig");
const DependencyGraph = @import("DependencyGraph.zig");
const ModuleInterface = @import("ModuleInterface.zig");

const TypeWriter = types_mod.TypeWriter;
const CompactWriter = collections.CompactWriter;
const SortedArrayBuilder = collections.SortedArrayBuilder;
const CommonEnv = base.CommonEnv;
const Ident = base.Ident;
const StringLiteral = base.StringLiteral;
const RegionInfo = base.RegionInfo;
const Region = base.Region;
const SExprTree = base.SExprTree;
const TypeVar = types_mod.Var;
const TypeStore = types_mod.Store;

const Self = @This();

/// The kind of module being canonicalized, set during header processing
pub const ModuleKind = union(enum) {
    type_module: Ident.Idx, // Holds the main type identifier for type modules
    default_app,
    app,
    package,
    platform,
    hosted,
    module,
    malformed,

    /// Extern-compatible tag for serialization
    pub const Tag = enum(u32) {
        type_module,
        default_app,
        app,
        package,
        platform,
        hosted,
        module,
        malformed,
    };

    /// Extern-compatible serialized form
    pub const Serialized = extern struct {
        tag: Tag,
        payload: u32,

        pub fn encode(kind: ModuleKind) @This() {
            return switch (kind) {
                .type_module => |idx| .{ .tag = .type_module, .payload = @as(u32, @bitCast(idx)) },
                .default_app => .{ .tag = .default_app, .payload = 0 },
                .app => .{ .tag = .app, .payload = 0 },
                .package => .{ .tag = .package, .payload = 0 },
                .platform => .{ .tag = .platform, .payload = 0 },
                .hosted => .{ .tag = .hosted, .payload = 0 },
                .module => .{ .tag = .module, .payload = 0 },
                .malformed => .{ .tag = .malformed, .payload = 0 },
            };
        }

        pub fn decode(self: @This()) ModuleKind {
            return switch (self.tag) {
                .type_module => .{ .type_module = @as(Ident.Idx, @bitCast(self.payload)) },
                .default_app => .default_app,
                .app => .app,
                .package => .package,
                .platform => .platform,
                .hosted => .hosted,
                .module => .module,
                .malformed => .malformed,
            };
        }
    };
};

/// Module role known before header canonicalization.
pub const ModuleRole = enum(u8) {
    /// The developer's own source: a module of the root package, or of a
    /// package reached from it through filesystem paths alone.
    user,
    /// The compiler's own builtin source.
    builtin,
    /// A module of a package whose tests are its author's: one downloaded
    /// from a URL, or one the compiler carries. No command runs its top-level
    /// `expect`s, so canonicalization leaves them out of the module
    /// (design.md "Test Root Ownership").
    dependency,
};

/// Which top-level `expect`s of a module canonicalization rewrites to record
/// their intermediate values (design.md "Expect Failure Diagrams").
pub const ExpectDiagrams = enum(u8) {
    /// Each `expect!`. Running one again would repeat its effects, so it
    /// records its values the only time it runs.
    effectful,
    /// Every top-level `expect`.
    every,
};

/// Whether checking records what a module's compiler-derived methods need of
/// their callers (design.md "Derived Method Needs").
pub const DerivedNeedsRecording = enum(u8) {
    /// Nothing that reads the module asks.
    unrecorded,
    /// In `derived_method_needs`.
    recorded,
};

/// Well-known identifiers that are interned once and reused throughout compilation.
/// These are needed for type checking, operator desugaring, and layout generation.
/// This is an extern struct so it can be embedded in serialized ModuleEnv.
pub const CommonIdents = extern struct {
    // Method names for operator desugaring
    plus: Ident.Idx,
    minus: Ident.Idx,
    times: Ident.Idx,
    div_by: Ident.Idx,
    div_trunc_by: Ident.Idx,
    rem_by: Ident.Idx,
    negate: Ident.Idx,
    abs: Ident.Idx,
    abs_diff: Ident.Idx,
    not: Ident.Idx,
    is_lt: Ident.Idx,
    is_lte: Ident.Idx,
    is_gt: Ident.Idx,
    is_gte: Ident.Idx,
    is_eq: Ident.Idx,
    range_exclusive_to: Ident.Idx,
    range_inclusive_to: Ident.Idx,
    to_hash: Ident.Idx,
    parser_for: Ident.Idx,
    encoder_for: Ident.Idx,
    map: Ident.Idx,
    map_bang: Ident.Idx,

    // Type/module names
    @"try": Ident.Idx,
    out_of_range: Ident.Idx,
    builtin_module: Ident.Idx,
    main_bang: Ident.Idx,
    str: Ident.Idx,
    list: Ident.Idx,
    iter: Ident.Idx,
    stream: Ident.Idx,
    box: Ident.Idx,
    dict: Ident.Idx,
    set: Ident.Idx,

    // Unqualified builtin type names (for checking if a type name shadows a builtin)
    num: Ident.Idx,
    bool: Ident.Idx,
    u8: Ident.Idx,
    u16: Ident.Idx,
    u32: Ident.Idx,
    u64: Ident.Idx,
    u128: Ident.Idx,
    i8: Ident.Idx,
    i16: Ident.Idx,
    i32: Ident.Idx,
    i64: Ident.Idx,
    i128: Ident.Idx,
    f32: Ident.Idx,
    f64: Ident.Idx,
    dec: Ident.Idx,

    // Fully-qualified type identifiers for type checking and layout generation
    builtin_iter: Ident.Idx,
    builtin_stream: Ident.Idx,
    builtin_range: Ident.Idx,
    builtin_try: Ident.Idx,
    builtin_numeral: Ident.Idx,
    builtin_str: Ident.Idx,
    builtin_list: Ident.Idx,
    builtin_box: Ident.Idx,
    builtin_dict: Ident.Idx,
    builtin_set: Ident.Idx,
    builtin_hasher: Ident.Idx,
    builtin_encoding_parse_tag_union_spec: Ident.Idx,
    builtin_encoding_field_names: Ident.Idx,
    builtin_encoding_field_name: Ident.Idx,
    builtin_str_inspect: Ident.Idx,
    builtin_crypto_sha256_digest: Ident.Idx,
    builtin_crypto_sha256_hasher: Ident.Idx,
    builtin_crypto_blake3_digest: Ident.Idx,
    builtin_crypto_blake3_hasher: Ident.Idx,
    u8_type: Ident.Idx,
    i8_type: Ident.Idx,
    u16_type: Ident.Idx,
    i16_type: Ident.Idx,
    u32_type: Ident.Idx,
    i32_type: Ident.Idx,
    u64_type: Ident.Idx,
    i64_type: Ident.Idx,
    u128_type: Ident.Idx,
    i128_type: Ident.Idx,
    f32_type: Ident.Idx,
    f64_type: Ident.Idx,
    dec_type: Ident.Idx,
    u8x16_type: Ident.Idx,
    i8x16_type: Ident.Idx,
    u16x8_type: Ident.Idx,
    i16x8_type: Ident.Idx,
    u32x4_type: Ident.Idx,
    i32x4_type: Ident.Idx,
    u64x2_type: Ident.Idx,
    i64x2_type: Ident.Idx,
    bool_type: Ident.Idx,

    // Field/tag names used during type checking and evaluation
    before_dot: Ident.Idx,
    after_dot: Ident.Idx,
    provided_by_compiler: Ident.Idx,
    tag: Ident.Idx,
    payload: Ident.Idx,
    is_negative: Ident.Idx,
    digits_before_pt: Ident.Idx,
    digits_after_pt: Ident.Idx,
    digits_after_pt_count: Ident.Idx,
    box_method: Ident.Idx,
    unbox_method: Ident.Idx,
    // Fully qualified Box intrinsic method names
    builtin_box_box: Ident.Idx,
    builtin_box_unbox: Ident.Idx,
    to_inspect: Ident.Idx,
    ok: Ident.Idx,
    err: Ident.Idx,
    from_numeral: Ident.Idx,
    from_quote: Ident.Idx,
    from_interpolation: Ident.Idx,
    true_tag: Ident.Idx,
    false_tag: Ident.Idx,
    // from_utf8 result fields
    byte_index: Ident.Idx,
    string: Ident.Idx,
    is_ok: Ident.Idx,
    problem_code: Ident.Idx,
    // from_utf8 error payload fields (BadUtf8 record)
    problem: Ident.Idx,
    index: Ident.Idx,
    // Synthetic identifiers for ? operator desugaring
    question_ok: Ident.Idx,
    question_err: Ident.Idx,
    // Synthetic identifier for .. implicit rigids in open tag unions or records
    open_ext: Ident.Idx,
    // Synthetic identifier naming the rigid presence variable minted when
    // checking a definition's body against its own `?:` optional-field signature.
    optional_presence: Ident.Idx,
    // Error tag produced by optional field access (`r.?x`) when the field is
    // absent: the Err side of `Try(field_type, [MissingField])`.
    missing_field: Ident.Idx,
    // Synthetic identifier for polarity-deferred tag union extensions in alias
    // declaration bodies (see types.polarity_var_text)
    polarity_var: Ident.Idx,

    /// The builtin number type `ident` names, in either its bare (`U8`) or its
    /// fully-qualified (`Builtin.Num.U8`) spelling.
    pub fn numKindFromTypeIdent(self: *const CommonIdents, ident: Ident.Idx) ?CIR.NumKind {
        inline for (CIR.builtin_type_specs) |spec| {
            if (spec.num_kind) |num_kind| {
                if (ident.eql(@field(self, @tagName(num_kind))) or ident.eql(@field(self, spec.type_field))) return num_kind;
            }
        }
        return null;
    }

    /// The fully-qualified ident of a concrete builtin number type.
    pub fn numTypeIdent(self: *const CommonIdents, num_kind: CIR.NumKind) Ident.Idx {
        inline for (CIR.builtin_type_specs) |spec| {
            const spec_kind = comptime spec.num_kind orelse continue;
            if (spec_kind == num_kind) return @field(self, spec.type_field);
        }
        unreachable; // unbound kinds name no builtin type
    }

    /// Insert all well-known identifiers into a CommonEnv.
    /// Use this when creating a fresh ModuleEnv from scratch.
    pub fn insert(gpa: std.mem.Allocator, common: *CommonEnv) std.mem.Allocator.Error!CommonIdents {
        return .{
            .plus = try common.insertIdent(gpa, Ident.for_text(Ident.PLUS_METHOD_NAME)),
            .minus = try common.insertIdent(gpa, Ident.for_text("minus")),
            .times = try common.insertIdent(gpa, Ident.for_text("times")),
            .div_by = try common.insertIdent(gpa, Ident.for_text("div_by")),
            .div_trunc_by = try common.insertIdent(gpa, Ident.for_text("div_trunc_by")),
            .rem_by = try common.insertIdent(gpa, Ident.for_text("rem_by")),
            .negate = try common.insertIdent(gpa, Ident.for_text(Ident.NEGATE_METHOD_NAME)),
            .abs = try common.insertIdent(gpa, Ident.for_text("abs")),
            .abs_diff = try common.insertIdent(gpa, Ident.for_text("abs_diff")),
            .not = try common.insertIdent(gpa, Ident.for_text("not")),
            .is_lt = try common.insertIdent(gpa, Ident.for_text("is_lt")),
            .is_lte = try common.insertIdent(gpa, Ident.for_text("is_lte")),
            .is_gt = try common.insertIdent(gpa, Ident.for_text("is_gt")),
            .is_gte = try common.insertIdent(gpa, Ident.for_text("is_gte")),
            .is_eq = try common.insertIdent(gpa, Ident.for_text(Ident.IS_EQ_METHOD_NAME)),
            .range_exclusive_to = try common.insertIdent(gpa, Ident.for_text("range_exclusive_to")),
            .range_inclusive_to = try common.insertIdent(gpa, Ident.for_text("range_inclusive_to")),
            .to_hash = try common.insertIdent(gpa, Ident.for_text(Ident.TO_HASH_METHOD_NAME)),
            .parser_for = try common.insertIdent(gpa, Ident.for_text(Ident.PARSER_FOR_METHOD_NAME)),
            .encoder_for = try common.insertIdent(gpa, Ident.for_text(Ident.ENCODER_FOR_METHOD_NAME)),
            .map = try common.insertIdent(gpa, Ident.for_text("map")),
            .map_bang = try common.insertIdent(gpa, Ident.for_text("map!")),
            .@"try" = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("try_type").display_name)),
            .out_of_range = try common.insertIdent(gpa, Ident.for_text("OutOfRange")),
            .builtin_module = try common.insertIdent(gpa, Ident.for_text("Builtin")),
            .main_bang = try common.insertIdent(gpa, Ident.for_text("main!")),
            .str = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("str_type").display_name)),
            .list = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("list_type").display_name)),
            .iter = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("iter_type").display_name)),
            .stream = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("stream_type").display_name)),
            .box = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("box_type").display_name)),
            .dict = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("dict_type").display_name)),
            .set = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("set_type").display_name)),
            // Unqualified builtin type names
            .num = try common.insertIdent(gpa, Ident.for_text("Num")),
            .bool = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("bool_type").display_name)),
            .u8 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u8_type").display_name)),
            .u16 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u16_type").display_name)),
            .u32 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u32_type").display_name)),
            .u64 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u64_type").display_name)),
            .u128 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u128_type").display_name)),
            .i8 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i8_type").display_name)),
            .i16 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i16_type").display_name)),
            .i32 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i32_type").display_name)),
            .i64 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i64_type").display_name)),
            .i128 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i128_type").display_name)),
            .f32 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("f32_type").display_name)),
            .f64 = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("f64_type").display_name)),
            .dec = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("dec_type").display_name)),
            .builtin_iter = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("iter_type").qualified_name)),
            .builtin_stream = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("stream_type").qualified_name)),
            .builtin_range = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("range_type").qualified_name)),
            .builtin_try = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("try_type").qualified_name)),
            .builtin_numeral = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("numeral_type").qualified_name)),
            .builtin_str = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("str_type").qualified_name)),
            .builtin_list = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("list_type").qualified_name)),
            .builtin_box = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("box_type").qualified_name)),
            .builtin_dict = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("dict_type").qualified_name)),
            .builtin_set = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("set_type").qualified_name)),
            .builtin_hasher = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("hasher_type").qualified_name)),
            .builtin_encoding_parse_tag_union_spec = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("parse_tag_union_spec_type").qualified_name)),
            .builtin_encoding_field_names = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("fields_type").qualified_name)),
            .builtin_encoding_field_name = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("field_type").qualified_name)),
            .builtin_str_inspect = try common.insertIdent(gpa, Ident.for_text("Builtin.Str.inspect")),
            .builtin_crypto_sha256_digest = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("crypto_sha256_digest_type").qualified_name)),
            .builtin_crypto_sha256_hasher = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("crypto_sha256_hasher_type").qualified_name)),
            .builtin_crypto_blake3_digest = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("crypto_blake3_digest_type").qualified_name)),
            .builtin_crypto_blake3_hasher = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("crypto_blake3_hasher_type").qualified_name)),
            .u8_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u8_type").qualified_name)),
            .i8_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i8_type").qualified_name)),
            .u16_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u16_type").qualified_name)),
            .i16_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i16_type").qualified_name)),
            .u32_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u32_type").qualified_name)),
            .i32_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i32_type").qualified_name)),
            .u64_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u64_type").qualified_name)),
            .i64_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i64_type").qualified_name)),
            .u128_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u128_type").qualified_name)),
            .i128_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i128_type").qualified_name)),
            .f32_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("f32_type").qualified_name)),
            .f64_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("f64_type").qualified_name)),
            .dec_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("dec_type").qualified_name)),
            .u8x16_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u8x16_type").qualified_name)),
            .i8x16_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i8x16_type").qualified_name)),
            .u16x8_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u16x8_type").qualified_name)),
            .i16x8_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i16x8_type").qualified_name)),
            .u32x4_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u32x4_type").qualified_name)),
            .i32x4_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i32x4_type").qualified_name)),
            .u64x2_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("u64x2_type").qualified_name)),
            .i64x2_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("i64x2_type").qualified_name)),
            .bool_type = try common.insertIdent(gpa, Ident.for_text(CIR.builtinTypeSpec("bool_type").qualified_name)),
            .before_dot = try common.insertIdent(gpa, Ident.for_text("before_dot")),
            .after_dot = try common.insertIdent(gpa, Ident.for_text("after_dot")),
            .provided_by_compiler = try common.insertIdent(gpa, Ident.for_text("ProvidedByCompiler")),
            .tag = try common.insertIdent(gpa, Ident.for_text("tag")),
            .payload = try common.insertIdent(gpa, Ident.for_text("payload")),
            .is_negative = try common.insertIdent(gpa, Ident.for_text("is_negative")),
            .digits_before_pt = try common.insertIdent(gpa, Ident.for_text("digits_before_pt")),
            .digits_after_pt = try common.insertIdent(gpa, Ident.for_text("digits_after_pt")),
            .digits_after_pt_count = try common.insertIdent(gpa, Ident.for_text("digits_after_pt_count")),
            .box_method = try common.insertIdent(gpa, Ident.for_text("box")),
            .unbox_method = try common.insertIdent(gpa, Ident.for_text("unbox")),
            // Fully qualified Box intrinsic method names
            .builtin_box_box = try common.insertIdent(gpa, Ident.for_text("Builtin.Box.box")),
            .builtin_box_unbox = try common.insertIdent(gpa, Ident.for_text("Builtin.Box.unbox")),
            .to_inspect = try common.insertIdent(gpa, Ident.for_text("to_inspect")),
            .ok = try common.insertIdent(gpa, Ident.for_text("Ok")),
            .err = try common.insertIdent(gpa, Ident.for_text("Err")),
            .from_numeral = try common.insertIdent(gpa, Ident.for_text(Ident.FROM_NUMERAL_METHOD_NAME)),
            .from_quote = try common.insertIdent(gpa, Ident.for_text(Ident.FROM_QUOTE_METHOD_NAME)),
            .from_interpolation = try common.insertIdent(gpa, Ident.for_text("from_interpolation")),
            .true_tag = try common.insertIdent(gpa, Ident.for_text("True")),
            .false_tag = try common.insertIdent(gpa, Ident.for_text("False")),
            // from_utf8 result fields
            .byte_index = try common.insertIdent(gpa, Ident.for_text("byte_index")),
            .string = try common.insertIdent(gpa, Ident.for_text("string")),
            .is_ok = try common.insertIdent(gpa, Ident.for_text("is_ok")),
            .problem_code = try common.insertIdent(gpa, Ident.for_text("problem_code")),
            // from_utf8 error payload fields (BadUtf8 record)
            .problem = try common.insertIdent(gpa, Ident.for_text("problem")),
            .index = try common.insertIdent(gpa, Ident.for_text("index")),
            // Synthetic identifiers for ? operator desugaring
            .question_ok = try common.insertIdent(gpa, Ident.for_text("#ok")),
            .question_err = try common.insertIdent(gpa, Ident.for_text("#err")),
            // Synthetic identifier for .. implicit rigids in open tag unions or records
            .open_ext = try common.insertIdent(gpa, Ident.for_text("#others")),
            // Synthetic identifier naming rigid presence vars for `?:` fields
            .optional_presence = try common.insertIdent(gpa, Ident.for_text("#optional")),
            // Error tag for optional field access on an absent field
            .missing_field = try common.insertIdent(gpa, Ident.for_text("MissingField")),
            // Synthetic identifier for polarity-deferred tag union extensions
            .polarity_var = try common.insertIdent(gpa, Ident.for_text(types_mod.polarity_var_text)),
        };
    }
};

/// Owner identity for static-dispatch method lookup: the declaration, in this
/// environment, of the type whose `.{ … }` block declares the method. A type's
/// methods are registered only by the module that declares the type, so every
/// owner in a method table is one of that module's own declarations.
pub const MethodOwner = extern struct {
    owner: CIR.Statement.Idx,

    pub fn initSelf(owner: CIR.Statement.Idx) MethodOwner {
        return .{ .owner = owner };
    }

    pub fn eql(a: MethodOwner, b: MethodOwner) bool {
        return a.owner == b.owner;
    }
};

/// Key for method lookup: (owner declaration, method_ident) pair.
pub const MethodKey = extern struct {
    owner: CIR.Statement.Idx,
    method_ident_bits: u32,

    pub fn init(owner: MethodOwner, method_ident: Ident.Idx) MethodKey {
        return .{
            .owner = owner.owner,
            .method_ident_bits = @bitCast(method_ident),
        };
    }

    pub fn ownerIdent(self: MethodKey) MethodOwner {
        return .{ .owner = self.owner };
    }

    pub fn methodIdent(self: MethodKey) Ident.Idx {
        return @bitCast(self.method_ident_bits);
    }

    pub fn order(a: MethodKey, b: MethodKey) std.math.Order {
        const a_owner = @backingInt(a.owner);
        const b_owner = @backingInt(b.owner);
        if (a_owner != b_owner) {
            return if (a_owner < b_owner) .lt else .gt;
        }

        const a_method = a.method_ident_bits;
        const b_method = b.method_ident_bits;
        if (a_method == b_method) return .eq;
        return if (a_method < b_method) .lt else .gt;
    }
};

/// Mapping from (owner declaration, method_ident) pairs to their qualified
/// method ident.
///
/// This is populated during canonicalization when methods are defined in associated blocks.
pub const MethodIdents = SortedArrayBuilder(MethodKey, Ident.Idx);
/// Type/checking and implementation metadata for a method.
pub const MethodBinding = extern struct {
    /// Node whose type variable contains the checked method type.
    type_node_idx: Node.Idx,
    /// Def that owns the method implementation identity.
    def_idx: CIR.Def.Idx,
};

/// Mapping from (owner declaration, method_ident) pairs to the method binding.
/// This keeps method implementation lookup explicit without requiring local
/// associated methods to be published through the module exposure table.
pub const MethodDefs = SortedArrayBuilder(MethodKey, MethodBinding);

/// A definition whose implementation was authored by the compiler as one
/// exact low-level operation. Canonicalization publishes this alongside CIR so
/// every later stage can consume the producer-owned runtime identity without
/// inspecting the generated lambda body.
pub const ProvidedLowLevelDef = extern struct {
    def_idx: u32,
    op: base.LowLevel,
    _padding: u16 = 0,

    pub const SafeList = collections.SafeList(@This());
};

/// Exact checker-owned shape of an iterator step result.
pub const IteratorStepTopology = extern struct {
    done_tag_ident: u32,
    one_tag_ident: u32,
    skip_tag_ident: u32,
    item_field_ident: u32,
    rest_field_ident: u32,
    one_payload_var: u32,
    skip_payload_var: u32,
};

/// Checked dispatch and topology metadata for one source `for` loop.
/// Later stages consume these exact identities instead of inferring the
/// iterator protocol from names or row shapes.
pub const ForLoopDispatchPlan = extern struct {
    node_idx: u32,
    pattern_idx: u32,
    iterable_idx: u32,
    iterator_var: u32,
    step_var: u32,
    iter_fn_var: u32,
    next_fn_var: u32,
    /// The method dispatched on the loop operand: `iter` for `for`, `stream` for `for!`.
    iter_method_ident: u32,
    /// The method that pulls each step: `next` for `for`, `next!` for `for!`.
    next_method_ident: u32,
    step_topology: IteratorStepTopology,

    pub const SafeList = collections.SafeList(@This());
};

/// Exact digit data for one numeric source node.
///
/// The parser converts numeric text to base-256 byte lists. Canonicalization
/// copies those bytes here so later stages can construct `Num.Numeral` values
/// for custom `from_numeral` calls without parsing source text. The node a
/// literal belongs to is recorded by `NumeralNodeIndex`, not here.
pub const NumeralLiteral = extern struct {
    digits_start: u32,
    before_len: u32,
    after_len: u32,
    flags: u32,
    after_decimal_digit_count: u64,

    pub const negative_flag: u32 = 1;
    pub const fractional_flag: u32 = 2;
    pub const decimal_point_flag: u32 = 4;
    pub const materialized_flag: u32 = 8;
    pub const SafeList = collections.SafeList(@This());

    pub fn isNegative(self: NumeralLiteral) bool {
        return (self.flags & negative_flag) != 0;
    }

    pub fn isFractional(self: NumeralLiteral) bool {
        return (self.flags & fractional_flag) != 0;
    }

    pub fn hadDecimalPoint(self: NumeralLiteral) bool {
        return (self.flags & decimal_point_flag) != 0;
    }

    pub fn isMaterialized(self: NumeralLiteral) bool {
        return (self.flags & materialized_flag) != 0;
    }

    comptime {
        // Every byte this struct persists must belong to a declared field. The checked
        // cache and the baked builtin artifact copy its representation verbatim, so an
        // implicit gap here writes whatever that memory happened to hold. This is the
        // same proof the serialization boundary runs; asserting it beside the
        // declaration points at this file when a field is added or reordered.
        collections.serde_validation.assertFullyDefined(@This(), "ModuleEnv.NumeralLiteral");
    }
};

/// Which source nodes have a `NumeralLiteral`, and where each one's row is:
/// one bit per node in `node_bits`, and in `word_ranks` the count of rows for
/// the nodes below each 64-node word. A node's row is that count plus the set
/// bits below it in its word, so a lookup takes constant time. Rows are
/// recorded in increasing node order.
pub const NumeralNodeIndex = struct {
    node_bits: collections.SafeList(u64),
    word_ranks: collections.SafeList(u32),

    /// An index with no nodes.
    pub fn init(gpa: std.mem.Allocator) std.mem.Allocator.Error!NumeralNodeIndex {
        var node_bits = try collections.SafeList(u64).initCapacity(gpa, 4);
        errdefer node_bits.deinit(gpa);
        return .{
            .node_bits = node_bits,
            .word_ranks = try collections.SafeList(u32).initCapacity(gpa, 4),
        };
    }

    /// Free the index.
    pub fn deinit(self: *NumeralNodeIndex, gpa: std.mem.Allocator) void {
        self.node_bits.deinit(gpa);
        self.word_ranks.deinit(gpa);
    }

    /// Record that `raw_node` has row `row_index`, the row after every row
    /// recorded so far. Nodes arrive in increasing order.
    pub fn append(self: *NumeralNodeIndex, gpa: std.mem.Allocator, raw_node: u32, row_index: u32) std.mem.Allocator.Error!void {
        const word = raw_node / 64;
        std.debug.assert(self.lastNode() == null or self.lastNode().? < raw_node);
        while (self.node_bits.len() <= word) {
            _ = try self.word_ranks.append(gpa, row_index);
            _ = self.node_bits.append(gpa, 0) catch |err| {
                _ = self.word_ranks.pop();
                return err;
            };
        }
        self.node_bits.items()[word] |= @as(u64, 1) << @intCast(raw_node % 64);
    }

    /// The row of `raw_node`, or null when it has none.
    pub fn row(self: *const NumeralNodeIndex, raw_node: u32) ?u32 {
        const word = raw_node / 64;
        const words = self.node_bits.items();
        if (word >= words.len) return null;
        const bits = words[word];
        const bit = @as(u64, 1) << @intCast(raw_node % 64);
        if (bits & bit == 0) return null;
        return self.word_ranks.items()[word] + @popCount(bits & (bit - 1));
    }

    fn lastNode(self: *const NumeralNodeIndex) ?u32 {
        const words = self.node_bits.items();
        var word = words.len;
        while (word > 0) {
            word -= 1;
            if (words[word] != 0) return @intCast(word * 64 + 63 - @clz(words[word]));
        }
        return null;
    }

    /// The serialized form: the two lists.
    pub const Serialized = extern struct {
        node_bits: collections.SafeList(u64).Serialized,
        word_ranks: collections.SafeList(u32).Serialized,

        /// Serialize `index` into this form.
        pub fn serialize(self: *@This(), index: *const NumeralNodeIndex, allocator: std.mem.Allocator, writer: *CompactWriter) std.mem.Allocator.Error!void {
            try self.node_bits.serialize(&index.node_bits, allocator, writer);
            try self.word_ranks.serialize(&index.word_ranks, allocator, writer);
        }

        /// The index this form describes, borrowing the serialized buffer.
        pub fn deserializeInto(self: *const @This(), base_addr: usize) NumeralNodeIndex {
            return .{
                .node_bits = self.node_bits.deserializeInto(base_addr),
                .word_ranks = self.word_ranks.deserializeInto(base_addr),
            };
        }
    };
};

/// One constrained-scheme use recorded by checking for static-dispatch
/// evidence. It names the source node, the scheme root used at that edge, and—
/// for an instantiation—the source-to-fresh var relation needed by its slot.
/// Ordinary evidence edges retain constrained vars; a where-method use retains
/// the instantiator's complete structural map. Shared monomorphic edges have no
/// copy pairs. Checked-artifact construction resolves the recorded vars after
/// checking settles to decide how each callee dispatch requirement was
/// satisfied at this site.
pub const SchemeUseRecord = extern struct {
    /// The node the scheme is used at, or zero, the node store's reserved
    /// node, for a `dispatch_target` or `where_method_use` edge that no
    /// source node introduced; such an edge is identified by `slot_data`.
    node_idx: u32,
    /// `Slot`—distinguishes several schemes instantiated at one node (a value
    /// use, an expression-position function stored as a value, the target of
    /// a dispatch constraint, or a per-use where-method signature copy).
    slot_kind: u32,
    /// For `dispatch_target` slots, the raw fn `Var` of the constraint whose
    /// discharge instantiated this scheme—unique per constraint
    /// instantiation, so nested evidence chains resolve without ambiguity.
    /// For `where_method_use`, the raw fn `Var` of the body dispatch whose
    /// callable instantiated the where-method signature. For
    /// `nested_function_use`, the raw `Var` of the instance the containing
    /// value stores. 0 for value use slots (keyed by `node_idx` instead).
    slot_data: u32,
    /// The scheme root `Var` used at this edge. For imported schemes this is
    /// the pristine local copy; for shared uses it is the in-flight local root.
    scheme_root: u32,
    /// Range into `scheme_use_pairs`.
    pairs_start: u32,
    pairs_len: u32,

    pub const SafeList = collections.SafeList(@This());

    pub const Slot = enum(u32) {
        /// The scheme of a value that was referenced (e.g. an `e_lookup` of a
        /// generalized definition).
        value_use,
        /// A generalized expression-position function instantiated when a
        /// containing value (record, tuple, list, tag, or nominal) stores it.
        /// The nested function specialization consumes this edge's evidence.
        nested_function_use,
        /// The scheme of the method target chosen while discharging a static
        /// dispatch constraint originating at this node.
        dispatch_target,
        /// A monomorphic reference to an in-flight unannotated definition.
        /// The edge shares the definition's vars, so its record has no copy
        /// pairs but still names the exact scheme root used by checking.
        shared_value_use,
        /// A recursive dispatch restates the obligation of the dispatch it was
        /// derived from, and reuses that ancestor's selected method instance.
        /// `slot_data` identifies this constraint, and `scheme_root` names the
        /// raw fn `Var` of the ancestor's constraint, whose `dispatch_target`
        /// record holds the evidence of both; no fresh pairs are minted.
        recursive_dispatch_target,
        /// Producer-authored provenance for a reference to a definition in an
        /// on-stack recursive binding group. This record carries no evidence
        /// or substitution of its own; an accompanying value/shared use owns
        /// those facts when the referenced scheme has quantified variables.
        recursive_reference,
        /// The platform invokes this app binding without a source call.
        /// `node_idx` names the binding's expression for diagnostics only;
        /// the platform solution owns this record, not an expression-use table.
        /// `slot_data` is the instantiated callable's raw type variable.
        platform_requirement,
        /// One body dispatch's per-use instantiation of its where-method
        /// signature. `slot_data` is the body's constraint callable and
        /// `scheme_root` is the pristine where-method signature callable.
        /// The use has no child dispatch requirements; this record deliberately
        /// relates the two callable identities for checked-plan construction.
        where_method_use,
    };
};

/// One (source scheme var → fresh instantiated var) pair of a
/// `SchemeUseRecord`. Ordinary evidence records retain constrained vars;
/// `where_method_use` retains the instantiator's complete structural map.
pub const SchemeUsePair = extern struct {
    /// Source var in the pristine scheme (`Var`).
    old_var: u32,
    /// The fresh copy created for this instantiation (`Var`).
    fresh_var: u32,

    pub const SafeList = collections.SafeList(@This());
};

/// A static-dispatch relation that checking folded into a retained same-name
/// relation, mapped to the relation on its merge chain whose target checking
/// selected. Its dispatch shares that relation's target instantiation.
pub const DispatchRelationMerge = extern struct {
    /// The folded relation's raw constraint function var (`Var`).
    dropped_fn_var: u32,
    /// The raw constraint function var of the relation that selected the
    /// target (`Var`).
    retained_fn_var: u32,

    pub const SafeList = collections.SafeList(@This());
};

/// One compiler-generated parser or encoder derivation validated by checking.
/// The referenced vars remain checker-owned here; checked publication converts
/// them to stable checked type ids before post-check compilation.
pub const GeneratedCodecDerivation = extern struct {
    kind: u32,
    /// The scheme relation this derivation answers for. It differs from
    /// `source_constraint_fn_var` when checking validated a private instance
    /// of that relation instead of the relation itself.
    template_constraint_fn_var: u32,
    source_constraint_fn_var: u32,
    source_runtime_fn_var: u32,
    source_shape_var: u32,
    source_body_shape_var: u32,
    source_encoding_var: u32,
    source_state_var: u32,
    source_error_var: u32,
    constraint_fn_var: u32,
    runtime_fn_var: u32,
    shape_var: u32,
    body_shape_var: u32,
    encoding_var: u32,
    state_var: u32,
    error_var: u32,
    calls_start: u32,
    calls_len: u32,
    /// Range of `generated_codec_renamings`: every variable-bearing type the
    /// derivation's snapshot copied, with its copy.
    renamings_start: u32,
    renamings_len: u32,

    pub const SafeList = collections.SafeList(@This());

    pub const Kind = enum(u32) {
        parser,
        encoder,
    };
};

/// One exact method callable used inside a checked generated codec.
pub const GeneratedCodecCall = extern struct {
    method_ident: u32,
    dispatcher_var: u32,
    callable_var: u32,
    /// Exact generated callable relation whose dispatch-target record owns the
    /// selected method scheme's nested evidence. A call that resolves to a
    /// nested generated derivation names that derivation's source constraint.
    evidence_var: u32,
    /// The value shape this call handles (`Var`), absent when the method has
    /// no shape-specific call contract.
    subject_var: collections.OptionalU32,
    /// Explicit dict key route (`DictKeyRoute`) for dict-subject calls, `.none` otherwise.
    dict_key_route: u32 = 0,

    pub const SafeList = collections.SafeList(@This());

    pub const DictKeyRoute = enum(u32) {
        none = 0,
        scalar_key = 1,
        unit_tag_key = 2,
        codec_with_key_start = 3,
    };
};

/// A type a generated codec derivation's snapshot copied because it contains a
/// type variable, and the copy the snapshot made of it. The derivation's
/// callables name the copy; anything checking recorded against the source
/// before the snapshot (a call's scheme substitution) names the source.
pub const GeneratedCodecRenaming = extern struct {
    /// Resolved root of the copied type at snapshot time (`Var`).
    source_var: u32,
    /// The snapshot's copy of it (`Var`).
    copy_var: u32,

    pub const SafeList = collections.SafeList(@This());
};

/// A generated codec relation that asks again for a derivation in the chain
/// of derivations whose method instantiations required it (design.md "Codec
/// Derivation Recurrence"). It is that derivation, and resolves to it.
pub const GeneratedCodecRecurrence = extern struct {
    /// The recurring relation's raw constraint function variable (`Var`).
    constraint_fn_var: u32,
    /// The `source_constraint_fn_var` of the derivation it recurs (`Var`).
    derivation_source_fn_var: u32,

    pub const SafeList = collections.SafeList(@This());
};

/// One component comparison of a derived `is_eq` or `to_hash`: the dispatch
/// checking resolved for it, exactly as if the program compared or hashed the
/// component itself (design.md "Derived Comparison Evidence").
pub const StructuralComponent = extern struct {
    /// The raw constraint function variable of the derived relation (`Var`).
    parent_fn_var: u32,
    /// The raw constraint function variable of the component's own relation,
    /// whose first argument is the component (`Var`).
    child_fn_var: u32,
    /// Which method both relations are of (`Method`).
    method: u32,

    pub const Method = enum(u32) { is_eq, to_hash };

    pub const SafeList = collections.SafeList(@This());
};

/// One static-dispatch obligation checking rejected. The raw constraint
/// function variable is the obligation identity used by dispatch expressions,
/// instantiated scheme evidence, and checked-artifact publication.
pub const RejectedStaticDispatch = extern struct {
    constraint_fn_var: u32,

    pub const SafeList = collections.SafeList(@This());

    pub fn fnVar(self: RejectedStaticDispatch) TypeVar {
        return @fromBackingInt(@intCast(self.constraint_fn_var));
    }
};

/// The use inspection makes of a `to_inspect` method: an instance of its type
/// whose result is `Str`, recorded by checking for each such method its module
/// declares (design.md "Inspect Overrides"). A method with no such instance
/// has no entry.
pub const InspectOverrideInstance = extern struct {
    def_idx: u32,
    /// Unified with the instance's callable type, and the raw identity of the
    /// use's dispatch-target scheme-use record.
    callable_var: u32,

    pub const SafeList = collections.SafeList(@This());

    pub fn def(self: InspectOverrideInstance) CIR.Def.Idx {
        return @fromBackingInt(@intCast(self.def_idx));
    }

    pub fn callableVar(self: InspectOverrideInstance) TypeVar {
        return @fromBackingInt(@intCast(self.callable_var));
    }
};

/// What a method the module declares as compiler-derived needs from its
/// callers, recorded by checking the derivation once at its owner's own type
/// parameters (design.md "Derived Method Needs"). Every such method of a
/// top-level type has one entry.
pub const DerivedMethodNeeds = extern struct {
    def_idx: u32,
    /// 0 when no caller can satisfy the derivation, whatever types it chooses.
    /// Such an entry names no parameters and no needs.
    available: u32,
    /// The type holding every type the entry names, as a function's arguments:
    /// the parameters, then each need's types in order.
    root_var: u32,
    /// How many of `root_var`'s arguments are the variables a caller chooses:
    /// the owner's type parameters and, for a codec, its encoding, state and
    /// error. One the derivation determines is the type it determined.
    parameters_len: u32,
    /// Range of `derived_method_needs_items`.
    needs_start: u32,
    needs_len: u32,

    pub const SafeList = collections.SafeList(@This());

    pub fn def(self: DerivedMethodNeeds) CIR.Def.Idx {
        return @fromBackingInt(@intCast(self.def_idx));
    }

    pub fn rootVar(self: DerivedMethodNeeds) TypeVar {
        return @fromBackingInt(@intCast(self.root_var));
    }

    pub fn isAvailable(self: DerivedMethodNeeds) bool {
        return self.available != 0;
    }
};

/// One need of a `DerivedMethodNeeds`. Its types are the next arguments of
/// the entry's root: the type the need is about and, for a kind that has one
/// (`Kind.hasCallable`), the method's type.
pub const DerivedMethodNeed = extern struct {
    kind_raw: u32,
    /// The method's name.
    method_ident: u32,

    pub const SafeList = collections.SafeList(@This());

    pub const Kind = enum(u32) {
        /// The type has the method at that type.
        method,
        /// The type, a dict's key, has the codec a dict calls for its keys.
        dict_key,
        /// The type, a codec's format, has the method. The codec protocol
        /// gives its type.
        format,

        pub fn hasCallable(self: Kind) bool {
            return switch (self) {
                .method, .dict_key => true,
                .format => false,
            };
        }
    };

    pub fn init(need_kind: Kind, method_name: Ident.Idx) DerivedMethodNeed {
        return .{ .kind_raw = @backingInt(need_kind), .method_ident = @bitCast(method_name) };
    }

    pub fn kind(self: DerivedMethodNeed) Kind {
        return @fromBackingInt(self.kind_raw);
    }

    pub fn method(self: DerivedMethodNeed) Ident.Idx {
        return @bitCast(self.method_ident);
    }
};

/// One record of the capture report a top-level `expect` builds when it
/// fails (design.md "Expect Failure Diagrams"). Canonicalization appends a
/// root's records in the order it creates their nodes, so the list is sorted
/// by `node` and each root's records are contiguous.
pub const ExpectCapture = extern struct {
    /// The top-level `s_expect` statement the record belongs to.
    expect_stmt: u32,
    /// The node the record describes: the capture block of a `value` or
    /// `region`, the `e_expect_err` of a `try_site` or `root_site`, the
    /// statement of a `slot_decl`.
    node_idx: u32,
    kind: u32,
    /// For a `value` or `region`, the capture slot it writes. For a
    /// `try_site` or `root_site`, how many slots its failure message lists:
    /// the slots that exist when control can reach it. For a `slot_decl`,
    /// the `{}` expression inside its initial value, which the checker turns
    /// the declaration into when it rejects the slot's type.
    slot: u32,
    /// Where a `value`'s diagram line hangs: the token that names it.
    anchor_start: u32,
    anchor_end: u32,
    /// The whole source expression: the captured value, the conditionally
    /// evaluated region, the `?` expression, or the expect's final expression.
    region_start: u32,
    region_end: u32,

    /// Stored capture records.
    pub const SafeList = collections.SafeList(@This());

    /// What a record describes.
    pub const Kind = enum(u32) {
        /// An intermediate value of the final expression.
        value,
        /// Source that only runs on some paths: a branch, or the right side
        /// of `and`/`or`. Its slot records whether control entered it.
        region,
        /// A `?` whose `Err` fails the expect.
        try_site,
        /// The final expression evaluating to `False`.
        root_site,
        /// The `s_var` statement that declares one capture slot. It binds no
        /// source name, so it is not a binding root of the program.
        slot_decl,
    };

    /// Decode the record's kind.
    pub fn kindOf(self: ExpectCapture) Kind {
        return @fromBackingInt(self.kind);
    }
};

/// Resolved type target for an explicit numeric suffix such as `123.U64` or
/// `123.Custom`. Canonicalization records this once from scope resolution;
/// checking consumes it directly instead of looking up the suffix text again.
pub const NumericSuffixTarget = extern struct {
    node_idx: u32,
    kind: u32,
    data1: u32,
    data2: u32,

    /// Stored suffix targets.
    pub const SafeList = collections.SafeList(@This());

    /// Encoding of the selected suffix type.
    pub const Kind = enum(u32) {
        builtin,
        local,
        external,
        external_identity,
        pending,
        invalid,
    };

    /// Selected type or an import awaiting resolution.
    pub const Target = union(enum) {
        builtin: CIR.NumKind,
        local: CIR.Statement.Idx,
        external: struct {
            import_idx: CIR.Import.Idx,
            target_node_idx: u32,
        },
        external_identity: struct {
            module_identity: base.ModuleIdentity.Idx,
            target_node_idx: u32,
        },
        pending: DeferredImportRef.Idx,
        invalid,
    };

    /// Decode the stored suffix target.
    pub fn target(self: NumericSuffixTarget) Target {
        return switch (@as(Kind, @fromBackingInt(@intCast(self.kind)))) {
            .builtin => .{ .builtin = @fromBackingInt(@intCast(self.data1)) },
            .local => .{ .local = @fromBackingInt(@intCast(self.data1)) },
            .external => .{ .external = .{
                .import_idx = @fromBackingInt(@intCast(self.data1)),
                .target_node_idx = self.data2,
            } },
            .external_identity => .{ .external_identity = .{
                .module_identity = @fromBackingInt(@intCast(self.data1)),
                .target_node_idx = self.data2,
            } },
            .pending => .{ .pending = @fromBackingInt(@intCast(self.data1)) },
            .invalid => .invalid,
        };
    }
};

/// Checker-produced construction evidence for one field omitted by a record
/// literal through defaulted-field width absorption. The field's default is
/// construction-site data; it must survive even when later value unification
/// normalizes the shared runtime row to `required`.
///
/// The module's table is sorted by `expr`, then `field_name`, so one
/// construction's omissions are a contiguous run found by `ofExpr`.
pub const RecordOmittedDefault = extern struct {
    expr: CIR.Expr.Idx,
    field_name: Ident.Idx,
    origin_module: base.ModuleIdentity.Idx,
    default_expr_node: u32,

    pub const SafeList = collections.SafeList(@This());

    pub fn lessThan(_: void, a: RecordOmittedDefault, b: RecordOmittedDefault) bool {
        if (a.expr != b.expr) return @backingInt(a.expr) < @backingInt(b.expr);
        return @as(u32, @bitCast(a.field_name)) < @as(u32, @bitCast(b.field_name));
    }

    /// The omissions of one construction in a table sorted by `lessThan`.
    pub fn ofExpr(table: []const RecordOmittedDefault, expr: CIR.Expr.Idx) []const RecordOmittedDefault {
        const wanted = @backingInt(expr);
        var low: usize = 0;
        var high: usize = table.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (@backingInt(table[mid].expr) < wanted) low = mid + 1 else high = mid;
        }
        var end = low;
        while (end < table.len and table[end].expr == expr) end += 1;
        return table[low..end];
    }
};

/// A value expression that flows into an annotated function's result with a
/// closed tag union where the annotation leaves the union open (design.md
/// "Row Subsumption"). The expression keeps its own type; the function's
/// result relates to `wide_var`, a copy of that type with each such closed
/// row re-opened. The checked body reader reports the coercion on the
/// expression's own node (`CheckedBodies.rowCoercion`), and each lowering
/// coerces the value to the wide type where the expression's parent reads it.
pub const RowCoercedResult = extern struct {
    /// The value expression node (`Node.Idx`).
    node_idx: u32,
    /// The widened copy of the expression's type (`Var`).
    wide_var: u32,

    /// The checked module's sorted table of row-coerced results.
    pub const SafeList = collections.SafeList(@This());
};

/// A source node whose own checked state is erroneous (`erroneous_nodes`).
pub const ErroneousNode = extern struct {
    node_idx: u32,

    /// The checked module's sorted table of erroneous nodes.
    pub const SafeList = collections.SafeList(@This());
};

/// A compile-time root checking selected (`selected_hoisted_roots`).
pub const SelectedHoistedRoot = HoistRoots.SelectedHoistedRoot;
/// A local function binding checking promoted to a procedure of its own
/// (`promoted_local_procedures`).
pub const PromotedLocalProcedure = HoistRoots.PromotedLocalProcedure;

/// The app definition checking solved one platform requirement with
/// (`platform_requirement_solutions`).
pub const PlatformRequirementSolution = struct {
    /// Index of the requirement in the platform's requires clause.
    requires_idx: u32,
    /// The exported app definition the requirement resolved to.
    def: CIR.Def.Idx,
    /// The solved requirement in the app's store. A function requirement names
    /// its checked invocation instance, not the uninstantiated binding scheme.
    solved_var: types_mod.Var,
    /// The checked instantiation used by this implicit platform invocation.
    /// Null when the binding has neither a substitution nor evidence.
    scheme_use: ?u32 = null,
    /// Whether the platform declares the requirement at a function type.
    is_function: bool,
    outcome: Outcome,
    /// Range of `platform_requirement_identity_vars`: the requirement type's
    /// identity variables in the app's store, in canonical identity-slot
    /// order.
    identities_start: u32,
    identities_len: u32,

    pub const Outcome = enum(u8) { success, checked_error };

    pub const SafeList = collections.SafeList(@This());
};

/// A `match` or destructure whose exhaustiveness checking left to be decided
/// after checking (`exhaustiveness_obligations`). Its index in the module's
/// list is the checked exhaustiveness site id.
pub const ExhaustivenessObligation = struct {
    mode: Mode,
    source: Source,
    region: Region,

    pub const Mode = enum(u8) {
        /// Missing cases are a diagnostic unless a compile-time root that
        /// replaces the site decides it by evaluation.
        static,
        /// Only an evaluation that reaches a missing case reports it.
        empirical,
    };

    pub const Source = union(enum) {
        match_expr: CIR.Expr.Idx,
        destructure_pattern: CIR.Pattern.Idx,
    };

    pub const SafeList = collections.SafeList(@This());
};

/// A source node whose checked value is a rank-1 polymorphic type scheme.
///
/// Generalization records this explicitly because a partially generalized
/// scheme can have a monomorphic structural root with quantified descendants.
/// Consumers must therefore not infer scheme-ness from the root variable's
/// rank. The table is kept sorted by `node_idx` for allocation-free imported
/// lookup.
pub const BindingScheme = extern struct {
    node_idx: u32,

    pub const SafeList = collections.SafeList(@This());
};

/// The top-level value definition that owns a node: the definition's own
/// node, its expression, or a node of its pattern.
pub const TopLevelDefOwner = extern struct {
    node: u32,
    def: CIR.Def.Idx,

    pub const SafeList = collections.SafeList(@This());
};

/// Import-facing eligibility of a callable definition for stored constants.
/// Checking publishes one row per module-global definition and per method
/// binding's definition, ordered by definition id.
/// The body and its transitive callee dependencies are owned by that checker.
pub const CallableCheckingFact = extern struct {
    def: CIR.Def.Idx,
    allows_stored_const: u32,

    pub const SafeList = collections.SafeList(@This());
};

/// Checking's import-facing identity and the current content identities that
/// bind its owner parameters. The digest never substitutes for an implementation
/// identity. Canonicalized environments have an unpublished dependency.
pub const CheckingDependency = struct {
    digest: [32]u8 = @splat(0),
    owners: collections.SafeList(base.ModuleIdentity.Hash) = .{},
    /// Producer-owned interface slot to current source node.
    references: collections.SafeList(u32) = .{},
    published: bool = false,
    /// The types importers read. Builtin has none: it is complete before any
    /// module that imports it is checked, so importers read its own store.
    interface: ?*ModuleInterface = null,

    pub fn deinit(self: *CheckingDependency, allocator: Allocator) void {
        if (self.interface) |interface| {
            interface.deinit(allocator);
            allocator.destroy(interface);
        }
        self.owners.deinit(allocator);
        self.references.deinit(allocator);
    }

    pub const Serialized = extern struct {
        digest: [32]u8,
        owners: collections.SafeList(base.ModuleIdentity.Hash).Serialized,
        references: collections.SafeList(u32).Serialized,
        published: u64,
        interface: ModuleInterface.Serialized,
        has_interface: u64,

        pub fn serialize(self: *@This(), value: *const CheckingDependency, allocator: Allocator, writer: *CompactWriter) Allocator.Error!void {
            self.digest = value.digest;
            self.published = @intFromBool(value.published);
            try self.owners.serialize(&value.owners, allocator, writer);
            try self.references.serialize(&value.references, allocator, writer);
            self.has_interface = @intFromBool(value.interface != null);
            if (value.interface) |interface| {
                try self.interface.serialize(interface, allocator, writer);
            } else {
                self.interface = std.mem.zeroes(ModuleInterface.Serialized);
            }
        }

        pub fn deserializeInto(self: *const @This(), address: usize, gpa: Allocator, access: types_mod.LoadedAccess) Allocator.Error!CheckingDependency {
            const interface = if (self.has_interface != 0) try gpa.create(ModuleInterface) else null;
            if (interface) |loaded| loaded.* = self.interface.deserializeInto(address, gpa, access);
            return .{
                .digest = self.digest,
                .owners = self.owners.deserializeInto(address),
                .references = self.references.deserializeInto(address),
                .published = self.published != 0,
                .interface = interface,
            };
        }
    };
};

/// One dispatch relation that remains part of a binding's scheme across
/// checked-module boundaries: a generated-codec relation, which every later
/// specialization revalidates, or a relation whose callable reaches a variable
/// the scheme quantifies but its type does not, which evidence reads that
/// variable through. A function-body binding holds the latter for its own
/// relations (design.md "Scheme Relations Through Unrooted Variables"), and a
/// definition for those of the definitions it generalizes with (design.md
/// "Requirements Of A Recursive Group"). `scheme_root` preserves alias
/// identity when a cached checked environment is rechecked, and
/// `constraint_index` names the exact `StaticDispatchConstraint` in this
/// environment's serialized `TypeStore`; import copying therefore preserves
/// the complete callable graph and metadata without reconstructing either from
/// the receiver's final shape.
pub const BindingSchemeCodecRequirement = extern struct {
    /// Binding source var, or a synthetic pristine imported scheme var. The
    /// latter has no CIR node but still owns a complete evidence schema.
    node_idx: u32,
    scheme_root: u32,
    receiver_var: u32,
    constraint_index: u32,
    /// The checker retired definition-side validation because this relation
    /// must be instantiated before a concrete codec can be selected.
    requires_instantiation: u32,
    /// Persist the producer's classification for checked-environment rechecks.
    is_synthetic: u32,
    /// Each use validates this relation at its own types, but nothing in the
    /// binding's body reads its evidence, so it is no evidence parameter of
    /// the scheme and no caller supplies it.
    validation_only: u32,

    pub const SafeList = collections.SafeList(@This());
};

/// A loaded cache entry an environment is relocated in place inside. The
/// environment's lists read and write its bytes until they grow, so the entry
/// lives exactly as long as the environment.
pub const LoadedEntry = struct {
    bytes: []align(collections.CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) u8,
    /// Releases `bytes` (an unmapping, or a free with the given allocator).
    release: *const fn ([]align(collections.CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) u8, std.mem.Allocator) void,
};

gpa: std.mem.Allocator,

/// The loaded cache entry this environment's borrowed lists point into, which
/// `deinit` releases after everything else. Null when the environment's lists
/// own their memory, or borrow memory that outlives it (such as the compiler's
/// embedded Builtin bytes).
loaded_entry: ?LoadedEntry = null,

common: CommonEnv,
types: TypeStore,

// Module compilation fields
// NOTE: These fields are populated during canonicalization and preserved for later use

/// The kind of module (type_module, app, etc.) - set during canonicalization
module_kind: ModuleKind,
/// The compiler role of this module, known before header canonicalization.
module_role: ModuleRole,
/// Which top-level `expect`s record their intermediate values.
expect_diagrams: ExpectDiagrams,
/// Whether checking fills `derived_method_needs`.
derived_needs_recording: DerivedNeedsRecording,
/// All the definitions in the module (populated by canonicalization)
all_defs: CIR.Def.Span,
/// Module-global value definitions: top-level values, associated items, and
/// compiler-created hosted globals. Local block definitions are not included.
global_value_defs: CIR.Def.Span,
/// Exact module-global value definitions selected by canonicalization's
/// source-name collision policy. Contains one definition per source-visible
/// name plus every definition whose pattern has no single source name.
top_level_value_defs: CIR.Def.Span,
/// Module-global definitions that introduce checked value bindings. Concrete
/// shadowed definitions retain their exact identities; annotation-only
/// declarations superseded by an implementation are excluded.
value_binding_defs: CIR.Def.Span,
/// Every definition whose value is a hosted lambda: the annotation-only
/// declarations the hosted transform rewrote, or a default app's `echo!`.
hosted_defs: CIR.Def.Span,
/// Every declaration in a function body that has no implementation: an
/// annotation-only declaration, or a compiler-derived method of a type
/// declared there. Each is also a statement of its enclosing block, and none
/// is in `all_defs`. It has no value, so nothing captures it, and checking
/// consults this list to report or resolve a reference to one.
bodyless_local_defs: collections.SafeList(CIR.Def.Idx),
/// Diagnostic-only host origins of callable results, indexed by definition node.
/// Names are owned by this module; NONE means no established origin.
diagnostic_hosted_returns: collections.SafeList(Ident.Idx),
/// All the top-level statements in the module (populated by canonicalization)
all_statements: CIR.Statement.Span,
/// All canonical type-declaration statements in the module.
type_decls: CIR.Statement.Span,
/// Type declarations prepared by forward references before their source declaration.
forward_type_decls: CIR.Statement.Span,
/// Definitions that are exported by this module (populated by canonicalization)
exports: CIR.Def.Span,
/// Required type signatures for platform modules (from `requires { main! : () => {} }`)
/// Maps identifier names to their expected type annotations.
/// Empty for non-platform modules.
requires_types: RequiredType.SafeList,
/// Type alias mappings from for-clauses in requires declarations.
/// Stores (alias_name, rigid_name) pairs like (Model, model).
for_clause_aliases: ForClauseAlias.SafeList,
/// Platform provides entries mapping Roc identifiers to FFI symbols.
/// Populated during canonicalization for platform modules. Empty for non-platform modules.
provides_entries: ProvidesEntry.SafeList,
/// Platform hosted entries in header declaration order (defines dispatch order)
hosted_entries: HostedEntry.SafeList,
/// All builtin stmts (temporary until module imports are working)
builtin_statements: CIR.Statement.Span,
/// All external declarations referenced in this module
external_decls: CIR.ExternalDecl.SafeList,
/// Store for interned module imports
imports: CIR.Import.Store,
/// Source-relative file imports read while canonicalizing this module.
file_dependencies: FileDependency.SafeList,
/// Deferred references into imported modules, in the order canonicalization
/// recorded them. `can`'s import-resolution drain consumes this list once.
deferred_import_refs: DeferredImportRef.SafeList,
/// The content identity of the module each entry of `imports` resolved to,
/// parallel to `imports.imports` by index. Written by the import-resolution
/// drain and absent for an import that resolution rejected. A module that
/// follows an exposed alias out of an imported module reads this table on the
/// alias's owning environment to reach the module the alias names, without
/// spelling any module's name.
import_identities: collections.SafeList(collections.OptionalId(base.ModuleIdentity.Idx)),
/// The module's source-visible final path segment, such as `Foo` for the
/// logical module path `Folder/Foo`.
/// Used for type-module main types and associated-name construction; logical
/// import paths remain in coordinator state.
module_name: []const u8,
/// The module's bare name as an interned identifier (e.g., "Color").
/// Used for display, type module validation, and method name construction.
display_module_name_idx: Ident.Idx,
/// Package-qualified module display name (e.g., "pf.Color"), borrowed from
/// the coordinator's module state. Display-only; identity comparisons use
/// content-based module identities (see `module_identities`). Which package a
/// module belongs to is workspace information, so it is runtime-only like
/// `module_name`: it is never serialized, and the coordinator records it on
/// every environment it installs for the module, whether canonicalized or
/// checked, fresh or loaded from a cache. Empty for environments built outside
/// the coordinator; `qualifiedModuleName` then reports the bare name.
qualified_module_name: []const u8,
/// How this module's source lines up with the user's file when the CLI
/// compiles it from a staged copy (a default app), so post-check source
/// locations name the user's lines. Workspace information like
/// `qualified_module_name`: never serialized, and recorded by the coordinator
/// on every environment it installs for the staged entry module. Hashed into
/// the module's source inputs, since lowered code carries its locations.
staged_source_map: ?base.StagedSourceMap = null,
/// The path of the user's file this module's source was read from (for a
/// staged default app, the user's file rather than the staged copy), for
/// reporting the work in progress on the module (`base.in_progress`).
/// Workspace information like `qualified_module_name`: never serialized,
/// never hashed, and recorded by the coordinator on every environment it
/// installs for the module. Empty for environments built outside the
/// coordinator.
source_path: []const u8 = "",
/// Env-local module identity table: dense `base.ModuleIdentity.Idx` -> 32-byte
/// deep content hash (see `base.module_identity`). Entry ids are the
/// `origin_module` values stored on nominal/alias types in this env's type
/// store. Populated by `setContentIdentity` (self) and by cross-store type
/// copies rebasing imported origins into this table.
module_identities: base.SerialStringInterner,
/// Display ident (into this env's ident store) for each `module_identities`
/// entry, parallel by index. Display-only by itself; identity decisions must
/// read the paired content hash from `module_identities`.
module_identity_displays: collections.SafeList(Ident.Idx),
/// This module's own entry in `module_identities`; absent until the deep
/// content identity has been computed (after import resolution, before
/// type-checking).
self_module_identity: collections.OptionalId(base.ModuleIdentity.Idx),
/// The hash `self_module_identity` names. Kept outside the table, which this
/// module's checking still adds to while importers read this.
content_identity: base.ModuleIdentity.Hash = @splat(0),
/// The digest of `common.source`, taken once where the source bytes were
/// first in hand. Every identity and cache key that depends on the source
/// text reads this instead of hashing the text: the content identity above,
/// the checked-module key, the typing key, and stored diagnostic provenance.
source_digest: base.SourceDigest,
/// Diagnostics collected during canonicalization (optional)
diagnostics: CIR.Diagnostic.Span,
/// Stores the raw nodes which represent the intermediate representation
/// Uses an efficient data structure, and provides helpers for storing and retrieving nodes.
store: NodeStore,

/// Exact strict-demand edges between top-level definitions, which checking
/// produces once it has resolved dispatch; serialization preserves them for
/// checked-artifact publication. It is not a transient traversal aid.
top_level_demand_dependencies: DependencyGraph.Dependency.SafeList,
top_level_demand_dependencies_ready: bool,
/// The top-level definitions whose calls can invoke a function value they do
/// not name, in ascending order (design.md "Function Values In Strict
/// Demand"): functions whose bodies can, and definitions holding values.
/// Checking produces it with the strict-demand relation; importers read it.
invoking_defs: collections.SafeList(CIR.Def.Idx),
/// Exact stored-constant eligibility of each global or method callable, published after
/// checking settles its body. Importers consume this instead of scanning CIR.
callable_checking_facts: CallableCheckingFact.SafeList,
/// The owning top-level value definition of each node a top-level value
/// definition owns, in ascending node order. Canonicalization produces it;
/// checking and importers read it.
top_level_def_owners: TopLevelDefOwner.SafeList,
checking_dependency: CheckingDependency,

/// True only after `check.TypedCIR.prepareRuntimeEnv` has prepared this env for
/// checked-artifact consumption. Serialized user modules intentionally do not
/// preserve this flag; the baked builtin module does, because its static env is
/// prepared before embedding and must not allocate/copy on compiler startup.
runtime_prepared: bool,

/// Well-known identifiers for type checking, operator desugaring, and layout generation.
/// Interned once during init to avoid repeated string comparisons.
idents: CommonIdents,

/// Import mapping for type display names in error messages.
/// Maps fully-qualified type identifiers to their shortest display names based on imports.
/// Built during canonicalization when processing import statements.
/// Example: "MyModule.Foo" -> "F" if user has `import MyModule exposing [Foo as F]`
import_mapping: types_mod.import_mapping.ImportMapping,

/// Mapping from (owner declaration, method_ident) pairs to qualified method idents.
/// Populated during canonicalization when methods are defined in associated blocks.
method_idents: MethodIdents,
/// Mapping from (owner declaration, method_ident) pairs to defining def indices.
method_defs: MethodDefs,
/// Compiler-authored low-level implementations, ordered by definition index.
provided_low_level_defs: ProvidedLowLevelDef.SafeList,

/// Dispatch plans attached by checking to source `for` loop nodes.
for_loop_dispatch_plans: ForLoopDispatchPlan.SafeList,
/// Base-256 bytes referenced by `numeral_literals`.
numeral_digit_bytes: collections.SafeList(u8),
/// Exact numeric literals attached to source expression and pattern nodes,
/// in node order.
numeral_literals: NumeralLiteral.SafeList,
/// The row in `numeral_literals` of each node that has one.
numeral_nodes: NumeralNodeIndex,
/// Scope-resolved explicit numeric suffix targets attached by canonicalization.
numeric_suffix_targets: NumericSuffixTarget.SafeList,
/// Capture records of every diagrammed top-level `expect`, sorted by node.
expect_captures: ExpectCapture.SafeList,
/// Constrained-scheme uses recorded by checking for static-dispatch evidence;
/// consumed at checked-module publication.
scheme_uses: SchemeUseRecord.SafeList,
/// Flat pool of (source scheme var → fresh var) pairs backing
/// `scheme_uses`.
scheme_use_pairs: SchemeUsePair.SafeList,
/// Static-dispatch relations folded into a relation whose target checking
/// selected; consumed at checked-module publication.
dispatch_relation_merges: DispatchRelationMerge.SafeList,
/// Exact source bindings that checking generalized into rank-1 type schemes.
/// Sorted by source node for allocation-free cross-module lookup.
binding_schemes: BindingScheme.SafeList,
/// Value expressions whose checked type is a widening copy of their own
/// type, which lowering coerces the expression's value to. Sorted by source
/// node.
row_coerced_results: RowCoercedResult.SafeList,
/// Nodes whose own checked state is erroneous: an expression or pattern
/// whose type contains an error, a runtime error node, or a dispatch whose
/// obligation checking rejected. Recorded once checking is complete.
/// Sorted by source node.
erroneous_nodes: ErroneousNode.SafeList,
/// Compile-time roots checking selected, in selection order.
selected_hoisted_roots: collections.SafeList(SelectedHoistedRoot),
/// Local function bindings checking promoted to procedures of their own.
promoted_local_procedures: collections.SafeList(PromotedLocalProcedure),
/// For an app checked against its platform's requirements: one solution per
/// requirement checking finalized, in requires-clause order.
platform_requirement_solutions: PlatformRequirementSolution.SafeList,
/// Flat pool backing `PlatformRequirementSolution.identities_start/identities_len`.
platform_requirement_identity_vars: collections.SafeList(types_mod.Var),
/// Exhaustiveness checks checking left to evaluation or to the build's
/// diagnostics, indexed by checked exhaustiveness site id.
exhaustiveness_obligations: ExhaustivenessObligation.SafeList,
/// Generated-codec relations carried by those schemes. Sorted by source node;
/// multiple requirements for one binding occupy one contiguous run.
binding_scheme_codec_requirements: BindingSchemeCodecRequirement.SafeList,
/// Generated codec derivations validated by checking and consumed by checked
/// artifact publication.
generated_codec_derivations: GeneratedCodecDerivation.SafeList,
/// Flat pool backing `generated_codec_derivations.calls_start/calls_len`.
generated_codec_calls: GeneratedCodecCall.SafeList,
/// Flat pool backing `generated_codec_derivations.renamings_start/renamings_len`.
generated_codec_renamings: GeneratedCodecRenaming.SafeList,
/// Generated codec relations that resolve to a derivation they recur.
generated_codec_recurrences: GeneratedCodecRecurrence.SafeList,
/// The component comparisons of derived `is_eq`s and `to_hash`es whose
/// evidence a type alone may not determine, in the order checking derived
/// them.
structural_components: StructuralComponent.SafeList,
/// Static-dispatch obligations explicitly rejected by checking. Publication
/// consumes these records instead of inferring rejection from erroneous types.
rejected_static_dispatches: RejectedStaticDispatch.SafeList,
/// Exact default identities selected at record-literal omission sites.
record_omitted_defaults: RecordOmittedDefault.SafeList,
/// Checked `to_inspect` instances at result `Str`, one per method that has one.
inspect_override_instances: InspectOverrideInstance.SafeList,
/// What each compiler-derived method of a top-level type needs.
derived_method_needs: DerivedMethodNeeds.SafeList,
/// Flat pool backing `derived_method_needs.needs_start/needs_len`.
derived_method_needs_items: DerivedMethodNeed.SafeList,

/// A type alias mapping from a for-clause: [Model : model]
/// Maps an alias name (Model) to a rigid variable name (model)
pub const ForClauseAlias = struct {
    /// The platform-local alias name (e.g., "Model").
    alias_name: Ident.Idx,
    /// The rigid variable name (e.g., "model") - the rigid in the required type
    rigid_name: Ident.Idx,
    /// The type annotation of this alias stmt
    alias_stmt_idx: CIR.Statement.Idx,

    pub const SafeList = collections.SafeList(@This());
};

/// Platform provides entry mapping a Roc identifier to its FFI symbol.
/// Populated during canonicalization for platform modules from the provides clause.
/// For example, `{ main_for_host!: "main" }` creates an entry with ident="main_for_host!"
/// and ffi_symbol pointing to the interned string "main".
pub const ProvidesEntry = struct {
    /// The Roc identifier (e.g., "main_for_host!")
    ident: Ident.Idx,
    /// The FFI symbol string (e.g., "main")
    ffi_symbol: StringLiteral.Idx,
    /// The platform-local definition selected by this declaration, or null
    /// when canonicalization diagnosed an invalid target.
    local_def: ?CIR.Def.Idx,

    pub const SafeList = collections.SafeList(@This());
};

/// Platform hosted entry mapping a linker symbol to a hosted function in an
/// exposed type module. Populated during canonicalization for platform modules
/// from the hosted clause, in declaration order (which defines hosted dispatch
/// order). For example, `hosted { "roc_stdout_line": Stdout.line! }` creates an
/// entry with module_ident="Stdout", func_ident="line!", and symbol pointing to
/// the interned string "roc_stdout_line".
pub const HostedEntry = struct {
    pub const TargetStatus = enum(u8) {
        unresolved,
        resolved,
        missing_module,
        missing_value,
        /// The target's module has no source file, which the import that names
        /// the module reports.
        source_not_found,
    };

    /// The type module name (e.g., "Stdout"); null for unqualified functions
    module_ident: ?Ident.Idx,
    /// The hosted function name (e.g., "line!")
    func_ident: Ident.Idx,
    /// The literal linker symbol (e.g., "roc_stdout_line")
    symbol: StringLiteral.Idx,
    /// Exact imported definition selected by this entry after canonicalization.
    target_import: ?CIR.Import.Idx,
    target_def: ?CIR.Def.Idx,
    target_status: TargetStatus,

    pub const SafeList = collections.SafeList(@This());
};

/// Required type for platform modules - maps an identifier to its expected type annotation.
/// Used to enforce that apps provide values matching the platform's required types.
pub const RequiredType = struct {
    /// The identifier name (e.g., "main!")
    ident: Ident.Idx,
    /// The canonicalized type annotation for this required value
    type_anno: CIR.TypeAnno.Idx,
    /// Region of the requirement for error reporting
    region: Region,
    /// Type alias mappings from the for-clause (e.g., [Model : model])
    /// These specify which app type aliases should be substituted for which rigids
    type_aliases: ForClauseAlias.SafeList.Range,

    pub const SafeList = collections.SafeList(@This());
};

/// File import dependency state for watch mode and checked-cache identity.
/// The content hash is meaningful only when the state is `present`, where it
/// is the `base.SourceDigest` of the file's bytes, taken when they were read.
pub const FileDependencyState = enum(u8) {
    pending,
    missing,
    unreadable,
    present,
};

/// Source-relative file import dependency for watch mode and checked-cache
/// identity. `relative_path` is interpreted relative to the module source
/// directory by higher-level build code; it is never an absolute or realpathed
/// host path.
pub const FileDependency = extern struct {
    relative_path: StringLiteral.Idx,
    state: FileDependencyState,
    _padding: [3]u8 = .{ 0, 0, 0 },
    content_hash: [32]u8,
    start_offset: u32,
    end_offset: u32,

    pub const SafeList = collections.SafeList(@This());

    pub fn region(self: @This()) Region {
        return .{
            .start = .{ .offset = self.start_offset },
            .end = .{ .offset = self.end_offset },
        };
    }
};

/// What a deferred import reference denotes at its source position, and which
/// node shape resolution patches it into.
pub const DeferredRefKind = enum(u8) {
    /// An expression naming a value in the imported module.
    expr_value,
    /// An expression applying an imported nominal type to a backing value.
    expr_nominal,
    /// A pattern matching an imported nominal type against a backing pattern.
    pattern_nominal,
    /// A type-annotation lookup (`ty_lookup`) naming an imported type.
    type_anno_lookup,
    /// A type-annotation application (`ty_apply`) naming an imported type.
    type_anno_apply,
    /// A literal suffix naming an imported type.
    numeric_suffix,
    /// An `import` statement itself. Whether the name it spells denotes a
    /// module at all is not a source-local question, so the statement waits
    /// here for the answer.
    import_statement,
    /// One item of an `import ... exposing [...]` list. Whether the module
    /// exposes it, and as what, is the import statement's own question.
    exposed_item,
    /// A platform `hosted` entry naming a function in an imported module.
    /// `node_idx` is the entry's index in `hosted_entries`.
    hosted_entry,
    /// An `import "path" as name` file import. Reading the file is filesystem
    /// input, so the expression waits here for its bytes.
    file_import,
    /// A platform or package header's `exposes` entry naming a type nested in
    /// another module (`Util.Inner`). Whether that module defines it is
    /// settled once, when the module completes, and handed to the drain.
    /// `item_name` is the public name the entry makes, `module_name` its
    /// qualifier, and `path` the nested type it names.
    header_exposure,
    /// An alias declaration whose name shadows a type bound by an import and
    /// whose annotation, reached through an import too, may name that same
    /// type. `node_idx` is the annotation, whose own entry precedes this one,
    /// `item_name` the alias's name, and the path the shadowed type. The alias
    /// shadows it unless both resolve to one declaration.
    shadowed_type,
};

/// The diagnostic a deferred import reference produces when resolution cannot
/// find what the source position named. Each member names the CIR diagnostic
/// it constructs from the entry's recorded idents and the node's region.
pub const DeferredRefFailure = enum(u8) {
    /// `type_not_exposed { module_name, type_name }`
    type_not_exposed,
    /// `type_from_missing_module { module_name, type_name }`
    type_from_missing_module,
    /// `nested_type_not_found { parent_name, nested_name }`
    nested_type_not_found,
    /// `nested_value_not_found { parent_name, nested_name }`
    nested_value_not_found,
    /// `qualified_ident_does_not_exist { ident }`
    qualified_ident_does_not_exist,
    /// `value_not_exposed { module_name, value_name }`
    value_not_exposed,
    /// `module_not_imported { module_name }`
    module_not_imported,
    /// `undeclared_type { name }`
    undeclared_type,
    /// `type_alias_but_needed_nominal { name }`
    type_alias_but_needed_nominal,
    /// `record_builder_map2_not_found { type_name }`, naming the builder's
    /// type through the entry's parent name.
    record_builder_map2_not_found,
};

/// One deferred reference into an imported module.
///
/// Canonicalization never reads another user module's environment, so every
/// reference through an import is emitted as a placeholder node plus one of
/// these entries. `can`'s import-resolution drain walks this list once, after
/// the module's imports have completed, and rewrites each named node in place
/// into its resolved form or into a malformed node carrying the recorded
/// diagnostic. The list is the only record of this work: nothing walks the
/// CIR to rediscover it.
pub const DeferredImportRef = extern struct {
    /// The import this reference goes through, absent when the reference
    /// goes through no module import.
    import_idx: collections.OptionalId(CIR.Import.Idx),
    /// Raw node index of the node this entry resolves.
    node_idx: u32,
    /// Dotted path relative to the imported module root (e.g. `Files.Dir.Read`).
    path_bits: u32,
    /// The imported module's name as this module's source spells it.
    module_name_bits: u32,
    /// The leaf name this reference selects, for diagnostics.
    item_name_bits: u32,
    /// The parent name nested-path diagnostics report. For exposed-item checks,
    /// the source import alias, or NONE for an unaliased import.
    parent_name_bits: u32,
    /// The whole qualified spelling, for diagnostics that name it. For
    /// exposed-item checks, the local name bound by the item.
    qualified_name_bits: u32,
    kind: DeferredRefKind,
    /// Diagnostic for an import that resolution rejected or that named no module.
    missing_module_failure: DeferredRefFailure,
    /// Diagnostic for an import that resolved to a module lacking this path.
    not_found_failure: DeferredRefFailure,
    /// Keeps `flags` aligned without implicit padding.
    _reserved: u8 = 0,
    /// See `Flags`.
    flags: u16,
    /// Keeps the following `u32` fields aligned without implicit padding.
    _reserved_after_flags: u16 = 0,
    /// For an entry with `Flags.allows_tag_member`, the node that accesses the
    /// member: the call written `Q.U.v(...)`, or this entry's own node when the
    /// member is not called.
    tag_member_access_node: u32 = 0,
    /// For `file_import`, the `file_dependencies` entry this import records
    /// its read state under.
    file_dependency_idx: u32,
    /// The region a diagnostic for this entry reports at, when the source
    /// position names something narrower than the node itself -- the type name
    /// inside a qualified reference, say. `Flags.has_diagnostic_region` says
    /// whether these two hold one; otherwise the node's own region is used.
    diagnostic_region_start: u32,
    diagnostic_region_end: u32,
    /// For an entry with `Flags.allows_tag_member`, where the qualified tag
    /// `Alias.Path.U` ends in the source. It starts where the node does.
    tag_receiver_end: u32 = 0,
    /// For `exposed_item`, the exposed item this entry checks; the drain
    /// records the declaration it resolves to on that item.
    exposed_item: u32 = 0,
    /// For `shadowed_type`, where the shadowed type's import is written.
    shadowed_region_start: u32 = 0,
    shadowed_region_end: u32 = 0,

    /// Bit flags recording source-local facts the drain needs.
    pub const Flags = struct {
        /// A resolved target that is a nominal declaration may also be reached
        /// through the imported module's main type as a tag constructor.
        pub const allows_nominal_tag: u16 = 1 << 0;
        /// The import was written package-qualified (`pf.Stdout`), which only
        /// the workspace resolver can judge, so a missing module is its
        /// diagnostic to report rather than this module's.
        pub const is_package_qualified: u16 = 1 << 1;
        /// The reference names the import's own selected declaration -- a type
        /// module's main type, or the declaration a package header makes
        /// public -- rather than a path inside it.
        pub const names_import_main_type: u16 = 1 << 2;
        /// An exposed-item check expects a type declaration rather than a
        /// value definition.
        pub const selects_type: u16 = 1 << 3;
        /// A file import binds the file's raw bytes rather than its text.
        pub const file_import_is_bytes: u16 = 1 << 4;
        /// The entry carries its own diagnostic region.
        pub const has_diagnostic_region: u16 = 1 << 5;
        /// The reference is written `Alias.Name(...)` in tag position with an
        /// import's alias as the qualifier. Which declaration the qualifier
        /// denotes depends on the import: when the import selects a public
        /// declaration, that declaration owns the tag `Name`; when it selects
        /// none, the qualifier names the module and `Name` names one of its
        /// exposed types.
        pub const tag_after_import_alias: u16 = 1 << 6;
        /// An exposed-item check spells `Type.*`, which retains the import
        /// constructor lookup rules rather than binding a same-name member.
        pub const exposes_constructors: u16 = 1 << 7;
        /// The reference is written `Alias.Path.U.v` with `U` spelled as a tag
        /// and `v` as a value. When the import has no value at that path but
        /// `Alias.Path` names a nominal type, `Alias.Path.U` is a qualified tag
        /// and `v` is a member accessed on it.
        pub const allows_tag_member: u16 = 1 << 8;
    };

    pub fn has(self: @This(), flag: u16) bool {
        return (self.flags & flag) != 0;
    }

    pub const SafeList = collections.SafeList(@This());

    /// Index into a module's deferred import worklist.
    pub const Idx = enum(u32) { _ };

    pub fn path(self: @This()) Ident.Idx {
        return @bitCast(self.path_bits);
    }

    pub fn moduleName(self: @This()) Ident.Idx {
        return @bitCast(self.module_name_bits);
    }

    pub fn itemName(self: @This()) Ident.Idx {
        return @bitCast(self.item_name_bits);
    }

    pub fn parentName(self: @This()) Ident.Idx {
        return @bitCast(self.parent_name_bits);
    }

    pub fn qualifiedName(self: @This()) Ident.Idx {
        return @bitCast(self.qualified_name_bits);
    }

    /// The import this reference goes through, or null for a reference that
    /// goes through no module import. A file import is such a reference: the
    /// file it names is the `file_dependencies` entry at `file_dependency_idx`.
    pub fn importIdx(self: @This()) ?CIR.Import.Idx {
        return self.import_idx.get();
    }
};

/// Initialize the compilation fields in an existing ModuleEnv
pub fn initCIRFields(self: *Self, module_name: []const u8) Allocator.Error!void {
    self.module_kind = .module; // Placeholder - set to actual kind during header canonicalization
    self.module_role = .user;
    self.expect_diagrams = .effectful;
    self.derived_needs_recording = .unrecorded;
    self.all_defs = .{ .span = .{ .start = 0, .len = 0 } };
    self.global_value_defs = .{ .span = .{ .start = 0, .len = 0 } };
    self.top_level_value_defs = .{ .span = .{ .start = 0, .len = 0 } };
    self.value_binding_defs = .{ .span = .{ .start = 0, .len = 0 } };
    self.hosted_defs = .{ .span = .{ .start = 0, .len = 0 } };
    self.all_statements = .{ .span = .{ .start = 0, .len = 0 } };
    self.type_decls = .{ .span = .{ .start = 0, .len = 0 } };
    self.forward_type_decls = .{ .span = .{ .start = 0, .len = 0 } };
    self.exports = .{ .span = .{ .start = 0, .len = 0 } };
    self.builtin_statements = .{ .span = .{ .start = 0, .len = 0 } };
    // Note: external_decls already exists from ModuleEnv.init(), so we don't create a new one
    self.imports = CIR.Import.Store.init();
    self.module_name = module_name;
    self.display_module_name_idx = try self.insertIdent(Ident.for_text(module_name));
    self.diagnostics = CIR.Diagnostic.Span{ .span = base.DataSpan{ .start = 0, .len = 0 } };
    // Note: self.store already exists from ModuleEnv.init(), so we don't create a new one
    self.top_level_demand_dependencies = .{};
    self.top_level_demand_dependencies_ready = false;
    self.invoking_defs = .{};
    self.callable_checking_facts = .{};
    self.top_level_def_owners = .{};
    self.checking_dependency = .{};
    self.runtime_prepared = false;
}

/// Initialize the module environment with capacity heuristics based on source
/// size. This digests `source`; a caller that already holds the digest of
/// these bytes uses `initWithSourceDigest` so the source is hashed once.
pub fn init(gpa: std.mem.Allocator, source: []const u8) std.mem.Allocator.Error!Self {
    return initWithSourceDigest(gpa, source, base.SourceDigest.of(source));
}

/// Initialize the module environment for `source`, whose digest the caller
/// already computed where it read the bytes.
pub fn initWithSourceDigest(
    gpa: std.mem.Allocator,
    source: []const u8,
    source_digest: base.SourceDigest,
) std.mem.Allocator.Error!Self {
    var common = try CommonEnv.init(gpa, source);
    const idents = try CommonIdents.insert(gpa, &common);

    // Use source-based heuristics for initial capacities
    // Typical Roc code generates ~1 node per 20 bytes
    // Use generous minimums to avoid too many reallocations for small files
    const source_len = source.len;
    const node_capacity = @max(1024, @min(100_000, source_len / 20));

    return Self{
        .gpa = gpa,
        .common = common,
        .types = try TypeStore.initFromSourceLen(gpa, source_len),
        .module_kind = .module, // Placeholder - set to actual kind during header canonicalization
        .module_role = .user,
        .expect_diagrams = .effectful,
        .derived_needs_recording = .unrecorded,
        .all_defs = .{ .span = .{ .start = 0, .len = 0 } },
        .global_value_defs = .{ .span = .{ .start = 0, .len = 0 } },
        .top_level_value_defs = .{ .span = .{ .start = 0, .len = 0 } },
        .value_binding_defs = .{ .span = .{ .start = 0, .len = 0 } },
        .hosted_defs = .{ .span = .{ .start = 0, .len = 0 } },
        .bodyless_local_defs = .{},
        .diagnostic_hosted_returns = .{},
        .all_statements = .{ .span = .{ .start = 0, .len = 0 } },
        .type_decls = .{ .span = .{ .start = 0, .len = 0 } },
        .forward_type_decls = .{ .span = .{ .start = 0, .len = 0 } },
        .exports = .{ .span = .{ .start = 0, .len = 0 } },
        .requires_types = try RequiredType.SafeList.initCapacity(gpa, 4),
        .for_clause_aliases = try ForClauseAlias.SafeList.initCapacity(gpa, 4),
        .provides_entries = try ProvidesEntry.SafeList.initCapacity(gpa, 4),
        .hosted_entries = try HostedEntry.SafeList.initCapacity(gpa, 4),
        .builtin_statements = .{ .span = .{ .start = 0, .len = 0 } },
        .external_decls = try CIR.ExternalDecl.SafeList.initCapacity(gpa, 16),
        .imports = CIR.Import.Store.init(),
        .file_dependencies = .{},
        .deferred_import_refs = .{},
        .import_identities = .{},
        .module_name = "", // May be set later during canonicalization
        .display_module_name_idx = Ident.Idx.NONE, // Will be set later during canonicalization
        .qualified_module_name = "", // Recorded by the coordinator
        .module_identities = .{},
        .module_identity_displays = .{},
        .self_module_identity = .none,
        .source_digest = source_digest,
        .diagnostics = CIR.Diagnostic.Span{ .span = base.DataSpan{ .start = 0, .len = 0 } },
        .store = try NodeStore.initCapacity(gpa, node_capacity),
        .top_level_demand_dependencies = .{},
        .top_level_demand_dependencies_ready = false,
        .invoking_defs = .{},
        .callable_checking_facts = .{},
        .top_level_def_owners = .{},
        .checking_dependency = .{},
        .runtime_prepared = false,
        .idents = idents,
        .import_mapping = types_mod.import_mapping.ImportMapping.init(gpa),
        .method_idents = MethodIdents.init(),
        .method_defs = MethodDefs.init(),
        .provided_low_level_defs = try ProvidedLowLevelDef.SafeList.initCapacity(gpa, 4),
        .for_loop_dispatch_plans = try ForLoopDispatchPlan.SafeList.initCapacity(gpa, 4),
        .numeral_digit_bytes = try collections.SafeList(u8).initCapacity(gpa, 32),
        .numeral_literals = try NumeralLiteral.SafeList.initCapacity(gpa, 8),
        .numeral_nodes = try NumeralNodeIndex.init(gpa),
        .numeric_suffix_targets = try NumericSuffixTarget.SafeList.initCapacity(gpa, 8),
        .expect_captures = try ExpectCapture.SafeList.initCapacity(gpa, 8),
        .scheme_uses = try SchemeUseRecord.SafeList.initCapacity(gpa, 8),
        .scheme_use_pairs = try SchemeUsePair.SafeList.initCapacity(gpa, 8),
        .dispatch_relation_merges = try DispatchRelationMerge.SafeList.initCapacity(gpa, 0),
        .binding_schemes = try BindingScheme.SafeList.initCapacity(gpa, 8),
        .row_coerced_results = try RowCoercedResult.SafeList.initCapacity(gpa, 8),
        .erroneous_nodes = try ErroneousNode.SafeList.initCapacity(gpa, 0),
        .selected_hoisted_roots = try collections.SafeList(SelectedHoistedRoot).initCapacity(gpa, 0),
        .promoted_local_procedures = try collections.SafeList(PromotedLocalProcedure).initCapacity(gpa, 0),
        .platform_requirement_solutions = try PlatformRequirementSolution.SafeList.initCapacity(gpa, 0),
        .platform_requirement_identity_vars = try collections.SafeList(types_mod.Var).initCapacity(gpa, 0),
        .exhaustiveness_obligations = try ExhaustivenessObligation.SafeList.initCapacity(gpa, 0),
        .binding_scheme_codec_requirements = try BindingSchemeCodecRequirement.SafeList.initCapacity(gpa, 4),
        .generated_codec_derivations = try GeneratedCodecDerivation.SafeList.initCapacity(gpa, 4),
        .generated_codec_calls = try GeneratedCodecCall.SafeList.initCapacity(gpa, 16),
        .generated_codec_renamings = try GeneratedCodecRenaming.SafeList.initCapacity(gpa, 4),
        .generated_codec_recurrences = try GeneratedCodecRecurrence.SafeList.initCapacity(gpa, 0),
        .structural_components = try StructuralComponent.SafeList.initCapacity(gpa, 0),
        .rejected_static_dispatches = try RejectedStaticDispatch.SafeList.initCapacity(gpa, 4),
        .record_omitted_defaults = try RecordOmittedDefault.SafeList.initCapacity(gpa, 4),
        .inspect_override_instances = try InspectOverrideInstance.SafeList.initCapacity(gpa, 0),
        .derived_method_needs = try DerivedMethodNeeds.SafeList.initCapacity(gpa, 0),
        .derived_method_needs_items = try DerivedMethodNeed.SafeList.initCapacity(gpa, 0),
    };
}

/// Move the node store, the identifier and string literal bytes and every
/// side list into allocations that hold exactly their entries. Checking
/// calls this when it finishes the module, so the module keeps no growth room
/// for the rest of the build; a list that grows again afterwards regrows from
/// its length.
pub fn releaseUnusedCapacity(self: *Self) std.mem.Allocator.Error!void {
    try self.store.releaseUnusedCapacity();
    try self.common.strings.buffer.releaseUnusedCapacity(self.gpa);
    try self.common.line_starts.releaseUnusedCapacity(self.gpa);
    try self.common.idents.interner.bytes.releaseUnusedCapacity(self.gpa);
    try self.common.idents.interner.ends.releaseUnusedCapacity(self.gpa);
    inline for (@typeInfo(Self).@"struct".field_names, @typeInfo(Self).@"struct".field_types) |name, field_type| {
        if (comptime isSideList(field_type)) try @field(self, name).releaseUnusedCapacity(self.gpa);
    }
}

/// Whether `T` is one of the module's own growable side lists.
fn isSideList(comptime T: type) bool {
    return @typeInfo(T) == .@"struct" and @hasDecl(T, "Range") and @hasDecl(T, "releaseUnusedCapacity");
}

/// Deinitialize the module environment.
pub fn deinit(self: *Self) void {
    self.common.deinit(self.gpa);
    self.types.deinit();
    self.module_identities.deinit(self.gpa);
    self.module_identity_displays.deinit(self.gpa);
    self.external_decls.deinit(self.gpa);
    self.requires_types.deinit(self.gpa);
    self.for_clause_aliases.deinit(self.gpa);
    self.provides_entries.deinit(self.gpa);
    self.hosted_entries.deinit(self.gpa);
    self.bodyless_local_defs.deinit(self.gpa);
    self.diagnostic_hosted_returns.deinit(self.gpa);
    self.imports.deinit(self.gpa);
    self.file_dependencies.deinit(self.gpa);
    self.deferred_import_refs.deinit(self.gpa);
    self.import_identities.deinit(self.gpa);
    self.import_mapping.deinit();
    self.method_idents.deinit(self.gpa);
    self.method_defs.deinit(self.gpa);
    self.provided_low_level_defs.deinit(self.gpa);
    self.for_loop_dispatch_plans.deinit(self.gpa);
    self.numeral_digit_bytes.deinit(self.gpa);
    self.numeral_literals.deinit(self.gpa);
    self.numeral_nodes.deinit(self.gpa);
    self.numeric_suffix_targets.deinit(self.gpa);
    self.expect_captures.deinit(self.gpa);
    self.scheme_uses.deinit(self.gpa);
    self.scheme_use_pairs.deinit(self.gpa);
    self.dispatch_relation_merges.deinit(self.gpa);
    self.binding_schemes.deinit(self.gpa);
    self.row_coerced_results.deinit(self.gpa);
    self.erroneous_nodes.deinit(self.gpa);
    self.selected_hoisted_roots.deinit(self.gpa);
    self.promoted_local_procedures.deinit(self.gpa);
    self.platform_requirement_solutions.deinit(self.gpa);
    self.platform_requirement_identity_vars.deinit(self.gpa);
    self.exhaustiveness_obligations.deinit(self.gpa);
    self.binding_scheme_codec_requirements.deinit(self.gpa);
    self.generated_codec_derivations.deinit(self.gpa);
    self.generated_codec_calls.deinit(self.gpa);
    self.generated_codec_renamings.deinit(self.gpa);
    self.generated_codec_recurrences.deinit(self.gpa);
    self.structural_components.deinit(self.gpa);
    self.rejected_static_dispatches.deinit(self.gpa);
    self.record_omitted_defaults.deinit(self.gpa);
    self.inspect_override_instances.deinit(self.gpa);
    self.derived_method_needs.deinit(self.gpa);
    self.derived_method_needs_items.deinit(self.gpa);
    self.top_level_demand_dependencies.deinit(self.gpa);
    self.invoking_defs.deinit(self.gpa);
    self.callable_checking_facts.deinit(self.gpa);
    self.top_level_def_owners.deinit(self.gpa);
    self.checking_dependency.deinit(self.gpa);
    // diagnostics are stored in the NodeStore, no need to free separately
    self.store.deinit();
    // Every list above that still borrows the entry freed nothing, so the
    // entry goes last.
    if (self.loaded_entry) |entry| entry.release(entry.bytes, self.gpa);
    self.loaded_entry = null;
}

/// Replace the module's exact strict-demand relation with freshly produced
/// canonical dependency data. Ownership of `dependencies` transfers here.
pub fn setTopLevelDemandDependencies(
    self: *Self,
    dependencies: DependencyGraph.Dependency.SafeList,
) void {
    self.top_level_demand_dependencies.deinit(self.gpa);
    self.top_level_demand_dependencies = dependencies;
    self.top_level_demand_dependencies_ready = true;
}

/// Replace the checked record of which top-level definitions' calls can
/// invoke a function value they do not name. `defs` must be ascending.
pub fn setInvokingDefs(self: *Self, defs: []const CIR.Def.Idx) std.mem.Allocator.Error!void {
    var list = try collections.SafeList(CIR.Def.Idx).initCapacity(self.gpa, defs.len);
    errdefer list.deinit(self.gpa);
    for (defs) |def_idx| _ = try list.append(self.gpa, def_idx);
    self.invoking_defs.deinit(self.gpa);
    self.invoking_defs = list;
}

/// Whether calling top-level `def_idx` can invoke a function value it does
/// not name.
pub fn defInvokes(self: *const Self, def_idx: CIR.Def.Idx) bool {
    const defs = self.invoking_defs.items();
    const wanted: u32 = @backingInt(def_idx);
    var low: usize = 0;
    var high: usize = defs.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        const candidate: u32 = @backingInt(defs[mid]);
        if (candidate < wanted) {
            low = mid + 1;
        } else if (candidate > wanted) {
            high = mid;
        } else {
            return true;
        }
    }
    return false;
}

/// Record that `def` owns `node`. Canonicalization records the def node, the
/// def's expression and every node of the def's pattern for each top-level
/// value def, in `global_value_defs` order, then calls
/// `finishTopLevelDefOwners`.
pub fn addTopLevelDefOwner(self: *Self, def: CIR.Def.Idx, node: CIR.Node.Idx) std.mem.Allocator.Error!void {
    _ = try self.top_level_def_owners.append(self.gpa, .{ .node = @backingInt(node), .def = def });
}

/// Put the recorded owners in ascending node order, keeping only the first
/// recorded owner of each node, so the first def in `global_value_defs` order
/// owns a node that defs share.
pub fn finishTopLevelDefOwners(self: *Self) void {
    const owners = self.top_level_def_owners.items();
    // A stable sort keeps each node's entries in recording order, so the
    // first entry of a run is its first owner.
    std.mem.sort(TopLevelDefOwner, owners, {}, struct {
        fn lessThan(_: void, a: TopLevelDefOwner, b: TopLevelDefOwner) bool {
            return a.node < b.node;
        }
    }.lessThan);
    var kept: usize = 0;
    for (owners) |owner| {
        if (kept > 0 and owners[kept - 1].node == owner.node) continue;
        owners[kept] = owner;
        kept += 1;
    }
    self.top_level_def_owners.shrinkRetainingCapacity(kept);
}

/// Replace the expression of `def_idx` with `expr`, a node created after
/// canonicalization. When `def_idx` is a top-level value def, `expr` takes the
/// place of the old expression in the owner table.
pub fn setTopLevelDefExpr(self: *Self, def_idx: CIR.Def.Idx, expr: CIR.Expr.Idx) std.mem.Allocator.Error!void {
    const old_node: u32 = @backingInt(nodeIdxFrom(self.store.getDef(def_idx).expr));
    const new_node: u32 = @backingInt(nodeIdxFrom(expr));
    try self.top_level_def_owners.ensureUnusedCapacity(self.gpa, 1);
    self.store.setDefExpr(def_idx, expr);

    const old_position = topLevelDefOwnerLowerBound(self.top_level_def_owners.items(), old_node);
    const owners = self.top_level_def_owners.items();
    if (old_position == owners.len or owners[old_position].node != old_node or owners[old_position].def != def_idx) {
        // A def that does not own its own expression is not a top-level value def.
        std.debug.assert(self.topLevelDefOwner(nodeIdxFrom(def_idx)) != def_idx);
        return;
    }
    _ = self.top_level_def_owners.orderedRemove(old_position);
    const new_position = topLevelDefOwnerLowerBound(self.top_level_def_owners.items(), new_node);
    std.debug.assert(new_position == self.top_level_def_owners.items().len or self.top_level_def_owners.items()[new_position].node != new_node);
    self.top_level_def_owners.insert(self.gpa, new_position, .{ .node = new_node, .def = def_idx }) catch unreachable; // capacity reserved above
}

fn topLevelDefOwnerLowerBound(owners: []const TopLevelDefOwner, node: u32) usize {
    var low: usize = 0;
    var high: usize = owners.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        if (owners[mid].node < node) low = mid + 1 else high = mid;
    }
    return low;
}

/// The top-level value definition that owns `node`, if one does.
pub fn topLevelDefOwner(self: *const Self, node: CIR.Node.Idx) ?CIR.Def.Idx {
    const owners = self.top_level_def_owners.items();
    const wanted: u32 = @backingInt(node);
    var low: usize = 0;
    var high: usize = owners.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        if (owners[mid].node < wanted) {
            low = mid + 1;
        } else if (owners[mid].node > wanted) {
            high = mid;
        } else {
            return owners[mid].def;
        }
    }
    return null;
}

/// Import-facing stored-constant eligibility. Every global definition and every
/// method binding's definition has a producer row, including rejected
/// definitions; absence is a compiler bug.
pub fn callableAllowsStoredConst(self: *const Self, def_idx: CIR.Def.Idx) bool {
    const facts = self.callable_checking_facts.items();
    var low: usize = 0;
    var high = facts.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        if (@backingInt(facts[mid].def) < @backingInt(def_idx)) {
            low = mid + 1;
        } else if (facts[mid].def != def_idx) {
            high = mid;
        } else {
            return facts[mid].allows_stored_const != 0;
        }
    }
    base.invariant("checked callable definition has no producer-owned stored-constant eligibility", .{});
}

/// Return the producer-authored low-level implementation for `def_idx`.
pub fn providedLowLevelForDef(self: *const Self, def_idx: CIR.Def.Idx) ?base.LowLevel {
    const entries = self.provided_low_level_defs.items();
    const wanted: u32 = @backingInt(def_idx);
    var low: usize = 0;
    var high: usize = entries.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        const candidate = entries[mid];
        if (candidate.def_idx < wanted) {
            low = mid + 1;
        } else if (candidate.def_idx > wanted) {
            high = mid;
        } else {
            return candidate.op;
        }
    }
    return null;
}

/// Return the current producer-authored exact strict-demand relation.
pub fn topLevelDemandDependencies(self: *const Self) []const DependencyGraph.Dependency {
    std.debug.assert(self.top_level_demand_dependencies_ready);
    return self.top_level_demand_dependencies.items();
}

/// Whether a compiler stage has produced the exact strict-demand relation.
pub fn topLevelDemandDependenciesReady(self: *const Self) bool {
    return self.top_level_demand_dependencies_ready;
}

/// Whether the current exact strict-demand relation contains one edge.
pub fn hasTopLevelDemandDependency(
    self: *const Self,
    dependent: CIR.Def.Idx,
    dependency: CIR.Def.Idx,
) bool {
    return DependencyGraph.hasDependency(
        self.topLevelDemandDependencies(),
        dependent,
        dependency,
    );
}

/// Whether every recorded file import has been read, which is what makes this
/// module's source inputs complete. The canonicalize task reads them, before
/// the module's source-input identity keys the checked-module cache.
pub fn fileDependenciesSettled(self: *const Self) bool {
    for (self.file_dependencies.items()) |dep| {
        if (dep.state == .pending) return false;
    }
    return true;
}

/// Whether one recorded file import has been read.
pub fn fileDependencySettled(self: *const Self, idx: FileDependency.SafeList.Idx) bool {
    return self.file_dependencies.items()[@backingInt(idx)].state != .pending;
}

/// Record a relative file dependency before its final read state is known.
pub fn recordFileDependency(self: *Self, relative_path: []const u8, start_offset: u32, end_offset: u32) Allocator.Error!FileDependency.SafeList.Idx {
    const path_idx = try self.insertString(relative_path);
    return try self.file_dependencies.append(self.gpa, .{
        .relative_path = path_idx,
        .state = .pending,
        ._padding = .{ 0, 0, 0 },
        .content_hash = @as([32]u8, @splat(0)),
        .start_offset = start_offset,
        .end_offset = end_offset,
    });
}

/// Mark a previously recorded file dependency as missing.
pub fn setFileDependencyMissing(self: *Self, idx: FileDependency.SafeList.Idx) void {
    const dep = &self.file_dependencies.items()[@backingInt(idx)];
    dep.state = .missing;
    dep.content_hash = @as([32]u8, @splat(0));
}

/// Mark a previously recorded file dependency as unreadable.
pub fn setFileDependencyUnreadable(self: *Self, idx: FileDependency.SafeList.Idx) void {
    const dep = &self.file_dependencies.items()[@backingInt(idx)];
    dep.state = .unreadable;
    dep.content_hash = @as([32]u8, @splat(0));
}

/// Set the content hash for a previously recorded file dependency.
pub fn setFileDependencyContentHash(self: *Self, idx: FileDependency.SafeList.Idx, content_hash: [32]u8) void {
    const dep = &self.file_dependencies.items()[@backingInt(idx)];
    dep.state = .present;
    dep.content_hash = content_hash;
}

/// Return the relative path string stored for a file dependency.
pub fn fileDependencyRelativePath(self: *const Self, dep: FileDependency) []const u8 {
    return self.getString(dep.relative_path);
}

// Module compilation functionality

/// Records a diagnostic error during canonicalization without blocking compilation.
pub fn pushDiagnostic(self: *Self, reason: CIR.Diagnostic) std.mem.Allocator.Error!void {
    _ = try self.addDiagnostic(reason);
}

/// Creates a malformed node that represents a runtime error in the IR.
pub fn pushMalformed(self: *Self, comptime RetIdx: type, reason: CIR.Diagnostic) std.mem.Allocator.Error!RetIdx {
    comptime if (!isCastable(RetIdx)) @compileError("Idx type " ++ @typeName(RetIdx) ++ " is not castable");
    // The import declaration owns this error. Every use of its rejected name
    // carries the same explicit recovery reason without reporting it again.
    if (reason == .builtin_import_conflict) return self.pushRuntimeErrorExpr(RetIdx, reason);
    const diag_idx = try self.addDiagnostic(reason);
    const region = getDiagnosticRegion(reason);
    const malformed_idx = try self.addMalformed(diag_idx, region);
    return castIdx(Node.Idx, RetIdx, malformed_idx);
}

/// Like `pushMalformed`, but does NOT register `reason` in the reported
/// diagnostics list. The malformed node still references the diagnostic (for
/// runtime crash text), but the diagnostic that is actually reported for this
/// site is pushed separately and later—used when forward-reference vs
/// mutual-recursion classification of a local definition is deferred to the end
/// of the enclosing block.
pub fn pushRuntimeErrorExpr(self: *Self, comptime RetIdx: type, reason: CIR.Diagnostic) std.mem.Allocator.Error!RetIdx {
    comptime if (!isCastable(RetIdx)) @compileError("Idx type " ++ @typeName(RetIdx) ++ " is not castable");
    const diag_idx = try self.store.addDiagnosticUnregistered(reason);
    const region = getDiagnosticRegion(reason);
    const malformed_idx = try self.addMalformed(diag_idx, region);
    return castIdx(Node.Idx, RetIdx, malformed_idx);
}

/// Like `pushRuntimeErrorExpr`, for an expression that evaluates `evaluated`
/// (`CIR.Expr.e_runtime_error.evaluated`), in order, before it crashes.
pub fn pushRuntimeErrorExprAfter(self: *Self, reason: CIR.Diagnostic, evaluated: []const CIR.Expr.Idx) std.mem.Allocator.Error!CIR.Expr.Idx {
    const diag_idx = try self.store.addDiagnosticUnregistered(reason);
    const region = getDiagnosticRegion(reason);
    const evaluated_span = try self.store.appendExprSpan(evaluated);
    const malformed_idx = try self.store.addMalformedAfter(diag_idx, region, evaluated_span);
    self.debugAssertArraysInSync();
    return castIdx(Node.Idx, CIR.Expr.Idx, malformed_idx);
}

/// Replaces an existing expression with a runtime error and records the diagnostic.
pub fn replaceExprWithRuntimeError(self: *Self, expr_idx: CIR.Expr.Idx, reason: CIR.Diagnostic) std.mem.Allocator.Error!void {
    const diag_idx = try self.addDiagnostic(reason);
    try self.store.replaceExprWithRuntimeError(expr_idx, diag_idx);
    self.debugAssertArraysInSync();
}

/// Settles a deferred import reference expression that resolves to nothing
/// as a runtime error whose recovery reason is `diag_idx`.
pub fn settleDeferredExprAsRuntimeError(self: *Self, expr_idx: CIR.Expr.Idx, diag_idx: CIR.Diagnostic.Idx) void {
    self.store.settleDeferredExprAsRuntimeError(expr_idx, diag_idx);
    self.debugAssertArraysInSync();
}

/// Extract the region from any diagnostic variant
fn getDiagnosticRegion(diagnostic: CIR.Diagnostic) Region {
    return diagnostic.toRegion();
}

/// Import helper functions from CIR
const isCastable = CIR.isCastable;
/// Cast function for safely converting between compatible index types
pub const castIdx = CIR.castIdx;

// Module compilation functions

/// Retrieve all diagnostics collected during canonicalization.
pub fn diagnosticCount(self: *const Self) u32 {
    return self.diagnostics.span.len;
}

/// The diagnostics recorded after the first `start` of them, which is how a
/// later stage reports only what it added. Import resolution runs after
/// canonicalization's diagnostics have already been reported, so its own
/// diagnostics are exactly this tail.
pub fn getDiagnosticsFrom(self: *Self, start: u32) std.mem.Allocator.Error![]CIR.Diagnostic {
    const diagnostic_indices = self.store.sliceDiagnostics(self.diagnostics);
    if (start >= diagnostic_indices.len) return &.{};
    const tail = diagnostic_indices[start..];
    const diagnostics = try self.gpa.alloc(CIR.Diagnostic, tail.len);
    for (tail, 0..) |diagnostic_idx, i| {
        diagnostics[i] = self.store.getDiagnostic(diagnostic_idx);
    }
    return diagnostics;
}

/// Retrieves all diagnostics recorded for this module.
pub fn getDiagnostics(self: *Self) std.mem.Allocator.Error![]CIR.Diagnostic {
    const diagnostic_indices = self.store.sliceDiagnostics(self.diagnostics);
    const diagnostics = try self.gpa.alloc(CIR.Diagnostic, diagnostic_indices.len);
    for (diagnostic_indices, 0..) |diagnostic_idx, i| {
        diagnostics[i] = self.store.getDiagnostic(diagnostic_idx);
    }
    return diagnostics;
}

/// Publish diagnostics that have been recorded since the current diagnostic
/// span was last finalized.
pub fn publishScratchDiagnostics(self: *Self) std.mem.Allocator.Error!void {
    return self.publishScratchDiagnosticsFrom(0);
}

/// The number of diagnostics recorded but not yet published. A later stage
/// takes this before it runs and publishes only what it added, leaving any
/// diagnostic an earlier stage deliberately left unpublished where it is.
pub fn unpublishedDiagnosticCount(self: *const Self) u32 {
    const scratch = self.store.scratch orelse return 0;
    return scratch.diagnostics.top();
}

/// Publish the diagnostics recorded after the first `start` unpublished ones.
pub fn publishScratchDiagnosticsFrom(self: *Self, start: u32) std.mem.Allocator.Error!void {
    const scratch = self.store.scratch orelse return;
    const scratch_top = scratch.diagnostics.top();
    if (scratch_top <= start) return;
    const new_top = scratch_top - start;

    const existing_span = self.diagnostics.span;
    const index_len = self.store.index_data.len();
    const existing_at_tail = @as(u64, existing_span.start) + @as(u64, existing_span.len) == index_len;
    const copy_count: u32 = if (existing_at_tail) 0 else existing_span.len;
    const additional_capacity: usize = @intCast(@as(u64, copy_count) + @as(u64, new_top));
    const index_start = if (existing_at_tail) existing_span.start else @as(u32, @intCast(index_len));

    // Reserve before borrowing existing diagnostics. The diagnostic span is a
    // view into index_data, so growing index_data while iterating that view
    // would invalidate it if the backing allocation moved.
    try self.store.index_data.ensureUnusedCapacity(self.gpa, additional_capacity);

    if (!existing_at_tail) {
        const existing = self.store.sliceDiagnostics(self.diagnostics);
        for (existing) |diagnostic_idx| {
            _ = self.store.index_data.appendAssumeCapacity(@backingInt(diagnostic_idx));
        }
    }

    var i: u32 = start;
    while (i < scratch_top) : (i += 1) {
        const diagnostic_idx = scratch.diagnostics.items.items[@intCast(i)];
        _ = self.store.index_data.appendAssumeCapacity(@backingInt(diagnostic_idx));
    }

    scratch.diagnostics.clearFrom(start);
    self.diagnostics = .{
        .span = .{
            .start = index_start,
            .len = @intCast(@as(u64, existing_span.len) + @as(u64, new_top)),
        },
    };
}

/// Compilation error report type for user-friendly error messages
pub const Report = CIR.Report;

/// Appends this module's source excerpt for `region_info` to `document`.
fn addSourceRegionTo(
    self: *const Self,
    document: *reporting.Document,
    region_info: RegionInfo,
    annotation: reporting.Annotation,
    filename: []const u8,
) Allocator.Error!void {
    try document.addSourceRegion(region_info, annotation, filename, self.getSourceAll(), self.getLineStartsAll());
}

/// Appends this module's source excerpt for `region_info` to `report`, which
/// takes its own copy of `filename`.
fn addOwnedSourceRegionTo(
    self: *const Self,
    report: *Report,
    region_info: RegionInfo,
    annotation: reporting.Annotation,
    filename: []const u8,
) Allocator.Error!void {
    const owned_filename = try report.addOwnedString(filename);
    try self.addSourceRegionTo(&report.document, region_info, annotation, owned_filename);
}

/// Convert a canonicalization diagnostic to a Report for rendering.
pub fn diagnosticToReport(self: *Self, diagnostic: CIR.Diagnostic, allocator: std.mem.Allocator, filename: []const u8) Allocator.Error!Report {
    return switch (diagnostic) {
        .invalid_num_literal => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            // Extract the literal text from the source
            const literal_text = self.getSource(data.region);

            var report = try Report.init(allocator, "Invalid Number", "", .runtime_error, .source);
            const owned_literal = try report.addOwnedString(literal_text);
            try report.headline.addReflowingText("This number literal is not valid: ");
            try report.headline.addInlineCode(owned_literal);
            try report.headline.addReflowingText(".");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("Check that the number is correctly formatted. Valid examples include: ");
            try report.document.addInlineCode("42");
            try report.document.addReflowingText(", ");
            try report.document.addInlineCode("3.14");
            try report.document.addReflowingText(", ");
            try report.document.addInlineCode("0x1A");
            try report.document.addReflowingText(", or ");
            try report.document.addInlineCode("1_000_000");
            try report.document.addReflowingText(".");

            break :blk report;
        },
        .ident_not_in_scope => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Name Not In Scope", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("Nothing is named ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" in this scope.");
            if (data.suggestion.isNone()) {
                try report.document.addReflowingText("Is it misspelled, or is there an import missing?");
            } else {
                try report.document.addReflowingText("Did you mean ");
                try report.document.addUnqualifiedSymbol(try report.addOwnedString(self.getIdent(data.suggestion)));
                try report.document.addReflowingText("?");
            }
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .read_uninitialized_var => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Reading Uninitialized Var", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("This reads ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" before every path has assigned it a value.");
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .self_referential_definition => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Invalid Assignment To Itself", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("The value ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is assigned to itself, which would cause an infinite loop at runtime.");
            try report.document.addReflowingText("Only functions can reference themselves (for recursion). For non-function values, the right-hand side must be fully computable without referring to the value being assigned.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        // Checking reports it, once it knows whether the value is a function.
        .recursive_value => base.invariant("canonicalization reported a recursive value itself", .{}),
        .circular_value_definition => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Circular Value Definition", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("The value ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is part of a recursive non-function definition cycle.");
            try report.document.addReflowingText("Only functions can be recursive. Non-function top-level values must be fully computable without depending on themselves through other values.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .local_reference_before_definition => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Used Before Definition", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("The name ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is used before it is defined.");
            try report.document.addReflowingText("Local definitions are evaluated in order: a definition can refer to itself or to definitions written before it, but not to definitions written later in the same block. Move ");
            try report.document.addUnqualifiedSymbol(owned_ident);
            try report.document.addReflowingText(" above this use, or move both to the top level.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .mutually_recursive_local_definitions => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident1_name = self.getIdent(data.ident1);
            const ident2_name = self.getIdent(data.ident2);

            var report = try Report.init(allocator, "Mutually Recursive Local Definitions", "", .runtime_error, .source);
            const owned_ident1 = try report.addOwnedString(ident1_name);
            const owned_ident2 = try report.addOwnedString(ident2_name);
            try report.headline.addReflowingText("The local definitions ");
            try report.headline.addUnqualifiedSymbol(owned_ident1);
            try report.headline.addReflowingText(" and ");
            try report.headline.addUnqualifiedSymbol(owned_ident2);
            try report.headline.addReflowingText(" are mutually recursive, which isn't supported for local definitions.");
            try report.document.addReflowingText("Local definitions are evaluated in order and can only refer to themselves or to earlier definitions. Move these mutually recursive definitions to the top level, where mutual recursion is supported.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .erroneous_value_use => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Erroneous Value Use", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("This use of ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" was rewritten to crash because the referenced top-level value failed type checking earlier.");
            try report.document.addReflowingText("Fix the earlier type error instead of trying to execute this value.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .expr_syntax_error => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Syntax Error", "This expression was replaced by a crash because it could not be parsed.", .runtime_error, .source);
            try report.document.addReflowingText("Fix the syntax error reported for this expression instead of trying to execute it.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .erroneous_value_expr => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Erroneous Value", "This expression was rewritten to crash because it failed type checking.", .runtime_error, .source);
            try report.document.addReflowingText("Fix the earlier type error instead of trying to execute this expression.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .qualified_ident_does_not_exist => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Does Not Exist", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" does not exist.");
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .exposed_but_not_implemented => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Exposed But Not Defined", "", .runtime_error, .source);

            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("The module header says that ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is exposed, but it is not defined anywhere in this module.");

            // Add source context with location
            const owned_filename = try report.addOwnedString(filename);
            try report.addSourceContext(region_info, owned_filename, self.getSourceAll(), self.getLineStartsAll());

            try report.document.addReflowingText("You can fix this by either defining ");
            try report.document.addUnqualifiedSymbol(owned_ident);
            try report.document.addReflowingText(" in this module, or by removing it from the list of exposed values.");

            break :blk report;
        },
        .provided_value_is_required => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);
            const is_effectful = std.mem.endsWith(u8, ident_name, "!");
            const stem = if (is_effectful) ident_name[0 .. ident_name.len - 1] else ident_name;
            const example = try std.fmt.allocPrint(
                allocator,
                "{s}_for_host{s} = {s}",
                .{ stem, if (is_effectful) "!" else "", ident_name },
            );
            defer allocator.free(example);

            var report = try Report.init(allocator, "Required Value in Provides", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is supplied by the app through the platform's ");
            try report.headline.addInlineCode("requires");
            try report.headline.addReflowingText(" section, so ");
            try report.headline.addInlineCode("provides");
            try report.headline.addReflowingText(" cannot expose it to the host directly.");

            const owned_filename = try report.addOwnedString(filename);
            try report.addSourceContext(region_info, owned_filename, self.getSourceAll(), self.getLineStartsAll());

            try report.document.addReflowingText("Define a platform-local entrypoint which forwards to ");
            try report.document.addUnqualifiedSymbol(owned_ident);
            try report.document.addReflowingText(", then reference that entrypoint from ");
            try report.document.addInlineCode("provides");
            try report.document.addReflowingText(". For example:");
            try report.document.addLineBreaks(2);
            const owned_example = try report.addOwnedString(example);
            try report.document.addInlineCode(owned_example);

            break :blk report;
        },
        .unused_variable => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Unused Variable", "", .warning, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("Variable ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is defined here and then never used.");

            switch (data.binder) {
                .variable => {
                    try report.document.addReflowingText("If this variable is intentionally unused, rename it to ");
                    const ident_with_underscore = try std.fmt.allocPrint(allocator, "_{s}", .{owned_ident});
                    defer allocator.free(ident_with_underscore);
                    try report.document.addUnqualifiedSymbol(ident_with_underscore);
                },
                .shorthand_record_field => {
                    try report.document.addReflowingText("If this field's value is intentionally unused, write the field as ");
                    const field_with_underscore = if (std.mem.startsWith(u8, owned_ident, "$"))
                        try std.fmt.allocPrint(allocator, "{s}: _", .{owned_ident})
                    else
                        try std.fmt.allocPrint(allocator, "{s}: _{s}", .{ owned_ident, owned_ident });
                    defer allocator.free(field_with_underscore);
                    try report.document.addInlineCode(field_with_underscore);
                },
            }
            try report.document.addReflowingText(".");

            try report.document.addLineBreak();

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .underscore_in_type_declaration => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, data.declared.underscoreReportTitle(), data.declared.underscoreHeadline(), .runtime_error, .source);

            // Add source context with location
            const owned_filename = try report.addOwnedString(filename);
            try report.addSourceContext(region_info, owned_filename, self.getSourceAll(), self.getLineStartsAll());

            try report.document.addLineBreak();
            switch (data.declared) {
                .alias, .where_alias, .nominal_backing => try report.document.addReflowingText("Underscores in type annotations mean \"I don't care about this type\", which doesn't make sense when declaring a type. If you need a placeholder type variable, use a named type variable like `a` instead."),
                .nominal, .@"opaque" => try report.document.addReflowingText("A bare underscore in a type annotation means \"I don't care about this type\", so it does not declare a type parameter. If this parameter is intentionally phantom, give it an underscore-prefixed name like `_a` instead."),
            }

            break :blk report;
        },
        .undeclared_type => |data| blk: {
            const type_name = self.getIdent(data.name);
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Undeclared Type", "", .runtime_error, .source);
            const owned_type_name = try report.addOwnedString(type_name);
            try report.headline.addReflowingText("The type ");
            try report.headline.addInlineCode(owned_type_name);
            try report.headline.addReflowingText(" is not declared in this scope.");
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            // Scope construction keeps a for-clause alias out of its own
            // requirement. Its recorded binder supplies the correction only
            // on this diagnostic path, not on every successful type lookup.
            for (self.requires_types.items()) |requirement| {
                if (data.region.start.offset < requirement.region.start.offset or
                    data.region.end.offset > requirement.region.end.offset) continue;
                for (self.for_clause_aliases.sliceRange(requirement.type_aliases)) |alias| {
                    if (!alias.alias_name.eql(data.name)) continue;
                    const variable_name = try report.addOwnedString(self.getIdent(alias.rigid_name));
                    try report.document.addLineBreaks(2);
                    try report.document.addReflowingText("Use the type variable ");
                    try report.document.addInlineCode(variable_name);
                    try report.document.addReflowingText(" in the requirement that introduces it. The alias ");
                    try report.document.addInlineCode(owned_type_name);
                    try report.document.addReflowingText(" is available outside this signature, including in functions provided to the host.");
                    break;
                }
            }

            break :blk report;
        },
        .type_alias_but_needed_nominal => |data| blk: {
            const type_name = self.getIdent(data.name);
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Expected Nominal Type", "", .runtime_error, .source);
            const owned_type_name = try report.addOwnedString(type_name);
            try report.headline.addReflowingText("You are using the type ");
            try report.headline.addInlineCode(owned_type_name);
            try report.headline.addReflowingText(" like a nominal type, but it is an alias.");
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addLineBreaks(2);
            try report.document.addAnnotated("Hint:", .emphasized);
            try report.document.addReflowingText(" You can declare this type with ");
            try report.document.addInlineCode(":=");
            try report.document.addReflowingText(" to make it nominal.");

            break :blk report;
        },
        .type_redeclared => |data| blk: {
            const type_name = self.getIdent(data.name);
            const original_region_info = self.calcRegionInfo(data.original_region);
            const redeclared_region_info = self.calcRegionInfo(data.redeclared_region);

            var report = try Report.init(allocator, "Type Redeclared", "", .runtime_error, .source);
            const owned_type_name = try report.addOwnedString(type_name);
            try report.headline.addReflowingText("The type ");
            try report.headline.addInlineCode(owned_type_name);
            try report.headline.addReflowingText(" is being redeclared.");

            const owned_filename = try report.addOwnedString(filename);
            try self.addSourceRegionTo(&report.document, redeclared_region_info, .error_highlight, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("But ");
            try report.document.addType(owned_type_name);
            try report.document.addReflowingText(" was already declared in ");
            try report.document.addSourceLocation(original_region_info, owned_filename);
            try report.document.addReflowingText(".");
            try report.document.addLineBreak();
            try self.addSourceRegionTo(&report.document, original_region_info, .dimmed, owned_filename);

            break :blk report;
        },
        .type_alias_redeclared => |data| blk: {
            const type_name = self.getIdent(data.name);
            const original_region_info = self.calcRegionInfo(data.original_region);
            const redeclared_region_info = self.calcRegionInfo(data.redeclared_region);

            var report = try Report.init(allocator, "Type Alias Redeclared", "", .runtime_error, .source);
            const owned_type_name = try report.addOwnedString(type_name);
            try report.headline.addReflowingText("The type alias ");
            try report.headline.addInlineCode(owned_type_name);
            try report.headline.addReflowingText(" is being redeclared.");

            const owned_filename = try report.addOwnedString(filename);
            try self.addSourceRegionTo(&report.document, redeclared_region_info, .error_highlight, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("But ");
            try report.document.addType(owned_type_name);
            try report.document.addReflowingText(" was already declared in ");
            try report.document.addSourceLocation(original_region_info, owned_filename);
            try report.document.addReflowingText(".");
            try report.document.addLineBreak();
            try self.addSourceRegionTo(&report.document, original_region_info, .dimmed, owned_filename);

            break :blk report;
        },
        .nominal_type_redeclared => |data| blk: {
            const type_name = self.getIdent(data.name);
            const original_region_info = self.calcRegionInfo(data.original_region);
            const redeclared_region_info = self.calcRegionInfo(data.redeclared_region);

            var report = try Report.init(allocator, "Nominal Type Redeclared", "", .runtime_error, .source);
            const owned_type_name = try report.addOwnedString(type_name);
            try report.headline.addReflowingText("The nominal type ");
            try report.headline.addInlineCode(owned_type_name);
            try report.headline.addReflowingText(" is being redeclared.");

            const owned_filename = try report.addOwnedString(filename);
            try self.addSourceRegionTo(&report.document, redeclared_region_info, .error_highlight, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("But ");
            try report.document.addType(owned_type_name);
            try report.document.addReflowingText(" was already declared in ");
            try report.document.addSourceLocation(original_region_info, owned_filename);
            try report.document.addReflowingText(".");
            try report.document.addLineBreak();
            try self.addSourceRegionTo(&report.document, original_region_info, .dimmed, owned_filename);

            break :blk report;
        },
        .invalid_top_level_statement => |data| blk: {
            const stmt_name = self.getString(data.stmt);
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Invalid Statement", "", .runtime_error, .source);
            const owned_stmt = try report.addOwnedString(stmt_name);
            try report.headline.addReflowingText("The statement ");
            try report.headline.addInlineCode(owned_stmt);
            try report.headline.addReflowingText(" is not allowed at the top level.");
            try report.document.addReflowingText("Only definitions, type annotations, and imports are allowed at the top level.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .invalid_associated_statement => |data| blk: {
            const stmt_name = self.getString(data.stmt);
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Invalid Statement", "", .runtime_error, .source);
            const owned_stmt = try report.addOwnedString(stmt_name);
            try report.headline.addReflowingText("The statement ");
            try report.headline.addInlineCode(owned_stmt);
            try report.headline.addReflowingText(" is not allowed in an associated block.");
            try report.document.addReflowingText("Only associated values, type declarations, and type annotations are allowed in an associated block.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .used_underscore_variable => |data| blk: {
            const ident_name = self.getIdent(data.ident);
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Underscore Variable Used", "", .warning, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("Variable ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is prefixed with an underscore but is actually used.");

            try report.document.addReflowingText("Variables prefixed with ");
            try report.document.addUnqualifiedSymbol("_");
            try report.document.addReflowingText(" are intended to be unused. Remove the underscore prefix: ");

            // Create the suggested name without underscore
            const suggested_name = ident_name[1..]; // Remove first character (_)
            const owned_suggested = try report.addOwnedString(suggested_name);
            try report.document.addUnqualifiedSymbol(owned_suggested);
            try report.document.addReflowingText(".");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .warning_highlight, filename);

            break :blk report;
        },
        .expr_not_canonicalized => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Unrecognized Syntax", "I don't recognize this syntax.", .runtime_error, .source);

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("This might be a syntax error, an unsupported language feature, or a typo.");

            break :blk report;
        },
        .crash_expects_string => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Crash Expects String", "", .runtime_error, .source);
            try report.headline.addReflowingText("The ");
            try report.headline.addAnnotated("crash", .inline_code);
            try report.headline.addReflowingText(" keyword expects a string literal as its argument.");
            try report.document.addReflowingText("For example: ");
            try report.document.addAnnotated("crash \"Something went wrong\"", .inline_code);
            try report.document.addLineBreak();
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .duplicate_record_field => |data| blk: {
            const field_name = self.getIdent(data.field_name);
            const duplicate_region_info = self.calcRegionInfo(data.duplicate_region);
            const original_region_info = self.calcRegionInfo(data.original_region);

            var report = try Report.init(allocator, "Duplicate Record Field", "", .runtime_error, .source);
            const owned_field_name = try report.addOwnedString(field_name);
            try report.headline.addReflowingText("The record field ");
            try report.headline.addRecordField(owned_field_name);
            try report.headline.addReflowingText(" appears more than once in this record.");

            const owned_filename = try report.addOwnedString(filename);
            try self.addSourceRegionTo(&report.document, duplicate_region_info, .error_highlight, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("The field ");
            try report.document.addRecordField(owned_field_name);
            try report.document.addReflowingText(" was first defined in ");
            try report.document.addSourceLocation(original_region_info, owned_filename);
            try report.document.addReflowingText(".");
            try report.document.addLineBreak();
            try self.addSourceRegionTo(&report.document, original_region_info, .dimmed, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("Record fields must have unique names. Consider renaming one of these fields or removing the duplicate.");

            break :blk report;
        },
        .duplicate_pattern_binder => |data| blk: {
            const ident_name = self.getIdent(data.ident);
            const duplicate_region_info = self.calcRegionInfo(data.duplicate_region);
            const original_region_info = self.calcRegionInfo(data.original_region);

            var report = try Report.init(allocator, "Duplicate Name In Pattern", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("The name ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is bound more than once in this pattern.");

            const owned_filename = try report.addOwnedString(filename);
            try self.addSourceRegionTo(&report.document, duplicate_region_info, .error_highlight, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("It was first bound here:");
            try report.document.addLineBreak();
            try self.addSourceRegionTo(&report.document, original_region_info, .dimmed, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("Each name in a pattern must be different. To check whether two values are equal, give them different names and compare them in a guard:");
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock("(a, b) if a == b => ...");

            break :blk report;
        },
        .duplicate_tag => |data| blk: {
            const tag_name = self.getIdent(data.tag_name);
            const duplicate_region_info = self.calcRegionInfo(data.duplicate_region);
            const original_region_info = self.calcRegionInfo(data.original_region);

            break :blk try CIR.Diagnostic.buildDuplicateTagReport(
                allocator,
                tag_name,
                duplicate_region_info,
                original_region_info,
                filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
        },
        .redundant_exposed => |data| blk: {
            const ident_name = self.getIdent(data.ident);
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Redundant Exposed", "", .warning, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("The identifier ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is exposed multiple times in the module header.");
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addReflowingText("You can remove the duplicate entry to fix this warning.");

            break :blk report;
        },
        .undeclared_type_var => |data| blk: {
            const type_var_name = self.getIdent(data.name);
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Undeclared Type Variable", "", .runtime_error, .source);
            const owned_type_var_name = try report.addOwnedString(type_var_name);
            try report.headline.addReflowingText("The type variable ");
            try report.headline.addInlineCode(owned_type_var_name);
            try report.headline.addReflowingText(" is not declared in this scope.");
            try report.document.addReflowingText("Type variables must be introduced in a type annotation before they can be used.");
            try report.document.addLineBreaks(2);

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .not_implemented => |data| blk: {
            const feature = self.getString(data.feature);
            var report = try Report.init(allocator, "Not Implemented", "", .fatal, .build);
            const owned_feature = try report.addOwnedString(feature);
            try report.headline.addReflowingText("This feature is not yet implemented: ");
            try report.headline.addAnnotatedText(owned_feature, .emphasized);
            try report.headline.addReflowingText(".");
            const owned_filename = try report.addOwnedString(filename);
            const region_info = self.calcRegionInfo(data.region);
            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, owned_filename);
            try report.document.addLineBreak();
            try report.document.addReflowingText("This error doesn't have a proper diagnostic report yet. Let us know if you want to help improve Roc's error messages!");
            try report.document.addLineBreak();
            break :blk report;
        },
        .malformed_type_annotation => |data| blk: {
            var report = try Report.init(allocator, "Malformed Type", "This type annotation is malformed or contains invalid syntax.", .runtime_error, .source);

            const owned_filename = try report.addOwnedString(filename);
            const region_info = self.calcRegionInfo(data.region);
            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, owned_filename);

            break :blk report;
        },
        .if_expr_without_else => blk: {
            var report = try Report.init(allocator, "If Expression Without Else", "", .runtime_error, .source);
            try report.headline.addReflowingText("This ");
            try report.headline.addKeyword("if");
            try report.headline.addReflowingText(" has no ");
            try report.headline.addKeyword("else");
            try report.headline.addReflowingText(" branch, but it's being used as an expression (assigned to a variable, passed to a function, etc.).");
            try report.document.addReflowingText("You can only use ");
            try report.document.addKeyword("if");
            try report.document.addReflowingText(" without ");
            try report.document.addKeyword("else");
            try report.document.addReflowingText(" when it's a statement. When ");
            try report.document.addKeyword("if");
            try report.document.addReflowingText(" is used as an expression that evaluates to a value, ");
            try report.document.addKeyword("else");
            try report.document.addReflowingText(" is required because otherwise there wouldn't always be a value available.");
            try report.document.addLineBreaks(2);
            try report.document.addReflowingText("Either add an ");
            try report.document.addKeyword("else");
            try report.document.addReflowingText(" branch, or use this ");
            try report.document.addKeyword("if");
            try report.document.addReflowingText(" as a standalone statement.");
            break :blk report;
        },
        .pattern_not_canonicalized => blk: {
            const report = try Report.init(allocator, "Invalid Pattern", "This pattern contains invalid syntax or uses unsupported features.", .runtime_error, .source);
            break :blk report;
        },
        .pattern_arg_invalid => blk: {
            const report = try Report.init(allocator, "Invalid Pattern Argument", "Pattern arguments must be valid patterns like identifiers, literals, or destructuring patterns.", .runtime_error, .source);
            break :blk report;
        },
        .unreachable_string_pattern_capture => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Unreachable Pattern Capture", "This string pattern capture is directly after another capture, so it is unreachable.", .warning, .source);
            try report.document.addReflowingText("String pattern captures need literal text between them. Add a delimiter between the captures, or remove this capture.");
            try report.document.addLineBreaks(2);

            try self.addOwnedSourceRegionTo(&report, region_info, .warning_highlight, filename);

            break :blk report;
        },
        .shadowing_warning => |data| blk: {
            const ident_name = self.getIdent(data.ident);
            const new_region_info = self.calcRegionInfo(data.region);
            const original_region_info = self.calcRegionInfo(data.original_region);

            var report = try Report.init(allocator, "Duplicate Definition", "", .warning, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("The name ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is being redeclared here.");

            // The primary region shows the new declaration; point below it at the original.
            const owned_filename = try report.addOwnedString(filename);
            try self.addSourceRegionTo(&report.document, new_region_info, .error_highlight, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("In this scope, ");
            try report.document.addUnqualifiedSymbol(owned_ident);
            try report.document.addReflowingText(" was already defined in ");
            try report.document.addSourceLocation(original_region_info, owned_filename);
            try report.document.addReflowingText(".");
            try report.document.addLineBreak();
            try self.addSourceRegionTo(&report.document, original_region_info, .dimmed, owned_filename);

            break :blk report;
        },
        .binding_name_does_not_match_mutability => |data| blk: {
            const ident_name = self.getIdent(data.ident);
            const region_info = self.calcRegionInfo(data.region);
            const title = switch (data.mutability) {
                .mutable => "Var Name Missing `$`",
                .immutable => "Dollar Prefix Without `var`",
            };
            var report = try Report.init(allocator, title, "", .warning, .source);
            const owned_ident = try report.addOwnedString(ident_name);

            switch (data.mutability) {
                .mutable => {
                    try report.headline.addReflowingText("The mutable binding ");
                    try report.headline.addUnqualifiedSymbol(owned_ident);
                    try report.headline.addReflowingText(" is declared with ");
                    try report.headline.addKeyword("var");
                    try report.headline.addReflowingText(" but its name does not start with ");
                    try report.headline.addInlineCode("$");
                    try report.headline.addReflowingText(".");

                    // An intentionally unused `var` keeps its leading `_` before the `$`.
                    const suggested = if (std.mem.startsWith(u8, ident_name, "_"))
                        try std.fmt.allocPrint(allocator, "_${s}", .{ident_name[1..]})
                    else
                        try std.fmt.allocPrint(allocator, "${s}", .{ident_name});
                    defer allocator.free(suggested);
                    const owned_suggested = try report.addOwnedString(suggested);
                    try report.document.addReflowingText("Rename this binding and all of its uses to ");
                    try report.document.addUnqualifiedSymbol(owned_suggested);
                    try report.document.addReflowingText(". The name is only a convention; mutability comes from the ");
                    try report.document.addKeyword("var");
                    try report.document.addReflowingText(" declaration.");
                },
                .immutable => {
                    try report.headline.addReflowingText("The immutable binding ");
                    try report.headline.addUnqualifiedSymbol(owned_ident);
                    try report.headline.addReflowingText(" starts with ");
                    try report.headline.addInlineCode("$");
                    try report.headline.addReflowingText(" but is not declared with ");
                    try report.headline.addKeyword("var");
                    try report.headline.addReflowingText(".");

                    // Drop the `$`, keeping the leading `_` of an intentionally unused name.
                    const suggested = if (std.mem.startsWith(u8, ident_name, "_$"))
                        try std.fmt.allocPrint(allocator, "_{s}", .{ident_name[2..]})
                    else
                        try allocator.dupe(u8, ident_name[1..]);
                    defer allocator.free(suggested);
                    const owned_suggested = try report.addOwnedString(suggested);
                    try report.document.addReflowingText("Either rename this binding and all of its uses to ");
                    try report.document.addUnqualifiedSymbol(owned_suggested);
                    try report.document.addReflowingText(", or declare it with ");
                    try report.document.addKeyword("var");
                    try report.document.addReflowingText(" if it should be mutable.");
                },
            }

            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .warning_highlight, filename);
            break :blk report;
        },
        .var_in_binder_pattern => |data| blk: {
            const ident_name = self.getIdent(data.ident);
            const region_info = self.calcRegionInfo(data.region);
            var report = try Report.init(allocator, switch (data.position) {
                .match_branch => "Var In Match Pattern",
                .for_loop => "Var In For Pattern",
            }, "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);

            try report.headline.addReflowingText(switch (data.position) {
                .match_branch => "This match branch pattern binds ",
                .for_loop => "This for loop pattern binds ",
            });
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(", but a pattern here cannot bind a ");
            try report.headline.addKeyword("var");
            try report.headline.addReflowingText(".");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addReflowingText("Only an assignment with ");
            try report.document.addInlineCode("=");
            try report.document.addReflowingText(" changes a ");
            try report.document.addKeyword("var");
            try report.document.addReflowingText(". Bind a name without ");
            try report.document.addInlineCode("$");
            try report.document.addReflowingText(" here, and assign it to the ");
            try report.document.addKeyword("var");
            try report.document.addReflowingText(" with ");
            try report.document.addInlineCode("=");
            try report.document.addReflowingText(" if it should change.");

            break :blk report;
        },
        .punned_field_needs_var => |data| blk: {
            const ident_name = self.getIdent(data.ident);
            const region_info = self.calcRegionInfo(data.region);
            var report = try Report.init(allocator, "Field Shorthand Needs `var`", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);

            // Drop the `$`, keeping the leading `_` of an intentionally unused name.
            const renamed = if (std.mem.startsWith(u8, ident_name, "_$"))
                try std.fmt.allocPrint(allocator, "_{s}", .{ident_name[2..]})
            else
                try allocator.dupe(u8, ident_name[1..]);
            defer allocator.free(renamed);
            const var_field = try std.fmt.allocPrint(allocator, "var {s}", .{ident_name});
            defer allocator.free(var_field);
            const renamed_field = try std.fmt.allocPrint(allocator, "{s}: {s}", .{ ident_name, renamed });
            defer allocator.free(renamed_field);
            const owned_var_field = try report.addOwnedString(var_field);
            const owned_renamed_field = try report.addOwnedString(renamed_field);

            try report.headline.addReflowingText("This record field shorthand binds ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" without declaring it with ");
            try report.headline.addKeyword("var");
            try report.headline.addReflowingText(".");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addReflowingText("Write ");
            try report.document.addInlineCode(owned_var_field);
            try report.document.addReflowingText(" to bind the field to a new ");
            try report.document.addKeyword("var");
            try report.document.addReflowingText(", or ");
            try report.document.addInlineCode(owned_renamed_field);
            try report.document.addReflowingText(" to bind it to a name without ");
            try report.document.addInlineCode("$");
            try report.document.addReflowingText(".");

            break :blk report;
        },
        .empty_tuple => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Empty Tuple Not Allowed", "I am part way through parsing this tuple, but it is empty.", .runtime_error, .source);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addReflowingText("If you want to represent nothing, try using an empty record: ");
            try report.document.addAnnotated("{}", .inline_code);
            try report.document.addReflowingText(".");

            break :blk report;
        },
        .malformed_where_clause => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Malformed Where Clause", "This where clause could not be parsed correctly.", .runtime_error, .source);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addReflowingText("Check the syntax of your where clause.");

            break :blk report;
        },
        .var_across_function_boundary => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Var Reassignment Error", "", .runtime_error, .source);
            try report.headline.addReflowingText("Cannot reassign a ");
            try report.headline.addKeyword("var");
            try report.headline.addReflowingText(" from outside the function where it was declared.");
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addReflowingText("Variables declared with ");
            try report.document.addKeyword("var");
            try report.document.addReflowingText(" can only be reassigned within the same function scope.");

            break :blk report;
        },
        inline .var_captured_by_function, .var_captured_by_method => |data, tag| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Closing Over A Var", "", .runtime_error, .source);
            const ident_name = try report.addOwnedString(self.getIdent(data.ident));
            try report.headline.addReflowingText("This function can't use ");
            try report.headline.addUnqualifiedSymbol(ident_name);
            try report.headline.addReflowingText(", because it is a ");
            try report.headline.addKeyword("var");
            try report.headline.addReflowingText(" declared outside the function.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            if (tag == .var_captured_by_method) {
                try report.document.addReflowingText("Methods can't capture values from the function body around them. Pass ");
                try report.document.addUnqualifiedSymbol(ident_name);
                try report.document.addReflowingText(" to the method as an argument instead.");
                break :blk report;
            }
            try report.document.addReflowingText("Functions can't close over a ");
            try report.document.addKeyword("var");
            try report.document.addReflowingText(", because it might be reassigned after the function is defined. Instead, you can assign its value to a constant outside the function, and use that constant inside the function:");
            try report.document.addLineBreaks(2);
            const example = try std.fmt.allocPrint(allocator, "{s} = {s}", .{ self.getIdent(data.constant), ident_name });
            defer allocator.free(example);
            try report.document.addCodeBlock(try report.addOwnedString(example));

            break :blk report;
        },
        .var_update_call_target_immutable => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Var Update Of Immutable Binding", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is not a ");
            try report.headline.addKeyword("var");
            try report.headline.addReflowingText(", so ");
            try report.headline.addInlineCode("->");
            try report.headline.addReflowingText(" cannot update it.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addReflowingText("A var update call stores the method's result back into the binding on the left of ");
            try report.document.addInlineCode("->");
            try report.document.addReflowingText(", so that binding must be declared with ");
            try report.document.addKeyword("var");
            try report.document.addReflowingText(". To call a method without storing its result, use ");
            try report.document.addInlineCode(".");
            try report.document.addReflowingText(" instead of ");
            try report.document.addInlineCode("->");
            try report.document.addReflowingText(". To pass a value to a function, use ");
            try report.document.addInlineCode("|>");
            try report.document.addReflowingText(".");

            break :blk report;
        },
        .var_update_call_target_field => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Var Update Of A Field", "", .runtime_error, .source);
            try report.headline.addReflowingText("A var update call cannot update a record field.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addInlineCode("->");
            try report.document.addReflowingText(" stores the method's result back into a ");
            try report.document.addKeyword("var");
            try report.document.addReflowingText(" binding, and a field is part of a record rather than a binding of its own. Update the whole record instead:");
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock("$record = { ..$record, field: $record.field.method(args) }");

            break :blk report;
        },
        .var_update_call_target_not_binding => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Invalid Var Update Target", "", .runtime_error, .source);
            try report.headline.addReflowingText("The left side of ");
            try report.headline.addInlineCode("->");
            try report.headline.addReflowingText(" must be a ");
            try report.headline.addKeyword("var");
            try report.headline.addReflowingText(" binding.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addReflowingText("A var update call, like ");
            try report.document.addInlineCode("$items->append(item)");
            try report.document.addReflowingText(", calls a method on a ");
            try report.document.addKeyword("var");
            try report.document.addReflowingText(" binding and stores the result back into that binding. To pass a value to a function, use ");
            try report.document.addInlineCode("|>");
            try report.document.addReflowingText(".");

            break :blk report;
        },
        .f64_pattern_literal => |data| blk: {
            // Extract the literal text from the source
            const literal_text = self.getSource(data.region);

            var report = try Report.init(allocator, "F64 Not Allowed In Pattern", "", .runtime_error, .source);
            const owned_literal = try report.addOwnedString(literal_text);
            try report.headline.addText("This floating-point literal cannot be used in a pattern match: ");
            try report.headline.addInlineCode(owned_literal);
            try report.headline.addReflowingText(".");

            try report.document.addReflowingText("This number exceeds the precision range of Roc's ");
            try report.document.addInlineCode("Dec");
            try report.document.addReflowingText(" type and would require F64 representation. ");
            try report.document.addReflowingText("Floating-point numbers (F64) cannot be used in patterns because they don't have reliable equality comparison.");
            try report.document.addLineBreaks(2);

            try report.document.addText("Consider one of these alternatives:");
            try report.document.addLineBreak();
            try report.document.addText("• Use a guard condition with a range check");
            try report.document.addLineBreak();
            try report.document.addText("• Use a smaller number that fits in Dec's precision");
            try report.document.addLineBreak();
            try report.document.addText("• Restructure your code to avoid pattern matching on this value");
            try report.document.addLineBreaks(2);

            try report.document.addText("For example, instead of:");
            try report.document.addLineBreak();
            try report.document.addInlineCode("1e100 => ...");
            try report.document.addLineBreak();
            try report.document.addText("Use a guard:");
            try report.document.addLineBreak();
            try report.document.addInlineCode("n if n > 1e99 => ...");

            break :blk report;
        },
        .type_not_exposed => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const type_name_bytes = self.getIdent(data.type_name);
            const module_name_bytes = self.getIdent(data.module_name);

            var report = try Report.init(allocator, "Type Not Exposed", "", .runtime_error, .source);
            const type_name = try report.addOwnedString(type_name_bytes);
            const module_name = try report.addOwnedString(module_name_bytes);
            try report.headline.addText("The type ");
            try report.headline.addInlineCode(type_name);
            try report.headline.addReflowingText(" is not exposed by the module ");
            try report.headline.addInlineCode(module_name);
            try report.headline.addReflowingText(".");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .private_type_in_exposed_type => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const exposed_type_bytes = self.getIdent(data.exposed_type);
            const private_type_bytes = self.getIdent(data.private_type);

            var report = try Report.init(allocator, "Private Type In Exposed Type", "", .warning, .source);
            const exposed_type = try report.addOwnedString(exposed_type_bytes);
            const private_type = try report.addOwnedString(private_type_bytes);
            try report.headline.addReflowingText("The exposed type ");
            try report.headline.addInlineCode(exposed_type);
            try report.headline.addReflowingText(" refers to ");
            try report.headline.addInlineCode(private_type);
            try report.headline.addReflowingText(", but ");
            try report.headline.addInlineCode(private_type);
            try report.headline.addReflowingText(" is private to this module.");

            try report.document.addReflowingText("Other modules can see ");
            try report.document.addType(exposed_type);
            try report.document.addReflowingText("'s public shape, but they cannot name this private type.");
            try report.document.addLineBreaks(2);

            try self.addOwnedSourceRegionTo(&report, region_info, .warning_highlight, filename);

            try report.document.addLineBreaks(2);
            try report.document.addAnnotated("Hint:", .emphasized);
            try report.document.addReflowingText(" Expose the referenced type, make ");
            try report.document.addType(exposed_type);
            try report.document.addReflowingText(" opaque with ");
            try report.document.addInlineCode("::");
            try report.document.addReflowingText(", or move the type into ");
            try report.document.addType(exposed_type);
            try report.document.addReflowingText("'s associated block.");

            break :blk report;
        },
        .private_type_in_exposed_field => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const exposed_type_bytes = self.getIdent(data.exposed_type);
            const field_name_bytes = self.getIdent(data.field_name);
            const private_type_bytes = self.getIdent(data.private_type);

            var report = try Report.init(allocator, "Private Type In Exposed Field", "", .warning, .source);
            const exposed_type = try report.addOwnedString(exposed_type_bytes);
            const field_name = try report.addOwnedString(field_name_bytes);
            const private_type = try report.addOwnedString(private_type_bytes);
            try report.headline.addReflowingText("The ");
            try report.headline.addUnqualifiedSymbol(field_name);
            try report.headline.addReflowingText(" field of ");
            try report.headline.addInlineCode(exposed_type);
            try report.headline.addReflowingText(" refers to ");
            try report.headline.addInlineCode(private_type);
            try report.headline.addReflowingText(", but ");
            try report.headline.addInlineCode(private_type);
            try report.headline.addReflowingText(" is private to this module.");

            try report.document.addReflowingText("Other modules can see this field because ");
            try report.document.addType(exposed_type);
            try report.document.addReflowingText(" is exposed and not opaque, but they cannot name this private type.");
            try report.document.addLineBreaks(2);

            try self.addOwnedSourceRegionTo(&report, region_info, .warning_highlight, filename);

            try report.document.addLineBreaks(2);
            try report.document.addAnnotated("Hint:", .emphasized);
            try report.document.addReflowingText(" Expose the referenced type, make ");
            try report.document.addType(exposed_type);
            try report.document.addReflowingText(" opaque with ");
            try report.document.addInlineCode("::");
            try report.document.addReflowingText(", or move the type into ");
            try report.document.addType(exposed_type);
            try report.document.addReflowingText("'s associated block.");

            break :blk report;
        },
        .type_from_missing_module => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const type_name_bytes = self.getIdent(data.type_name);
            const module_name_bytes = self.getIdent(data.module_name);

            var report = try Report.init(allocator, "Module Not Found", "", .runtime_error, .build);
            const type_name = try report.addOwnedString(type_name_bytes);
            const module_name = try report.addOwnedString(module_name_bytes);
            try report.headline.addText("This ");
            try report.headline.addInlineCode(type_name);
            try report.headline.addReflowingText(" type is declared to be in ");
            try report.headline.addInlineCode(module_name);
            try report.headline.addReflowingText(", which does not exist.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .value_not_exposed => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Value Not Exposed", "", .runtime_error, .source);
            try report.headline.addText("The value ");
            try report.headline.addInlineCode(self.getIdent(data.value_name));
            try report.headline.addReflowingText(" is not exposed by the module ");
            try report.headline.addInlineCode(self.getIdent(data.module_name));
            try report.headline.addReflowingText(".");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .file_import_not_found => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const path_text = self.common.getString(data.path);
            break :blk try CIR.Diagnostic.buildFileImportNotFoundReport(
                allocator,
                path_text,
                region_info,
                filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
        },
        .file_import_io_error => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const path_text = self.common.getString(data.path);
            break :blk try CIR.Diagnostic.buildFileImportIOErrorReport(
                allocator,
                path_text,
                region_info,
                filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
        },
        .file_import_absolute_path => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const path_text = self.common.getString(data.path);
            break :blk try CIR.Diagnostic.buildFileImportAbsolutePathReport(
                allocator,
                path_text,
                region_info,
                filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
        },
        .file_import_not_utf8 => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const path_text = self.common.getString(data.path);
            break :blk try CIR.Diagnostic.buildFileImportNotUtf8Report(
                allocator,
                path_text,
                region_info,
                filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
        },
        .module_not_found => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const module_name_bytes = self.getIdent(data.module_name);

            var report = try Report.init(allocator, "Module Not Found", "", .runtime_error, .build);
            const module_name = try report.addOwnedString(module_name_bytes);
            try report.headline.addText("The module ");
            try report.headline.addInlineCode(module_name);
            try report.headline.addReflowingText(" was not found in this Roc project.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .public_type_not_defined => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const import_name_bytes = self.getIdent(data.import_name);

            var report = try Report.init(allocator, "Public Type Not Defined", "", .runtime_error, .source);
            const import_name = try report.addOwnedString(import_name_bytes);
            try report.headline.addText("The package import ");
            try report.headline.addInlineCode(import_name);
            try report.headline.addReflowingText(" names a type its package exposes, but the package does not define that type.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .module_not_imported => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const module_name_bytes = self.getIdent(data.module_name);

            var report = try Report.init(allocator, "Module Not Imported", "", .runtime_error, .source);
            const module_name = try report.addOwnedString(module_name_bytes);
            try report.headline.addText("There is no module with the name ");
            try report.headline.addInlineCode(module_name);
            try report.headline.addReflowingText(" imported into this Roc file.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .nested_type_not_found => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const parent_bytes = self.getIdent(data.parent_name);
            const nested_bytes = self.getIdent(data.nested_name);

            var report = try Report.init(allocator, "Missing Nested Type", "", .runtime_error, .source);
            const parent_name = try report.addOwnedString(parent_bytes);
            const nested_name = try report.addOwnedString(nested_bytes);

            try report.headline.addInlineCode(parent_name);
            try report.headline.addReflowingText(" is in scope, but it doesn't have a nested type ");

            if (std.mem.eql(u8, parent_bytes, nested_bytes)) {
                // Say "also named" if the parent and nested types are equal, e.g. `Foo.Foo` - when
                // this happens it can be kind of a confusing message if the message just says
                // "Foo is in scope, but it doesn't have a nested type named Foo" compared to
                // "Foo is in scope, but it doesn't have a nested type that's also named Foo"
                try report.headline.addReflowingText("that's also ");
            }

            try report.headline.addReflowingText("named ");
            try report.headline.addInlineCode(nested_name);
            try report.headline.addReflowingText(".");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .internal_builtin_type => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const parent_bytes = self.getIdent(data.parent_name);
            const nested_bytes = self.getIdent(data.nested_name);

            var report = try Report.init(allocator, "Internal Builtin Type", "", .runtime_error, .source);
            const parent_name = try report.addOwnedString(parent_bytes);
            const nested_name = try report.addOwnedString(nested_bytes);

            try report.headline.addInlineCode(nested_name);
            try report.headline.addReflowingText(" is internal to ");
            try report.headline.addInlineCode(parent_name);
            try report.headline.addReflowingText(", so it can't be named here.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addReflowingText("It describes how a builtin format tracks its own state while encoding or parsing, which is why it has no spelling in Roc code. To require that a type can be encoded or parsed, name the constraint instead, as in ");
            try report.document.addInlineCode(switch (data.kind) {
                .json => "where [a.Json.Encodable([])]",
                .http_header => "where [a.Encoding.HttpHeader.Parseable([])]",
            });
            try report.document.addReflowingText(".");

            break :blk report;
        },
        .nested_value_not_found => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const parent_bytes = self.getIdent(data.parent_name);
            const nested_bytes = self.getIdent(data.nested_name);

            var report = try Report.init(allocator, "Does Not Exist", "", .runtime_error, .source);

            const parent_name = try report.addOwnedString(parent_bytes);
            const nested_name = try report.addOwnedString(nested_bytes);

            // First line: "Foo.bar does not exist."
            const full_name = try std.fmt.allocPrint(allocator, "{s}.{s}", .{ parent_bytes, nested_bytes });
            defer allocator.free(full_name);
            const owned_full_name = try report.addOwnedString(full_name);
            try report.headline.addInlineCode(owned_full_name);
            try report.headline.addReflowingText(" does not exist.");

            // Second line: "Foo is in scope, but it has no associated bar."
            try report.document.addInlineCode(parent_name);
            try report.document.addReflowingText(" is in scope, but it has no associated ");
            try report.document.addInlineCode(nested_name);
            try report.document.addReflowingText(".");
            try report.document.addLineBreaks(2);

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .record_builder_map2_not_found => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const type_bytes = self.getIdent(data.type_name);

            var report = try Report.init(allocator, "Record Builder Not Supported", "", .runtime_error, .source);
            const type_name = try report.addOwnedString(type_bytes);

            // "The type `Foo` is used in a record builder expression, but does not implement `map2`:"
            try report.headline.addReflowingText("The type ");
            try report.headline.addInlineCode(type_name);
            try report.headline.addReflowingText(" is used in a record builder expression, but does not implement ");
            try report.headline.addInlineCode("map2");
            try report.headline.addReflowingText(".");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();

            // Hint
            try report.document.addReflowingText("Hint: To use ");
            try report.document.addInlineCode(type_name);
            try report.document.addReflowingText(" as a record builder, add a ");
            try report.document.addInlineCode("map2");
            try report.document.addReflowingText(" method to its type module.");

            break :blk report;
        },
        .derived_traversal_ambiguous => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Ambiguous Derived Method", "", .runtime_error, .source);
            const type_name = try report.addOwnedString(self.getIdent(data.type_name));
            const method_name = try report.addOwnedString(self.getIdent(data.method_name));

            try report.headline.addReflowingText("I can't tell which type parameter of ");
            try report.headline.addInlineCode(type_name);
            try report.headline.addReflowingText(" this derived ");
            try report.headline.addInlineCode(method_name);
            try report.headline.addReflowingText(" should go over.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();

            try report.document.addInlineCode(type_name);
            try report.document.addReflowingText(" has more than one type parameter that holds values. Instead of ");
            try report.document.addInlineCode("_");
            try report.document.addReflowingText(", write out the type of ");
            try report.document.addInlineCode(method_name);
            try report.document.addReflowingText(", so its function argument says which parameter's values it takes.");

            break :blk report;
        },
        .derived_traversal_unsupported => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Cannot Derive Method", "", .runtime_error, .source);
            const type_name = try report.addOwnedString(self.getIdent(data.type_name));
            const method_name = try report.addOwnedString(self.getIdent(data.method_name));

            try report.headline.addReflowingText("I can't derive ");
            try report.headline.addInlineCode(method_name);
            try report.headline.addReflowingText(" for ");
            try report.headline.addInlineCode(type_name);
            try report.headline.addReflowingText(".");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();

            try report.document.addReflowingText("A derived ");
            try report.document.addInlineCode(method_name);
            try report.document.addReflowingText(" goes over the values of one type parameter of ");
            try report.document.addInlineCode(type_name);
            try report.document.addReflowingText(". That works when:");
            try report.document.addLineBreak();
            try report.document.addReflowingText("- the type has a type parameter that some value inside it has");
            try report.document.addLineBreak();
            try report.document.addReflowingText("- that parameter appears in only one type argument of each named type it is inside, like ");
            try report.document.addInlineCode("List(a)");
            try report.document.addLineBreak();
            try report.document.addReflowingText("- it is not inside a function type, a type alias, an optional or defaulted record field, or an open record or tag union");
            try report.document.addLineBreaks(2);
            try report.document.addReflowingText("Hint: You can always write the implementation of ");
            try report.document.addInlineCode(method_name);
            try report.document.addReflowingText(" yourself instead.");

            break :blk report;
        },
        .too_many_exports => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const count_text = try std.fmt.allocPrint(allocator, "{d}", .{data.count});
            defer allocator.free(count_text);

            var report = try Report.init(allocator, "Too Many Exports", "", .runtime_error, .source);
            const owned_count = try report.addOwnedString(count_text);

            try report.headline.addReflowingText("This module exposes ");
            try report.headline.addInlineCode(owned_count);
            try report.headline.addReflowingText(" values, which exceeds the compiler limit.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .where_clause_not_allowed_in_type_decl => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Where Clause Not Allowed In Type Declaration", "", .runtime_error, .source);
            try report.headline.addText("You cannot define a ");
            try report.headline.addInlineCode("where");
            try report.headline.addReflowingText(" clause inside a type declaration.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addAnnotated("Hint:", .emphasized);
            try report.document.addReflowingText(" ");
            try report.document.addInlineCode("where");
            try report.document.addReflowingText(" clauses can only go on function type annotations.");

            break :blk report;
        },
        .where_alias_constraint_not_on_receiver => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Where Alias Constrains Another Type", "", .runtime_error, .source);
            try report.headline.addReflowingText("A where alias constrains only its receiver, but this constraint is on a different type variable.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);
            try report.document.addLineBreak();
            try report.document.addReflowingText("Write this constraint against ");
            try report.document.addInlineCode(self.getIdent(data.receiver_name));
            try report.document.addReflowingText(", or declare a separate where alias for the other type variable and apply it alongside this one.");

            break :blk report;
        },
        .open_ext_not_allowed_in_type_decl => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Open Ext Not Allowed In Type Declaration", "", .runtime_error, .source);
            try report.headline.addText("You cannot use a ");
            try report.headline.addInlineCode("..");
            try report.headline.addReflowingText(" inside a type declaration.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addLineBreaks(2);
            try report.document.addAnnotated("Hint:", .emphasized);
            try report.document.addReflowingText(" You need a named variable, like ");
            try report.document.addInlineCode("..others");
            try report.document.addReflowingText(", to use this here.");

            break :blk report;
        },
        .record_default_reference_cycle => |data| blk: {
            const field_name = self.getIdent(data.field_name);
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Default Value Cycle", "", .runtime_error, .source);
            const owned_field_name = try report.addOwnedString(field_name);
            try report.headline.addReflowingText("The default value for the ");
            try report.headline.addRecordField(owned_field_name);
            try report.headline.addReflowingText(" field depends on itself.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("A field default (");
            try report.document.addInlineCode("??");
            try report.document.addReflowingText(") is materialized at every construction site that omits the field. This default reaches itself again—through values it references, or through constructions that omit the field and would materialize it—so there is no value to start from. Break the cycle by supplying the field at one of the constructions involved, or by removing the self-dependent reference from the default.");

            break :blk report;
        },
        .optional_field_cannot_have_default => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Optional Field Cannot Have A Default", "", .runtime_error, .source);
            try report.headline.addReflowingText("A field cannot be both optional (");
            try report.headline.addInlineCode("?:");
            try report.headline.addReflowingText(") and defaulted (");
            try report.headline.addInlineCode("??");
            try report.headline.addReflowingText("): a default fills the field whenever construction omits it, so the field can never be missing. Use ");
            try report.headline.addInlineCode(":");
            try report.headline.addReflowingText(" with ");
            try report.headline.addInlineCode("??");
            try report.headline.addReflowingText(" instead.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .unnamed_field_cannot_have_default => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Unnamed Field Cannot Have A Default", "", .runtime_error, .source);
            try report.headline.addReflowingText("Unnamed fields (");
            try report.headline.addInlineCode("_");
            try report.headline.addReflowingText(" or ");
            try report.headline.addInlineCode("_name");
            try report.headline.addReflowingText(") reserve padding in a nominal record layout, so they cannot have a ");
            try report.headline.addInlineCode("??");
            try report.headline.addReflowingText(" default. Remove the default, or give the field a regular name if it should be filled when omitted.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .default_not_allowed_in_structural_record => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Default Not Allowed In Structural Record", "", .runtime_error, .source);
            try report.headline.addReflowingText("Field defaults (");
            try report.headline.addInlineCode("??");
            try report.headline.addReflowingText(") are only allowed on the fields of a nominal record type declaration's backing record, not in structural record types (type aliases, inline annotations, or nested records).");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addLineBreaks(2);
            try report.document.addAnnotated("Hint:", .emphasized);
            try report.document.addReflowingText(" A default belongs to one named type, so declare a nominal type (with ");
            try report.document.addInlineCode(":=");
            try report.document.addReflowingText(") whose backing record carries the default, and use that type here.");

            break :blk report;
        },
        .default_not_allowed_on_local_type_decl => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Default Not Allowed On Local Type Declaration", "", .runtime_error, .source);
            try report.headline.addReflowingText("Field defaults (");
            try report.headline.addInlineCode("??");
            try report.headline.addReflowingText(") are only allowed on nominal type declarations at the top level of a module, not on type declarations inside a function or block.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addLineBreaks(2);
            try report.document.addAnnotated("Hint:", .emphasized);
            try report.document.addReflowingText(" A default is materialized at every construction site that omits the field, so it cannot depend on the locals of one function. Move the type declaration to the module top level, or remove the default.");

            break :blk report;
        },
        .unnamed_field_not_allowed_in_structural_record => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Unnamed Field Not Allowed In Structural Record", "", .runtime_error, .source);
            try report.headline.addReflowingText("Unnamed fields (written ");
            try report.headline.addInlineCode("_");
            try report.headline.addReflowingText(" or ");
            try report.headline.addInlineCode("_name");
            try report.headline.addReflowingText(") are only allowed in nominal record type declarations, not in structural record types.");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addLineBreaks(2);
            try report.document.addAnnotated("Hint:", .emphasized);
            try report.document.addReflowingText(" Unnamed fields reserve layout padding for a nominal type (declared with ");
            try report.document.addInlineCode(":=");
            try report.document.addReflowingText("). Give the field a name, or move it into a nominal type declaration.");

            break :blk report;
        },
        .type_module_missing_matching_type => |data| blk: {
            var report = try Report.init(allocator, "Type Module Missing Matching Type", "Type modules must have a nominal type declaration matching the module name.", .runtime_error, .source);

            const module_name_bytes = self.getIdent(data.module_name);
            const module_name = try report.addOwnedString(module_name_bytes);

            try report.document.addText("This file is named ");
            try report.document.addInlineCode(module_name);
            try report.document.addReflowingText(".roc, but no top-level nominal type named ");
            try report.document.addInlineCode(module_name);
            try report.document.addReflowingText(" was found.");
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("Add a nominal type like:");
            try report.document.addLineBreak();
            const nominal_msg = try std.fmt.allocPrint(allocator, "{s} := ...", .{module_name_bytes});
            defer allocator.free(nominal_msg);
            const owned_nominal = try report.addOwnedString(nominal_msg);
            try report.document.addInlineCode(owned_nominal);
            try report.document.addLineBreak();
            try report.document.addReflowingText("or:");
            try report.document.addLineBreak();
            const opaque_msg = try std.fmt.allocPrint(allocator, "{s} :: ...", .{module_name_bytes});
            defer allocator.free(opaque_msg);
            const owned_opaque = try report.addOwnedString(opaque_msg);
            try report.document.addInlineCode(owned_opaque);
            try report.document.addReflowingText(" (opaque nominal type)");
            try report.document.addLineBreak();

            try report.setFile(filename);

            break :blk report;
        },
        .type_module_has_alias_not_nominal => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const module_name_bytes = self.getIdent(data.module_name);

            var report = try Report.init(allocator, "Type Module Requires Nominal Type", "", .runtime_error, .source);
            const module_name = try report.addOwnedString(module_name_bytes);
            try report.headline.addText("This file is named ");
            try report.headline.addInlineCode(module_name);
            try report.headline.addText(".roc, and contains a type alias ");
            try report.headline.addInlineCode(module_name);
            try report.headline.addReflowingText(".");

            try report.document.addReflowingText("Type modules must use nominal types (");
            try report.document.addInlineCode(":=");
            try report.document.addReflowingText(" or ");
            try report.document.addInlineCode("::");
            try report.document.addReflowingText("), not type aliases (");
            try report.document.addInlineCode(":");
            try report.document.addReflowingText(").");
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("Here are two examples of nominal type declarations:");
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("# Record example:");
            try report.document.addLineBreak();
            const record_example = try std.fmt.allocPrint(allocator, "{s} := {{ data : List(U8) }}", .{module_name_bytes});
            defer allocator.free(record_example);
            const owned_record = try report.addOwnedString(record_example);
            try report.document.addInlineCode(owned_record);
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("# Tag union example:");
            try report.document.addLineBreak();
            const tag_example = try std.fmt.allocPrint(allocator, "{s} := [State(List(U8))]", .{module_name_bytes});
            defer allocator.free(tag_example);
            const owned_tag = try report.addOwnedString(tag_example);
            try report.document.addInlineCode(owned_tag);
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("Tip: Nominal types have their own identity and can have associated functions. Type aliases (");
            try report.document.addInlineCode(":");
            try report.document.addReflowingText(") are just shorthand for another type and cannot define modules.");
            try report.document.addLineBreak();

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .module_name_reserved => |data| blk: {
            var report = try Report.init(allocator, "Reserved Module Name", "", .runtime_error, .source);

            const module_name_bytes = self.getIdent(data.module_name);
            const module_name = try report.addOwnedString(module_name_bytes);

            try report.headline.addText("This file is named ");
            try report.headline.addInlineCode(module_name);
            try report.headline.addReflowingText(".roc, but ");
            try report.headline.addInlineCode(module_name);
            try report.headline.addReflowingText(" is the name of a builtin type.");

            try report.document.addReflowingText("Module names that match builtin types are reserved for those types, so no module can be named ");
            try report.document.addInlineCode(module_name);
            try report.document.addReflowingText(".");
            try report.document.addLineBreaks(2);
            try report.document.addReflowingText("Rename this module to something else.");
            try report.document.addLineBreak();

            try report.setFile(filename);

            break :blk report;
        },
        .default_app_missing_main => blk: {
            var report = try Report.init(allocator, "Missing `main!` Function", "", .runtime_error, .source);
            try report.headline.addReflowingText("This file has no header and declares no types, so it is a default app, but it has no ");
            try report.headline.addInlineCode("main!");
            try report.headline.addReflowingText(" function.");

            try report.document.addReflowingText("Add a ");
            try report.document.addInlineCode("main!");
            try report.document.addReflowingText(" function that takes 1 argument:");
            try report.document.addLineBreaks(2);
            try report.document.addCodeBlock("main! = |arg| { ... }");
            try report.document.addLineBreaks(2);
            try report.document.addReflowingText("If this file is meant to be imported by other files instead, declare a nominal type named after the file.");
            try report.document.addLineBreak();

            try report.setFile(filename);

            break :blk report;
        },
        .default_app_wrong_arity => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "`main!` Should Take 1 Argument", "", .runtime_error, .source);
            try report.headline.addInlineCode("main!");
            try report.headline.addReflowingText(" is defined but has the wrong number of arguments. ");
            try report.headline.addInlineCode("main!");
            try report.headline.addReflowingText(" should take 1 argument.");

            const arity_msg = try std.fmt.allocPrint(allocator, "{d}", .{data.arity});
            defer allocator.free(arity_msg);
            const owned_arity = try report.addOwnedString(arity_msg);
            try report.document.addText("Found ");
            try report.document.addInlineCode(owned_arity);
            try report.document.addReflowingText(" arguments.");
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("Change it to:");
            try report.document.addLineBreak();
            try report.document.addInlineCode("main! = |arg| { ... }");
            try report.document.addLineBreak();

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .cannot_import_default_app => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Cannot Import Default App", "You cannot import a default app module.", .runtime_error, .source);

            const module_name_bytes = self.getIdent(data.module_name);
            const module_name = try report.addOwnedString(module_name_bytes);

            try report.document.addText("The module ");
            try report.document.addInlineCode(module_name);
            try report.document.addReflowingText(" is a default app module and cannot be imported.");
            try report.document.addLineBreak();

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .type_name_case_mismatch => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Type Name Case Mismatch", "Type module name must match the type declaration.", .runtime_error, .source);

            const module_name_bytes = self.getIdent(data.module_name);
            const module_name = try report.addOwnedString(module_name_bytes);
            const type_name_bytes = self.getIdent(data.type_name);
            const type_name = try report.addOwnedString(type_name_bytes);

            try report.document.addText("This file is named ");
            try report.document.addInlineCode(module_name);
            try report.document.addReflowingText(".roc, but the type is named ");
            try report.document.addInlineCode(type_name);
            try report.document.addReflowingText(".");
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("Make sure the type name matches the filename exactly (case-sensitive).");
            try report.document.addLineBreak();

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .module_header_deprecated => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Module Header Deprecated", "", .warning, .source);
            try report.headline.addReflowingText("The ");
            try report.headline.addInlineCode("module");
            try report.headline.addReflowingText(" header is deprecated.");

            try report.document.addReflowingText("Type modules (headerless files with a top-level type matching the filename) are now the preferred way to define modules.");
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("Remove the ");
            try report.document.addInlineCode("module");
            try report.document.addReflowingText(" header and ensure your file defines a type that matches the filename.");
            try report.document.addLineBreak();

            try self.addOwnedSourceRegionTo(&report, region_info, .warning_highlight, filename);

            break :blk report;
        },
        .roc_version_mismatch => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const pinned_bytes = self.getIdent(data.pinned);
            const running_bytes = self.getIdent(data.running);

            var report = try Report.init(allocator, "Roc Version Mismatch", "", .warning, .source);
            const pinned = try report.addOwnedString(pinned_bytes);
            const running = try report.addOwnedString(running_bytes);
            try report.headline.addReflowingText("This header pins Roc version ");
            try report.headline.addInlineCode(pinned);
            try report.headline.addReflowingText(", but you are running ");
            try report.headline.addInlineCode(running);
            try report.headline.addReflowingText(".");

            try report.document.addReflowingText("Run ");
            try report.document.addInlineCode("roc fmt");
            try report.document.addReflowingText(" to update the pin, or switch to the pinned version of the compiler.");
            try report.document.addLineBreak();

            try self.addOwnedSourceRegionTo(&report, region_info, .warning_highlight, filename);

            break :blk report;
        },
        .redundant_expose_main_type => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const type_name_bytes = self.getIdent(data.type_name);
            const module_name_bytes = self.getIdent(data.module_name);

            var report = try Report.init(allocator, "Redundant Expose", "", .runtime_error, .source);
            const type_name = try report.addOwnedString(type_name_bytes);
            const module_name = try report.addOwnedString(module_name_bytes);
            try report.headline.addReflowingText("Redundantly exposing ");
            try report.headline.addInlineCode(type_name);
            try report.headline.addReflowingText(" when importing ");
            try report.headline.addInlineCode(module_name);
            try report.headline.addReflowingText(".");

            try report.document.addReflowingText("The type ");
            try report.document.addInlineCode(type_name);
            try report.document.addReflowingText(" is automatically exposed when importing a type module.");
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("Remove ");
            try report.document.addInlineCode(type_name);
            try report.document.addReflowingText(" from the exposing clause.");
            try report.document.addLineBreak();

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .invalid_main_type_rename_in_exposing => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            const type_name_bytes = self.getIdent(data.type_name);
            const alias_bytes = self.getIdent(data.alias);

            var report = try Report.init(allocator, "Invalid Type Rename", "", .runtime_error, .source);
            const type_name = try report.addOwnedString(type_name_bytes);
            const alias = try report.addOwnedString(alias_bytes);
            try report.headline.addReflowingText("Cannot rename ");
            try report.headline.addInlineCode(type_name);
            try report.headline.addReflowingText(" to ");
            try report.headline.addInlineCode(alias);
            try report.headline.addReflowingText(" in the exposing clause.");

            try report.document.addReflowingText("To rename both the module and its main type, use ");
            try report.document.addInlineCode("as");
            try report.document.addReflowingText(" at the module level:");
            try report.document.addLineBreak();

            const example_msg = try std.fmt.allocPrint(allocator, "import ModuleName as {s}", .{alias_bytes});
            defer allocator.free(example_msg);
            const owned_example = try report.addOwnedString(example_msg);
            try report.document.addInlineCode(owned_example);
            try report.document.addLineBreak();

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .ident_already_in_scope => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const ident_name = self.getIdent(data.ident);

            var report = try Report.init(allocator, "Shadowing", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            try report.headline.addReflowingText("The name ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(" is already defined in this scope.");
            try report.document.addReflowingText("Choose a different name for this identifier.");
            try report.document.addLineBreaks(2);
            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .break_outside_loop => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Break Outside Loop", "", .runtime_error, .source);
            try report.headline.addReflowingText("The ");
            try report.headline.addAnnotated("break", .inline_code);
            try report.headline.addReflowingText(" statement can only be used inside loops like ");
            try report.headline.addAnnotated("while", .inline_code);
            try report.headline.addReflowingText(" or ");
            try report.headline.addAnnotated("for", .inline_code);
            try report.headline.addReflowingText(" to exit the loop early.");

            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, filename);

            break :blk report;
        },
        .continue_outside_loop => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Continue Outside Loop", "", .runtime_error, .source);
            try report.headline.addReflowingText("The ");
            try report.headline.addAnnotated("continue", .inline_code);
            try report.headline.addReflowingText(" statement can only be used inside loops like ");
            try report.headline.addAnnotated("while", .inline_code);
            try report.headline.addReflowingText(" or ");
            try report.headline.addAnnotated("for", .inline_code);
            try report.headline.addReflowingText(" to skip to the next iteration.");

            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, filename);

            break :blk report;
        },
        .effectful_expect_not_top_level => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Effectful Expect Not At Top Level", "", .runtime_error, .source);
            try report.headline.addReflowingText("An ");
            try report.headline.addAnnotated("expect!", .inline_code);
            try report.headline.addReflowingText(" can only be written at the top level of a module. Only ");
            try report.headline.addAnnotated("roc test", .inline_code);
            try report.headline.addReflowingText(" runs it, so it cannot be part of a function body. Use a plain ");
            try report.headline.addAnnotated("expect", .inline_code);
            try report.headline.addReflowingText(" here instead.");

            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, filename);

            break :blk report;
        },
        .infinite_loop_never_exits => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Infinite Loop Never Exits", "", .warning, .source);
            try report.headline.addReflowingText("This infinite loop has no ");
            try report.headline.addAnnotated("return", .inline_code);
            try report.headline.addReflowingText(", ");
            try report.headline.addAnnotated("?", .inline_code);
            try report.headline.addReflowingText(", ");
            try report.headline.addAnnotated("crash", .inline_code);
            try report.headline.addReflowingText(", or ");
            try report.headline.addAnnotated("break", .inline_code);
            try report.headline.addReflowingText(" that exits this loop, so it will run forever and hang the program.");

            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, filename);

            break :blk report;
        },
        .trailing_try_suffix => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Trailing `?`", "", .warning, .source);
            try report.headline.addReflowingText("It's usually a mistake to use a postfix ");
            try report.headline.addAnnotated("?", .inline_code);
            try report.headline.addReflowingText(" on a value being returned implicitly at the end of a function.");

            try self.addSourceRegionTo(&report.document, region_info, .warning_highlight, filename);
            try report.document.addLineBreak();

            try report.document.addReflowingText("This is because ");
            try report.document.addAnnotated("?", .inline_code);
            try report.document.addReflowingText(" is syntax sugar for doing a ");
            try report.document.addAnnotated("match", .inline_code);
            try report.document.addReflowingText(" on a ");
            try report.document.addAnnotated("Try", .inline_code);
            try report.document.addReflowingText(" value like this:");
            try report.document.addLineBreaks(2);
            try report.document.startAnnotation(.code_block);
            try report.document.addIndent(1);
            try report.document.addKeyword("match");
            try report.document.addText(" ");
            try report.document.addUnqualifiedSymbol("value_before_question_mark");
            try report.document.addText(" {");
            try report.document.addLineBreak();
            try report.document.addIndent(2);
            try report.document.addTagName("Ok");
            try report.document.addText("(");
            try report.document.addUnqualifiedSymbol("ok_payload");
            try report.document.addText(") ");
            try report.document.addBinaryOperator("=>");
            try report.document.addText(" ");
            try report.document.addUnqualifiedSymbol("ok_payload");
            try report.document.addLineBreak();
            try report.document.addIndent(2);
            try report.document.addTagName("Err");
            try report.document.addText("(");
            try report.document.addUnqualifiedSymbol("err_payload");
            try report.document.addText(") ");
            try report.document.addBinaryOperator("=>");
            try report.document.addText(" ");
            try report.document.addKeyword("return");
            try report.document.addText(" ");
            try report.document.addTagName("Err");
            try report.document.addText("(");
            try report.document.addUnqualifiedSymbol("err_payload");
            try report.document.addText(")");
            try report.document.addLineBreak();
            try report.document.addIndent(1);
            try report.document.addText("}");
            try report.document.endAnnotation();
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("When you use ");
            try report.document.addAnnotated("?", .inline_code);
            try report.document.addReflowingText(" on the value at the end of a function, it changes \"implicitly return this ");
            try report.document.addAnnotated("Try", .inline_code);
            try report.document.addReflowingText(" value\" to \"return this ");
            try report.document.addAnnotated("Try", .inline_code);
            try report.document.addReflowingText(" value if it's an ");
            try report.document.addAnnotated("Err", .inline_code);
            try report.document.addReflowingText(", but if it's ");
            try report.document.addAnnotated("Ok", .inline_code);
            try report.document.addReflowingText(", unwrap its ");
            try report.document.addAnnotated("Ok", .inline_code);
            try report.document.addReflowingText(" payload and return that instead\" - which can only possibly type-check when returning ");
            try report.document.addAnnotated("Try(Try(..., ...), ...)", .inline_code);
            try report.document.addReflowingText(", which is so unusual that using ");
            try report.document.addAnnotated("?", .inline_code);
            try report.document.addReflowingText(" here is almost always a mistake in practice.");
            try report.document.addLineBreaks(2);

            try report.document.addReflowingText("Usually removing the ");
            try report.document.addAnnotated("?", .inline_code);
            try report.document.addReflowingText(" here is what makes the most sense, but if you really want this behavior, make it clear by using an explicit ");
            try report.document.addAnnotated("match", .inline_code);
            try report.document.addReflowingText(" instead of the ");
            try report.document.addAnnotated("?", .inline_code);
            try report.document.addReflowingText(" syntax sugar.");

            break :blk report;
        },
        .unreachable_code => |data| blk: {
            var report = try Report.init(allocator, "Unreachable Code", "", .warning, .source);
            try report.headline.addReflowingText("This code will never run, because the code before it always ends with a ");
            try report.headline.addAnnotated("return", .inline_code);
            try report.headline.addReflowingText(", ");
            try report.headline.addAnnotated("crash", .inline_code);
            try report.headline.addReflowingText(", or ");
            try report.headline.addAnnotated("break", .inline_code);
            try report.headline.addReflowingText(", or loops forever.");
            try self.addSourceRegionTo(&report.document, self.calcRegionInfo(data.region), .error_highlight, filename);
            try report.document.addReflowingText("Remove this code, or change the code before it so that it can finish.");
            break :blk report;
        },
        .redundant_return => |data| blk: {
            var report = try Report.init(allocator, "Redundant Return", "", .warning, .source);
            try report.headline.addReflowingText("This return is unnecessary because its value is already the function's final expression.");
            const owned_filename = try report.addOwnedString(filename);
            try report.document.addSourceRegion(
                self.calcRegionInfo(data.region),
                .error_highlight,
                owned_filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
            try report.document.addReflowingText("Remove `return` or run `roc fmt` to remove it automatically.");
            break :blk report;
        },
        .return_outside_fn => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = switch (data.context) {
                .try_suffix => r: {
                    var r = try Report.init(allocator, "Try Operator Outside Function", "", .runtime_error, .source);
                    try r.headline.addReflowingText("The ");
                    try r.headline.addAnnotated("?", .inline_code);
                    try r.headline.addReflowingText(" operator can only be used inside function bodies because it can cause an early return.");
                    break :r r;
                },
                .return_statement, .return_expr => r: {
                    var r = try Report.init(allocator, "Return Outside Function", "", .runtime_error, .source);
                    try r.headline.addReflowingText("The ");
                    try r.headline.addAnnotated("return", .inline_code);
                    try r.headline.addReflowingText(" keyword can only be used inside function bodies.");
                    break :r r;
                },
            };

            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, filename);

            break :blk report;
        },
        .control_flow_in_expect => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = switch (data.kind) {
                .try_suffix => r: {
                    var r = try Report.init(allocator, "Try Operator In Expect", "", .runtime_error, .source);
                    try r.headline.addReflowingText("The ");
                    try r.headline.addAnnotated("?", .inline_code);
                    try r.headline.addReflowingText(" operator cannot be used directly inside an inline ");
                    try r.headline.addAnnotated("expect", .inline_code);
                    try r.headline.addReflowingText(".");
                    break :r r;
                },
                .return_keyword => r: {
                    var r = try Report.init(allocator, "Return In Expect", "", .runtime_error, .source);
                    try r.headline.addReflowingText("The ");
                    try r.headline.addAnnotated("return", .inline_code);
                    try r.headline.addReflowingText(" keyword cannot be used directly inside an ");
                    try r.headline.addAnnotated("expect", .inline_code);
                    try r.headline.addReflowingText(".");
                    break :r r;
                },
                .break_keyword => r: {
                    var r = try Report.init(allocator, "Break In Expect", "", .runtime_error, .source);
                    try r.headline.addReflowingText("The ");
                    try r.headline.addAnnotated("break", .inline_code);
                    try r.headline.addReflowingText(" statement cannot exit a loop from inside an ");
                    try r.headline.addAnnotated("expect", .inline_code);
                    try r.headline.addReflowingText(".");
                    break :r r;
                },
                .continue_keyword => r: {
                    var r = try Report.init(allocator, "Continue In Expect", "", .runtime_error, .source);
                    try r.headline.addReflowingText("The ");
                    try r.headline.addAnnotated("continue", .inline_code);
                    try r.headline.addReflowingText(" statement cannot resume a loop from inside an ");
                    try r.headline.addAnnotated("expect", .inline_code);
                    try r.headline.addReflowingText(".");
                    break :r r;
                },
            };

            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("Optimized builds remove inline ");
            try report.document.addAnnotated("expect", .inline_code);
            try report.document.addReflowingText("s, so an ");
            try report.document.addAnnotated("expect", .inline_code);
            try report.document.addReflowingText(" must not move control flow outside of itself, or the program would behave differently in optimized builds.");
            if (data.kind == .try_suffix) {
                try report.document.addReflowingText(" Handle the ");
                try report.document.addAnnotated("Err", .inline_code);
                try report.document.addReflowingText(" case explicitly instead, for example with a ");
                try report.document.addAnnotated("match", .inline_code);
                try report.document.addReflowingText(".");
            }

            break :blk report;
        },
        .var_reassigned_in_expect => |data| blk: {
            const ident_name = self.getIdent(data.ident);
            const region_info = self.calcRegionInfo(data.region);
            const declaration_region_info = self.calcRegionInfo(data.declaration_region);

            var report = try Report.init(allocator, "Var Reassigned In Expect", "", .runtime_error, .source);
            const owned_ident = try report.addOwnedString(ident_name);
            const owned_filename = try report.addOwnedString(filename);
            try report.headline.addReflowingText("This ");
            try report.headline.addAnnotated("expect", .inline_code);
            try report.headline.addReflowingText(" reassigns ");
            try report.headline.addUnqualifiedSymbol(owned_ident);
            try report.headline.addReflowingText(", which was declared outside of it.");

            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, owned_filename);

            try report.document.addLineBreak();
            try report.document.addUnqualifiedSymbol(owned_ident);
            try report.document.addReflowingText(" was declared in ");
            try report.document.addSourceLocation(declaration_region_info, owned_filename);
            try report.document.addReflowingText(".");
            try report.document.addLineBreak();
            try self.addSourceRegionTo(&report.document, declaration_region_info, .dimmed, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("Optimized builds remove inline ");
            try report.document.addAnnotated("expect", .inline_code);
            try report.document.addReflowingText("s, so an ");
            try report.document.addAnnotated("expect", .inline_code);
            try report.document.addReflowingText(" must not change variables declared outside of it, or the program would behave differently in optimized builds. Variables declared inside the ");
            try report.document.addAnnotated("expect", .inline_code);
            try report.document.addReflowingText(" can be reassigned freely.");

            break :blk report;
        },
        .mutually_recursive_type_aliases => |data| blk: {
            const type_name = self.getIdent(data.name);
            const other_type_name = self.getIdent(data.other_name);
            const region_info = self.calcRegionInfo(data.region);
            const other_region_info = self.calcRegionInfo(data.other_region);

            var report = try Report.init(allocator, "Mutually Recursive Type Aliases", "", .runtime_error, .source);
            const owned_type_name = try report.addOwnedString(type_name);
            const owned_other_name = try report.addOwnedString(other_type_name);
            try report.headline.addReflowingText("The type aliases ");
            try report.headline.addInlineCode(owned_type_name);
            try report.headline.addReflowingText(" and ");
            try report.headline.addInlineCode(owned_other_name);
            try report.headline.addReflowingText(" form a recursive cycle.");

            const owned_filename = try report.addOwnedString(filename);
            try self.addSourceRegionTo(&report.document, region_info, .error_highlight, owned_filename);

            try report.document.addLineBreak();
            try report.document.addType(owned_type_name);
            try report.document.addReflowingText(" references ");
            try report.document.addType(owned_other_name);
            try report.document.addReflowingText(", which is declared in ");
            try report.document.addSourceLocation(other_region_info, owned_filename);
            try report.document.addReflowingText(".");
            try report.document.addLineBreak();
            try self.addSourceRegionTo(&report.document, other_region_info, .dimmed, owned_filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("Type aliases are transparent synonyms and cannot be mutually recursive. ");
            try report.document.addReflowingText("If you need recursive types, use nominal types (");
            try report.document.addAnnotated(":=", .inline_code);
            try report.document.addReflowingText(") instead.");

            break :blk report;
        },
        .deprecated_number_suffix => |data| blk: {
            const suffix = self.getString(data.suffix);
            const suggested = self.getString(data.suggested);
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Deprecated Number Suffix", "This number literal uses a deprecated suffix syntax.", .runtime_error, .source);
            const owned_suffix = try report.addOwnedString(suffix);
            const owned_suggested = try report.addOwnedString(suggested);

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            try report.document.addLineBreak();
            try report.document.addReflowingText("The ");
            try report.document.addInlineCode(owned_suffix);
            try report.document.addReflowingText(" suffix is no longer supported. Use ");
            try report.document.addInlineCode(owned_suggested);
            try report.document.addReflowingText(" instead.");

            break :blk report;
        },
        .range_op_chained => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);

            var report = try Report.init(allocator, "Chained Range", "", .runtime_error, .source);
            try report.headline.addReflowingText("Range operators can't be chained. Write a single range instead, like ");
            try report.headline.addInlineCode("a..<b");
            try report.headline.addReflowingText(" or ");
            try report.headline.addInlineCode("a..=b");
            try report.headline.addReflowingText(".");

            try self.addOwnedSourceRegionTo(&report, region_info, .error_highlight, filename);

            break :blk report;
        },
        .type_parameter_conflict => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            const original_region_info = self.calcRegionInfo(data.original_region);
            break :blk try CIR.Diagnostic.buildTypeParameterConflictReport(
                allocator,
                self.getIdent(data.name),
                self.getIdent(data.parameter_name),
                region_info,
                original_region_info,
                filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
        },
        .type_shadowed_warning => |data| blk: {
            const new_region_info = self.calcRegionInfo(data.region);
            const original_region_info = self.calcRegionInfo(data.original_region);
            break :blk try CIR.Diagnostic.buildTypeShadowedWarningReport(
                allocator,
                self.getIdent(data.name),
                new_region_info,
                original_region_info,
                filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
        },
        .builtin_import_conflict => |data| try CIR.Diagnostic.buildBuiltinImportConflictReport(
            allocator,
            self.getIdent(data.name),
            self.calcRegionInfo(data.region),
            filename,
            self.getSourceAll(),
            self.getLineStartsAll(),
        ),
        .builtin_type_shadowed_warning => |data| blk: {
            const new_region_info = self.calcRegionInfo(data.region);
            break :blk try CIR.Diagnostic.buildBuiltinTypeShadowedWarningReport(
                allocator,
                self.getIdent(data.name),
                new_region_info,
                filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
        },
        .type_var_starting_with_dollar => |data| blk: {
            const region_info = self.calcRegionInfo(data.region);
            break :blk try CIR.Diagnostic.buildTypeVarStartingWithDollarReport(
                allocator,
                self.getIdent(data.name),
                self.getIdent(data.suggested_name),
                region_info,
                filename,
                self.getSourceAll(),
                self.getLineStartsAll(),
            );
        },
    };
}

/// Get region info for a given region
pub fn getRegionInfo(self: *const Self, region: Region) error{ BeginTooLarge, EndTooLarge, InvalidPosition, NoLineStarts, OutOfOrder }!RegionInfo {
    return self.common.getRegionInfo(region);
}

/// Returns diagnostic position information for the given region.
/// This is a standalone utility function that takes the source text as a parameter
/// to avoid storing it in the cacheable IR structure.
pub fn calcRegionInfo(self: *const Self, region: Region) RegionInfo {
    return self.common.calcRegionInfo(region);
}

/// Get the source line for a given region
pub fn getSourceLine(self: *const Self, region: Region) error{ BeginTooLarge, EndTooLarge, InvalidPosition, NoLineStarts, OutOfOrder }![]const u8 {
    return self.common.getSourceLine(region);
}

/// Serialized representation of ModuleEnv.
/// Uses extern struct to guarantee consistent field layout across optimization levels.
pub const Serialized = extern struct {
    // Field order must match the runtime ModuleEnv struct exactly for in-place deserialization
    gpa: [2]u64, // Reserve space for allocator (vtable ptr + context ptr), provided during deserialization
    common: CommonEnv.Serialized,
    types: TypeStore.Serialized,
    module_kind: ModuleKind.Serialized,
    module_role: ModuleRole,
    expect_diagrams: ExpectDiagrams,
    derived_needs_recording: DerivedNeedsRecording,
    all_defs: CIR.Def.Span,
    global_value_defs: CIR.Def.Span,
    top_level_value_defs: CIR.Def.Span,
    value_binding_defs: CIR.Def.Span,
    hosted_defs: CIR.Def.Span,
    bodyless_local_defs: collections.SafeList(CIR.Def.Idx).Serialized,
    diagnostic_hosted_returns: collections.SafeList(Ident.Idx).Serialized,
    all_statements: CIR.Statement.Span,
    type_decls: CIR.Statement.Span,
    forward_type_decls: CIR.Statement.Span,
    exports: CIR.Def.Span,
    requires_types: RequiredType.SafeList.Serialized,
    for_clause_aliases: ForClauseAlias.SafeList.Serialized,
    provides_entries: ProvidesEntry.SafeList.Serialized,
    hosted_entries: HostedEntry.SafeList.Serialized,
    builtin_statements: CIR.Statement.Span,
    external_decls: CIR.ExternalDecl.SafeList.Serialized,
    imports: CIR.Import.Store.Serialized,
    file_dependencies: FileDependency.SafeList.Serialized,
    deferred_import_refs: DeferredImportRef.SafeList.Serialized,
    import_identities: collections.SafeList(collections.OptionalId(base.ModuleIdentity.Idx)).Serialized,
    module_name: [2]u64, // Reserve space for slice (ptr + len), provided during deserialization
    display_module_name_idx_reserved: u32, // Reserved space for display_module_name_idx field (interned during deserialization)
    display_module_name_idx_padding: u32 = 0,
    module_identities: base.SerialStringInterner.Serialized,
    module_identity_displays: collections.SafeList(Ident.Idx).Serialized,
    self_module_identity_reserved: u32,
    self_module_identity_padding: u32 = 0,
    /// The digest of the source this env was built from. A loader supplies
    /// the source bytes themselves, and an entry is only ever loaded for
    /// bytes with this digest, because every key that admits it hashes it.
    source_digest: [32]u8,
    diagnostics: CIR.Diagnostic.Span,
    store: NodeStore.Serialized,
    top_level_demand_dependencies: DependencyGraph.Dependency.SafeList.Serialized,
    invoking_defs: collections.SafeList(CIR.Def.Idx).Serialized,
    callable_checking_facts: CallableCheckingFact.SafeList.Serialized,
    top_level_def_owners: TopLevelDefOwner.SafeList.Serialized,
    checking_dependency: CheckingDependency.Serialized,
    top_level_demand_dependencies_ready: bool,
    runtime_prepared: bool,
    runtime_prepared_padding: [6]u8,
    // Well-known identifier indices (serialized directly, no lookup needed during deserialization)
    idents: CommonIdents,
    import_mapping_reserved: [6]u64, // Reserved space for import_mapping (AutoHashMap is ~40 bytes), initialized at runtime
    method_idents: MethodIdents.Serialized,
    method_defs: MethodDefs.Serialized,
    provided_low_level_defs: ProvidedLowLevelDef.SafeList.Serialized,
    for_loop_dispatch_plans: ForLoopDispatchPlan.SafeList.Serialized,
    numeral_digit_bytes: collections.SafeList(u8).Serialized,
    numeral_literals: NumeralLiteral.SafeList.Serialized,
    numeral_nodes: NumeralNodeIndex.Serialized,
    numeric_suffix_targets: NumericSuffixTarget.SafeList.Serialized,
    expect_captures: ExpectCapture.SafeList.Serialized,
    scheme_uses: SchemeUseRecord.SafeList.Serialized,
    scheme_use_pairs: SchemeUsePair.SafeList.Serialized,
    dispatch_relation_merges: DispatchRelationMerge.SafeList.Serialized,
    binding_schemes: BindingScheme.SafeList.Serialized,
    row_coerced_results: RowCoercedResult.SafeList.Serialized,
    erroneous_nodes: ErroneousNode.SafeList.Serialized,
    selected_hoisted_roots: collections.SafeList(SelectedHoistedRoot).Serialized,
    promoted_local_procedures: collections.SafeList(PromotedLocalProcedure).Serialized,
    platform_requirement_solutions: PlatformRequirementSolution.SafeList.Serialized,
    platform_requirement_identity_vars: collections.SafeList(types_mod.Var).Serialized,
    exhaustiveness_obligations: ExhaustivenessObligation.SafeList.Serialized,
    binding_scheme_codec_requirements: BindingSchemeCodecRequirement.SafeList.Serialized,
    generated_codec_derivations: GeneratedCodecDerivation.SafeList.Serialized,
    generated_codec_calls: GeneratedCodecCall.SafeList.Serialized,
    generated_codec_renamings: GeneratedCodecRenaming.SafeList.Serialized,
    generated_codec_recurrences: GeneratedCodecRecurrence.SafeList.Serialized,
    structural_components: StructuralComponent.SafeList.Serialized,
    rejected_static_dispatches: RejectedStaticDispatch.SafeList.Serialized,
    record_omitted_defaults: RecordOmittedDefault.SafeList.Serialized,
    inspect_override_instances: InspectOverrideInstance.SafeList.Serialized,
    derived_method_needs: DerivedMethodNeeds.SafeList.Serialized,
    derived_method_needs_items: DerivedMethodNeed.SafeList.Serialized,
    // Reserved space (was is_lambda_lifted and is_defunctionalized, now unused)
    _reserved_flags: [2]u8 = .{ 0, 0 },
    _padding: [6]u8 = .{ 0, 0, 0, 0, 0, 0 },

    pub const root_contract: collections.serde_validation.RootContract = .{
        .Owner = Self,
        .owner_only_fields = &.{
            "qualified_module_name", // Workspace information, recorded by the coordinator.
            "staged_source_map", // Workspace information, recorded by the coordinator.
            "source_path", // Workspace information, recorded by the coordinator.
            "content_identity", // The self entry of `module_identities`, read back from it.
            "loaded_entry", // The process-local mapping or buffer a loaded environment lives in.
        },
        .serialized_only_fields = &.{
            "display_module_name_idx_padding", // Fixed-width padding after the display name slot.
            "self_module_identity_padding", // Fixed-width padding for the reserved identity slot.
            "runtime_prepared_padding", // Fixed-width padding for the serialized bool.
            "_reserved_flags", // Format-reserved bytes for fields removed from ModuleEnv.
            "_padding", // Tail padding kept explicit and zeroed for deterministic bytes.
        },
        .renames = &.{
            .{ .owner = "display_module_name_idx", .serialized = "display_module_name_idx_reserved" },
            .{ .owner = "self_module_identity", .serialized = "self_module_identity_reserved" },
            .{ .owner = "import_mapping", .serialized = "import_mapping_reserved" },
        },
    };

    fn contentIdentity(self: *const Serialized, base_addr: usize) base.ModuleIdentity.Hash {
        const own: @FieldType(Self, "self_module_identity") = @fromBackingInt(@intCast(self.self_module_identity_reserved));
        const identities = self.module_identities.deserialize(base_addr);
        return identities.getText(@backingInt(own.get() orelse return @splat(0)))[0..@sizeOf(base.ModuleIdentity.Hash)].*;
    }

    comptime {
        collections.serde_validation.assertSerializedRelocatable(Serialized);
    }

    pub fn validate(self: *const Serialized, backing_len: usize) error{CorruptArtifact}!void {
        if (backing_len < @sizeOf(Serialized)) return error.CorruptArtifact;
        try collections.validateSerializedRelocations(Serialized, self, backing_len);
    }

    /// Serialize a ModuleEnv into this Serialized struct, appending data to the writer
    pub fn serialize(
        self: *Serialized,
        env: *const Self,
        allocator: std.mem.Allocator,
        writer: *CompactWriter,
    ) Allocator.Error!void {
        try self.common.serialize(&env.common, allocator, writer);
        try self.types.serialize(&env.types, allocator, writer);

        // Copy simple values directly
        self.module_kind = ModuleKind.Serialized.encode(env.module_kind);
        self.module_role = env.module_role;
        self.expect_diagrams = env.expect_diagrams;
        self.derived_needs_recording = env.derived_needs_recording;
        self.all_defs = env.all_defs;
        self.global_value_defs = env.global_value_defs;
        self.top_level_value_defs = env.top_level_value_defs;
        self.value_binding_defs = env.value_binding_defs;
        self.hosted_defs = env.hosted_defs;
        try self.bodyless_local_defs.serialize(&env.bodyless_local_defs, allocator, writer);
        try self.diagnostic_hosted_returns.serialize(&env.diagnostic_hosted_returns, allocator, writer);
        self.all_statements = env.all_statements;
        self.type_decls = env.type_decls;
        self.forward_type_decls = env.forward_type_decls;
        self.exports = env.exports;
        self.builtin_statements = env.builtin_statements;

        try self.requires_types.serialize(&env.requires_types, allocator, writer);
        try self.for_clause_aliases.serialize(&env.for_clause_aliases, allocator, writer);
        try self.provides_entries.serialize(&env.provides_entries, allocator, writer);
        try self.hosted_entries.serialize(&env.hosted_entries, allocator, writer);
        try self.external_decls.serialize(&env.external_decls, allocator, writer);
        try self.imports.serialize(&env.imports, allocator, writer);
        try self.file_dependencies.serialize(&env.file_dependencies, allocator, writer);
        try self.deferred_import_refs.serialize(&env.deferred_import_refs, allocator, writer);
        try self.import_identities.serialize(&env.import_identities, allocator, writer);

        self.diagnostics = env.diagnostics;

        // Serialize NodeStore
        try self.store.serialize(&env.store, allocator, writer);

        try self.top_level_demand_dependencies.serialize(
            &env.top_level_demand_dependencies,
            allocator,
            writer,
        );
        try self.invoking_defs.serialize(&env.invoking_defs, allocator, writer);
        try self.callable_checking_facts.serialize(&env.callable_checking_facts, allocator, writer);
        try self.top_level_def_owners.serialize(&env.top_level_def_owners, allocator, writer);
        try self.checking_dependency.serialize(&env.checking_dependency, allocator, writer);

        // Set gpa and module_name to zeros;
        // these are runtime-only and will be set during deserialization.
        // Preserve display_module_name_idx since the ident store is also serialized and indices remain valid.
        self.gpa = .{ 0, 0 };
        self.module_name = .{ 0, 0 };
        self.display_module_name_idx_reserved = @bitCast(env.display_module_name_idx);
        self.display_module_name_idx_padding = 0;
        try self.module_identities.serialize(&env.module_identities, allocator, writer);
        try self.module_identity_displays.serialize(&env.module_identity_displays, allocator, writer);
        self.self_module_identity_reserved = @backingInt(env.self_module_identity);
        self.self_module_identity_padding = 0;
        self.source_digest = env.source_digest.bytes;
        self.top_level_demand_dependencies_ready = env.top_level_demand_dependencies_ready;
        self.runtime_prepared = env.module_role == .builtin and env.runtime_prepared;
        self.runtime_prepared_padding = .{ 0, 0, 0, 0, 0, 0 };
        // Serialize well-known identifier indices directly (no lookup needed during deserialization)
        self.idents = env.idents;
        // import_mapping is runtime-only and initialized fresh during deserialization
        self.import_mapping_reserved = .{ 0, 0, 0, 0, 0, 0 };
        if (builtin.mode == .debug) {
            std.debug.assert(env.method_idents.sorted);
            std.debug.assert(env.method_idents.deduplicated);
            std.debug.assert(env.method_defs.sorted);
            std.debug.assert(env.method_defs.deduplicated);
        }
        try self.method_idents.serialize(&env.method_idents, allocator, writer);
        try self.method_defs.serialize(&env.method_defs, allocator, writer);
        try self.provided_low_level_defs.serialize(&env.provided_low_level_defs, allocator, writer);
        try self.for_loop_dispatch_plans.serialize(&env.for_loop_dispatch_plans, allocator, writer);
        try self.numeral_digit_bytes.serialize(&env.numeral_digit_bytes, allocator, writer);
        try self.numeral_literals.serialize(&env.numeral_literals, allocator, writer);
        try self.numeral_nodes.serialize(&env.numeral_nodes, allocator, writer);
        try self.numeric_suffix_targets.serialize(&env.numeric_suffix_targets, allocator, writer);
        try self.expect_captures.serialize(&env.expect_captures, allocator, writer);
        try self.scheme_uses.serialize(&env.scheme_uses, allocator, writer);
        try self.scheme_use_pairs.serialize(&env.scheme_use_pairs, allocator, writer);
        try self.dispatch_relation_merges.serialize(&env.dispatch_relation_merges, allocator, writer);
        try self.binding_schemes.serialize(&env.binding_schemes, allocator, writer);
        try self.row_coerced_results.serialize(&env.row_coerced_results, allocator, writer);
        try self.erroneous_nodes.serialize(&env.erroneous_nodes, allocator, writer);
        try self.selected_hoisted_roots.serialize(&env.selected_hoisted_roots, allocator, writer);
        try self.promoted_local_procedures.serialize(&env.promoted_local_procedures, allocator, writer);
        try self.platform_requirement_solutions.serialize(&env.platform_requirement_solutions, allocator, writer);
        try self.platform_requirement_identity_vars.serialize(&env.platform_requirement_identity_vars, allocator, writer);
        try self.exhaustiveness_obligations.serialize(&env.exhaustiveness_obligations, allocator, writer);
        try self.binding_scheme_codec_requirements.serialize(&env.binding_scheme_codec_requirements, allocator, writer);
        try self.generated_codec_derivations.serialize(&env.generated_codec_derivations, allocator, writer);
        try self.generated_codec_calls.serialize(&env.generated_codec_calls, allocator, writer);
        try self.generated_codec_renamings.serialize(&env.generated_codec_renamings, allocator, writer);
        try self.generated_codec_recurrences.serialize(&env.generated_codec_recurrences, allocator, writer);
        try self.structural_components.serialize(&env.structural_components, allocator, writer);
        try self.rejected_static_dispatches.serialize(&env.rejected_static_dispatches, allocator, writer);
        try self.record_omitted_defaults.serialize(&env.record_omitted_defaults, allocator, writer);
        try self.inspect_override_instances.serialize(&env.inspect_override_instances, allocator, writer);
        try self.derived_method_needs.serialize(&env.derived_method_needs, allocator, writer);
        try self.derived_method_needs_items.serialize(&env.derived_method_needs_items, allocator, writer);

        self._reserved_flags = .{ 0, 0 };
    }

    /// A view over the compiler's embedded Builtin bytes, which hold no
    /// imports and start with this header. Its lists point into the
    /// executable's static data and nothing is copied. The bytes are shared by
    /// every compilation in the process, so nothing writes through the view:
    /// its type store is sealed, it has no imports or node scratch, and the
    /// baked module is already prepared for checked-artifact use, so nothing
    /// inserts into its identifier or string-literal tables.
    pub fn viewStatic(
        self: *const Serialized,
        backing: []align(collections.CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) const u8,
        gpa: std.mem.Allocator,
        source: []const u8,
        module_basename: []const u8,
    ) std.mem.Allocator.Error!Self {
        std.debug.assert(@intFromPtr(self) == @intFromPtr(backing.ptr));
        if (base.checks_cache_contents and
            (self.imports.imports.len != 0 or self.imports.import_idents.len != 0 or self.imports.resolved_modules.len != 0))
        {
            base.invariant("the embedded Builtin module records imports", .{});
        }
        // The view's lists hold mutable item pointers, so this is where the
        // bytes' constness is dropped. Nothing writes through a static view;
        // an optimized native build keeps the bytes in read-only data, where a
        // write faults.
        const base_addr = @intFromPtr(@constCast(backing.ptr));
        return self.deserializeInPlace(base_addr, gpa, source, module_basename, .sealed);
    }

    /// The environment serialized at `base_addr`, relocated in place: every
    /// list borrows the serialized bytes, reading and writing them where they
    /// lie, and copies itself into memory owned by `gpa` the first time it
    /// grows. Nothing is copied up front, and `deinit` frees only those copies,
    /// so the bytes must outlive the environment (a cache entry is handed to it
    /// as `loaded_entry`).
    ///
    /// A checked module's types are solved, so `.sealed` loads them read-only.
    /// A canonicalized module is still to be checked, so `.writable` loads its
    /// types for solving and gives its node store scratch buffers.
    pub fn deserializeInPlace(
        self: *const Serialized,
        base_addr: usize,
        gpa: std.mem.Allocator,
        source: []const u8,
        module_basename: []const u8,
        access: types_mod.LoadedAccess,
    ) std.mem.Allocator.Error!Self {
        var env = Self{
            .gpa = gpa,
            .common = self.common.deserializeInto(base_addr, source),
            .types = self.types.deserializeInto(base_addr, gpa, access),
            .module_kind = self.module_kind.decode(),
            .module_role = self.module_role,
            .expect_diagrams = self.expect_diagrams,
            .derived_needs_recording = self.derived_needs_recording,
            .all_defs = self.all_defs,
            .global_value_defs = self.global_value_defs,
            .top_level_value_defs = self.top_level_value_defs,
            .value_binding_defs = self.value_binding_defs,
            .hosted_defs = self.hosted_defs,
            .bodyless_local_defs = self.bodyless_local_defs.deserializeInto(base_addr),
            .diagnostic_hosted_returns = self.diagnostic_hosted_returns.deserializeInto(base_addr),
            .all_statements = self.all_statements,
            .type_decls = self.type_decls,
            .forward_type_decls = self.forward_type_decls,
            .exports = self.exports,
            .requires_types = self.requires_types.deserializeInto(base_addr),
            .for_clause_aliases = self.for_clause_aliases.deserializeInto(base_addr),
            .provides_entries = self.provides_entries.deserializeInto(base_addr),
            .hosted_entries = self.hosted_entries.deserializeInto(base_addr),
            .builtin_statements = self.builtin_statements,
            .external_decls = self.external_decls.deserializeInto(base_addr),
            .imports = self.imports.deserializeInto(base_addr),
            .file_dependencies = self.file_dependencies.deserializeInto(base_addr),
            .deferred_import_refs = self.deferred_import_refs.deserializeInto(base_addr),
            .import_identities = self.import_identities.deserializeInto(base_addr),
            .module_name = module_basename,
            .display_module_name_idx = @bitCast(self.display_module_name_idx_reserved),
            .qualified_module_name = "",
            .module_identities = self.module_identities.deserialize(base_addr),
            .module_identity_displays = self.module_identity_displays.deserializeInto(base_addr),
            .self_module_identity = @fromBackingInt(@intCast(self.self_module_identity_reserved)),
            .content_identity = self.contentIdentity(base_addr),
            .source_digest = .{ .bytes = self.source_digest },
            .diagnostics = self.diagnostics,
            .store = self.store.deserializeInto(base_addr, gpa),
            .top_level_demand_dependencies = self.top_level_demand_dependencies.deserializeInto(base_addr),
            .top_level_demand_dependencies_ready = self.top_level_demand_dependencies_ready,
            .invoking_defs = self.invoking_defs.deserializeInto(base_addr),
            .callable_checking_facts = self.callable_checking_facts.deserializeInto(base_addr),
            .top_level_def_owners = self.top_level_def_owners.deserializeInto(base_addr),
            .checking_dependency = try self.checking_dependency.deserializeInto(base_addr, gpa, access),
            .runtime_prepared = self.runtime_prepared,
            .idents = self.idents,
            .import_mapping = types_mod.import_mapping.ImportMapping.init(gpa),
            .method_idents = self.method_idents.deserializeInto(base_addr),
            .method_defs = self.method_defs.deserializeInto(base_addr),
            .provided_low_level_defs = self.provided_low_level_defs.deserializeInto(base_addr),
            .for_loop_dispatch_plans = self.for_loop_dispatch_plans.deserializeInto(base_addr),
            .numeral_digit_bytes = self.numeral_digit_bytes.deserializeInto(base_addr),
            .numeral_literals = self.numeral_literals.deserializeInto(base_addr),
            .numeral_nodes = self.numeral_nodes.deserializeInto(base_addr),
            .numeric_suffix_targets = self.numeric_suffix_targets.deserializeInto(base_addr),
            .expect_captures = self.expect_captures.deserializeInto(base_addr),
            .scheme_uses = self.scheme_uses.deserializeInto(base_addr),
            .scheme_use_pairs = self.scheme_use_pairs.deserializeInto(base_addr),
            .dispatch_relation_merges = self.dispatch_relation_merges.deserializeInto(base_addr),
            .binding_schemes = self.binding_schemes.deserializeInto(base_addr),
            .row_coerced_results = self.row_coerced_results.deserializeInto(base_addr),
            .erroneous_nodes = self.erroneous_nodes.deserializeInto(base_addr),
            .selected_hoisted_roots = self.selected_hoisted_roots.deserializeInto(base_addr),
            .promoted_local_procedures = self.promoted_local_procedures.deserializeInto(base_addr),
            .platform_requirement_solutions = self.platform_requirement_solutions.deserializeInto(base_addr),
            .platform_requirement_identity_vars = self.platform_requirement_identity_vars.deserializeInto(base_addr),
            .exhaustiveness_obligations = self.exhaustiveness_obligations.deserializeInto(base_addr),
            .binding_scheme_codec_requirements = self.binding_scheme_codec_requirements.deserializeInto(base_addr),
            .generated_codec_derivations = self.generated_codec_derivations.deserializeInto(base_addr),
            .generated_codec_calls = self.generated_codec_calls.deserializeInto(base_addr),
            .generated_codec_renamings = self.generated_codec_renamings.deserializeInto(base_addr),
            .generated_codec_recurrences = self.generated_codec_recurrences.deserializeInto(base_addr),
            .structural_components = self.structural_components.deserializeInto(base_addr),
            .rejected_static_dispatches = self.rejected_static_dispatches.deserializeInto(base_addr),
            .record_omitted_defaults = self.record_omitted_defaults.deserializeInto(base_addr),
            .inspect_override_instances = self.inspect_override_instances.deserializeInto(base_addr),
            .derived_method_needs = self.derived_method_needs.deserializeInto(base_addr),
            .derived_method_needs_items = self.derived_method_needs_items.deserializeInto(base_addr),
        };
        errdefer env.checking_dependency.deinit(gpa);
        if (access == .writable) try env.store.ensureScratch();

        env.debugAssertModuleBasename();
        return env;
    }
};

/// Assert that the runtime-only module basename agrees with its serialized
/// identifier. The basename is supplied by the cache consumer because its
/// slice is not relocatable; it must never be replaced with a logical path.
fn debugAssertModuleBasename(self: *const Self) void {
    if (comptime builtin.mode == .debug) {
        std.debug.assert(!self.display_module_name_idx.isNone());
        std.debug.assert(std.mem.eql(
            u8,
            self.module_name,
            self.getIdent(self.display_module_name_idx),
        ));
    }
}

/// Convert a type into a node index
pub fn nodeIdxFrom(idx: anytype) Node.Idx {
    return @fromBackingInt(@intCast(@backingInt(idx)));
}

/// Convert a type into a type var
pub fn varFrom(idx: anytype) TypeVar {
    return @fromBackingInt(@intCast(@backingInt(idx)));
}

/// Record the checked iterator dispatch functions for a semantic `for` loop.
pub fn recordForLoopDispatchPlan(
    self: *Self,
    node_idx: Node.Idx,
    pattern_idx: Node.Idx,
    iterable_idx: Node.Idx,
    iterator_var: TypeVar,
    step_var: TypeVar,
    iter_fn_var: TypeVar,
    next_fn_var: TypeVar,
    iter_method: Ident.Idx,
    next_method: Ident.Idx,
    step_topology: IteratorStepTopology,
) std.mem.Allocator.Error!void {
    const raw_node: u32 = @backingInt(node_idx);
    const raw_pattern: u32 = @backingInt(pattern_idx);
    const raw_iterable: u32 = @backingInt(iterable_idx);
    for (self.for_loop_dispatch_plans.items()) |*plan| {
        if (plan.node_idx != raw_node) continue;
        plan.* = .{
            .node_idx = raw_node,
            .pattern_idx = raw_pattern,
            .iterable_idx = raw_iterable,
            .iterator_var = @backingInt(iterator_var),
            .step_var = @backingInt(step_var),
            .iter_fn_var = @backingInt(iter_fn_var),
            .next_fn_var = @backingInt(next_fn_var),
            .iter_method_ident = @bitCast(iter_method),
            .next_method_ident = @bitCast(next_method),
            .step_topology = step_topology,
        };
        return;
    }
    _ = try self.for_loop_dispatch_plans.append(self.gpa, .{
        .node_idx = raw_node,
        .pattern_idx = raw_pattern,
        .iterable_idx = raw_iterable,
        .iterator_var = @backingInt(iterator_var),
        .step_var = @backingInt(step_var),
        .iter_fn_var = @backingInt(iter_fn_var),
        .next_fn_var = @backingInt(next_fn_var),
        .iter_method_ident = @bitCast(iter_method),
        .next_method_ident = @bitCast(next_method),
        .step_topology = step_topology,
    });
}

/// Record exact base-256 digits for a numeric source node.
///
/// Canonicalization records each literal right after allocating its node, so
/// records arrive in increasing node order; `numeral_nodes` finds a node's
/// row in constant time.
pub fn recordNumeralLiteral(
    self: *Self,
    node_idx: Node.Idx,
    before: []const u8,
    after: []const u8,
    after_decimal_digit_count: u64,
    is_negative: bool,
    is_fractional: bool,
    had_decimal_point: bool,
    is_materialized: bool,
) std.mem.Allocator.Error!void {
    const raw_node: u32 = @backingInt(node_idx);
    const digits_start: u32 = @intCast(self.numeral_digit_bytes.len());
    const row_index: u32 = @intCast(self.numeral_literals.len());
    _ = try self.numeral_digit_bytes.appendSlice(self.gpa, before);
    _ = try self.numeral_digit_bytes.appendSlice(self.gpa, after);

    const literal = NumeralLiteral{
        .digits_start = digits_start,
        .before_len = @intCast(before.len),
        .after_len = @intCast(after.len),
        .after_decimal_digit_count = after_decimal_digit_count,
        .flags = (if (is_negative) NumeralLiteral.negative_flag else 0) |
            (if (is_fractional) NumeralLiteral.fractional_flag else 0) |
            (if (had_decimal_point) NumeralLiteral.decimal_point_flag else 0) |
            (if (is_materialized) NumeralLiteral.materialized_flag else 0),
    };
    _ = try self.numeral_literals.append(self.gpa, literal);
    self.numeral_nodes.append(self.gpa, raw_node, row_index) catch |err| {
        _ = self.numeral_literals.pop();
        return err;
    };
}

/// Return exact base-256 digits for a numeric source node.
pub fn numeralLiteralForNode(self: *const Self, node_idx: Node.Idx) ?NumeralLiteral {
    const row = self.numeral_nodes.row(@backingInt(node_idx)) orelse return null;
    return self.numeral_literals.items()[row];
}

/// First index whose `node_idx` is >= `raw_node` in a node-sorted table.
fn sortedNodeSlot(comptime T: type, entries: []const T, raw_node: u32) usize {
    var low: usize = 0;
    var high: usize = entries.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        if (entries[mid].node_idx < raw_node) {
            low = mid + 1;
        } else {
            high = mid;
        }
    }
    return low;
}

/// First index whose `node_idx` is greater than `raw_node` in a node-sorted
/// table. This is the end of the contiguous run returned for multi-entry
/// source-node metadata.
fn sortedNodeEndSlot(comptime T: type, entries: []const T, raw_node: u32) usize {
    var low: usize = 0;
    var high: usize = entries.len;
    while (low < high) {
        const mid = low + (high - low) / 2;
        if (entries[mid].node_idx <= raw_node) {
            low = mid + 1;
        } else {
            high = mid;
        }
    }
    return low;
}

/// Insert or replace `entry` in a node-sorted SafeList. Appends are O(1) when
/// entries arrive in increasing node order (the common case—recording
/// follows node allocation); out-of-order inserts shift the tail.
fn upsertSortedByNode(comptime T: type, list: *collections.SafeList(T), gpa: std.mem.Allocator, entry: T) std.mem.Allocator.Error!void {
    const entries = list.items();
    if (entries.len == 0 or entries[entries.len - 1].node_idx < entry.node_idx) {
        _ = try list.append(gpa, entry);
        return;
    }
    const slot = sortedNodeSlot(T, entries, entry.node_idx);
    if (slot < entries.len and entries[slot].node_idx == entry.node_idx) {
        entries[slot] = entry;
        return;
    }
    _ = try list.append(gpa, entry);
    const grown = list.items();
    std.mem.copyBackwards(T, grown[slot + 1 ..], grown[slot .. grown.len - 1]);
    grown[slot] = entry;
}

/// Binary-search a node-sorted table for `raw_node`.
fn findSortedByNode(comptime T: type, entries: []const T, raw_node: u32) ?T {
    const slot = sortedNodeSlot(T, entries, raw_node);
    if (slot < entries.len and entries[slot].node_idx == raw_node) return entries[slot];
    return null;
}

/// Record one capture of a diagrammed top-level `expect`. Canonicalization
/// creates the nodes these describe in increasing order.
pub fn recordExpectCapture(self: *Self, capture: ExpectCapture) std.mem.Allocator.Error!void {
    if (builtin.mode == .debug) {
        const recorded = self.expect_captures.items();
        if (recorded.len != 0) std.debug.assert(recorded[recorded.len - 1].node_idx < capture.node_idx);
    }
    _ = try self.expect_captures.append(self.gpa, capture);
}

/// Whether block `expr_idx` binds one captured value of a diagrammed
/// `expect`: its first statement binds the source expression the block
/// stands for.
pub fn blockIsExpectValueCapture(self: *const Self, expr_idx: CIR.Expr.Idx) bool {
    const captures = self.expect_captures.items();
    if (captures.len == 0) return false;
    const capture = findSortedByNode(ExpectCapture, captures, @backingInt(nodeIdxFrom(expr_idx))) orelse return false;
    return capture.kindOf() == .value;
}

/// When statement `stmt_idx` declares a capture slot of a diagrammed
/// `expect`, the `{}` expression inside the slot's initial value.
pub fn expectSlotDeclUnit(self: *const Self, stmt_idx: CIR.Statement.Idx) ?CIR.Expr.Idx {
    const captures = self.expect_captures.items();
    if (captures.len == 0) return null;
    const capture = findSortedByNode(ExpectCapture, captures, @backingInt(nodeIdxFrom(stmt_idx))) orelse return null;
    if (capture.kindOf() != .slot_decl) return null;
    return @fromBackingInt(capture.slot);
}

/// The capture records of top-level `expect` statement `stmt_idx`, in node
/// order. Empty when the expect is not diagrammed.
pub fn expectCapturesOf(self: *const Self, stmt_idx: CIR.Statement.Idx) []const ExpectCapture {
    const captures = self.expect_captures.items();
    const raw_stmt = @backingInt(stmt_idx);
    var start: usize = 0;
    while (start < captures.len and captures[start].expect_stmt != raw_stmt) start += 1;
    var end = start;
    while (end < captures.len and captures[end].expect_stmt == raw_stmt) end += 1;
    return captures[start..end];
}

/// Record that `node_idx` names a rank-1 polymorphic value scheme. This is
/// checker-produced binding metadata, not a property reconstructed from the
/// solved type graph.
pub fn recordBindingScheme(self: *Self, node_idx: Node.Idx) std.mem.Allocator.Error!void {
    try upsertSortedByNode(
        BindingScheme,
        &self.binding_schemes,
        self.gpa,
        .{ .node_idx = @backingInt(node_idx) },
    );
}

/// Whether checking classified `node_idx` as a rank-1 polymorphic value
/// scheme. Imported value resolution uses this exact producer-authored bit to
/// preserve the classification on its local type-graph copy.
pub fn nodeIsBindingScheme(self: *const Self, node_idx: Node.Idx) bool {
    return findSortedByNode(
        BindingScheme,
        self.binding_schemes.items(),
        @backingInt(node_idx),
    ) != null;
}

/// Record that the value expression at `node_idx` flows into its function's
/// result as a widening copy `wide_var` of its own type (`RowCoercedResult`).
/// Checker-produced use metadata.
pub fn recordRowCoercedResult(self: *Self, node_idx: Node.Idx, wide_var: types_mod.Var) std.mem.Allocator.Error!void {
    try upsertSortedByNode(
        RowCoercedResult,
        &self.row_coerced_results,
        self.gpa,
        .{ .node_idx = @backingInt(node_idx), .wide_var = @backingInt(wide_var) },
    );
}

/// Drop the row-coerced result record for the expression at `node_idx`: its
/// widening copy gained nothing, so the expression is read at its own type.
pub fn removeRowCoercedResult(self: *Self, node_idx: Node.Idx) void {
    const entries = self.row_coerced_results.items();
    const slot = sortedNodeSlot(RowCoercedResult, entries, @backingInt(node_idx));
    if (slot >= entries.len or entries[slot].node_idx != @backingInt(node_idx)) return;
    _ = self.row_coerced_results.orderedRemove(slot);
}

/// The widening copy the expression at `node_idx` flows into its function's
/// result as, if checking recorded one (`RowCoercedResult`).
pub fn rowCoercedResultWideVar(self: *const Self, node_idx: Node.Idx) ?types_mod.Var {
    const entry = findSortedByNode(
        RowCoercedResult,
        self.row_coerced_results.items(),
        @backingInt(node_idx),
    ) orelse return null;
    return @fromBackingInt(entry.wide_var);
}

/// The identity variables of a platform requirement solution, in canonical
/// identity-slot order.
pub fn platformRequirementIdentityVars(self: *const Self, solution: PlatformRequirementSolution) []const types_mod.Var {
    return self.platform_requirement_identity_vars.items()[solution.identities_start..][0..solution.identities_len];
}

/// Record the nodes whose own checked state is erroneous, in increasing node
/// order (`erroneous_nodes`).
pub fn recordErroneousNodes(self: *Self, nodes: []const u32) std.mem.Allocator.Error!void {
    self.erroneous_nodes.clearRetainingCapacity();
    try self.erroneous_nodes.ensureTotalCapacity(self.gpa, nodes.len);
    for (nodes, 0..) |node, index| {
        std.debug.assert(index == 0 or nodes[index - 1] < node);
        _ = self.erroneous_nodes.appendAssumeCapacity(.{ .node_idx = node });
    }
}

/// Whether checking recorded the node at `node_idx` as erroneous in its own
/// right (`erroneous_nodes`).
pub fn nodeIsErroneous(self: *const Self, node_idx: Node.Idx) bool {
    return findSortedByNode(ErroneousNode, self.erroneous_nodes.items(), @backingInt(node_idx)) != null;
}

/// Hand every type variable and type-store constraint index checking
/// recorded in this module's side tables and CIR to `visitor`, as sealing
/// the module's type store needs them (`types.Store.canonicalizeAndSeal`).
/// Every table that names a variable of the store is visited here, and
/// nothing else is: a new such table must be added.
pub fn visitSealHolders(self: *Self, visitor: anytype) void {
    for (self.for_loop_dispatch_plans.items()) |*plan| {
        inline for (.{ "iterator_var", "step_var", "iter_fn_var", "next_fn_var" }) |name| visitor.rawVar(&@field(plan, name));
        visitor.rawVar(&plan.step_topology.one_payload_var);
        visitor.rawVar(&plan.step_topology.skip_payload_var);
    }
    for (self.scheme_uses.items()) |*use| {
        visitor.rawVar(&use.scheme_root);
        switch (@as(SchemeUseRecord.Slot, @fromBackingInt(use.slot_kind))) {
            .nested_function_use, .dispatch_target, .recursive_dispatch_target, .platform_requirement, .where_method_use => visitor.rawVar(&use.slot_data),
            .value_use, .shared_value_use, .recursive_reference => {},
        }
    }
    for (self.scheme_use_pairs.items()) |*pair| {
        visitor.rawVar(&pair.old_var);
        visitor.rawVar(&pair.fresh_var);
    }
    for (self.dispatch_relation_merges.items()) |*merge| {
        visitor.rawVar(&merge.dropped_fn_var);
        visitor.rawVar(&merge.retained_fn_var);
    }
    for (self.generated_codec_derivations.items()) |*derivation| {
        inline for (.{
            "template_constraint_fn_var", "source_constraint_fn_var", "source_runtime_fn_var", "source_shape_var",
            "source_body_shape_var",      "source_encoding_var",      "source_state_var",      "source_error_var",
            "constraint_fn_var",          "runtime_fn_var",           "shape_var",             "body_shape_var",
            "encoding_var",               "state_var",                "error_var",
        }) |name| visitor.rawVar(&@field(derivation, name));
    }
    for (self.generated_codec_calls.items()) |*call| {
        visitor.rawVar(&call.dispatcher_var);
        visitor.rawVar(&call.callable_var);
        visitor.rawVar(&call.evidence_var);
        visitor.optionalRawVar(&call.subject_var);
    }
    for (self.generated_codec_renamings.items()) |*renaming| {
        visitor.rawVar(&renaming.source_var);
        visitor.rawVar(&renaming.copy_var);
    }
    for (self.generated_codec_recurrences.items()) |*recurrence| {
        visitor.rawVar(&recurrence.constraint_fn_var);
        visitor.rawVar(&recurrence.derivation_source_fn_var);
    }
    for (self.structural_components.items()) |*component| {
        visitor.rawVar(&component.parent_fn_var);
        visitor.rawVar(&component.child_fn_var);
    }
    for (self.rejected_static_dispatches.items()) |*rejected| visitor.rawVar(&rejected.constraint_fn_var);
    for (self.inspect_override_instances.items()) |*instance| visitor.rawVar(&instance.callable_var);
    for (self.derived_method_needs.items()) |*needs| visitor.rawVar(&needs.root_var);
    for (self.row_coerced_results.items()) |*result| visitor.rawVar(&result.wide_var);
    for (self.platform_requirement_solutions.items()) |*solution| visitor.typeVar(&solution.solved_var);
    for (self.platform_requirement_identity_vars.items()) |*var_| visitor.typeVar(var_);
    for (self.binding_scheme_codec_requirements.items()) |*requirement| {
        // A synthetic pristine imported scheme names its variable in place
        // of a node; a node is below every variable sealing renumbers.
        visitor.rawVar(&requirement.node_idx);
        visitor.rawVar(&requirement.scheme_root);
        visitor.rawVar(&requirement.receiver_var);
        visitor.constraintIndex(&requirement.constraint_index);
    }
    self.store.visitSealHolders(visitor);
}

/// Record one exact generated-codec relation owned by a source binding scheme.
/// Duplicate aliases are harmless but duplicate relations for the same alias
/// would create redundant imported work, so exact entries are coalesced here.
pub fn recordBindingSchemeCodecRequirement(
    self: *Self,
    node_idx: Node.Idx,
    scheme_root: TypeVar,
    receiver_var: TypeVar,
    constraint_index: u32,
    requires_instantiation: bool,
    is_synthetic: bool,
    validation_only: bool,
) std.mem.Allocator.Error!void {
    const entry = BindingSchemeCodecRequirement{
        .node_idx = @backingInt(node_idx),
        .scheme_root = @backingInt(scheme_root),
        .receiver_var = @backingInt(receiver_var),
        .constraint_index = constraint_index,
        .requires_instantiation = @intFromBool(requires_instantiation),
        .is_synthetic = @intFromBool(is_synthetic),
        .validation_only = @intFromBool(validation_only),
    };
    const entries = self.binding_scheme_codec_requirements.items();
    const start = sortedNodeSlot(BindingSchemeCodecRequirement, entries, entry.node_idx);
    const end = sortedNodeEndSlot(BindingSchemeCodecRequirement, entries, entry.node_idx);
    for (entries[start..end]) |existing| {
        if (existing.scheme_root == entry.scheme_root and
            existing.receiver_var == entry.receiver_var and
            existing.constraint_index == entry.constraint_index)
        {
            std.debug.assert(existing.requires_instantiation == entry.requires_instantiation and existing.is_synthetic == entry.is_synthetic and existing.validation_only == entry.validation_only);
            return;
        }
    }

    if (end == entries.len) {
        _ = try self.binding_scheme_codec_requirements.append(self.gpa, entry);
        return;
    }
    _ = try self.binding_scheme_codec_requirements.append(self.gpa, entry);
    const grown = self.binding_scheme_codec_requirements.items();
    std.mem.copyBackwards(
        BindingSchemeCodecRequirement,
        grown[end + 1 ..],
        grown[end .. grown.len - 1],
    );
    grown[end] = entry;
}

/// Return all generated-codec relations belonging to `node_idx`. The borrowed
/// slice is allocation-free and remains valid until the table is mutated.
pub fn bindingSchemeCodecRequirementsForNode(
    self: *const Self,
    node_idx: Node.Idx,
) []const BindingSchemeCodecRequirement {
    const entries = self.binding_scheme_codec_requirements.items();
    const raw_node = @backingInt(node_idx);
    const start = sortedNodeSlot(BindingSchemeCodecRequirement, entries, raw_node);
    const end = sortedNodeEndSlot(BindingSchemeCodecRequirement, entries, raw_node);
    return entries[start..end];
}

/// Return the digits before the decimal point for a recorded numeral.
pub fn numeralDigitsBefore(self: *const Self, literal: NumeralLiteral) []const u8 {
    return self.numeral_digit_bytes.items()[literal.digits_start..][0..literal.before_len];
}

/// Return the digits after the decimal point for a recorded numeral.
pub fn numeralDigitsAfter(self: *const Self, literal: NumeralLiteral) []const u8 {
    const start = literal.digits_start + literal.before_len;
    return self.numeral_digit_bytes.items()[start..][0..literal.after_len];
}

/// The exact-digit view of a recorded numeral—the input every literal fit
/// and bit computation consumes (src/types/numeral.zig). Borrowed from this
/// env's digit pool.
pub fn exactNumeral(self: *const Self, literal: NumeralLiteral) types_mod.numeral.Exact {
    return .{
        .before = self.numeralDigitsBefore(literal),
        .after = self.numeralDigitsAfter(literal),
        // Saturating: a materialized literal's scale is bounded by the digit
        // recording limit (~158k), far below u32. Only unmaterialized
        // literals (whose digit buffers are empty and whose fit set is
        // forced empty) can carry a u64-sized count.
        .scale = std.math.lossyCast(u32, literal.after_decimal_digit_count),
        .is_negative = literal.isNegative(),
        .is_fractional = literal.after_decimal_digit_count != 0 or literal.hadDecimalPoint(),
    };
}

/// Record the checked `from_numeral` function for a numeric expression.
pub fn recordNumeralDispatchPlan(
    self: *Self,
    node_idx: Node.Idx,
    target_var: TypeVar,
    fn_var: TypeVar,
    pattern_failure_owner: ?CIR.Node.Idx,
) std.mem.Allocator.Error!void {
    try self.store.recordLiteralDispatchPlan(
        node_idx,
        .numeral,
        target_var,
        fn_var,
        if (pattern_failure_owner) |expr_idx| @backingInt(expr_idx) else null,
    );
}

/// Return the checked `from_numeral` function for a numeric expression.
pub fn numeralDispatchPlanForNode(self: *const Self, node_idx: Node.Idx) ?NodeStore.LiteralDispatchPlan {
    const plan = self.store.literalDispatchPlanForNode(node_idx) orelse return null;
    return if (plan.dispatchKind() == .numeral) plan else null;
}

/// Commit checking's exact resolution for a live numeral or quote literal.
pub fn finalizeLiteralDispatchResolution(
    self: *Self,
    node_idx: Node.Idx,
    resolution: NodeStore.LiteralDispatchPlan.Resolution,
) void {
    self.store.finalizeLiteralDispatchResolution(node_idx, resolution);
}

/// Record the checked `from_quote` function for a string literal node.
pub fn recordQuoteDispatchPlan(
    self: *Self,
    node_idx: Node.Idx,
    target_var: TypeVar,
    fn_var: TypeVar,
    pattern_failure_owner: ?CIR.Node.Idx,
) std.mem.Allocator.Error!void {
    try self.store.recordLiteralDispatchPlan(
        node_idx,
        .quote,
        target_var,
        fn_var,
        if (pattern_failure_owner) |expr_idx| @backingInt(expr_idx) else null,
    );
}

/// Record a constrained-scheme use for static-dispatch evidence.
/// `slot_data` is the raw fn `Var` of the discharged constraint for
/// `dispatch_target` slots, the body constraint callable for
/// `where_method_use`, and 0 for value and nested-function use slots.
pub fn recordSchemeUse(
    self: *Self,
    node_idx: u32,
    slot: SchemeUseRecord.Slot,
    slot_data: u32,
    scheme_root: TypeVar,
    pairs: []const SchemeUsePair,
) std.mem.Allocator.Error!void {
    const pairs_start: u32 = @intCast(self.scheme_use_pairs.items().len);
    for (pairs) |pair| {
        _ = try self.scheme_use_pairs.append(self.gpa, pair);
    }
    _ = try self.scheme_uses.append(self.gpa, .{
        .node_idx = node_idx,
        .slot_kind = @backingInt(slot),
        .slot_data = slot_data,
        .scheme_root = @backingInt(scheme_root),
        .pairs_start = pairs_start,
        .pairs_len = @intCast(pairs.len),
    });
}

/// The substitution of the scheme use at `record_index`.
pub fn schemeUsePairs(self: *const Self, record_index: u32) []const SchemeUsePair {
    const record = self.scheme_uses.items()[record_index];
    return self.scheme_use_pairs.items()[record.pairs_start..][0..record.pairs_len];
}

/// Give the scheme use at `record_index` the substitution `pairs`.
pub fn replaceSchemeUsePairs(self: *Self, record_index: u32, pairs: []const SchemeUsePair) std.mem.Allocator.Error!void {
    const pairs_start: u32 = @intCast(self.scheme_use_pairs.items().len);
    for (pairs) |pair| {
        _ = try self.scheme_use_pairs.append(self.gpa, pair);
    }
    const record = &self.scheme_uses.items()[record_index];
    record.pairs_start = pairs_start;
    record.pairs_len = @intCast(pairs.len);
}

/// Record one successfully checked generated codec derivation and its exact
/// internal method callables.
pub fn recordGeneratedCodecDerivation(
    self: *Self,
    kind: GeneratedCodecDerivation.Kind,
    template_constraint_fn_var: TypeVar,
    source_constraint_fn_var: TypeVar,
    source_runtime_fn_var: TypeVar,
    source_shape_var: TypeVar,
    source_body_shape_var: TypeVar,
    source_encoding_var: TypeVar,
    source_state_var: TypeVar,
    source_error_var: TypeVar,
    constraint_fn_var: TypeVar,
    runtime_fn_var: TypeVar,
    shape_var: TypeVar,
    body_shape_var: TypeVar,
    encoding_var: TypeVar,
    state_var: TypeVar,
    error_var: TypeVar,
    calls: []const GeneratedCodecCall,
    renamings: []const GeneratedCodecRenaming,
) std.mem.Allocator.Error!void {
    var existing_index: ?usize = null;
    for (self.generated_codec_derivations.items(), 0..) |existing, index| {
        if (existing.kind == @backingInt(kind) and
            existing.source_constraint_fn_var == @backingInt(source_constraint_fn_var))
        {
            existing_index = index;
            break;
        }
    }
    if (existing_index) |index| {
        const existing = self.generated_codec_derivations.items()[index];
        if (existing.calls_start + existing.calls_len == self.generated_codec_calls.items().len) {
            self.generated_codec_calls.shrinkRetainingCapacity(existing.calls_start);
        }
        if (existing.renamings_start + existing.renamings_len == self.generated_codec_renamings.items().len) {
            self.generated_codec_renamings.shrinkRetainingCapacity(existing.renamings_start);
        }
    }

    const calls_start: u32 = @intCast(self.generated_codec_calls.items().len);
    _ = try self.generated_codec_calls.appendSlice(self.gpa, calls);
    const renamings_start: u32 = @intCast(self.generated_codec_renamings.items().len);
    _ = try self.generated_codec_renamings.appendSlice(self.gpa, renamings);
    const derivation = GeneratedCodecDerivation{
        .kind = @backingInt(kind),
        .template_constraint_fn_var = @backingInt(template_constraint_fn_var),
        .source_constraint_fn_var = @backingInt(source_constraint_fn_var),
        .source_runtime_fn_var = @backingInt(source_runtime_fn_var),
        .source_shape_var = @backingInt(source_shape_var),
        .source_body_shape_var = @backingInt(source_body_shape_var),
        .source_encoding_var = @backingInt(source_encoding_var),
        .source_state_var = @backingInt(source_state_var),
        .source_error_var = @backingInt(source_error_var),
        .constraint_fn_var = @backingInt(constraint_fn_var),
        .runtime_fn_var = @backingInt(runtime_fn_var),
        .shape_var = @backingInt(shape_var),
        .body_shape_var = @backingInt(body_shape_var),
        .encoding_var = @backingInt(encoding_var),
        .state_var = @backingInt(state_var),
        .error_var = @backingInt(error_var),
        .calls_start = calls_start,
        .calls_len = @intCast(calls.len),
        .renamings_start = renamings_start,
        .renamings_len = @intCast(renamings.len),
    };
    if (existing_index) |index| {
        self.generated_codec_derivations.items()[index] = derivation;
        return;
    }
    _ = try self.generated_codec_derivations.append(self.gpa, derivation);
}

/// Persist one generated codec relation that recurs a derivation.
pub fn recordGeneratedCodecRecurrence(
    self: *Self,
    constraint_fn_var: TypeVar,
    derivation_source_fn_var: TypeVar,
) std.mem.Allocator.Error!void {
    _ = try self.generated_codec_recurrences.append(self.gpa, .{
        .constraint_fn_var = @backingInt(constraint_fn_var),
        .derivation_source_fn_var = @backingInt(derivation_source_fn_var),
    });
}

/// Persist one checker-rejected static-dispatch obligation.
pub fn recordRejectedStaticDispatch(self: *Self, constraint_fn_var: TypeVar) std.mem.Allocator.Error!void {
    _ = try self.rejected_static_dispatches.append(self.gpa, .{
        .constraint_fn_var = @backingInt(constraint_fn_var),
    });
}

/// Checker-rejected static-dispatch obligations in production order.
pub fn rejectedStaticDispatches(self: *const Self) []const RejectedStaticDispatch {
    return self.rejected_static_dispatches.items();
}

/// Persist the use inspection makes of one `to_inspect` method.
pub fn recordInspectOverrideInstance(self: *Self, def_idx: CIR.Def.Idx, callable_var: TypeVar) std.mem.Allocator.Error!void {
    _ = try self.inspect_override_instances.append(self.gpa, .{
        .def_idx = @backingInt(def_idx),
        .callable_var = @backingInt(callable_var),
    });
}

/// The operand the comparison or hash with the callable `fn_var` compares or
/// hashes: its first argument.
pub fn comparedOperandVar(self: *const Self, fn_var: TypeVar) TypeVar {
    const func = self.types.resolveThroughAliases(fn_var).desc.content.unwrapFunc() orelse
        base.invariant("a comparison's relation was not a function", .{});
    return self.types.sliceVars(func.args)[0];
}

/// The component a derived comparison or hash compares or hashes in
/// `component`.
pub fn structuralComponentVar(self: *const Self, component: StructuralComponent) TypeVar {
    return self.comparedOperandVar(@fromBackingInt(@intCast(component.child_fn_var)));
}

/// The use inspection makes of the `to_inspect` method `def_idx`, or null
/// when its type has no instance whose result is `Str`.
pub fn inspectOverrideInstance(self: *const Self, def_idx: CIR.Def.Idx) ?TypeVar {
    for (self.inspect_override_instances.items()) |instance| {
        if (instance.def() == def_idx) return instance.callableVar();
    }
    return null;
}

/// Persist what one compiler-derived method needs. `needs` is empty when the
/// derivation is unavailable.
pub fn recordDerivedMethodNeeds(
    self: *Self,
    def_idx: CIR.Def.Idx,
    available: bool,
    root_var: TypeVar,
    parameters_len: u32,
    needs: []const DerivedMethodNeed,
) std.mem.Allocator.Error!void {
    std.debug.assert(available or (needs.len == 0 and parameters_len == 0));
    const range = try self.derived_method_needs_items.appendSlice(self.gpa, needs);
    _ = try self.derived_method_needs.append(self.gpa, .{
        .def_idx = @backingInt(def_idx),
        .available = @intFromBool(available),
        .root_var = @backingInt(root_var),
        .parameters_len = parameters_len,
        .needs_start = @backingInt(range.start),
        .needs_len = range.count,
    });
}

/// What the compiler-derived method `def_idx` needs, or null when it derives
/// for a type declared in a function body or the module records no needs.
pub fn derivedMethodNeeds(self: *const Self, def_idx: CIR.Def.Idx) ?DerivedMethodNeeds {
    for (self.derived_method_needs.items()) |needs| {
        if (needs.def() == def_idx) return needs;
    }
    return null;
}

/// The needs of `entry`, in the order of `root_var`'s arguments.
pub fn derivedMethodNeedItems(self: *const Self, entry: DerivedMethodNeeds) []const DerivedMethodNeed {
    return self.derived_method_needs_items.items()[entry.needs_start..][0..entry.needs_len];
}

/// Return the checked `from_quote` function for a string literal node.
pub fn quoteDispatchPlanForNode(self: *const Self, node_idx: Node.Idx) ?NodeStore.LiteralDispatchPlan {
    const plan = self.store.literalDispatchPlanForNode(node_idx) orelse return null;
    return if (plan.dispatchKind() == .quote) plan else null;
}

/// Record the scope-resolved type target for an explicit numeric suffix.
pub fn recordNumericSuffixTarget(
    self: *Self,
    node_idx: Node.Idx,
    target: NumericSuffixTarget.Target,
) std.mem.Allocator.Error!void {
    const raw_node: u32 = @backingInt(node_idx);
    const suffix_target = switch (target) {
        .builtin => |num_kind| NumericSuffixTarget{
            .node_idx = raw_node,
            .kind = @backingInt(NumericSuffixTarget.Kind.builtin),
            .data1 = @backingInt(num_kind),
            .data2 = 0,
        },
        .local => |stmt_idx| NumericSuffixTarget{
            .node_idx = raw_node,
            .kind = @backingInt(NumericSuffixTarget.Kind.local),
            .data1 = @backingInt(stmt_idx),
            .data2 = 0,
        },
        .external => |external| NumericSuffixTarget{
            .node_idx = raw_node,
            .kind = @backingInt(NumericSuffixTarget.Kind.external),
            .data1 = @backingInt(external.import_idx),
            .data2 = external.target_node_idx,
        },
        .external_identity => |external| NumericSuffixTarget{
            .node_idx = raw_node,
            .kind = @backingInt(NumericSuffixTarget.Kind.external_identity),
            .data1 = @backingInt(external.module_identity),
            .data2 = external.target_node_idx,
        },
        .pending => |ref| blk: {
            self.deferred_import_refs.items()[@backingInt(ref)].node_idx = raw_node;
            break :blk NumericSuffixTarget{
                .node_idx = raw_node,
                .kind = @backingInt(NumericSuffixTarget.Kind.pending),
                .data1 = @backingInt(ref),
                .data2 = 0,
            };
        },
        .invalid => NumericSuffixTarget{
            .node_idx = raw_node,
            .kind = @backingInt(NumericSuffixTarget.Kind.invalid),
            .data1 = 0,
            .data2 = 0,
        },
    };

    try upsertSortedByNode(NumericSuffixTarget, &self.numeric_suffix_targets, self.gpa, suffix_target);
}

/// Return the scope-resolved type target for an explicit numeric suffix.
pub fn numericSuffixTargetForNode(self: *const Self, node_idx: Node.Idx) ?NumericSuffixTarget {
    return findSortedByNode(NumericSuffixTarget, self.numeric_suffix_targets.items(), @backingInt(node_idx));
}

/// Adds an identifier to the list of exposed items by its identifier index.
pub fn addExposedById(self: *Self, ident_idx: Ident.Idx) Allocator.Error!void {
    return try self.common.exposed_items.addExposedById(self.gpa, @bitCast(ident_idx));
}

/// Associates a value definition node index with an exposed identifier.
pub fn setExposedValueNodeIndexById(self: *Self, ident_idx: Ident.Idx, node_idx: u32) Allocator.Error!void {
    return try self.common.setValueNodeIndexById(self.gpa, ident_idx, node_idx);
}

/// Associates a type declaration node index with an exposed identifier.
pub fn setExposedTypeNodeIndexById(self: *Self, ident_idx: Ident.Idx, node_idx: u32) Allocator.Error!void {
    return try self.common.setTypeNodeIndexById(self.gpa, ident_idx, node_idx);
}

/// Retrieves the value definition node index associated with an exposed identifier, if any.
pub fn getExposedValueNodeIndexById(self: *const Self, ident_idx: Ident.Idx) ?u32 {
    return self.common.getValueNodeIndexById(self.gpa, ident_idx);
}

/// Retrieves the type declaration node index associated with an exposed identifier, if any.
pub fn getExposedTypeNodeIndexById(self: *const Self, ident_idx: Ident.Idx) ?u32 {
    return self.common.getTypeNodeIndexById(self.gpa, ident_idx);
}

/// Retrieves the explicit exposure target associated with an exposed identifier, if any.
pub fn getExposedTargetById(self: *const Self, ident_idx: Ident.Idx) ?collections.ExposedItemTarget {
    return self.common.getExposedTargetById(self.gpa, ident_idx);
}

/// Get the exposed node index for a type given its statement index.
/// This is used for auto-imported builtin types where we have the statement index pre-computed.
/// For auto-imported types, the statement index IS the node/var index directly.
pub fn getExposedNodeIndexByStatementIdx(_: *const Self, stmt_idx: CIR.Statement.Idx) ?u32 {

    // For auto-imported builtin types (Bool, Try, etc.), the statement index
    // IS the node/var index. This is because type declarations get type variables
    // indexed by their statement index, not by their position in arrays.
    return @backingInt(stmt_idx);
}

/// Ensures that the exposed items are sorted by identifier index.
pub fn ensureExposedSorted(self: *Self, allocator: std.mem.Allocator) void {
    self.common.exposed_items.ensureSorted(allocator);
}

/// Assert that nodes and regions are in sync
pub inline fn debugAssertArraysInSync(self: *const Self) void {
    if (builtin.mode == .debug) {
        const cir_nodes = self.store.nodes.len();
        const region_nodes = self.store.regions.len();

        if (!(cir_nodes == region_nodes)) {
            base.invariant(
                "Arrays out of sync:\n  cir_nodes={}\n  region_nodes={}\n",
                .{ cir_nodes, region_nodes },
            );
        }
    }
}

/// Add a new expression to the node store.
pub const addDef = storeAdder("addDef");

/// Add a new type header to the node store.
pub const addTypeHeader = storeAdder("addTypeHeader");

/// Add a new statement to the node store.
pub const addStatement = storeAdder("addStatement");

/// Add a new pattern to the node store.
pub const addPattern = storeAdder("addPattern");

/// Add an expression, recording whether its subtree is literal-only
/// (`NodeStore.exprIsLiteralOnly`).
pub fn addExpr(self: *Self, expr: CIR.Expr, region: Region) std.mem.Allocator.Error!CIR.Expr.Idx {
    const idx = try storeAdder("addExpr")(self, expr, region);
    try self.store.recordLiteralOnly(idx, expr);
    return idx;
}

/// Reserve one contiguous field-access path plus its enclosing expression.
pub fn startFieldAccessPath(self: *Self, segment_count: u32) std.mem.Allocator.Error!NodeStore.FieldAccessPathBuilder {
    return self.store.startFieldAccessPath(segment_count);
}

/// Append one source-ordered field-access segment to a reserved path.
pub fn appendFieldAccessPathSegmentAssumeCapacity(
    self: *Self,
    builder: NodeStore.FieldAccessPathBuilder,
    segment: CIR.Expr.FieldAccessSegment,
    region: Region,
) CIR.Expr.FieldAccessSegment.Idx {
    const segment_idx = self.store.appendFieldAccessPathSegmentAssumeCapacity(builder, segment, region);
    self.debugAssertArraysInSync();
    return segment_idx;
}

/// Finish a fully populated field-access path.
pub fn finishFieldAccessPath(self: *Self, builder: NodeStore.FieldAccessPathBuilder) CIR.Expr.FieldAccessSegment.Span {
    const span = self.store.finishFieldAccessPath(builder);
    self.debugAssertArraysInSync();
    return span;
}

/// Roll back a field-access path whose construction did not finish.
pub fn rollbackFieldAccessPath(self: *Self, builder: NodeStore.FieldAccessPathBuilder) void {
    self.store.rollbackFieldAccessPath(builder);
    self.debugAssertArraysInSync();
}

/// Add a new capture to the node store.
pub const addCapture = storeAdder("addCapture");

/// Add a new record field to the node store.
pub const addRecordField = storeAdder("addRecordField");

/// Add a new unset record field (`name: _`) to the node store.
pub const addUnsetField = storeAdder("addUnsetField");

/// Add a new record destructuring to the node store.
pub const addRecordDestruct = storeAdder("addRecordDestruct");

/// Adds a new if branch to the store.
pub const addIfBranch = storeAdder("addIfBranch");

/// Add a new match branch to the node store.
pub const addMatchBranch = storeAdder("addMatchBranch");

/// Add a new where clause to the node store.
pub const addWhereClause = storeAdder("addWhereClause");

/// Add a new type annotation to the node store.
pub const addTypeAnno = storeAdder("addTypeAnno");

/// Add a new annotation to the node store.
pub const addAnnotation = storeAdder("addAnnotation");

/// Add a new record field to the node store.
pub const addAnnoRecordField = storeAdder("addAnnoRecordField");

/// Add a new exposed item to the node store.
pub const addExposedItem = storeAdder("addExposedItem");

/// The value type `NodeStore.<name>` stores.
fn StoreValue(comptime name: []const u8) type {
    return @typeInfo(@TypeOf(@field(NodeStore, name))).@"fn".param_types[1].?;
}

/// The index type `NodeStore.<name>` returns.
fn StoreIdx(comptime name: []const u8) type {
    const store_fn = @typeInfo(@TypeOf(@field(NodeStore, name))).@"fn";
    return @typeInfo(store_fn.return_type.?).error_union.payload;
}

/// `NodeStore.<name>(value, region)` forwarded through this env, asserting the
/// node and region arrays are in sync once the store has grown.
fn storeAdder(comptime name: []const u8) fn (*Self, StoreValue(name), Region) std.mem.Allocator.Error!StoreIdx(name) {
    return struct {
        fn add(self: *Self, value: StoreValue(name), region: Region) std.mem.Allocator.Error!StoreIdx(name) {
            const idx = try @field(NodeStore, name)(&self.store, value, region);
            // Index zero is the store's reserved node.
            std.debug.assert(@backingInt(idx) != 0);
            self.debugAssertArraysInSync();
            return idx;
        }
    }.add;
}

/// Add a diagnostic.
/// This function asserts that the nodes and regions are in sync.
pub fn addDiagnostic(self: *Self, reason: CIR.Diagnostic) std.mem.Allocator.Error!CIR.Diagnostic.Idx {
    const expr_idx = try self.store.addDiagnostic(reason);
    std.debug.assert(@backingInt(expr_idx) != 0);
    self.debugAssertArraysInSync();
    return expr_idx;
}

/// Creates a diagnostic that is a node's recovery reason without being one of
/// the module's reported diagnostics.
pub fn addUnreportedDiagnostic(self: *Self, reason: CIR.Diagnostic) std.mem.Allocator.Error!CIR.Diagnostic.Idx {
    const diag_idx = try self.store.addDiagnosticUnregistered(reason);
    self.debugAssertArraysInSync();
    return diag_idx;
}

/// Add a new malformed node to the node store.
pub const addMalformed = storeAdder("addMalformed");

/// Add a new match branch pattern to the node store.
pub const addMatchBranchPattern = storeAdder("addMatchBranchPattern");

/// Retrieves the text of an identifier by its index
pub fn getIdentText(self: *const Self, idx: Ident.Idx) []const u8 {
    return self.getIdent(idx);
}

/// The coordinator-assigned package-qualified module name (e.g.
/// `pf.Utils`), unique across the build's packages. Module identity
/// comparisons in diagnostics must use this rather than the bare module
/// name, which can collide between packages. Environments constructed
/// outside the coordinator (unit tests) have no qualified name; they are
/// single-module worlds, so the bare name is their qualified name.
pub fn qualifiedModuleName(self: *const Self) []const u8 {
    if (self.qualified_module_name.len == 0) return self.module_name;
    return self.qualified_module_name;
}

/// Helper function to generate the S-expression node for the entire module.
/// If a single expression is provided, only that expression is returned.
pub fn pushToSExprTree(self: *Self, maybe_expr_idx: ?CIR.Expr.Idx, tree: *SExprTree) std.mem.Allocator.Error!void {
    if (maybe_expr_idx) |expr_idx| {
        // Only output the given expression
        try self.store.getExpr(expr_idx).pushToSExprTree(self, tree, expr_idx);
    } else {
        const root_begin = try tree.beginNamedNode("can-ir");

        // Iterate over all the definitions in the file and convert each to an S-expression tree
        const defs_slice = self.store.sliceDefs(self.all_defs);
        const statements_slice = self.store.sliceStatements(self.all_statements);

        if (defs_slice.len == 0 and statements_slice.len == 0 and self.external_decls.len() == 0) {
            try tree.pushBoolPair("empty", true);
        }
        const attrs = tree.beginNode();

        for (defs_slice) |def_idx| {
            try self.store.getDef(def_idx).pushToSExprTree(self, tree);
        }

        for (statements_slice) |stmt_idx| {
            try self.store.getStatement(stmt_idx).pushToSExprTree(self, tree, stmt_idx);
        }

        for (0..@intCast(self.external_decls.len())) |i| {
            const external_decl = self.external_decls.get(@fromBackingInt(@intCast(i)));
            try external_decl.pushToSExprTree(self, tree);
        }

        try tree.endNode(root_begin, attrs);
    }
}

/// Begin an S-expression node named `name` that carries the region of node `idx`.
pub fn beginSExprNodeAt(self: *const Self, tree: *SExprTree, name: []const u8, idx: anytype) std.mem.Allocator.Error!SExprTree.NodeBegin {
    const begin = try tree.beginNamedNode(name);
    try self.appendRegionInfoToSExprTree(tree, idx);
    return begin;
}

/// Append the module an external nominal construction or pattern names. The
/// Builtin module is an implementation detail, printed as `(builtin)`.
pub fn pushNominalExternalModuleToSExprTree(
    self: *const Self,
    tree: *SExprTree,
    module: CIR.Expr.NominalExternalModule,
) std.mem.Allocator.Error!void {
    const module_name = switch (module) {
        .import => |import_idx| blk: {
            const module_idx_int = @backingInt(import_idx);
            std.debug.assert(module_idx_int < self.imports.imports.len());
            break :blk self.common.strings.get(self.imports.imports.items()[module_idx_int]);
        },
        .identity => |identity| self.moduleIdentityDisplayText(identity),
    };
    if (std.mem.eql(u8, module_name, "Builtin") or CIR.Import.isCompilerBuiltinImportName(module_name)) {
        const field_begin = try tree.beginNamedNode("builtin");
        try tree.endNodeWithoutChildren(field_begin);
    } else {
        try tree.pushStringPair("external-module", module_name);
    }
}

/// Append region information to an S-expression node for a given index.
pub fn appendRegionInfoToSExprTree(self: *const Self, tree: *SExprTree, idx: anytype) std.mem.Allocator.Error!void {
    const region = self.store.getNodeRegion(@fromBackingInt(@intCast(@backingInt(idx))));
    try self.appendRegionInfoToSExprTreeFromRegion(tree, region);
}

/// Append region information to an S-expression node from a specific region.
pub fn appendRegionInfoToSExprTreeFromRegion(self: *const Self, tree: *SExprTree, region: Region) std.mem.Allocator.Error!void {
    const info = self.getRegionInfo(region) catch RegionInfo{
        .start_line_idx = 0,
        .start_col_idx = 0,
        .end_line_idx = 0,
        .end_col_idx = 0,
    };
    try tree.pushBytesRange(
        region.start.offset,
        region.end.offset,
        info,
    );
}

/// Helper function to convert type information to an SExpr node
/// in S-expression format for snapshot testing. Implements the definition-focused
/// format showing final types for defs, expressions, and builtins.
pub fn pushTypesToSExprTree(self: *Self, maybe_expr_idx: ?CIR.Expr.Idx, tree: *SExprTree) (std.mem.Allocator.Error || error{WriteFailed})!void {
    if (maybe_expr_idx) |expr_idx| {
        try self.pushExprTypesToSExprTree(expr_idx, tree);
    } else {
        // Create a TypeWriter to format the type
        var type_writer = try self.initTypeWriter();
        defer type_writer.deinit();

        // Generate full type information for all definitions and expressions
        const root_begin = try tree.beginNamedNode("inferred-types");

        const root_attrs = tree.beginNode();

        // Create defs section
        const defs_begin = try tree.beginNamedNode("defs");
        const defs_attrs = tree.beginNode();

        // Iterate through all definitions to extract pattern types
        const defs_slice = self.store.sliceDefs(self.all_defs);
        for (defs_slice) |def_idx| {
            const def = self.store.getDef(def_idx);

            // Only process assign patterns - skip destructuring patterns
            const pattern = self.store.getPattern(def.pattern);
            if (std.meta.activeTag(pattern) != .assign) continue; // Skip non-assign patterns (like destructuring)

            // Use def_idx for type lookup, not def.pattern. During type checking,
            // def_var and pattern_var are unified, but the type store may not have
            // slots for all pattern indices. Def indices are always within bounds.
            const def_var = varFrom(def_idx);

            // Get the region for this definition
            const pattern_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(def.pattern)));
            const pattern_region = self.store.getRegionAt(pattern_node_idx);

            // Write the type to the buffer
            try type_writer.write(def_var, .one_line);

            // Add the pattern type entry
            const patt_begin = try tree.beginNamedNode("patt");
            try self.appendRegionInfoToSExprTreeFromRegion(tree, pattern_region);

            const type_str = type_writer.get();
            try tree.pushStringPair("type", type_str);

            try tree.endNode(patt_begin, tree.beginNode());
        }

        try tree.endNode(defs_begin, defs_attrs);

        // Check if we have any type declarations to output
        const all_stmts = self.store.sliceStatements(self.all_statements);
        var has_type_decl = false;
        for (all_stmts) |stmt_idx| {
            const tag = self.store.statementKind(stmt_idx);
            if (tag == .s_alias_decl or tag == .s_nominal_decl or tag == .s_where_alias_decl) {
                has_type_decl = true;
                break;
            }
        }

        // Create type_decls section if we have any type declarations
        if (has_type_decl) {
            const type_decls_begin = try tree.beginNamedNode("type_decls");
            const type_decls_attrs = tree.beginNode();

            for (all_stmts) |stmt_idx| {
                switch (self.store.statementKind(stmt_idx)) {
                    .s_alias_decl => {
                        const alias = self.store.statementView(stmt_idx).s_alias_decl.decode();
                        const stmt_begin = try tree.beginNamedNode("alias");

                        // Add region info for the statement
                        const stmt_region = self.store.getStatementRegion(stmt_idx);
                        try self.appendRegionInfoToSExprTreeFromRegion(tree, stmt_region);

                        // Get the type variable for this statement
                        const stmt_var = varFrom(stmt_idx);

                        // Write the type to the buffer
                        try type_writer.write(stmt_var, .one_line);

                        const type_str = type_writer.get();
                        try tree.pushStringPair("type", type_str);

                        const stmt_attrs = tree.beginNode();

                        // Add the type header
                        const header = self.store.getTypeHeader(alias.header);
                        try header.pushToSExprTree(self, tree, alias.header);

                        try tree.endNode(stmt_begin, stmt_attrs);
                    },
                    .s_where_alias_decl => {
                        const where_alias = self.store.statementView(stmt_idx).s_where_alias_decl.decode();
                        const stmt_begin = try tree.beginNamedNode("where-alias");

                        const stmt_region = self.store.getStatementRegion(stmt_idx);
                        try self.appendRegionInfoToSExprTreeFromRegion(tree, stmt_region);

                        try type_writer.write(varFrom(stmt_idx), .one_line);
                        try tree.pushStringPair("type", type_writer.get());

                        const stmt_attrs = tree.beginNode();
                        const header = self.store.getTypeHeader(where_alias.header);
                        try header.pushToSExprTree(self, tree, where_alias.header);
                        try tree.endNode(stmt_begin, stmt_attrs);
                    },
                    .s_nominal_decl => {
                        const nominal = self.store.statementView(stmt_idx).s_nominal_decl.decode();
                        const stmt_begin = try tree.beginNamedNode("nominal");

                        // Add region info for the statement
                        const stmt_region = self.store.getStatementRegion(stmt_idx);
                        try self.appendRegionInfoToSExprTreeFromRegion(tree, stmt_region);

                        // Get the type variable for this statement
                        const stmt_var = varFrom(stmt_idx);

                        // Write the type to the buffer
                        try type_writer.write(stmt_var, .one_line);

                        const type_str = type_writer.get();
                        try tree.pushStringPair("type", type_str);

                        const stmt_attrs = tree.beginNode();

                        // Add the type header
                        const header = self.store.getTypeHeader(nominal.header);
                        try header.pushToSExprTree(self, tree, nominal.header);

                        try tree.endNode(stmt_begin, stmt_attrs);
                    },
                    .s_decl,
                    .s_var,
                    .s_var_uninitialized,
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
                    .s_type_anno,
                    .s_type_var_alias,
                    .s_runtime_error,
                    => continue,
                }
            }

            try tree.endNode(type_decls_begin, type_decls_attrs);
        }

        // Create expressions section
        const exprs_begin = try tree.beginNamedNode("expressions");
        const exprs_attrs = tree.beginNode();

        // Iterate through all definitions to extract expression types
        for (defs_slice) |def_idx| {
            const def = self.store.getDef(def_idx);
            const expr_var = varFrom(def.expr);

            // Get the region for this expression
            const expr_node_idx: CIR.Node.Idx = @fromBackingInt(@intCast(@backingInt(def.expr)));
            const expr_region = self.store.getRegionAt(expr_node_idx);

            // Create a TypeWriter to format the type
            // Write the type to the buffer
            try type_writer.write(expr_var, .one_line);

            // Add the expression type entry
            const expr_begin = try tree.beginNamedNode("expr");
            try self.appendRegionInfoToSExprTreeFromRegion(tree, expr_region);

            const type_str = type_writer.get();
            try tree.pushStringPair("type", type_str);

            try tree.endNode(expr_begin, tree.beginNode());
        }

        try tree.endNode(exprs_begin, exprs_attrs);
        try tree.endNode(root_begin, root_attrs);
    }
}

fn pushExprTypesToSExprTree(self: *Self, expr_idx: CIR.Expr.Idx, tree: *SExprTree) (std.mem.Allocator.Error || error{WriteFailed})!void {
    const expr_begin = try tree.beginNamedNode("expr");

    // Add region info for the expression
    try self.appendRegionInfoToSExprTree(tree, expr_idx);

    // Get the type variable for this expression
    const expr_var = varFrom(expr_idx);

    // Create a TypeWriter to format the type
    var type_writer = try self.initTypeWriter();
    defer type_writer.deinit();

    // Write the type to the buffer
    try type_writer.write(expr_var, .one_line);

    // Add the formatted type to the S-expression tree
    const type_str = type_writer.get();
    try tree.pushStringPair("type", type_str);

    try tree.endNode(expr_begin, tree.beginNode());
}

/// Retrieves a string literal by its index from the common environment.
pub fn getString(self: *const Self, idx: StringLiteral.Idx) []const u8 {
    return self.common.getString(idx);
}

/// Inserts a string literal into the common environment and returns its index.
pub fn insertString(self: *Self, string: []const u8) std.mem.Allocator.Error!StringLiteral.Idx {
    return try self.common.insertString(self.gpa, string);
}

/// Returns a mutable reference to the identifier store.
pub fn getIdentStore(self: *Self) *Ident.Store {
    return &self.common.idents;
}

/// Returns an immutable reference to the identifier store.
pub fn getIdentStoreConst(self: *const Self) *const Ident.Store {
    return &self.common.idents;
}

/// Retrieves the text of an identifier by its index.
pub fn getIdent(self: *const Self, idx: Ident.Idx) []const u8 {
    return self.common.getIdent(idx);
}

/// Get the source text for a given region
pub fn getSource(self: *const Self, region: Region) []const u8 {
    return self.common.getSource(region);
}

/// Get the entire source text. This is primarily needed for diagnostic output
/// where `addSourceRegion` requires access to the full source and line starts
/// to render error messages with context lines.
///
/// For extracting source text for a specific region, prefer `getSource(region)` instead.
pub fn getSourceAll(self: *const Self) []const u8 {
    return self.common.getSourceAll();
}

/// Get all line start offsets. This is primarily needed for diagnostic output
/// where `addSourceRegion` requires access to the full source and line starts
/// to render error messages with context lines.
pub fn getLineStartsAll(self: *const Self) []const u32 {
    return self.common.getLineStartsAll();
}

pub fn initTypeWriter(self: *Self) std.mem.Allocator.Error!TypeWriter {
    var type_writer = try TypeWriter.initFromParts(self.gpa, &self.types, self.getIdentStore(), null);
    type_writer.setDefaultSourceResolver(self, typeWriterDefaultSource);
    return type_writer;
}

/// Resolve a defaulted field's identity to its default's source snippet for
/// type rendering (design.md "Defaulted Fields"): renderable exactly when
/// the default was declared in THIS module and its source text is a short
/// single line; a foreign or unwieldy default renders as `?? …`.
pub fn typeWriterDefaultSource(ctx: *const anyopaque, id: types_mod.DefaultId) ?[]const u8 {
    const env: *const Self = @ptrCast(@alignCast(ctx));
    if (id.origin_module != env.selfModuleIdentity()) return null;
    const region = env.store.getExprRegion(@as(CIR.Expr.Idx, @fromBackingInt(@intCast(id.expr_node))));
    const source = env.getSourceAll();
    if (region.start.offset > region.end.offset or region.end.offset > source.len) return null;
    const snippet = source[region.start.offset..region.end.offset];
    // Keep type strings readable: long or multi-line defaults render `…`.
    if (snippet.len == 0 or snippet.len > 40) return null;
    if (std.mem.findScalar(u8, snippet, '\n') != null) return null;
    return snippet;
}

/// Inserts an identifier into the common environment and returns its index.
pub fn insertIdent(self: *Self, ident: Ident) std.mem.Allocator.Error!Ident.Idx {
    return try self.common.insertIdent(self.gpa, ident);
}

/// Creates and inserts a qualified identifier (e.g., "Foo.bar") into the common environment.
/// This handles the full lifecycle: building the qualified name, creating the Ident,
/// inserting it into the store, and cleaning up any temporary allocations.
/// All memory management is handled internally with no caller obligations.
pub fn insertQualifiedIdent(
    self: *Self,
    parent: []const u8,
    child: []const u8,
) std.mem.Allocator.Error!Ident.Idx {
    const qualified = try std.fmt.allocPrint(self.gpa, "{s}.{s}", .{ parent, child });
    defer self.gpa.free(qualified);
    return try self.insertIdent(Ident.for_text(qualified));
}

// Module identity table --------------------------------------------------
//
// See `base.module_identity` for the identity model. The table maps dense
// env-local ids to 32-byte deep content hashes; `origin_module` fields on
// nominal/alias types in this env's type store are indices into this table.

/// Intern a 32-byte module content identity into this env's identity table,
/// recording `display` (an ident in this env's ident store, used only for
/// diagnostics) when the hash is new. Returns the dense env-local index.
pub fn internModuleIdentity(
    self: *Self,
    hash: *const base.ModuleIdentity.Hash,
    display: Ident.Idx,
) std.mem.Allocator.Error!base.ModuleIdentity.Idx {
    const before = self.module_identities.count();
    const id = try self.module_identities.insert(self.gpa, hash);
    if (id == before) {
        _ = try self.module_identity_displays.append(self.gpa, display);
    }
    std.debug.assert(self.module_identity_displays.len() == self.module_identities.count());
    return @fromBackingInt(@intCast(id));
}

/// The content identity of the module an import resolved to, or null when the
/// drain has not recorded one (a rejected import, or an env whose imports were
/// never drained).
pub fn importIdentity(self: *const Self, import_idx: CIR.Import.Idx) ?base.ModuleIdentity.Idx {
    const idx: usize = @backingInt(import_idx);
    if (idx >= self.import_identities.len()) return null;
    return self.import_identities.items()[idx].get();
}

/// Record the content identity of the module an import resolved to. The table
/// is parallel to the import store by index, so it grows to cover every import
/// the drain has reached.
pub fn setImportIdentity(
    self: *Self,
    import_idx: CIR.Import.Idx,
    identity: base.ModuleIdentity.Idx,
) std.mem.Allocator.Error!void {
    const idx: usize = @backingInt(import_idx);
    while (self.import_identities.len() <= idx) {
        _ = try self.import_identities.append(self.gpa, .none);
    }
    self.import_identities.items()[idx] = .some(identity);
}

/// Look up a module content identity in this env's table without inserting.
pub fn lookupModuleIdentity(self: *const Self, hash: *const base.ModuleIdentity.Hash) ?base.ModuleIdentity.Idx {
    const id = self.module_identities.lookup(hash) orelse return null;
    return @fromBackingInt(@intCast(id));
}

/// The 32-byte content identity hash for an env-local identity index.
pub fn moduleIdentityHash(self: *const Self, idx: base.ModuleIdentity.Idx) *const base.ModuleIdentity.Hash {
    const bytes = self.module_identities.getText(@backingInt(idx));
    std.debug.assert(bytes.len == 32);
    return @ptrCast(bytes.ptr);
}

/// Display ident for an env-local identity index. Diagnostics only—never
/// use for identity decisions.
pub fn moduleIdentityDisplayIdent(self: *const Self, idx: base.ModuleIdentity.Idx) Ident.Idx {
    return self.module_identity_displays.items()[@backingInt(idx)];
}

/// Display text for an env-local identity index. Diagnostics only.
pub fn moduleIdentityDisplayText(self: *const Self, idx: base.ModuleIdentity.Idx) []const u8 {
    const display = self.moduleIdentityDisplayIdent(idx);
    if (display.isNone()) return "";
    return self.getIdent(display);
}

/// This module's own deep content identity hash; null until finalized.
pub fn contentIdentityHash(self: *const Self) ?*const base.ModuleIdentity.Hash {
    return if (self.self_module_identity == .none) null else &self.content_identity;
}

/// This module's own identity table entry. Panics if not yet finalized:
/// callers run after import resolution, where the identity must exist.
pub fn selfModuleIdentity(self: *const Self) base.ModuleIdentity.Idx {
    return self.self_module_identity.get() orelse
        base.invariant("module content identity not finalized for module '{s}'", .{self.module_name});
}

/// Record this module's deep content identity. Idempotent for an equal hash;
/// panics if a different identity was already recorded.
pub fn setContentIdentity(self: *Self, hash: base.ModuleIdentity.Hash) std.mem.Allocator.Error!void {
    if (self.contentIdentityHash()) |existing| {
        if (!std.mem.eql(u8, existing, &hash)) {
            base.invariant("conflicting module content identity for module '{s}'", .{self.module_name});
        }
        return;
    }
    const identity = try self.internModuleIdentity(&hash, self.display_module_name_idx);
    self.content_identity = hash;
    self.self_module_identity = .some(identity);
}

/// Replace the identity table with one whose entries name the same modules at
/// the same indices, by their current hashes.
pub fn rebindModuleIdentities(self: *Self, identities: base.SerialStringInterner) void {
    self.module_identities.deinit(self.gpa);
    self.module_identities = identities;
    if (self.self_module_identity.get()) |own| self.content_identity = self.moduleIdentityHash(own).*;
}

/// Compute and record this module's deep content identity from its resolved
/// direct imports: H(module name, source digest, import identity hashes).
/// Idempotent. Every imported env must already be finalized—imports are
/// checked (or at least identity-finalized) before their dependents.
pub fn ensureContentIdentity(
    self: *Self,
    imported_envs: []const *const Self,
) std.mem.Allocator.Error!void {
    if (self.self_module_identity != .none) return;

    var import_hashes = try std.ArrayList(base.ModuleIdentity.Hash).initCapacity(self.gpa, imported_envs.len);
    defer import_hashes.deinit(self.gpa);
    for (imported_envs) |imported_env| {
        if (imported_env == @as(*const Self, self)) continue;
        const import_hash = imported_env.contentIdentityHash() orelse {
            base.invariant(
                "module content identity missing for import '{s}' of module '{s}'",
                .{ imported_env.module_name, self.module_name },
            );
        };
        import_hashes.appendAssumeCapacity(import_hash.*);
    }

    const hash = try base.ModuleIdentity.computeDeep(
        self.gpa,
        self.module_name,
        self.source_digest,
        import_hashes.items,
    );
    try self.setContentIdentity(hash);
}

/// Registers a method identifier mapping for an explicit owner declaration.
pub fn registerMethodIdentForOwner(self: *Self, owner: CIR.Statement.Idx, method_ident: Ident.Idx, qualified_ident: Ident.Idx) Allocator.Error!void {
    try self.registerMethodIdentForMethodOwner(MethodOwner.initSelf(owner), method_ident, qualified_ident);
}

/// Registers a method identifier mapping for an explicit receiver owner declaration.
pub fn registerMethodIdentForMethodOwner(self: *Self, owner: MethodOwner, method_ident: Ident.Idx, qualified_ident: Ident.Idx) Allocator.Error!void {
    const key = MethodKey.init(owner, method_ident);
    try self.method_idents.put(self.gpa, key, qualified_ident);
}

/// Registers a method definition mapping for an explicit owner declaration.
pub fn registerMethodDefForOwner(self: *Self, owner: CIR.Statement.Idx, method_ident: Ident.Idx, binding: MethodBinding) Allocator.Error!void {
    try self.registerMethodDefForMethodOwner(MethodOwner.initSelf(owner), method_ident, binding);
}

/// Registers a method definition mapping for an explicit receiver owner declaration.
pub fn registerMethodDefForMethodOwner(self: *Self, owner: MethodOwner, method_ident: Ident.Idx, binding: MethodBinding) Allocator.Error!void {
    const key = MethodKey.init(owner, method_ident);
    try self.method_defs.put(self.gpa, key, binding);
}

/// Appends one complete method entry to the parallel construction tables.
pub fn appendMethodForMethodOwner(
    self: *Self,
    owner: MethodOwner,
    method_ident: Ident.Idx,
    qualified_ident: Ident.Idx,
    binding: MethodBinding,
) Allocator.Error!void {
    std.debug.assert(self.method_idents.entries.items().len == self.method_defs.entries.items().len);
    try self.method_idents.entries.ensureUnusedCapacity(self.gpa, 1);
    try self.method_defs.entries.ensureUnusedCapacity(self.gpa, 1);
    try self.registerMethodIdentForMethodOwner(owner, method_ident, qualified_ident);
    try self.registerMethodDefForMethodOwner(owner, method_ident, binding);
}

/// Looks up a qualified method ident for an explicit owner declaration.
pub fn lookupMethodIdentForOwner(self: *Self, owner: CIR.Statement.Idx, method_ident: Ident.Idx) ?Ident.Idx {
    const key = MethodKey.init(MethodOwner.initSelf(owner), method_ident);
    return self.method_idents.get(self.gpa, key);
}

/// Looks up a qualified method ident in finalized tables for an explicit owner declaration.
pub fn lookupMethodIdentForOwnerConst(self: *const Self, owner: CIR.Statement.Idx, method_ident: Ident.Idx) ?Ident.Idx {
    return self.lookupMethodIdentForMethodOwnerConst(MethodOwner.initSelf(owner), method_ident);
}

/// Looks up a qualified method ident in finalized tables for an explicit receiver owner declaration.
pub fn lookupMethodIdentForMethodOwnerConst(self: *const Self, owner: MethodOwner, method_ident: Ident.Idx) ?Ident.Idx {
    const key = MethodKey.init(owner, method_ident);
    return self.method_idents.getFinalized(key);
}

/// Looks up method type/check metadata in finalized tables for an explicit owner declaration.
pub fn lookupMethodBindingForOwnerConst(self: *const Self, owner: CIR.Statement.Idx, method_ident: Ident.Idx) ?MethodBinding {
    return self.lookupMethodBindingForMethodOwnerConst(MethodOwner.initSelf(owner), method_ident);
}

/// Looks up method type/check metadata in finalized tables for an explicit receiver owner declaration.
pub fn lookupMethodBindingForMethodOwnerConst(self: *const Self, owner: MethodOwner, method_ident: Ident.Idx) ?MethodBinding {
    const key = MethodKey.init(owner, method_ident);
    return self.method_defs.getFinalized(key);
}

/// Finalizes method owner, ident, and definition tables.
pub fn finalizeMethodTables(self: *Self) void {
    self.method_idents.ensureSortedUnique();
    self.method_defs.ensureSortedUnique();
}

/// Looks up method metadata for one of this environment's type declarations
/// by a method ident from another source environment.
pub fn lookupMethodBindingFromTwoEnvsAndDeclConst(
    self: *const Self,
    source_decl: ?u32,
    method_source_env: *const Self,
    method_ident: Ident.Idx,
) ?MethodBinding {
    const method_name = method_source_env.getIdent(method_ident);
    const local_method_ident = self.common.findIdent(method_name) orelse return null;
    const owner: CIR.Statement.Idx = @fromBackingInt(@intCast(source_decl orelse return null));
    return self.lookupMethodBindingForOwnerConst(owner, local_method_ident);
}

/// Returns the line start positions for source code position mapping.
/// Each element represents the byte offset where a new line begins.
pub fn getLineStarts(self: *const Self) []const u32 {
    return self.common.getLineStartsAll();
}

test "NumeralNodeIndex finds each recorded node's row and no other node's" {
    const gpa = std.testing.allocator;
    var index = try NumeralNodeIndex.init(gpa);
    defer index.deinit(gpa);
    const nodes = [_]u32{ 0, 3, 63, 64, 65, 200, 1000, 1001 };
    for (nodes, 0..) |node, row_index| try index.append(gpa, node, @intCast(row_index));
    var expected_row: u32 = 0;
    var node: u32 = 0;
    while (node < 1100) : (node += 1) {
        if (std.mem.findScalar(u32, &nodes, node) != null) {
            try std.testing.expectEqual(@as(?u32, expected_row), index.row(node));
            expected_row += 1;
        } else {
            try std.testing.expectEqual(@as(?u32, null), index.row(node));
        }
    }
}

test "NumeralLiteral: serialized bytes are a function of the recorded literals" {
    // The numeral pool is copied verbatim into `Builtin.bin` and into every checked
    // module cache entry, so its bytes must depend on the literals alone. Before this
    // struct declared the bytes its 8-byte alignment adds after `flags`, those four
    // bytes carried whatever the pool's storage last held, and two runs of the same
    // compilation disagreed there.
    const gpa = std.testing.allocator;

    const Build = struct {
        fn pool(allocator: std.mem.Allocator, poison: u8) std.mem.Allocator.Error!NumeralLiteral.SafeList {
            var list = try NumeralLiteral.SafeList.initCapacity(allocator, 8);
            errdefer list.deinit(allocator);
            for (0..5) |_| _ = try list.append(allocator, std.mem.zeroes(NumeralLiteral));
            // Poison each row, then write its fields one at a time. A whole-struct store
            // may overwrite an undeclared gap with the temporary's own bytes, so putting
            // the stale bytes in deliberately is what makes this test able to fail.
            for (list.items(), 0..) |*slot, i| {
                @memset(std.mem.asBytes(slot), poison);
                slot.digits_start = @intCast(i * 4);
                slot.before_len = @intCast(i);
                slot.after_len = @intCast(i + 1);
                slot.after_decimal_digit_count = i;
                slot.flags = NumeralLiteral.materialized_flag;
            }
            return list;
        }

        fn serialize(
            allocator: std.mem.Allocator,
            list: *const NumeralLiteral.SafeList,
        ) (std.mem.Allocator.Error || error{BufferTooSmall})![]align(CompactWriter.SERIALIZATION_ALIGNMENT.toByteUnits()) u8 {
            var writer = CompactWriter.init();
            defer writer.deinit(allocator);
            const serialized = try writer.appendAlloc(allocator, NumeralLiteral.SafeList.Serialized);
            try serialized.serialize(list, allocator, &writer);
            const buffer = try allocator.alignedAlloc(u8, CompactWriter.SERIALIZATION_ALIGNMENT, writer.total_bytes);
            errdefer allocator.free(buffer);
            _ = try writer.writeToBuffer(buffer);
            return buffer;
        }
    };

    var over_ones = try Build.pool(gpa, 0xAA);
    defer over_ones.deinit(gpa);
    var over_fives = try Build.pool(gpa, 0x55);
    defer over_fives.deinit(gpa);

    const ones_bytes = try Build.serialize(gpa, &over_ones);
    defer gpa.free(ones_bytes);
    const fives_bytes = try Build.serialize(gpa, &over_fives);
    defer gpa.free(fives_bytes);

    try std.testing.expectEqualSlices(u8, ones_bytes, fives_bytes);

    // No poison survives anywhere in the output, including the bytes after `flags`.
    try std.testing.expect(std.mem.findScalar(u8, ones_bytes, 0xAA) == null);
    try std.testing.expect(std.mem.findScalar(u8, ones_bytes, 0x55) == null);

    // And the literals themselves round-trip.
    const serialized: *const NumeralLiteral.SafeList.Serialized = @ptrCast(@alignCast(ones_bytes.ptr));
    const loaded = serialized.deserializeInto(@intFromPtr(ones_bytes.ptr));
    try std.testing.expectEqual(@as(u64, 5), loaded.len());
    for (0..5) |i| {
        const literal = loaded.get(@fromBackingInt(@intCast(@as(u32, @intCast(i))))).*;
        try std.testing.expectEqual(@as(u32, @intCast(i * 4)), literal.digits_start);
        try std.testing.expectEqual(@as(u64, i), literal.after_decimal_digit_count);
        try std.testing.expect(literal.isMaterialized());
    }
}

/// Diagnostic origin summaries cross imports without requiring private modules
/// to become visible to their callers.
pub fn diagnosticHostedReturn(self: *const Self, def: CIR.Def.Idx) ?Ident.Idx {
    const index = @backingInt(def);
    if (index >= self.diagnostic_hosted_returns.len()) return null;
    const origin = self.diagnostic_hosted_returns.items()[index];
    return if (origin.isNone()) null else origin;
}

/// Record the diagnostic-only hosted origin of an unchanged forwarded return.
pub fn setDiagnosticHostedReturn(self: *Self, def: CIR.Def.Idx, origin: Ident.Idx) Allocator.Error!void {
    const index = @backingInt(def);
    while (self.diagnostic_hosted_returns.len() <= index) {
        _ = try self.diagnostic_hosted_returns.append(self.gpa, Ident.Idx.NONE);
    }
    self.diagnostic_hosted_returns.items()[index] = origin;
}
