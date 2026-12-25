//! Computes what a compiler-derived method (`encoder_for : _`) needs from its
//! callers, which its declaration does not spell out.
//!
//! A derived method calls the same method on everything its type's backing
//! holds, so it needs that method from each type parameter the backing uses,
//! and a derived codec also needs its format's methods for each shape the
//! backing contains. A caller that lacks one of them is rejected, so they are
//! part of the public API even when the backing itself is opaque.
//!
//! The walk follows the derivation rules the checker applies to a use of the
//! method (`Check.stepDerivedEncode`, `Check.stepDerivedParse`,
//! `Check.pushStructuralDeriveComponents`, `Check.analyzeDerivedMap`), with
//! the type's own parameters in place of a use's arguments. A nominal type in
//! the backing is reached the way a use reaches it: through its backing when
//! its method is derived, and through the signature it declares otherwise. A
//! type variable that ends a row holds the rest of it, so it needs the method
//! as the row's fields or payloads do.

const std = @import("std");
const collections = @import("collections");
const can = @import("can");
const check = @import("check");

const PackageApi = @import("PackageApi.zig");
const extract = @import("extract.zig");

const CIR = can.CIR;
const ModuleEnv = can.ModuleEnv;
const CheckedArtifact = check.CheckedArtifact;
const Extractor = extract.Extractor;
const ExtractError = extract.ExtractError;
const TypeId = PackageApi.TypeId;

const DerivedNeeds = @This();

extractor: *Extractor,
/// The declaration behind each nominal type the walk converted.
nominals: collections.DenseMapUnmanaged(TypeId, NominalRef) = .empty,
goals: std.ArrayListUnmanaged(Goal) = .empty,
/// Goals about a type variable no signature has determined yet.
waiting: std.ArrayListUnmanaged(Goal) = .empty,
/// The canonical text of every goal already taken up.
seen: std.StringHashMapUnmanaged(void) = .empty,
needs: std.ArrayListUnmanaged(FoundNeed) = .empty,
/// The type a declared signature fixes each caller-chosen variable to, by the
/// variable's index.
pins: std.AutoArrayHashMapUnmanaged(u32, Pin) = .empty,
/// The first type the walk added, so the first that can name one of its
/// undetermined variables.
first_type: usize,
/// Some part of the backing has no such method, whatever the caller supplies.
unavailable: bool = false,

/// The declaration a nominal type names.
pub const NominalRef = struct {
    /// The checked artifact of the module that declares the type.
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    source_decl: u32,
    builtin: ?CheckedArtifact.CheckedBuiltinNominal,

    fn sameDeclaration(self: NominalRef, other: NominalRef) bool {
        return self.artifact == other.artifact and self.source_decl == other.source_decl;
    }
};

/// A method the walk found that a caller's type must have. It is described
/// once the walk ends, when every variable a signature determines is known.
const FoundNeed = struct {
    subject: TypeId,
    /// The subject is a dict key, so it needs the codec a `Dict` of it does.
    dict_key: bool = false,
    name: []const u8,
    /// Null for a format's method, whose type the codec protocol gives.
    callable: ?TypeId,
};

const Pin = struct { variable: TypeId, required: TypeId };

/// One method the derived method calls, on one type it reaches.
const Goal = union(enum) {
    equality: TypeId,
    hash: TypeId,
    encode: Codec,
    encode_key: Codec,
    parse: Codec,
    parse_key: Codec,
    /// A method some declared signature requires of a type.
    method: MethodGoal,
};

/// A codec call: the type it writes or reads, and the types its signature
/// names for the format, the format's state, and its error.
const Codec = struct {
    subject: TypeId,
    format: TypeId,
    state: TypeId,
    err: TypeId,

    fn of(self: Codec, subject: TypeId) Codec {
        return .{ .subject = subject, .format = self.format, .state = self.state, .err = self.err };
    }
};

const MethodGoal = struct {
    subject: TypeId,
    name: []const u8,
    callable: TypeId,
};

/// What the method `kind` that `owner`'s declaration derives needs.
pub fn compute(
    extractor: *Extractor,
    artifact: *const CheckedArtifact.CheckedModuleArtifact,
    owner: CIR.Statement.Idx,
    kind: CIR.DerivedMethodKind,
) ExtractError!PackageApi.Derived {
    var self = DerivedNeeds{ .extractor = extractor, .first_type = extractor.api.types.items.len };
    defer self.deinit();
    std.debug.assert(extractor.backing_nominals == null);
    extractor.backing_nominals = &self.nominals;
    defer extractor.backing_nominals = null;

    const ref = NominalRef{ .artifact = artifact, .source_decl = @backingInt(owner), .builtin = null };
    const declaration = self.declarationOf(ref) orelse
        return extractor.fail(.unpublished_public_type, "type with a derived method has no published declaration");
    const view = artifact.typesView();
    var memo = Extractor.ConvertMemo.empty;
    defer memo.deinit(extractor.gpa);

    // The type's parameters and the codec's own type variables are the only
    // variables a caller chooses, so they are numbered first.
    var next_index: u32 = 0;
    for (try extractor.convertFormals(&view, &artifact.canonical_names, declaration.formalArgs(&view), &memo)) |formal| {
        extractor.api.getType(formal).variable.index = next_index;
        next_index += 1;
    }
    var roles: [3]TypeId = undefined;
    for (&roles, [_][]const u8{ "encoding", "state", "err" }) |*role, name| {
        role.* = try extractor.api.addType(.{ .variable = .{ .index = next_index, .display_name = name } });
        next_index += 1;
    }

    const subject = try extractor.convertType(&view, &artifact.canonical_names, declaration.declaration_root, &memo);
    const codec = Codec{ .subject = subject, .format = roles[0], .state = roles[1], .err = roles[2] };
    switch (kind) {
        .equality => try self.push(.{ .equality = subject }),
        .hash => try self.push(.{ .hash = subject }),
        .encoder => try self.push(.{ .encode = codec }),
        .parser => try self.push(.{ .parse = codec }),
        .map, .map_effectful => return .{ .payloads = try self.mapPayloads(subject) orelse return .unavailable },
    }
    try self.run();
    return try self.finish();
}

fn deinit(self: *DerivedNeeds) void {
    const gpa = self.extractor.gpa;
    self.nominals.deinit(gpa);
    self.goals.deinit(gpa);
    self.waiting.deinit(gpa);
    self.seen.deinit(gpa);
    self.needs.deinit(gpa);
    self.pins.deinit(gpa);
}

fn api(self: *DerivedNeeds) *PackageApi {
    return self.extractor.api;
}

fn push(self: *DerivedNeeds, goal: Goal) ExtractError!void {
    try self.goals.append(self.extractor.gpa, goal);
}

/// Take up goals until none remain. A goal whose subject or format is an
/// undetermined type variable waits until the other goals' signatures have
/// had the chance to determine it; one nothing determines is stated by the
/// signature of the need that mentions the variable.
fn run(self: *DerivedNeeds) ExtractError!void {
    while (true) {
        while (self.goals.pop()) |goal| {
            if (self.unavailable) return;
            try self.step(goal);
        }
        var index: usize = 0;
        while (index < self.waiting.items.len) {
            if (self.mustWait(self.waiting.items[index])) {
                index += 1;
            } else {
                try self.goals.append(self.extractor.gpa, self.waiting.swapRemove(index));
            }
        }
        if (self.goals.items.len == 0) return;
    }
}

fn mustWait(self: *DerivedNeeds, goal: Goal) bool {
    return switch (goal) {
        .equality, .hash => |subject| self.isUndetermined(subject),
        .encode, .encode_key, .parse, .parse_key => |codec| self.isUndetermined(codec.subject) or
            (self.isUndetermined(codec.format) and self.api().getType(codec.subject).* != .variable),
        .method => |method| self.isUndetermined(method.subject),
    };
}

fn step(self: *DerivedNeeds, goal: Goal) ExtractError!void {
    if (self.mustWait(goal)) {
        try self.waiting.append(self.extractor.gpa, goal);
        return;
    }
    if (try self.alreadySeen(goal)) return;
    switch (goal) {
        .equality => |subject| try self.stepComparison(subject, goal, "is_eq", try self.equalityCallable(subject)),
        .hash => |subject| try self.stepComparison(subject, goal, "to_hash", try self.hashCallable(subject)),
        .encode => |codec| try self.stepEncode(codec),
        .encode_key => |codec| try self.stepEncodeKey(codec),
        .parse => |codec| try self.stepParse(codec),
        .parse_key => |codec| try self.stepParseKey(codec),
        .method => |method| try self.stepMethod(method),
    }
}

fn alreadySeen(self: *DerivedNeeds, goal: Goal) ExtractError!bool {
    var named: [4]TypeId = undefined;
    const ids = named[0..switch (goal) {
        .equality, .hash => |subject| count: {
            named[0] = subject;
            break :count 1;
        },
        .encode, .encode_key, .parse, .parse_key => |codec| count: {
            named = .{ codec.subject, codec.format, codec.state, codec.err };
            break :count named.len;
        },
        // Each names the variables of one instance of one signature.
        .method => return false,
    }];
    const gpa = self.extractor.gpa;
    var key = std.ArrayListUnmanaged(u8).empty;
    try key.appendSlice(self.api().allocator(), @tagName(goal));
    try key.appendSlice(self.api().allocator(), (try self.api().describeTypes(ids)).canonical);
    // Private types of two packages can have the same path.
    var reached = collections.DenseMapUnmanaged(TypeId, void).empty;
    defer reached.deinit(gpa);
    var order = std.ArrayListUnmanaged(TypeId).empty;
    defer order.deinit(gpa);
    for (ids) |id| try self.collectReached(id, &reached, &order);
    for (order.items) |id| {
        const ref = self.nominals.get(id) orelse continue;
        try key.print(self.api().allocator(), " {x}.{d}", .{ @intFromPtr(ref.artifact), ref.source_decl });
    }
    return (try self.seen.getOrPut(gpa, key.items)).found_existing;
}

/// Derived `is_eq` and `to_hash`: every part of the type must have the method.
fn stepComparison(self: *DerivedNeeds, subject: TypeId, goal: Goal, name: []const u8, callable: TypeId) ExtractError!void {
    const subject_type = self.api().getType(subject).*;
    switch (subject_type) {
        .variable => try self.needMethod(subject, name, callable),
        .function => self.unavailable = true,
        .record => |record| {
            for (record.fields) |field| try self.push(sameGoal(goal, field.ty));
            if (record.ext) |ext| try self.push(sameGoal(goal, ext));
        },
        .tuple => |elems| for (elems) |elem| try self.push(sameGoal(goal, elem)),
        .tag_union => |tag_union| {
            for (tag_union.tags) |tag| {
                for (tag.args) |arg| try self.push(sameGoal(goal, arg));
            }
            if (tag_union.ext) |ext| try self.push(sameGoal(goal, ext));
        },
        .empty_record, .empty_tag_union => {},
        .named => |named| {
            const ref = self.nominals.get(subject).?;
            if (ref.builtin) |builtin| {
                if (scalarName(builtin) != null) return;
                // A box compares by neither.
                if (builtin == .box) {
                    self.unavailable = true;
                    return;
                }
            }
            switch (try self.methodOf(ref, name)) {
                .missing => self.unavailable = true,
                .declared => |root| try self.useSignature(ref, root, callable),
                .derived => {
                    // A derived comparison needs the method of every argument,
                    // whether or not the backing holds a value of it.
                    for (named.args) |arg| try self.push(sameGoal(goal, arg));
                    if (try self.backingOf(ref, named.args)) |backing| try self.push(sameGoal(goal, backing));
                },
            }
        },
    }
}

fn sameGoal(goal: Goal, subject: TypeId) Goal {
    return switch (goal) {
        .equality => .{ .equality = subject },
        .hash => .{ .hash = subject },
        .encode, .encode_key, .parse, .parse_key, .method => unreachable, // only comparison goals recur this way
    };
}

fn stepEncode(self: *DerivedNeeds, codec: Codec) ExtractError!void {
    const subject_type = self.api().getType(codec.subject).*;
    switch (subject_type) {
        .variable => try self.needMethod(codec.subject, "encoder_for", try self.encoderCallable(codec)),
        .function, .empty_tag_union => self.unavailable = true,
        .empty_record => try self.needFormatMethod(codec, "encode_record"),
        .record => |record| {
            try self.needFormatMethod(codec, "encode_record");
            if (record.fields.len > 0) try self.needFormatMethod(codec, "rename_field");
            for (record.fields) |field| {
                try self.push(.{ .encode = codec.of(self.tryOkWhenErrorIs(field.ty, "Missing") orelse field.ty) });
            }
            if (record.ext) |ext| try self.push(.{ .encode = codec.of(ext) });
        },
        .tuple => |elems| {
            try self.needFormatMethod(codec, "encode_tuple");
            for (elems) |elem| try self.push(.{ .encode = codec.of(elem) });
        },
        .tag_union => |tag_union| {
            if (tag_union.tags.len == 0 and tag_union.ext == null) {
                self.unavailable = true;
                return;
            }
            try self.needFormatMethod(codec, "encode_tag");
            for (tag_union.tags) |tag| {
                for (tag.args) |arg| try self.push(.{ .encode = codec.of(arg) });
            }
            if (tag_union.ext) |ext| try self.push(.{ .encode = codec.of(ext) });
        },
        .named => |named| {
            const ref = self.nominals.get(codec.subject).?;
            if (ref.builtin) |builtin| {
                if (scalarName(builtin)) |scalar| return self.needFormatMethodFor(codec, "encode_", scalar);
                switch (builtin) {
                    .list, .set => {
                        try self.needFormatMethod(codec, "encode_list");
                        return self.push(.{ .encode = codec.of(named.args[0]) });
                    },
                    .box => return self.push(.{ .encode = codec.of(named.args[0]) }),
                    .dict => {
                        try self.needFormatMethod(codec, "encode_dict");
                        try self.push(.{ .encode_key = codec.of(named.args[0]) });
                        return self.push(.{ .encode = codec.of(named.args[1]) });
                    },
                    .try_ => {
                        if (self.tryOkWhenErrorIs(codec.subject, "Null")) |ok| {
                            try self.needFormatMethod(codec, "encode_null");
                            return self.push(.{ .encode = codec.of(ok) });
                        }
                        // Only a record can leave a value out.
                        if (self.tryOkWhenErrorIs(codec.subject, "Missing") != null) {
                            self.unavailable = true;
                            return;
                        }
                    },
                    // zig fmt: off
                    .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec => unreachable, // scalarName names each of these
                    .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .iter, .stream, .parse_tag_union_spec, .fields, .field,
                    .crypto_sha256_digest, .crypto_sha256_hasher, .crypto_blake3_digest, .crypto_blake3_hasher => {},
                    // zig fmt: on
                }
            }
            switch (try self.methodOf(ref, "encoder_for")) {
                .missing => self.unavailable = true,
                .declared => |root| try self.useSignature(ref, root, try self.encoderCallable(codec)),
                .derived => if (try self.backingOf(ref, named.args)) |backing| try self.push(.{ .encode = codec.of(backing) }),
            }
        },
    }
}

fn stepParse(self: *DerivedNeeds, codec: Codec) ExtractError!void {
    const subject_type = self.api().getType(codec.subject).*;
    switch (subject_type) {
        .variable => try self.needMethod(codec.subject, "parser_for", try self.parserCallable(codec)),
        .function, .empty_tag_union => self.unavailable = true,
        .empty_record => try self.needRecordParser(codec),
        .record => |record| {
            try self.needRecordParser(codec);
            if (record.fields.len > 0) try self.needFormatMethod(codec, "rename_field");
            for (record.fields) |field| {
                const present = self.tryOkWhenErrorIs(field.ty, "Missing");
                const required = switch (field.kind) {
                    .required, .undetermined => present == null,
                    .optional, .defaulted => false,
                };
                if (required) try self.needFormatMethod(codec, "missing_field");
                try self.push(.{ .parse = codec.of(present orelse field.ty) });
            }
            if (record.ext) |ext| try self.push(.{ .parse = codec.of(ext) });
        },
        .tuple => |elems| {
            try self.needFormatMethods(codec, &.{ "parse_tuple_start", "parse_tuple_next", "parse_tuple_end" });
            for (elems) |elem| try self.push(.{ .parse = codec.of(elem) });
        },
        .tag_union => |tag_union| {
            if (tag_union.tags.len == 0 and tag_union.ext == null) {
                self.unavailable = true;
                return;
            }
            try self.needFormatMethod(codec, "parse_tag_union");
            for (tag_union.tags) |tag| {
                for (tag.args) |arg| try self.push(.{ .parse = codec.of(arg) });
            }
            if (tag_union.ext) |ext| try self.push(.{ .parse = codec.of(ext) });
        },
        .named => |named| {
            const ref = self.nominals.get(codec.subject).?;
            if (ref.builtin) |builtin| {
                if (scalarName(builtin)) |scalar| return self.needFormatMethodFor(codec, "parse_", scalar);
                switch (builtin) {
                    .list, .set => {
                        try self.needFormatMethods(codec, &.{ "parse_list_start", "parse_list_next", "parse_list_after_item" });
                        if (builtin == .set) {
                            // The parser builds the set by inserting each item.
                            try self.push(.{ .equality = named.args[0] });
                            try self.push(.{ .hash = named.args[0] });
                        }
                        return self.push(.{ .parse = codec.of(named.args[0]) });
                    },
                    .box => return self.push(.{ .parse = codec.of(named.args[0]) }),
                    .dict => {
                        try self.needFormatMethods(codec, &.{ "parse_dict_start", "parse_dict_next", "parse_dict_after_key", "parse_dict_after_entry" });
                        // The parser builds the dict by inserting each entry.
                        try self.push(.{ .equality = named.args[0] });
                        try self.push(.{ .hash = named.args[0] });
                        try self.push(.{ .parse_key = codec.of(named.args[0]) });
                        return self.push(.{ .parse = codec.of(named.args[1]) });
                    },
                    .try_ => {
                        if (self.tryOkWhenErrorIs(codec.subject, "Null")) |ok| {
                            try self.needFormatMethod(codec, "parse_null");
                            return self.push(.{ .parse = codec.of(ok) });
                        }
                        // Only a record can leave a value out.
                        if (self.tryOkWhenErrorIs(codec.subject, "Missing") != null) {
                            self.unavailable = true;
                            return;
                        }
                    },
                    // zig fmt: off
                    .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec => unreachable, // scalarName names each of these
                    .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .iter, .stream, .parse_tag_union_spec, .fields, .field,
                    .crypto_sha256_digest, .crypto_sha256_hasher, .crypto_blake3_digest, .crypto_blake3_hasher => {},
                    // zig fmt: on
                }
            }
            switch (try self.methodOf(ref, "parser_for")) {
                .missing => self.unavailable = true,
                .declared => |root| try self.useSignature(ref, root, try self.parserCallable(codec)),
                .derived => if (try self.backingOf(ref, named.args)) |backing| try self.push(.{ .parse = codec.of(backing) }),
            }
        },
    }
}

fn needRecordParser(self: *DerivedNeeds, codec: Codec) ExtractError!void {
    try self.needFormatMethods(codec, &.{ "parse_record_start", "parse_record_field", "parse_record_after_field", "skip_record_field" });
}

/// A dict key is written as a key string when its type has one, and by its
/// own encoder after `encode_key_start` otherwise.
fn stepEncodeKey(self: *DerivedNeeds, codec: Codec) ExtractError!void {
    switch (self.keyForm(codec.subject)) {
        .parameter => try self.needKeyCodec(codec, "encoder_for", try self.encoderCallable(codec)),
        .scalar => |scalar| try self.needFormatMethodFor(codec, "encode_key_", scalar),
        .tag_name => try self.needFormatMethod(codec, "encode_key_str"),
        .composite => {
            try self.needFormatMethod(codec, "encode_key_start");
            try self.push(.{ .encode = codec });
        },
    }
}

fn stepParseKey(self: *DerivedNeeds, codec: Codec) ExtractError!void {
    switch (self.keyForm(codec.subject)) {
        .parameter => try self.needKeyCodec(codec, "parser_for", try self.parserCallable(codec)),
        .scalar => |scalar| try self.needFormatMethodFor(codec, "parse_key_", scalar),
        .tag_name => try self.needFormatMethods(codec, &.{ "parse_key_str", "invalid_value" }),
        .composite => {
            try self.needFormatMethod(codec, "parse_key_start");
            try self.push(.{ .parse = codec });
        },
    }
}

const KeyForm = union(enum) {
    /// The caller's type decides.
    parameter,
    scalar: []const u8,
    /// A tag union whose tags all lack payloads.
    tag_name,
    composite,
};

fn keyForm(self: *DerivedNeeds, key: TypeId) KeyForm {
    return switch (self.api().getType(key).*) {
        .variable => .parameter,
        .tag_union => |tag_union| {
            for (tag_union.tags) |tag| {
                if (tag.args.len > 0) return .composite;
            }
            return if (tag_union.tags.len > 0 and tag_union.ext == null) .tag_name else .composite;
        },
        .named => {
            const builtin = self.nominals.get(key).?.builtin orelse return .composite;
            return if (scalarName(builtin)) |scalar| .{ .scalar = scalar } else .composite;
        },
        .function, .record, .tuple, .empty_record, .empty_tag_union => .composite,
    };
}

/// A method a declared `where` clause requires of a type the walk knows.
fn stepMethod(self: *DerivedNeeds, method: MethodGoal) ExtractError!void {
    const is_nominal = switch (self.api().getType(method.subject).*) {
        .variable => return self.needMethod(method.subject, method.name, method.callable),
        .named => true,
        .function, .record, .tuple, .tag_union, .empty_record, .empty_tag_union => false,
    };
    if (std.mem.eql(u8, method.name, "is_eq")) {
        try self.relate(method.callable, try self.equalityCallable(method.subject));
        return self.push(.{ .equality = method.subject });
    }
    if (std.mem.eql(u8, method.name, "to_hash")) {
        try self.relate(method.callable, try self.hashCallable(method.subject));
        return self.push(.{ .hash = method.subject });
    }
    const encodes = std.mem.eql(u8, method.name, "encoder_for");
    if (encodes or std.mem.eql(u8, method.name, "parser_for")) {
        const codec = Codec{
            .subject = method.subject,
            .format = try self.extractor.addBackingVariable(null),
            .state = try self.extractor.addBackingVariable(null),
            .err = try self.extractor.addBackingVariable(null),
        };
        try self.relate(method.callable, try if (encodes) self.encoderCallable(codec) else self.parserCallable(codec));
        return self.push(if (encodes) .{ .encode = codec } else .{ .parse = codec });
    }
    if (!is_nominal) {
        // A structural type's only other method is a derived `map`, whose
        // signature no `where` clause can state of a caller's type.
        self.unavailable = true;
        return;
    }
    const ref = self.nominals.get(method.subject).?;
    switch (try self.methodOf(ref, method.name)) {
        .missing => self.unavailable = true,
        .declared => |root| try self.useSignature(ref, root, method.callable),
        .derived => {},
    }
}

const Method = union(enum) {
    missing,
    derived,
    /// The checked type the method was declared with.
    declared: CheckedArtifact.CheckedTypeId,
};

fn methodOf(self: *DerivedNeeds, ref: NominalRef, name: []const u8) ExtractError!Method {
    const module_env = ref.artifact.moduleEnvConst();
    const ident = module_env.common.findIdent(name) orelse return .missing;
    const binding = module_env.lookupMethodBindingForOwnerConst(@fromBackingInt(ref.source_decl), ident) orelse return .missing;
    if (module_env.store.exprKind(module_env.store.getDef(binding.def_idx).expr) == .e_derived_method) return .derived;
    const view = ref.artifact.typesView();
    return .{ .declared = view.sourceTypeRoot(ModuleEnv.varFrom(binding.type_node_idx)) orelse
        return self.extractor.fail(.unpublished_public_type, "method a derived method calls has no published checked type") };
}

/// Call a method at the type `callable`: what its signature leaves to the
/// caller becomes this walk's own, and what its `where` clauses require of
/// types the call determines becomes goals.
fn useSignature(self: *DerivedNeeds, ref: NominalRef, root: CheckedArtifact.CheckedTypeId, callable: TypeId) ExtractError!void {
    const gpa = self.extractor.gpa;
    const view = ref.artifact.typesView();
    var memo = Extractor.ConvertMemo.empty;
    defer memo.deinit(gpa);
    const declared = try self.extractor.convertType(&view, &ref.artifact.canonical_names, root, &memo);
    var converted = memo.valueIterator();
    while (converted.next()) |id| {
        switch (self.api().getType(id.*).*) {
            .variable => |variable| for (variable.constraints) |constraint| {
                try self.push(.{ .method = .{ .subject = id.*, .name = constraint.method, .callable = constraint.fn_ty } });
            },
            .function, .record, .tuple, .tag_union, .named, .empty_record, .empty_tag_union => {},
        }
    }
    try self.relate(declared, callable);
}

fn declarationOf(_: *DerivedNeeds, ref: NominalRef) ?CheckedArtifact.CheckedNominalDeclaration {
    const view = ref.artifact.typesView();
    if (ref.builtin) |builtin| return view.builtinNominalDeclaration(builtin);
    const self_hash = ref.artifact.moduleEnvConst().contentIdentityHash() orelse return null;
    return view.nominalDeclaration(.{
        .module = ref.artifact.canonical_names.lookupModuleIdentity(self_hash) orelse return null,
        .source_decl = ref.source_decl,
    });
}

/// The declared backing at `args`, or null for a builtin the compiler
/// represents itself.
fn backingOf(self: *DerivedNeeds, ref: NominalRef, args: []const TypeId) ExtractError!?TypeId {
    if (ref.builtin) |builtin| {
        if (!CheckedArtifact.builtinNominalHasDeclarationBacking(builtin)) return null;
    }
    const declaration = self.declarationOf(ref) orelse
        return self.extractor.fail(.unpublished_public_type, "type a derived method reaches has no published declaration");
    const view = ref.artifact.typesView();
    var memo = Extractor.ConvertMemo.empty;
    defer memo.deinit(self.extractor.gpa);
    for (declaration.formalArgs(&view), args) |formal, arg| try memo.put(self.extractor.gpa, formal, arg);
    return try self.extractor.convertType(&view, &ref.artifact.canonical_names, declaration.backing, &memo);
}

/// The success type of a `Try` whose error type is exactly `[error_tag]`,
/// which codecs read as a value that may be absent.
fn tryOkWhenErrorIs(self: *DerivedNeeds, id: TypeId, error_tag: []const u8) ?TypeId {
    const ref = self.nominals.get(id) orelse return null;
    if (ref.builtin == null or ref.builtin.? != .try_) return null;
    const args = self.api().getType(id).named.args;
    return switch (self.api().getType(args[1]).*) {
        .tag_union => |tag_union| if (tag_union.ext == null and tag_union.tags.len == 1 and
            tag_union.tags[0].args.len == 0 and std.mem.eql(u8, tag_union.tags[0].name, error_tag)) args[0] else null,
        .variable, .function, .record, .tuple, .named, .empty_record, .empty_tag_union => null,
    };
}

/// The name a format's methods use for a builtin with its own method
/// (`encode_u64`), or null for any other builtin.
fn scalarName(builtin: CheckedArtifact.CheckedBuiltinNominal) ?[]const u8 {
    return switch (builtin) {
        // zig fmt: off
        .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec => @tagName(builtin),
        .try_, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2, .list, .box, .dict, .set, .iter, .stream,
        .parse_tag_union_spec, .fields, .field, .crypto_sha256_digest, .crypto_sha256_hasher, .crypto_blake3_digest, .crypto_blake3_hasher => null,
        // zig fmt: on
    };
}

// Callable types

/// The builtin type named `path` at `args`.
fn builtinType(self: *DerivedNeeds, comptime path: []const u8, builtin: ?CheckedArtifact.CheckedBuiltinNominal, args: []const TypeId) ExtractError!TypeId {
    const artifact = self.extractor.origins.builtinArtifact() orelse
        return self.extractor.fail(.unpublished_public_type, "builtin module has no checked artifact");
    const view = artifact.typesView();
    const declaration = for (view.nominal_declarations) |declaration| {
        if (std.mem.eql(u8, artifact.canonical_names.typeNameText(view.nominalDeclarationName(declaration)), "Builtin." ++ path)) break declaration;
    } else return self.extractor.fail(.unpublished_public_type, "builtin type has no published declaration");
    const id = try self.api().addType(.{ .named = .{
        .origin = .builtin,
        .path = path,
        .args = try self.api().allocator().dupe(TypeId, args),
    } });
    try self.nominals.put(self.extractor.gpa, id, .{ .artifact = artifact, .source_decl = declaration.source_statement, .builtin = builtin });
    return id;
}

fn functionType(self: *DerivedNeeds, args: []const TypeId, ret: TypeId) ExtractError!TypeId {
    return try self.api().addType(.{ .function = .{
        .effectful = false,
        .args = try self.api().allocator().dupe(TypeId, args),
        .ret = ret,
    } });
}

fn equalityCallable(self: *DerivedNeeds, subject: TypeId) ExtractError!TypeId {
    return self.functionType(&.{ subject, subject }, try self.builtinType("Bool", .bool, &.{}));
}

fn hashCallable(self: *DerivedNeeds, subject: TypeId) ExtractError!TypeId {
    const hasher = try self.builtinType("Hasher", null, &.{});
    return self.functionType(&.{ subject, hasher }, hasher);
}

/// `format -> (value, state -> Try(state, err))`
fn encoderCallable(self: *DerivedNeeds, codec: Codec) ExtractError!TypeId {
    const result = try self.builtinType("Try", .try_, &.{ codec.state, codec.err });
    return self.functionType(&.{codec.format}, try self.functionType(&.{ codec.subject, codec.state }, result));
}

/// `format -> (state -> Try({ value : value, rest : state }, err))`
fn parserCallable(self: *DerivedNeeds, codec: Codec) ExtractError!TypeId {
    const parsed = try self.api().addType(.{ .record = .{
        .fields = try self.api().allocator().dupe(PackageApi.Field, &.{
            .{ .name = "rest", .ty = codec.state },
            .{ .name = "value", .ty = codec.subject },
        }),
        .ext = null,
    } });
    const result = try self.builtinType("Try", .try_, &.{ parsed, codec.err });
    return self.functionType(&.{codec.format}, try self.functionType(&.{codec.state}, result));
}

// Needs

fn needFormatMethods(self: *DerivedNeeds, codec: Codec, names: []const []const u8) ExtractError!void {
    for (names) |name| try self.needFormatMethod(codec, name);
}

fn needFormatMethodFor(self: *DerivedNeeds, codec: Codec, comptime prefix: []const u8, scalar: []const u8) ExtractError!void {
    try self.needFormatMethod(codec, try std.fmt.allocPrint(self.api().allocator(), prefix ++ "{s}", .{scalar}));
}

/// The derived codec calls the format method `name`, at the type the codec
/// protocol gives it.
fn needFormatMethod(self: *DerivedNeeds, codec: Codec, name: []const u8) ExtractError!void {
    if (self.api().getType(codec.format).* == .variable) {
        try self.needs.append(self.extractor.gpa, .{ .subject = codec.format, .name = name, .callable = null });
    } else if (!try self.typeHasMethod(codec.format, name)) {
        self.unavailable = true;
    }
}

fn typeHasMethod(self: *DerivedNeeds, id: TypeId, name: []const u8) ExtractError!bool {
    const ref = self.nominals.get(id) orelse return false;
    return try self.methodOf(ref, name) != .missing;
}

fn needMethod(self: *DerivedNeeds, subject: TypeId, name: []const u8, callable: TypeId) ExtractError!void {
    try self.needs.append(self.extractor.gpa, .{ .subject = subject, .name = name, .callable = callable });
}

fn needKeyCodec(self: *DerivedNeeds, codec: Codec, name: []const u8, callable: TypeId) ExtractError!void {
    try self.needs.append(self.extractor.gpa, .{ .subject = codec.subject, .dict_key = true, .name = name, .callable = callable });
}

/// A declared signature fixes the caller-chosen `variable` to `required`.
fn pinVariable(self: *DerivedNeeds, pending: *std.ArrayListUnmanaged([2]TypeId), variable: TypeId, required: TypeId) ExtractError!void {
    const pin = try self.pins.getOrPut(self.extractor.gpa, self.api().getType(variable).variable.index);
    if (pin.found_existing) {
        try pending.append(self.extractor.gpa, .{ pin.value_ptr.required, required });
    } else {
        pin.value_ptr.* = .{ .variable = variable, .required = required };
    }
}

/// Describe what the walk found. The order and repetition of its goals follow
/// the backing's own order, which no caller can see, so neither is kept.
fn finish(self: *DerivedNeeds) ExtractError!PackageApi.Derived {
    if (self.unavailable) return .unavailable;
    const alloc = self.api().allocator();
    var needs = std.ArrayListUnmanaged(PackageApi.Need).empty;
    for (self.needs.items) |found| {
        if (found.callable == null) {
            // A format some signature fixes answers for its methods itself.
            if (self.pins.get(self.api().getType(found.subject).variable.index)) |pin| {
                if (!try self.typeHasMethod(pin.required, found.name)) return .unavailable;
                continue;
            }
        }
        const role = if (found.dict_key) "Dict key " else "";
        const subject = try self.api().describeTypes(&.{found.subject});
        const callable = if (found.callable) |callable| try self.api().describeTypes(&.{callable}) else null;
        const name = try std.fmt.allocPrint(alloc, "{s}{s}.{s}", .{ role, subject.rendered, found.name });
        try needs.append(alloc, .{
            .method = try std.fmt.allocPrint(alloc, "{s}{s} {s}", .{ role, subject.canonical, found.name }),
            .signature = if (callable) |text| text.canonical else null,
            .rendered = if (callable) |text| try std.fmt.allocPrint(alloc, "{s} : {s}", .{ name, text.rendered }) else name,
        });
    }
    for (self.pins.values()) |pin| {
        const variable = try self.api().describeTypes(&.{pin.variable});
        const required = try self.api().describeTypes(&.{pin.required});
        try needs.append(alloc, .{
            .method = try std.fmt.allocPrint(alloc, "is {s}", .{variable.canonical}),
            .signature = required.canonical,
            .rendered = try std.fmt.allocPrint(alloc, "{s} is {s}", .{ variable.rendered, required.rendered }),
        });
    }
    std.mem.sort(PackageApi.Need, needs.items, {}, PackageApi.Need.lessThan);
    var kept: usize = 0;
    for (needs.items, 0..) |need, index| {
        // Of one method's needs, those that state its type sort first and
        // state all that one without a type does.
        const repeats = kept > 0 and std.mem.eql(u8, needs.items[kept - 1].method, need.method) and
            (need.signature == null or std.mem.eql(u8, needs.items[kept - 1].signature.?, need.signature.?));
        if (repeats) continue;
        needs.items[kept] = needs.items[index];
        kept += 1;
    }
    return .{ .needs = needs.items[0..kept] };
}

// Type variables

/// Whether the caller chooses `variable`: it is one of the type's parameters
/// or of the codec's own variables, rather than one of a signature the walk
/// instantiated.
fn isParameter(_: *const DerivedNeeds, variable: PackageApi.Variable) bool {
    return variable.index < PackageApi.first_backing_variable;
}

fn isUndetermined(self: *DerivedNeeds, id: TypeId) bool {
    return switch (self.api().getType(id).*) {
        .variable => |variable| !self.isParameter(variable),
        .function, .record, .tuple, .tag_union, .named, .empty_record, .empty_tag_union => false,
    };
}

/// Make two types equal. An undetermined variable takes the other type; a
/// variable the caller chooses must be the other type.
fn relate(self: *DerivedNeeds, left_root: TypeId, right_root: TypeId) ExtractError!void {
    const gpa = self.extractor.gpa;
    var pending = std.ArrayListUnmanaged([2]TypeId).empty;
    defer pending.deinit(gpa);
    try pending.append(gpa, .{ left_root, right_root });
    while (pending.pop()) |pair| {
        const left_id, const right_id = pair;
        if (left_id == right_id) continue;
        const left = self.api().getType(left_id).*;
        const right = self.api().getType(right_id).*;
        if (left == .variable and right == .variable and left.variable.index == right.variable.index) continue;
        if (self.isUndetermined(left_id)) {
            try self.determine(left_id, right_id);
            continue;
        }
        if (self.isUndetermined(right_id)) {
            try self.determine(right_id, left_id);
            continue;
        }
        if (left == .variable) {
            try self.pinVariable(&pending, left_id, right_id);
            continue;
        }
        if (right == .variable) {
            try self.pinVariable(&pending, right_id, left_id);
            continue;
        }
        if (!try self.relateParts(&pending, left_id, right_id)) {
            self.unavailable = true;
            return;
        }
    }
}

/// Queue the corresponding parts of two types with the same outermost form,
/// or return false when the forms differ.
fn relateParts(self: *DerivedNeeds, pending: *std.ArrayListUnmanaged([2]TypeId), left_id: TypeId, right_id: TypeId) ExtractError!bool {
    const gpa = self.extractor.gpa;
    const left = self.api().getType(left_id).*;
    const right = self.api().getType(right_id).*;
    if (recordRow(left)) |left_row| {
        const right_row = recordRow(right) orelse return false;
        var shared: usize = 0;
        for (left_row.fields) |field| {
            for (right_row.fields) |other| {
                if (!std.mem.eql(u8, field.name, other.name)) continue;
                shared += 1;
                try pending.append(gpa, .{ field.ty, other.ty });
            }
        }
        return rowsAgree(shared, left_row.fields.len, left_row.ext, right_row.fields.len, right_row.ext);
    }
    if (tagRow(left)) |left_row| {
        const right_row = tagRow(right) orelse return false;
        var shared: usize = 0;
        for (left_row.tags) |tag| {
            for (right_row.tags) |other| {
                if (!std.mem.eql(u8, tag.name, other.name)) continue;
                shared += 1;
                if (tag.args.len != other.args.len) return false;
                for (tag.args, other.args) |arg, other_arg| try pending.append(gpa, .{ arg, other_arg });
            }
        }
        return rowsAgree(shared, left_row.tags.len, left_row.ext, right_row.tags.len, right_row.ext);
    }
    if (std.meta.activeTag(left) != std.meta.activeTag(right)) return false;
    switch (left) {
        .function => |function| {
            if (function.args.len != right.function.args.len) return false;
            for (function.args, right.function.args) |arg, other| try pending.append(gpa, .{ arg, other });
            try pending.append(gpa, .{ function.ret, right.function.ret });
        },
        .tuple => |elems| {
            if (elems.len != right.tuple.len) return false;
            for (elems, right.tuple) |elem, other| try pending.append(gpa, .{ elem, other });
        },
        .named => |named| {
            if (!self.nominals.get(left_id).?.sameDeclaration(self.nominals.get(right_id).?)) return false;
            for (named.args, right.named.args) |arg, other| try pending.append(gpa, .{ arg, other });
        },
        .variable => unreachable, // relate answers variables itself
        .record, .empty_record, .tag_union, .empty_tag_union => unreachable, // the rows above cover these
    }
    return true;
}

/// Whether two rows sharing `shared` labels can be equal: neither lists a
/// label that a closed other side lacks.
fn rowsAgree(shared: usize, left_len: usize, left_ext: ?TypeId, right_len: usize, right_ext: ?TypeId) bool {
    return (shared == left_len or right_ext != null) and (shared == right_len or left_ext != null);
}

fn recordRow(ty: PackageApi.ApiType) ?PackageApi.Record {
    return switch (ty) {
        .record => |record| record,
        .empty_record => .{ .fields = &.{}, .ext = null },
        .variable, .function, .tuple, .tag_union, .named, .empty_tag_union => null,
    };
}

fn tagRow(ty: PackageApi.ApiType) ?PackageApi.TagUnion {
    return switch (ty) {
        .tag_union => |tag_union| tag_union,
        .empty_tag_union => .{ .tags = &.{}, .ext = null },
        .variable, .function, .record, .tuple, .named, .empty_record => null,
    };
}

/// Give the undetermined variable `variable` the type `ty`: every node that
/// names the variable takes the type's form.
fn determine(self: *DerivedNeeds, variable: TypeId, ty: TypeId) ExtractError!void {
    const gpa = self.extractor.gpa;
    const index = self.api().getType(variable).variable.index;
    var form = self.api().getType(ty).*;
    if (self.isUndetermined(ty)) {
        // The variables become one, which has both's constraints.
        const constraints = try std.mem.concat(self.api().allocator(), PackageApi.Constraint, &.{
            form.variable.constraints,
            self.api().getType(variable).variable.constraints,
        });
        form.variable.constraints = constraints;
        for (self.api().types.items[self.first_type..]) |*node| {
            switch (node.*) {
                .variable => |other| if (other.index == index or other.index == form.variable.index) {
                    node.* = form;
                },
                .function, .record, .tuple, .tag_union, .named, .empty_record, .empty_tag_union => {},
            }
        }
        return;
    }
    var reached = collections.DenseMapUnmanaged(TypeId, void).empty;
    defer reached.deinit(gpa);
    var order = std.ArrayListUnmanaged(TypeId).empty;
    defer order.deinit(gpa);
    try self.collectReached(ty, &reached, &order);
    for (order.items) |id| {
        const part = self.api().getType(id).*;
        // No type contains itself.
        if (part == .variable and part.variable.index == index) {
            self.unavailable = true;
            return;
        }
    }
    const ref = self.nominals.get(ty);
    for (self.api().types.items[self.first_type..], self.first_type..) |*node, node_index| {
        switch (node.*) {
            .variable => |other| if (other.index == index) {
                node.* = form;
                if (ref) |nominal| try self.nominals.put(gpa, @fromBackingInt(@as(u32, @intCast(node_index))), nominal);
            },
            .function, .record, .tuple, .tag_union, .named, .empty_record, .empty_tag_union => {},
        }
    }
}

/// Append every type `root` is made of to `order`, outermost first. What a
/// variable's constraints mention is no part of the type.
fn collectReached(
    self: *DerivedNeeds,
    root: TypeId,
    reached: *collections.DenseMapUnmanaged(TypeId, void),
    order: *std.ArrayListUnmanaged(TypeId),
) ExtractError!void {
    const gpa = self.extractor.gpa;
    var pending = std.ArrayListUnmanaged(TypeId).empty;
    defer pending.deinit(gpa);
    try pending.append(gpa, root);
    while (pending.pop()) |id| {
        if ((try reached.getOrPut(gpa, id)).found_existing) continue;
        try order.append(gpa, id);
        switch (self.api().getType(id).*) {
            .variable, .empty_record, .empty_tag_union => {},
            .function => |function| {
                try pending.appendSlice(gpa, function.args);
                try pending.append(gpa, function.ret);
            },
            .record => |record| {
                for (record.fields) |field| try pending.append(gpa, field.ty);
                if (record.ext) |ext| try pending.append(gpa, ext);
            },
            .tuple => |elems| try pending.appendSlice(gpa, elems),
            .tag_union => |tag_union| {
                for (tag_union.tags) |tag| try pending.appendSlice(gpa, tag.args);
                if (tag_union.ext) |ext| try pending.append(gpa, ext);
            },
            .named => |named| try pending.appendSlice(gpa, named.args),
        }
    }
}

// Derived `map`

/// The payloads a derived `map` chooses the mapped value from, or null when
/// the type has none. Which payload it maps, and whether it can, follows from
/// the payload types at each use's arguments.
fn mapPayloads(self: *DerivedNeeds, subject: TypeId) ExtractError!?[]PackageApi.TypeText {
    const alloc = self.api().allocator();
    const backing = try self.backingOf(self.nominals.get(subject).?, self.api().getType(subject).named.args) orelse return null;
    const row = tagRow(self.api().getType(backing).*) orelse return null;
    var payloads = std.ArrayListUnmanaged(PackageApi.TypeText).empty;
    for (row.tags) |tag| {
        for (tag.args) |arg| try payloads.append(alloc, try self.api().describeTypes(&.{arg}));
    }
    if (row.ext) |ext| {
        const rest = try self.api().describeTypes(&.{ext});
        try payloads.append(alloc, .{
            .canonical = try std.fmt.allocPrint(alloc, "(row {s})", .{rest.canonical}),
            .rendered = try std.fmt.allocPrint(alloc, "..{s}", .{rest.rendered}),
        });
    }
    if (payloads.items.len == 0) return null;
    // Neither the tags' names nor their order decides what `map` maps.
    std.mem.sort(PackageApi.TypeText, payloads.items, {}, PackageApi.TypeText.lessThan);
    return payloads.items;
}
