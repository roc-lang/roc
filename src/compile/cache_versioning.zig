//! Cache-entry admission versioning.
//!
//! Every persisted cache entry carries an entry-version hash in its header, and a
//! read admits the entry only when that hash equals the running compiler's hash
//! for the entry's kind. This module is the only place those hashes are composed:
//! each entry kind's hash folds its envelope version and the layout fingerprint of
//! every serialization root its bodies hold, so the composition rule (what folds
//! into admission, in what order) exists exactly once. A layout fingerprint that
//! is not folded here guards no cache entry.
//!
//! Layout fingerprints come from `check.rootLayoutVersionHash`, which accepts only
//! a `Serialized` type that declares a `collections.serde_validation.RootContract`,
//! so every root an entry admits has had its owner/serialized field set audited.

const std = @import("std");
const can = @import("can");
const check = @import("check");

const canonicalized_cache_entry = @import("canonicalized_cache_entry.zig");
const Constants = @import("cache_config.zig").Constants;

const CheckedModuleArtifact = check.CheckedArtifact.CheckedModuleArtifact;
const PlatformPairing = check.CheckedArtifact.PlatformPairing;

/// A kind of persisted cache entry.
pub const Entry = enum {
    /// One combined checking entry: source env, publication inputs, artifact,
    /// and the reports its checking and evaluation produced.
    checked_module,
    /// One exact platform/app composition's changed columns and the reports
    /// its evaluation produced, written in the checked-module envelope with an
    /// empty env body.
    platform_pairing,
    /// One module's canonicalization output: an env body and the encoded
    /// parse-stage record.
    canonicalized_module,
};

/// Layout fingerprint of `ModuleEnv.Serialized`.
pub const module_env_layout: [32]u8 = check.rootLayoutVersionHash(can.ModuleEnv.Serialized, Constants.CACHE_VERSION);

/// Layout fingerprint of `CheckedReports.Serialized`, the reports body of
/// checked-module and platform-pairing entries.
const checked_reports_layout: [32]u8 = check.rootLayoutVersionHash(check.CheckedReports.Serialized, 1);

/// Version of the checked-module envelope and opaque body encodings not
/// reflected in layout fingerprints. Version 48 stores reproducible checking
/// and evaluation reports beside paired callable forwarding and request
/// completion and cached literal argument roots for both strategies,
/// body-local type context arguments, generated-codec recurrences,
/// field-default identities in Boxy stored-function types, integer list
/// worker item-type bindings, Boxy stored-function type tables that store a
/// padded record's declaration entries rather than its slots, nominal
/// declaration backings whose formals bind by binder identity rather than by
/// name, stored function recipes naming modules the storing module imports,
/// type stores listing their widening field names once, anonymous structure
/// that every use shares when nothing visible can lift or widen it, record and
/// tag tails a use closes or lifts in place of that sharing, literal conversion
/// roots published for deferred literals, checked artifacts' type, scheme, blob
/// and proc-base interning tables, type tags that record whether only `match`
/// branch patterns put them in their row, literal argument roots whose source
/// is their edge owner and which hold no expression, stored function recipes
/// whose lambda tables refer to their creators' tables, compile-time roots
/// indexed by pattern, each checking problem carrying the source regions its
/// report highlights in place of a region per type variable, validate-only
/// interpolation conversion roots and literal argument roots completed as
/// `discarded`, specialization-interface relations that equate no use of a
/// name a destructuring scheme alias binds with that name's type, and site
/// evidence that leaves a requirement a use of a constant's scheme alias does
/// not pin to the stored function's request, hoisted source-pattern root
/// wrappers whose requirement paths lie below their return, the bodies of
/// those roots resolved against no evidence chain, and top-level constants'
/// right-hand sides resolved against their wrapper's own requirements,
/// evidence parameters recording the edge that hands a captured codec
/// requirement on, an alias-bound dispatch edge's among them, private codec
/// instances whose copies of a template's variables the ambiguity rule does
/// not judge, procedure templates' named row nodes, and compile-time roots
/// the checked-value writer completes when they read only constants it
/// completes. It rejects every earlier format, including the independent
/// version 19 through 51 formats.
/// Version 52 also excludes artifacts with builtin-conflicting import bindings.
/// Version 53 stores constant stores whose type tables hold one copy of each
/// type a store writer copied from its program.
/// Version 54 stores every tag union's own tags in name order.
/// Version 55 stores lists of tag unions whose payloads are all zero-sized,
/// and of records and tuples holding them, as packed bytes.
/// Version 56 combines version 55 with checked bindings and stored constant
/// types that carry no iterator representation fields.
/// Version 57 stores absent optional ids and indices as zero. Version 58
/// gives the remaining absences explicit representations.
/// Version 59 stores sealed type stores whose dead descriptors, pool rows and
/// merged-away variables sealing removed, renumbering the variables checking
/// made with every variable checking recorded outside the store. Version 60
/// stores each checked type's identity-variable fact.
/// Version 61 combines version 60 with these: a compile-time root whose value
/// is data alone is stored as an image with the type it was stored at, and
/// each strategy's entry is filed under its own key; each closed instance of a
/// polymorphic constant is stored as a `constant_instance` root of its own,
/// with the canonical instantiation's roots; for each use of a name a
/// destructuring scheme alias binds, the variables of the name's scheme are
/// recorded, with a constant's instances at the substitutions checking
/// recorded for those uses and for dispatches to methods bound to polymorphic
/// callable bindings; for each `to_inspect` override whose inspection instance
/// is closed, that use's edge and the constant instances it names are
/// recorded; and value-form bytes literals and files imported as `Str` are
/// stored as images.
/// Version 66 combines version 61 with these: each part holding no function
/// of a stored value holding one is stored as an image of its own, no stored
/// list is stored as packed bytes, and the `zst`, `scalar` and `str`
/// constant store node forms, which no producer writes, are gone.
/// Version 67 combines version 66 with these: a polymorphic constant's
/// instance roots are evaluated by the compilation's own strategy, so a
/// literal argument root records no function-holding flag, and a Solved
/// program's data root is stored as an image at its declared rows' layout.
/// Platform-pairing entries share it.
/// Version 68 records unchanged imported-file ranges in stored images.
/// Version 69 stores a recursive tag union's payload that is a record or
/// tuple through nominal wrappers inline, with its own recursive slots boxed.
/// Version 71 stores a separate base lookup per pattern root and preserves
/// the payload scheme of a destructuring alias across field-kind judgment.
/// Version 72 marks the own root of a top-level binding that always crashes as
/// `valueless`, and resolves its body against no evidence chain.
/// Version 73 stores each capture of a stored function at the capture's own
/// Monotype type, never at a row its program joined it to.
/// Version 74 lists the named row nodes of generalized local scopes as of
/// procedure templates, open ones with another's labels and row variable
/// among them; marks a row tail that holds method requirements; types a
/// polymorphic constant's instance and a literal's conversion at the nominal
/// types their use has; and records the type each destructured use
/// instantiates its declaration's lookup at.
/// Version 75 publishes a top-level constant whose type holds an uncommitted
/// tag tail as a polymorphic constant, with an instance for each type its
/// uses lift the tail's tag union into.
const checked_envelope_version: u32 = 75;

/// Version of the canonicalized-module envelope: its magic, header layout, and
/// body order and alignment. Version 5 rejects builtin-conflicting import
/// bindings and records their uses as explicit errors. Version 6 stores
/// absent optional ids and indices as zero. Version 7 gives the remaining
/// absences explicit representations.
const canonicalized_envelope_version: u32 = 7;

/// The running compiler's admission hash for `entry`.
pub fn entryVersionHash(comptime entry: Entry) [32]u8 {
    return comptime switch (entry) {
        .checked_module => compose(
            "roc-checked-module-entry-v1",
            &.{checked_envelope_version},
            &.{ CheckedModuleArtifact.SERIALIZED_VERSION_HASH, module_env_layout, check.rootLayoutVersionHash(check.CheckingReuse.Serialized, 1), checked_reports_layout },
        ),
        .platform_pairing => compose(
            "roc-platform-pairing-entry-v1",
            &.{checked_envelope_version},
            &.{ CheckedModuleArtifact.SERIALIZED_VERSION_HASH, PlatformPairing.SERIALIZED_VERSION_HASH, checked_reports_layout },
        ),
        .canonicalized_module => compose(
            "roc-canonicalized-module-entry-v1",
            &.{ canonicalized_envelope_version, canonicalized_cache_entry.format_version },
            &.{module_env_layout},
        ),
    };
}

/// Fold a domain tag, the manual versions, and the layout fingerprints, in that
/// order, with FNV-1a, and expand the fold to 32 bytes via splitmix64 so a change
/// to any input perturbs the whole hash.
fn compose(
    comptime domain: []const u8,
    comptime versions: []const u32,
    comptime fingerprints: []const [32]u8,
) [32]u8 {
    @setEvalBranchQuota(100_000);
    var state: u64 = 0xcbf29ce484222325;
    foldBytes(&state, domain);
    for (versions) |version| {
        inline for (0..4) |i| foldByte(&state, @truncate(version >> (i * 8)));
    }
    for (fingerprints) |fingerprint| foldBytes(&state, &fingerprint);

    var result: [32]u8 = undefined;
    var split_state = state;
    inline for (0..4) |lane| {
        split_state = splitmix64(split_state);
        inline for (0..8) |byte_i| {
            result[lane * 8 + byte_i] = @truncate(split_state >> (byte_i * 8));
        }
    }
    return result;
}

fn foldBytes(state: *u64, bytes: []const u8) void {
    for (bytes) |byte| foldByte(state, byte);
}

fn foldByte(state: *u64, byte: u8) void {
    state.* = (state.* ^ byte) *% 0x100000001b3;
}

fn splitmix64(x: u64) u64 {
    var z = x +% 0x9E3779B97F4A7C15;
    z = (z ^ (z >> 30)) *% 0xBF58476D1CE4E5B9;
    z = (z ^ (z >> 27)) *% 0x94D049BB133111EB;
    return z ^ (z >> 31);
}

test "every entry kind has a distinct admission hash" {
    const hashes = [_][32]u8{
        entryVersionHash(.checked_module),
        entryVersionHash(.platform_pairing),
        entryVersionHash(.canonicalized_module),
    };
    for (hashes, 0..) |a, i| {
        for (hashes[i + 1 ..]) |b| try std.testing.expect(!std.mem.eql(u8, &a, &b));
    }
}

test "each admission hash moves with every input it folds" {
    const base_hash = comptime compose("domain", &.{ 1, 2 }, &.{ @splat(3), @splat(4) });
    const variants = comptime [_][32]u8{
        compose("other-domain", &.{ 1, 2 }, &.{ @splat(3), @splat(4) }),
        compose("domain", &.{ 9, 2 }, &.{ @splat(3), @splat(4) }),
        compose("domain", &.{ 1, 9 }, &.{ @splat(3), @splat(4) }),
        compose("domain", &.{ 1, 2 }, &.{ @splat(9), @splat(4) }),
        compose("domain", &.{ 1, 2 }, &.{ @splat(3), @splat(9) }),
        compose("domain", &.{ 1, 2 }, &.{ @splat(4), @splat(3) }),
    };
    for (variants) |variant| try std.testing.expect(!std.mem.eql(u8, &base_hash, &variant));
}

test "module_env_layout golden value" {
    // Tripwire: an *accidental* change to `ModuleEnv.Serialized`'s layout silently
    // invalidates every on-disk module cache. It flips this hash and fails here. On
    // an *intentional* layout change, bump `Constants.CACHE_VERSION` and replace the
    // golden bytes below with the ones this assertion prints.
    const golden: [32]u8 = .{
        0x40, 0x1B, 0x3D, 0x52, 0x0E, 0xC3, 0xBF, 0x64, 0x8A, 0x9D, 0xDD, 0xFD, 0x52, 0x1C, 0xF9, 0xD4,
        0x0A, 0x42, 0xDF, 0xE6, 0xB3, 0x9D, 0xA7, 0xCF, 0xA8, 0x0A, 0x34, 0x44, 0xDA, 0x6E, 0xCC, 0x19,
    };
    try std.testing.expectEqualSlices(u8, &golden, &module_env_layout);
}
