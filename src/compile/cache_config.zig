//! Cache configuration and directory management for the Roc compiler cache system.
//!
//! Resolves the shared native store root and explicit logical cache scopes.
//! Artifact scopes are identity data; only tooling/package paths are directories.

const std = @import("std");
const builtin = @import("builtin");
const compiler_identity = @import("compiler_identity");
const CoreCtx = @import("ctx").CoreCtx;

const Allocator = std.mem.Allocator;

/// Why the environment names no usable cache directory.
pub const CacheDirError = error{
    /// Neither the cache variables nor the home directory variable is set.
    NoHomeDirectory,
    /// `XDG_CACHE_HOME` holds a relative path.
    RelativeXdgCacheHome,
};

const CacheOs = enum { windows, macos, other };

fn cacheOs(os: std.Target.Os.Tag) CacheOs {
    return switch (os) {
        .windows => .windows,
        .macos => .macos,
        .freestanding,
        .other,
        .contiki,
        .fuchsia,
        .hermit,
        .managarm,
        .haiku,
        .hurd,
        .illumos,
        .linux,
        .plan9,
        .rtems,
        .serenity,
        .dragonfly,
        .freebsd,
        .netbsd,
        .openbsd,
        .driverkit,
        .ios,
        .maccatalyst,
        .tvos,
        .visionos,
        .watchos,
        .uefi,
        .@"3ds",
        .wiiu,
        .@"switch",
        .gba,
        .psx,
        .tios,
        .ashetos,
        .ps3,
        .ps4,
        .ps5,
        .psp,
        .vita,
        .emscripten,
        .wasi,
        .amdhsa,
        .amdpal,
        .cuda,
        .mesa3d,
        .nvcl,
        .opencl,
        .opengl,
        .vulkan,
        => .other,
    };
}

/// Cache configuration constants
pub const Constants = struct {
    /// Cache format version. Folded into the module-cache version hash, so bump
    /// this whenever the serialized layout changes in a way the automatic
    /// top-level-field hash can't see (e.g. a node-payload layout edit).
    /// 3: annotation node payload gained mentions/introduces-type-var flags.
    /// 4: numeric suffix metadata was renamed to suffix targets.
    /// 5: nominal record declared-field-order and unnamed padding fields added
    ///    node, diagnostic, and type-annotation payloads.
    /// 6: merge with typed node/static-dispatch payload layout changes.
    /// 7: field-order layout metadata moved from nominal-only to general field-order.
    /// 8: ModuleEnv stores source-relative file-import dependency metadata.
    /// 9: ModuleEnv records runtime-prepared static builtin serialization state.
    /// 10: ModuleEnv common identifiers include Crypto digest and hasher builtin names.
    /// 11: Builtin indices and common identifiers changed for Encoding.Json and Encoding.HttpHeader.
    /// 12: Builtin.Encoding.Json structural encode/parse support changed common identifiers.
    /// 13: ModuleEnv stores deep content identity hashes.
    /// 14: ModuleEnv also stores scheme instantiation evidence records.
    /// 15: Checked encoder_for runtime representation changed serialized compiler state.
    /// 16: Static dispatch constraints carry introducing-site provenance.
    /// 17: Numeral literals carry materialization metadata.
    /// 18: Exact-numeral pipeline: parser-owned numeral digit tables, the
    ///     exact-numeral pattern node, and NumeralInfo constraint payloads.
    /// 19: Annotation node payload records a precomputed `contains_underscore` flag.
    /// 20: Static-data roots and iterator representation metadata changed serialized state.
    /// 21: Nominal declaration table serialized with the type store.
    /// 22: Checked function serialization no longer carries instantiation stamps.
    /// 23: Stored nested functions carry durable local-procedure context identity.
    /// 24: CommonIdents carries the range_exclusive/range_inclusive method idents.
    /// 25: Canonical node storage records where-clause rigid ownership.
    /// 26: ModuleEnv scheme instantiation evidence was renamed to scheme-use evidence.
    /// 27: Empty-row provenance and checked iterator-step topology changed serialized state.
    /// 28: Field access canonicalization no longer contains method or qualified-dispatch fallbacks.
    /// 29: String interpolation constraint metadata moved into the type store.
    /// 30: Checked interpolation nodes retain their explicit dispatcher type variable.
    /// 31: Canonical expression storage includes compiler-derived method nodes.
    /// 32: Builtin indices include width-specific f32 conversion and math wrappers.
    /// 33: Builtin indices, identifiers, and checked layouts include integer SIMD vectors.
    /// 34: Combined the empty-row and interpolation checked-artifact layouts.
    /// 35: Platform requirement roots carry producer-authored dispatch evidence.
    /// 36: Checked iterator procedure identity includes Str.iter_utf8.
    /// 37: Nested procedure sites declare their producer-authored evidence source.
    /// 38: Platform provides entries include their exact platform-local definition.
    /// 39: ModuleEnv stores exact top-level demand dependencies.
    /// 41: Encoding protocol names containers by Roc shape: list, tuple, record, dict.
    /// 42: Checked modules store explicitly rejected static-dispatch obligations.
    /// 43: Checked type stores persist representatives and structural union ranks.
    /// 45: Where-clause owners persist rooted annotation ownership semantics.
    /// 46: Where alias declarations are their own statement kind.
    /// 47: Type descriptors carry the static-dispatch rejection marker.
    /// 48: Source imports retain parser-owned bindings and type-module owners
    ///     instead of reconstructing them from normalized module identities.
    /// 49: Associated lookups retain exact alias-resolution targets in CIR.
    /// 50: Interned literal entries record maximum runtime backing alignment.
    /// 51: Checked dispatch evidence and Boxy runtime metadata changed serialized compiler state.
    /// 52: Optional + defaulted record fields: canonical record annotations
    ///     carry field presence and default expressions, field-access paths
    ///     keep source-ordered required/optional segments, type-store fields
    ///     carry the static kind axis (required/optional/defaulted with a
    ///     default identity; no `absent` state, `present` renamed
    ///     `required`), and checked layouts include field kinds and archived
    ///     defaults (design.md "Field Kinds", "Defaulted Fields").
    /// 53: Generalized checked record fields retain presence-variable identity,
    ///     and const record evidence retains optional source-value types.
    /// 54: Compile-time root requests retain exact checked-root identity.
    /// 55: Record constructors retain exact checker-selected omitted defaults.
    /// 56: Record field presence uses an explicit sentinel representation.
    /// 57: Field-default roots can own their literal-conversion evaluation.
    /// 58: Checked iterator procedure identity includes List.iter_rev, the
    ///     numeric to/until ranges, and the F32/F64 range helpers, with
    ///     to/until carrying producer-specific representations distinct from
    ///     the range helpers they do not delegate to.
    /// 59: Range syntax produces Builtin.Num.Range values, range dispatch uses
    ///     `_to` methods, and stored ranges mint iterator representations while
    ///     numeric range hooks explicitly delegate to that representation.
    /// 60: Checked modules retain explicit rank-1 binding-scheme identities.
    /// 61: Static dispatch constraints no longer serialize checker-local expect regions.
    /// 62: For-loop dispatch plans retain explicit iterator and step type variables.
    /// 63: ModuleEnv retains canonicalization-selected top-level and value-binding definitions.
    /// 64: Compile-time root selection rejects values containing callables.
    /// 65: A hosted entry written without a module resolves to the platform
    ///     module's own declaration.
    /// 66: Record expressions carry a span of unset (`name: _`) fields.
    /// 67: Checked record expressions carry their unset field labels.
    /// 68: `??` defaults restricted to nominal backing records (new diagnostic).
    /// 69: Defaults are any pure expression; the not-literal diagnostic became
    ///     the CAN default-cycle diagnostic.
    /// 70: Serialized canonicalization diagnostics retain the explicit codec
    ///     family for internal builtin types.
    /// 71: Annotation node payload packs its boolean flags into one byte and
    ///     records the source region of the annotated name.
    /// 72: Checked binding schemes serialize generated-codec relations that
    ///     downstream specializations must revalidate.
    /// 73: Generated codec contracts retain structural body shapes and mark
    ///     specialization-conditional method capabilities.
    /// 74: Canonicalization warns on a `?` applied to a function's return
    ///     value (new diagnostic).
    /// 75: Checked dispatch data drops symbolic constraint-callable evidence
    ///     and records recursive resolved references explicitly.
    /// 76: Scheme uses record their substitution; schemes record their
    ///     quantified variables and each evidence parameter its slot.
    /// 77: Evidence parameters record their constraint callable type.
    /// 78: Procedure templates record their root evidence.
    /// 79: Recursive-reference provenance is separate from shared scheme uses.
    /// 80: CIR has an explicit mutable-binder pattern and binding-name warning
    ///     diagnostic node tags.
    /// 81: Stored functions retain callable-path dispatch evidence across
    ///     reusable compile-time values.
    /// 82: Literal dispatch plans retain their enclosing pattern-failure
    ///     expression without increasing the serialized plan size.
    /// 83: Where methods retain their complete type annotation in CIR.
    /// 84: Literal patterns record their exact failure owner, including
    ///     statements and definitions as well as expressions.
    /// 85: Scheme codec requirements retain instantiation and synthetic-owner
    ///     classifications across checked-environment rechecks.
    /// 86: Hoisted-root pruning resolves associated lookup identities through
    ///     the expression's owning module, including imported callable bodies.
    /// 87: Pure function types carry no effect dependencies; unifying an
    ///     effect-polymorphic function with a pure one makes each dependency
    ///     pure.
    /// 88: CIR retains exact source occurrences for mutable binding writes.
    /// 89: Literal patterns retain their equality callable and failure owner
    ///     in a pattern-only context.
    /// 90: Scheme-use evidence belongs to explicit value and dispatch edges;
    ///     type applications no longer publish spurious value-use records.
    /// 93: A mismatched `if`/`match` branch or return value is reported at and
    ///     poisons the expression producing its value, leaving the expected
    ///     result type intact.
    /// 94: Hosted declarations must have effectful function types and keep
    ///     their hosted type variables intact.
    /// 95: Tag unions in annotation output positions are implicitly open
    ///     (polarity): extensionless unions there carry an anonymous flex
    ///     extension, while alias declaration bodies and where-method
    ///     signatures store a rigid deferral marker resolved per use site.
    ///     Scheme-use records distinguish per-use where-method signature
    ///     copies from evidence-bearing instantiations, and checked dispatch
    ///     plans retain independent-callable/nested-evidence-reuse flags.
    /// 96: Serialized `SafeMultiList` columns hold live rows only (capacity ==
    ///     len) instead of a capacity-sized region, and every persisted byte is
    ///     declared: `Node.Payload` variants fill the union exactly and
    ///     `NumeralLiteral` declares its trailing bytes.
    /// 97: Record types always carry an explicit extension variable; a record
    ///     update's base row is an ordinary record whose tail is a flex var.
    /// 98: Checked procedure template tables publish the templates whose
    ///     evaluation can reach code checking replaced with a runtime error.
    /// 99: Calls of non-function values report a dedicated diagnostic, and
    ///     a call to an in-flight recursive def whose annotation is an alias
    ///     of a function type classifies its effect through the alias.
    /// 100: A static-dispatch obligation whose where-method signature is
    ///      erroneous is recorded as rejected on every receiver.
    /// 101: Canonicalization caches source-local output and defers imported
    ///      names, including literal suffixes, until imports finish checking.
    /// 102: Generated-codec method roles identify subject types modulo
    ///      transparent aliases, so subjects spelled through different aliases
    ///      of one type share a role.
    /// 103: A use of an annotated binding's predeclared scheme is recorded
    ///      against the binding's own scheme, never the predeclared copy.
    /// 104: Generated-codec calls carry no conditional flag; a derived record
    ///      parser always adds `MissingRequiredField(Str)` to its error row.
    /// 105: A generated-codec call for a derived nominal application the walk
    ///      already covers names the derivation that covers it.
    /// 106: A stored nested-function use records its scheme substitution and
    ///      the checked instance its containing value stores.
    /// 107: An expression that did not parse canonicalizes to a runtime error
    ///      carrying `expr_syntax_error`, and the canonicalize diagnostic tags
    ///      no stage produces are gone.
    /// 108: A source expression or statement replaced by a runtime error stays
    ///      readable to source tooling.
    /// 109: Every source node replaced by a runtime error, patterns included,
    ///      stays readable through the node store's `replaced_source_nodes`,
    ///      named by the `.malformed` payload.
    /// 110: Expect roots reaching checked errors are ineligible for execution,
    ///      including errors in referenced procedures and constants.
    /// 111: Checked type keys refer to each context-free subtree by its own
    ///      key, use one-byte tags and varint integers, and a synthetic
    ///      function over composed children shares its source key.
    /// 112: `for` nodes carry their `ForKind`, `ForLoopDispatchPlan` records its
    ///      dispatched method names, and common idents include `Builtin.Stream`.
    /// 113: `Stream` is a checked builtin nominal, so every module interns its
    ///      unqualified and fully qualified type names as common identifiers.
    /// 114: Combined with the Stream loop format, derived-method markers record
    ///      their owner type declaration, and a type-rooted dispatch call can
    ///      dispatch on an explicit type var. Version 113 is reserved for the
    ///      separate Stream builtin change.
    /// 115: Combine derived-method and Stream dispatch metadata with 32-bit
    ///      representation counts, offsets, and discriminants.
    /// 116: Combine Stream builtin identity with derived-method dispatch metadata.
    /// 117: A type variable's rank is a full word, since valid source can nest
    ///      generalization scopes past any narrower bound.
    /// 118: Combine full-word type variable ranks with 32-bit representation
    ///      counts, offsets, and discriminants.
    /// 119: Checked type keys are computed by the shared key engine: equal
    ///      recursive types share one key however they are unrolled, type
    ///      variables are written as relative references, and a child is
    ///      referred to by its key plus the variables it shares.
    /// 120: Checking records each `to_inspect` method's use at result `Str`,
    ///      and a method registry entry carries that use's instance type and
    ///      evidence.
    /// 121: Raw alias types record the source argument boundary before their
    ///      hidden polarity parameters.
    /// 122: Builtin indices include the Encoding and Json declarations.
    /// 123: Exposed-item import checks carry local binding identities and exact
    ///      source regions; main-type exposures are errors.
    /// 125: Checked modules drop checked-error reachability templates, and
    ///      compile-time values and test results record checked-error crashes.
    /// 126: Evidence paths store shared prefixes instead of complete paths.
    /// 127: Type descriptors mark declared nominal backing structure.
    /// 128: Module environments carry no package-qualified module name, and
    ///      checked procedure names use the module's own name.
    /// 129: Interpolation plans validate segments before assembling values.
    /// 130: Recursive value bindings, erased row evidence, and row-default
    /// constraint discharge are explicit in checked artifacts.
    /// 131: If-expression metadata records source, and, or or origin instead
    ///      of a boolean warning flag.
    /// 132: Scheme-use records of replayed uses name their source's
    ///      substitution.
    /// 133: Type descriptor flags mark deferred requirement callables.
    /// 134: Hoisted roots record an unannotated top-level value that always
    ///      crashes as a valueless binding.
    /// 135: Canonicalization warns on redundant returns recorded by parsing.
    /// 136: Folded dispatch relations carry explicit target substitutions.
    /// 137: Module environments persist diagnostic host-return provenance.
    /// 138: Hosted Try errors no longer widen implicitly at question operators.
    /// 139: Literal dispatch plans store an optional conversion function, absent
    ///      for a proved concrete builtin numeral.
    /// 140: Stored closure captures record whether each is a lexical capture
    ///      or a top-level compile-time root's recursive binding.
    /// 141: Checked bodies gain the `row_coerce` expression form (design.md
    ///      "Row Coercion Primitive").
    /// 142: Module environments record the uses of top-level values that read
    ///      the value through a row coercion.
    /// 143: Module environments record row-coerced callees and the definitions
    ///      whose bodies closed an annotated open result row.
    /// 144: Annotation polarity flips through function argument positions, so a
    ///      callback's result row is generated closed and its argument row open.
    /// 145: Checked modules publish compile-time roots no compilation
    ///      demanded as unevaluated, with every evaluated root's reads.
    /// 146: Annotations record an erroneous generated type, and procedure
    ///      templates record whether their signature reaches every scheme
    ///      variable.
    /// 147: Canonical node payloads are encoded from their payload field types.
    /// 148: Low-level op numbering covers only ops that lowering produces.
    /// 149: A stored checked runtime error keeps its evaluated operands in a
    ///      field of their own.
    /// 150: `str_from_utf8`'s builtin call takes only the `Try` discriminant
    ///      and error-record field offsets.
    /// 151: an import's exposed items record the declaration import
    ///      resolution selected for them.
    /// 152: a nested procedure site records whether its module's source
    ///      calls it at exactly one site.
    /// 153: a package or platform header's qualified exposures record a
    ///      deferred reference, and canonical diagnostics gain
    ///      `public_type_not_defined`.
    /// 154: Type stores keep each slot's kind in a column beside its payload,
    ///      and numeric literal facts in a table that static dispatch
    ///      constraints index.
    /// 155: Identifier stores assign serial indices, keep each name's end
    ///      offset and probe fingerprints in columns of their own, and drop
    ///      the per-identifier attribute column.
    /// 156: Type stores keep each derived map payload selection in a table
    ///      keyed by its callable's class instead of on every static
    ///      dispatch constraint.
    /// 157: canonical diagnostics drop `execution_requires_app_or_default_app`,
    ///      and file-level diagnostics store no region.
    /// 158: Module environments record row-coerced results in place of
    ///      row-coerced callees and closed-result definitions.
    /// 159: a module records which top-level definitions' calls can invoke a
    ///      function value they do not name, and its strict-demand relation
    ///      follows function values and every selected dispatch; type stores
    ///      keep interpolation metadata in a table that static dispatch
    ///      constraints index.
    /// 160: procedure templates record how much of each quantified variable
    ///      their bodies demand.
    /// 161: generated codec derivations record the renaming their snapshot
    ///      applied to every type that holds a variable.
    /// 162: modules publish checking interfaces and imported callable eligibility.
    /// 163: producer-owned declaration slots and stored checking diagnostics.
    /// 164: sorted array builders serialize zeroed entry padding and an
    ///      integer offset that the cache validator checks.
    /// 165: compile-time reads persist placement and semantic root identity.
    /// 175: platform invocation scheme uses and deferred diagnostic captures.
    /// 176: type-store columns serialize independently in declared field order.
    /// 177: checked-module entries store reproducible checking and evaluation
    ///      reports beside body-local type context arguments, per-use
    ///      anonymous structure and generated-codec recurrences.
    /// 178: checked-module entries combine independently serialized type-store
    ///      columns with body-local type context arguments, per-use anonymous
    ///      structure and generated-codec recurrences.
    /// 179: selected hoisted roots store their optional ids in four bytes.
    /// 180: stored function recipes name modules the storing module imports.
    /// 181: type stores list the names of their optional and defaulted fields
    ///      once, and anonymous structure nothing visible can lift or widen is
    ///      shared by every use instead of copied per use.
    /// 183: module envs store their string-literal dedup table, the import
    ///      store's lookup table and the type store's written flags.
    /// 184: combines the independent 179 and 183 entry changes.
    /// 185: combines the independent 181 and 184 entry changes.
    /// 186: combines the independently merged 183 and 185 entry layouts.
    /// 187: CIR external nominal construction and pattern nodes record which
    ///      index space their module refers to, and a reserved-module-name
    ///      diagnostic node is added.
    /// 188: a serialized module env records the BLAKE3 digest of its source,
    ///      and module identities, cache keys and file-dependency content
    ///      hashes are computed from source digests; a flex variable records
    ///      whether it is a deferred literal's type. Includes the 187 changes.
    /// 189: checked artifacts store their type, scheme, blob and proc-base
    ///      interning tables; combines with the independent 187 entry change.
    /// 190: type tags record whether they are in their row only because `match`
    ///      branch patterns asked for them.
    /// 191: includes both the 188 changes (source digests, deferred-literal
    ///      flex variables) and the 190 changes (pattern-only type tags).
    /// 191: combines the independent 189 and 190 entry changes.
    /// 192: combines the two independent 191 entries, so it includes the 188,
    ///      189 and 190 changes.
    /// 192: literal argument roots record their edge owner as their own root
    ///      source and hold no expression.
    /// 193: combines the two independent 192 entries.
    /// 193: a `return` in its function's result position canonicalizes to its
    ///      operand rather than to a return node.
    /// 193: on top of the 192 entry layout, uncommitted record and tag tails
    ///      replace per-use structure, checked variables record uncommitted
    ///      record tails, type stores list no widening field names, quantified
    ///      record tails are restricted at every use, record pattern tails are
    ///      marked, nominal declarations record padding, method requirements on
    ///      open rows are held on the row variable for the whole record or tag
    ///      union, and snapshots record which value a requirement is about.
    /// 194: combines the two independent 193 entries.
    /// 194: a Boxy lambda's type table refers to its creator's table instead
    ///      of repeating its creator's inputs, in needs lists, stored function
    ///      recipes and compiler-only function metadata.
    /// 194: combines the two independent 193 entries.
    /// 195: combines the three independent 194 entries.
    /// 194: checked artifacts index their compile-time roots by pattern.
    /// 196: combines the 194 entry above with the 195 entry.
    /// 194: two independent entries. A type descriptor is stored as a 16-byte
    ///      row: one word of kind, flags, a flex's literal marker, two
    ///      generalization marks that are always clear in a stored row and a
    ///      14-bit rank, and a payload of three words. A type store interns
    ///      the identities of its nominal types and aliases, which their
    ///      descriptors name by row, and every vars range has its length in
    ///      the pool slot just before it, so a stored descriptor keeps only a
    ///      range's start. And checked artifacts index their compile-time
    ///      roots by pattern.
    /// 195: combines the two independent 194 entries.
    /// 197: combines the 196 entry with the 195 entry above, and a stored
    ///      descriptor's word packs its flags by kind.
    /// 195: unary `!` canonicalizes to its own node and checks as a dispatch
    ///      of the operand's `not` method.
    /// 198: combines the 197 entry with the 195 entry above.
    /// 199: combines the 198 entry above with selected hoisted roots
    ///      recording whether a kept root reads their binding, and checked
    ///      artifacts listing the value-form expressions their bodies keep.
    /// 194: procedure templates record whether their scheme holds an
    ///      uncommitted tag tail and list their signature's named row nodes,
    ///      and generalized local scopes record whether their scheme holds an
    ///      uncommitted tag tail.
    /// 199: combines the 198 entry with the 194 entry above.
    /// 200: two independent entries. Checked bindings and stored constant
    ///      types carry no iterator representation fields; and, separately,
    ///      a combination of the two independent 199 entries.
    /// 201: unary `!` canonicalizes to a call to `Bool.not`, on top of the 200
    ///      entry that combines the 199 entries.
    /// 202: combines the 201 entry with the 200 entry that removes iterator
    ///      representation fields.
    /// 203: hoist-root selection judges every closed expression by whether
    ///      its type holds a function, and a payload-free tag is no root.
    /// 204: combines the 203 entry with checked envelope versions 51 and 52
    ///      (compile-time roots the checked-value writer completes when they
    ///      read only constants it completes, and builtin-conflicting import
    ///      bindings rejected).
    /// 205: selected data hoists carry their callable-slot proof and validation
    /// candidates survive until request eligibility is known.
    /// 206: absent optional ids and indices are stored as zero.
    /// 207: each module records the top-level value definition that owns each
    /// of its nodes.
    /// 208: remaining absences in backend, runtime and module data are explicit.
    /// 209: each module records its numeral-node index.
    /// 210: a default app records its `echo!` among its hosted definitions.
    /// 211: each module's node store records which expressions are
    /// literal-only.
    /// 212: a type store keeps each slot's kind in its payload word, and a
    /// sealed store keeps only the descriptors and pool entries its classes
    /// reach.
    /// 213: whole-file literal nodes name their file dependency.
    /// 215: an access with nothing after its dot is a runtime error that
    /// evaluates its receiver.
    /// 216: each module records the capture slots of its top-level expects'
    /// final expressions.
    /// 217: generated codec calls record their explicit dict key route.
    /// 218: each expect statement records whether it is an `expect` or an
    /// `expect!`.
    /// 219: nominal declarations record whether their tag list ends with `..`.
    /// 220: reassignment statements record the source form that produced them
    /// (`=` or a var update call), and the var update call diagnostics.
    /// 221: a type store marks the tail a non-exhaustive nominal type's value
    /// gives a plain tag row it becomes, and a rank is 13 bits.
    /// 222: each module records which of its top-level expects record their
    /// intermediate values.
    /// 223: each module carries the types and names its importers read.
    /// 224: a selected hoisted root records the range of destructure validations
    /// inside its expression.
    /// 225: each module lists the declarations in its function bodies that
    /// have no implementation, separately from its definitions.
    /// 226: a deferred import reference can ask whether an alias shadows an
    /// imported type, and records where that type's import is written.
    /// 227: a read of a `var` from inside another function is a runtime error
    /// with its own diagnostic, so no closure captures a `var`.
    /// 228: each module records the component comparisons of its derived
    /// `is_eq`s and `to_hash`es whose evidence a type alone may not determine.
    /// 229: a rejected reference to a local value from a function inside its own
    /// definition has a diagnostic of its own.
    /// 230: each codec requirement a binding scheme captured records whether
    /// it is validation-only.
    /// 231: CommonIdents carries the builtin Hasher's qualified ident.
    /// 232: a module can record what each derived method it publishes needs
    /// from its type's parameters.
    pub const CACHE_VERSION = 232;
};

/// Configuration for the Roc cache system.
///
/// This struct controls whether the cache is used, where it is stored, and
/// whether its statistics are printed.
pub const CacheConfig = struct {
    enabled: bool = true,
    /// When false, reads still work but new entries are not written.
    write_enabled: bool = true,
    cache_dir: ?[]const u8 = null, // null = use default
    verbose: bool = false, // Print cache statistics
    roc_ctx: CoreCtx = undefined,

    const Self = @This();

    /// Get the default cache directory for the current platform.
    ///
    /// This implementation matches the Rust roc_cache_dir() function:
    /// - Respects XDG_CACHE_HOME if set, rejecting a relative path
    /// - Falls back to ~/.cache/roc on Unix and %APPDATA%\Roc on Windows
    /// - Uses "roc" on Unix and "Roc" on Windows as the cache dir name
    pub fn getDefaultCacheDir(self: Self, allocator: Allocator) (Allocator.Error || CacheDirError)![]u8 {
        // ROC_CACHE_DIR selects the cache root ahead of platform defaults.
        // Useful for test isolation and CI on any OS.
        if (try nonEmptyEnvVar(self.roc_ctx, allocator, "ROC_CACHE_DIR")) |roc_dir| return roc_dir;

        // Respect XDG_CACHE_HOME if set
        if (try xdgCacheHome(self.roc_ctx, allocator)) |xdg_cache| {
            defer allocator.free(xdg_cache);
            return std.fs.path.join(allocator, &[_][]const u8{ xdg_cache, getCacheDirName() });
        }

        // Fall back to platform defaults
        const home_env = switch (cacheOs(builtin.target.os.tag)) {
            .windows => "APPDATA",
            .macos, .other => "HOME",
        };
        const home_dir = (try nonEmptyEnvVar(self.roc_ctx, allocator, home_env)) orelse return error.NoHomeDirectory;
        defer allocator.free(home_dir);

        return switch (cacheOs(builtin.target.os.tag)) {
            .macos => std.fs.path.join(allocator, &[_][]const u8{ home_dir, "Library", "Caches", getCacheDirName() }),
            .windows => std.fs.path.join(allocator, &[_][]const u8{ home_dir, getCacheDirName() }),
            .other => std.fs.path.join(allocator, &[_][]const u8{ home_dir, ".cache", getCacheDirName() }),
        };
    }

    /// Get the effective cache directory, using default if none specified.
    pub fn getEffectiveCacheDir(self: Self, allocator: Allocator) (Allocator.Error || CacheDirError)![]u8 {
        if (self.cache_dir) |dir| {
            return allocator.dupe(u8, dir);
        } else {
            return self.getDefaultCacheDir(allocator);
        }
    }

    /// Get the version-specific cache directory.
    ///
    /// This isolates cache entries by compiler version to prevent
    /// conflicts when switching between compiler versions.
    pub fn getVersionCacheDir(self: Self, allocator: Allocator) (Allocator.Error || CacheDirError)![]u8 {
        const base_dir = try self.getEffectiveCacheDir(allocator);
        defer allocator.free(base_dir);

        const version_dir = try getCompilerVersionDir(allocator);
        defer allocator.free(version_dir);

        return std.fs.path.join(allocator, &[_][]const u8{ base_dir, version_dir });
    }

    /// Logical checked-artifact scope within this compiler compatibility identity.
    pub fn getCheckedArtifactCacheDir(self: Self, allocator: Allocator) (Allocator.Error || CacheDirError)![]u8 {
        const version_dir = try self.getVersionCacheDir(allocator);
        defer allocator.free(version_dir);

        return std.fs.path.join(allocator, &[_][]const u8{ version_dir, "mod" });
    }

    /// Exact platform/app composition results, separate from reusable modules.
    pub fn getPlatformPairingCacheDir(self: Self, allocator: Allocator) (Allocator.Error || CacheDirError)![]u8 {
        const version_dir = try self.getVersionCacheDir(allocator);
        defer allocator.free(version_dir);
        return std.fs.path.join(allocator, &.{ version_dir, "pair" });
    }

    /// Logical canonicalized-module scope.
    ///
    /// Separate from the checked-artifact directory because the two caches key
    /// their entries on different inputs: a canonicalized entry names one
    /// module's source alone, while a checked entry names a module together
    /// with its imports' checked keys.
    pub fn getCanonicalizedModuleCacheDir(self: Self, allocator: Allocator) (Allocator.Error || CacheDirError)![]u8 {
        const version_dir = try self.getVersionCacheDir(allocator);
        defer allocator.free(version_dir);

        return std.fs.path.join(allocator, &[_][]const u8{ version_dir, "can" });
    }

    /// Get the module source cache directory for tooling-owned materialized sources.
    pub fn getModuleCacheDir(self: Self, allocator: Allocator) (Allocator.Error || CacheDirError)![]u8 {
        const version_dir = try self.getVersionCacheDir(allocator);
        defer allocator.free(version_dir);

        return std.fs.path.join(allocator, &[_][]const u8{ version_dir, "src" });
    }

    /// Get the cache entries directory (alias for module cache dir).
    pub fn getCacheEntriesDir(self: Self, allocator: Allocator) (Allocator.Error || CacheDirError)![]u8 {
        return self.getModuleCacheDir(allocator);
    }
};

/// Per-cache counters of a `CacheManager`'s hits, misses, invalidations and
/// stores, which tests read. Only compilers that track them (see
/// `CacheManager.tracks_stats`) keep them. They are shared between the
/// coordinator and worker threads, so they are only ever recorded through the
/// manager's `record*For` methods, which hold its stats mutex.
pub const CacheStats = struct {
    /// Checked-module cache counters. These keep their original meaning: they
    /// count only checked-artifact entries.
    hits: u64 = 0,
    misses: u64 = 0,
    invalidations: u64 = 0,
    stores: u64 = 0,
    store_failures: u64 = 0,
    bytes_read: u64 = 0,
    bytes_written: u64 = 0,

    /// Canonicalized-module cache counters, parallel to the checked ones above.
    canonicalized_hits: u64 = 0,
    canonicalized_misses: u64 = 0,
    canonicalized_invalidations: u64 = 0,
    canonicalized_stores: u64 = 0,
    canonicalized_store_failures: u64 = 0,
    canonicalized_bytes_read: u64 = 0,
    canonicalized_bytes_written: u64 = 0,

    const Self = @This();

    /// Which cache an operation belongs to. Every recording call names one, so
    /// no counter is shared between caches.
    pub const Kind = enum { checked, canonicalized };

    /// Record a cache hit for one cache.
    pub fn recordHitFor(self: *Self, kind: Kind, bytes_read: u64) void {
        switch (kind) {
            .checked => {
                self.hits += 1;
                self.bytes_read += bytes_read;
            },
            .canonicalized => {
                self.canonicalized_hits += 1;
                self.canonicalized_bytes_read += bytes_read;
            },
        }
    }

    /// Record a cache miss for one cache.
    pub fn recordMissFor(self: *Self, kind: Kind) void {
        switch (kind) {
            .checked => self.misses += 1,
            .canonicalized => self.canonicalized_misses += 1,
        }
    }

    /// Record a cache invalidation for one cache.
    pub fn recordInvalidationFor(self: *Self, kind: Kind) void {
        switch (kind) {
            .checked => self.invalidations += 1,
            .canonicalized => self.canonicalized_invalidations += 1,
        }
    }

    /// Record a successful cache store for one cache.
    pub fn recordStoreFor(self: *Self, kind: Kind, bytes_written: u64) void {
        switch (kind) {
            .checked => {
                self.stores += 1;
                self.bytes_written += bytes_written;
            },
            .canonicalized => {
                self.canonicalized_stores += 1;
                self.canonicalized_bytes_written += bytes_written;
            },
        }
    }

    /// Record a failed cache store for one cache.
    pub fn recordStoreFailureFor(self: *Self, kind: Kind) void {
        switch (kind) {
            .checked => self.store_failures += 1,
            .canonicalized => self.canonicalized_store_failures += 1,
        }
    }
};

/// Get the platform-specific cache directory name.
/// Returns "roc" on Unix and "Roc" on Windows (matches Rust implementation).
pub fn getCacheDirName() []const u8 {
    return switch (cacheOs(builtin.target.os.tag)) {
        .windows => "Roc",
        .macos, .other => "roc",
    };
}

/// Get a compiler version-specific directory name.
///
/// Uses an explicit namespace prefix followed by the owning compiler's content
/// identity. Older compilers recognize bare hexadecimal directories as legacy
/// caches and delete them, so the prefix also preserves concurrent-version use.
/// The directory spelling does not change semantic compatibility or cache keys.
pub fn getCompilerVersionDir(allocator: Allocator) Allocator.Error![]u8 {
    return std.fmt.allocPrint(allocator, "compat-{s}", .{compiler_identity.compiler_compatibility_id});
}

/// An environment variable's value, or null when it is unset or empty. An
/// empty value counts as unset (as the XDG spec says), since joining it would
/// put the cache in whatever directory the compiler runs from.
pub fn nonEmptyEnvVar(ctx: CoreCtx, allocator: Allocator, key: []const u8) Allocator.Error!?[]u8 {
    const value = ctx.getEnvVar(key, allocator) catch |err| switch (err) {
        error.OutOfMemory => return error.OutOfMemory,
        error.EnvironmentVariableMissing => return null,
    };
    if (value.len == 0) {
        allocator.free(value);
        return null;
    }
    return value;
}

/// What an XDG base directory variable holds. The XDG Base Directory spec
/// requires an absolute path, since a relative one would name a different
/// directory for every directory the compiler runs from.
pub const XdgBaseDir = union(enum) {
    unset,
    absolute: []u8,
    relative: []u8,

    pub fn read(ctx: CoreCtx, allocator: Allocator, key: []const u8) Allocator.Error!XdgBaseDir {
        const value = (try nonEmptyEnvVar(ctx, allocator, key)) orelse return .unset;
        return if (std.fs.path.isAbsolute(value)) .{ .absolute = value } else .{ .relative = value };
    }
};

/// The environment variable holding the XDG base directory for caches.
pub const xdg_cache_home_env_var = "XDG_CACHE_HOME";

/// The XDG base directory for caches, or null when it is unset. Every cache
/// location derived from `XDG_CACHE_HOME` is derived from this path.
pub fn xdgCacheHome(ctx: CoreCtx, allocator: Allocator) (Allocator.Error || error{RelativeXdgCacheHome})!?[]u8 {
    switch (try XdgBaseDir.read(ctx, allocator, xdg_cache_home_env_var)) {
        .unset => return null,
        .absolute => |path| return path,
        .relative => |path| {
            allocator.free(path);
            return error.RelativeXdgCacheHome;
        },
    }
}

/// Environment for the empty-variable cache test: every cache variable is set
/// but empty, except HOME.
fn emptyCacheEnvVar(_: ?*anyopaque, _: std.Io, key: []const u8, allocator: Allocator) CoreCtx.GetEnvVarError![]u8 {
    if (std.mem.eql(u8, key, "HOME")) return allocator.dupe(u8, "/home/user");
    return allocator.dupe(u8, "");
}

test "getDefaultCacheDir treats empty environment variables as unset" {
    if (comptime cacheOs(builtin.target.os.tag) != .other) return error.SkipZigTest;
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    var ctx = CoreCtx.testing(std.testing.allocator, arena.allocator());
    ctx.vtable.getEnvVar = &emptyCacheEnvVar;
    const config = CacheConfig{ .roc_ctx = ctx };
    const dir = try config.getDefaultCacheDir(arena.allocator());
    try std.testing.expectEqualStrings("/home/user/.cache/roc", dir);
}

/// Environment for the relative-path cache test: `XDG_CACHE_HOME` is relative
/// and HOME names a usable directory.
fn relativeXdgEnvVar(_: ?*anyopaque, _: std.Io, key: []const u8, allocator: Allocator) CoreCtx.GetEnvVarError![]u8 {
    if (std.mem.eql(u8, key, "HOME")) return allocator.dupe(u8, "/home/user");
    if (std.mem.eql(u8, key, xdg_cache_home_env_var)) return allocator.dupe(u8, "relcache");
    return error.EnvironmentVariableMissing;
}

test "getDefaultCacheDir rejects a relative XDG_CACHE_HOME" {
    var ctx = CoreCtx.testing(std.testing.allocator, std.testing.allocator);
    ctx.vtable.getEnvVar = &relativeXdgEnvVar;
    const config = CacheConfig{ .roc_ctx = ctx };
    try std.testing.expectError(error.RelativeXdgCacheHome, config.getDefaultCacheDir(std.testing.allocator));
}
