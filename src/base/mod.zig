//! Basic types that are useful throughout the compiler.
const std = @import("std");
const builtin = @import("builtin");

/// Shared declaration polarity equations for AST and CIR producers.
pub const annotation_positions = @import("annotation_positions.zig");

pub const SExprTree = @import("SExprTree.zig");
pub const structural_observe = @import("structural_observe.zig");
pub const TextRankCache = @import("TextRankCache.zig");
pub const Ident = @import("Ident.zig");
pub const Region = @import("Region.zig");
pub const StringLiteral = @import("StringLiteral.zig");
pub const LowLevel = @import("LowLevel.zig").LowLevel;
pub const LowLevelBuiltins = @import("LowLevelBuiltins.zig");
/// Structural rules for `LowLevel.rcEffect()` rows, enforced over the whole
/// table by the comptime block below.
pub const rc_effect_rules = @import("rc_effect_rules.zig");
/// The source type, destination type, and mode of each numeric conversion
/// low-level, parsed from its name.
pub const numeric_conversion = @import("numeric_conversion.zig");

comptime {
    rc_effect_rules.assertTableConforms();
    numeric_conversion.assertTableConforms();
}

pub const RegionInfo = @import("RegionInfo.zig");
pub const SourceLoc = @import("source_loc.zig").SourceLoc;
pub const SourceFileEntry = @import("source_loc.zig").SourceFileEntry;
pub const StagedSourceMap = @import("source_loc.zig").StagedSourceMap;
pub const Scratch = @import("Scratch.zig").Scratch;
pub const parallel = @import("parallel.zig");
pub const post_check_task_executor = @import("post_check_task_executor.zig");
pub const ConcurrentU64 = @import("ConcurrentU64.zig").ConcurrentU64;
pub const SmallStringInterner = @import("SmallStringInterner.zig");

pub const invariant = @import("invariant.zig").invariant;
/// Whether this build checks what a cache entry it reads contains, beyond
/// the length its file records at both ends: Debug builds only (design.md
/// "Cache storage"). Every other property of an entry is a compiler
/// invariant, so a content check that fails calls `invariant`.
pub const checks_cache_contents = builtin.mode == .debug;
/// Tests that pin a compiler invariant firing, by running the violation in a
/// child copy of the test binary.
pub const death_test = @import("death_test.zig");
pub const expect_err_message = @import("expect_err_message.zig");
/// Per-thread record of in-flight compiler work, printed when the compiler
/// crashes.
pub const ice_context = @import("ice_context.zig");
/// What every thread is executing and since when, readable from any thread:
/// the report Roc prints when interrupted.
pub const in_progress = @import("in_progress.zig");
/// The exhaustive classification of each phase-state field against the
/// phase's definitional frames.
pub const state_discipline = @import("state_discipline.zig");
pub const SerialStringInterner = @import("SerialStringInterner.zig");
pub const InternedBytes = @import("InternedBytes.zig");
pub const SpecializationStrategy = @import("SpecializationStrategy.zig").SpecializationStrategy;
pub const TypeDigestHasher = @import("TypeDigestHasher.zig");
pub const recursive_digest = @import("recursive_digest.zig");
/// SHA-256 on the CPU's SHA-256 instructions, interchangeable with `std.crypto.hash.sha2.Sha256`.
pub const Sha256 = @import("sha256.zig").Sha256;
pub const ModuleIdentity = @import("module_identity.zig");
/// BLAKE3-256 of one input file's bytes, computed once per file read.
pub const SourceDigest = @import("SourceDigest.zig");

/// Single-threaded arena allocator, re-exported from `collections` for callers
/// that already depend on `base`.
pub const SingleThreadArena = @import("collections").SingleThreadArena;

/// Allocator that refuses in-place growth, re-exported from `collections`.
pub const DeterministicAllocator = @import("collections").DeterministicAllocator;
pub const memory_fault = @import("memory_fault.zig");
pub const process_memory = @import("process_memory.zig");
pub const signal_handler = @import("signal_handler.zig");
pub const stack_budget = @import("stack_budget.zig");
pub const eval_stack = @import("eval_stack.zig");
pub const stack_overflow = @import("stack_overflow.zig");

pub const target = @import("target.zig");
pub const DataSpan = @import("DataSpan.zig").DataSpan;

pub const CommonEnv = @import("CommonEnv.zig");
/// Exact Unicode bidi-control source policy and visible display helpers.
pub const bidi = @import("bidi.zig");
pub const source_utils = @import("source_utils.zig");
pub const read_file_failure = @import("read_file_failure.zig");
pub const module_path = @import("module_path.zig");
pub const url = @import("url.zig");
pub const typo = @import("typo.zig");
/// Default expanded-size cap for platform and CLI URL bundles.
pub const max_bundle_expanded_bytes: u64 = 512 * 1024 * 1024;
pub const roc_version = @import("roc_version.zig");
pub const doc_comment = @import("doc_comment.zig");
/// Canonical byte encodings shared across compiler stages.
pub const byte_encoding = @import("byte_encoding.zig");
/// Strict line-oriented text records for on-disk compiler metadata.
pub const line_record = @import("line_record.zig");

/// Allocator wrapper that recycles freed large blocks instead of unmapping them.
pub const LargeBlockAllocator = @import("LargeBlockAllocator.zig").LargeBlockAllocator;
/// Logical CPU counts used to size worker pools.
pub const cpu_count = @import("cpu_count.zig");
/// Developer-only environment variables, read only by compilers built with developer diagnostics.
pub const dev_diagnostics = @import("dev_diagnostics.zig");
/// Settings only tests may change; production builds fix them at compile time.
pub const TestSwitch = @import("test_switch.zig").TestSwitch;

/// The compiler's allocator for requests of up to 32 KiB.
pub const SmallBlockAllocator = @import("SmallBlockAllocator.zig");

var default_small_blocks: SmallBlockAllocator = .init;
var default_large_blocks: LargeBlockAllocator(defaultBackingGpa()) = .{};

/// The Debug-build allocator wrapper that makes stale borrows fail; see
/// `src/stale_borrow_allocator.zig`.
pub const StaleBorrowAllocator = @import("stale_borrow_allocator");

var default_stale_borrow: if (StaleBorrowAllocator.available) StaleBorrowAllocator else void =
    if (StaleBorrowAllocator.available) StaleBorrowAllocator.init(default_large_blocks.allocator(), .{}) else {};

/// Whether small requests go to `SmallBlockAllocator`: on targets without libc,
/// and where it measures faster than libc's malloc (musl and macOS).
const uses_small_block_pool = builtin.target.os.tag != .freestanding and
    (!builtin.link_libc or builtin.target.abi.isMusl() or builtin.target.os.tag.isDarwin());

fn defaultBackingGpa() std.mem.Allocator {
    if (uses_small_block_pool) return default_small_blocks.allocator();
    if (builtin.target.os.tag == .freestanding) return std.heap.wasm_allocator;
    return std.heap.c_allocator;
}

/// Non-tracing storage for Roc values during in-process evaluation. Sharing
/// the compiler's small-block pool lets execution reuse pages freed by lowering.
pub fn runtimeBytesAllocator() std.mem.Allocator {
    if (uses_small_block_pool) return default_small_blocks.allocator();
    if (builtin.target.os.tag == .freestanding) return std.heap.wasm_allocator;
    return std.heap.smp_allocator;
}

/// The default general-purpose allocator for the current target (fast, not leak-checking).
/// Large blocks are recycled by `LargeBlockAllocator`. Smaller requests go to
/// `SmallBlockAllocator` on macOS, on musl and on targets without libc; with
/// any other libc they go to libc's malloc. Freestanding targets use
/// wasm_allocator. Debug builds off freestanding wrap it in
/// `StaleBorrowAllocator`.
pub fn defaultGpa() std.mem.Allocator {
    if (builtin.target.os.tag == .freestanding) return std.heap.wasm_allocator;
    if (StaleBorrowAllocator.available) return default_stale_borrow.allocator();
    return default_large_blocks.allocator();
}

test {
    const ident = @import("Ident.zig");
    const module_path_mod = @import("module_path.zig");
    std.testing.refAllDecls(ident);
    std.testing.refAllDecls(TextRankCache);
    std.testing.refAllDecls(@import("LargeBlockAllocator.zig"));
    std.testing.refAllDecls(SmallBlockAllocator);
    std.testing.refAllDecls(cpu_count);
    std.testing.refAllDecls(dev_diagnostics);
    std.testing.refAllDecls(TypeDigestHasher);
    std.testing.refAllDecls(recursive_digest);
    std.testing.refAllDecls(@import("sha256.zig"));
    std.testing.refAllDecls(module_path_mod);
    std.testing.refAllDecls(@import("roc_version.zig"));
    std.testing.refAllDecls(@import("typo.zig"));
    std.testing.refAllDecls(line_record);
    std.testing.refAllDecls(@import("source_loc.zig"));
}

/// Whether a function calls itself.
pub const Recursive = enum {
    NotRecursive,
    Recursive,
    /// Functions that only recurse at the very end of the function body,
    /// meaning they can be converted to loops when compiled.
    TailRecursive,
};

/// The manner in which a function was called, useful for giving better feedback to users.
pub const CalledVia = enum {
    /// Normal function application, e.g. `foo(bar)`
    apply,
    /// Calling with an operator, e.g. `(1 + 2)`
    binop,
    /// Logical negation `!foo`, desugared to a call to builtin Bool.not.
    unary_op,
    /// This call is the result of desugaring string interpolation,
    /// e.g. "${first} ${last}" is transformed into `Str.concat(Str.concat(first, " "))` last.
    string_interpolation,
    /// This call is the result of desugaring a map2-based Record Builder field. e.g.
    /// ```roc
    /// { Try.parallel <-
    ///     foo: get("a"),
    ///     bar: get("b"),
    /// }
    /// ```
    /// is transformed into
    /// ```roc
    /// Try.parallel(get("a"), get("b"), (|foo, bar | { foo, bar }))
    /// ```
    record_builder,
};

/// Represents a value written as-is in a Roc source file.
pub const Literal = union(enum) {
    Int: IntLiteral,
    Float: FracLiteral,
    Bool: bool,
    Str: StringLiteral.Idx,
    /// A crash with a textual message describing why a crash occurred.
    Crash: StringLiteral.Idx,
};

/// An integer number literal.
pub const IntLiteral = union(enum) {
    I8: i8,
    U8: u8,
    I16: i16,
    U16: u16,
    I32: i32,
    U32: u32,
    I64: i64,
    U64: u64,
    I128: i128,
    U128: u128,
};

/// A fractional number literal.
pub const FracLiteral = union(enum) {
    F32: f32,
    F64: f64,
    // We represent Dec as a large integer divided by 10^18, which is the maximum
    // number of decimal places that allow lossless conversion of U64 to Dec.
    Dec: u128,
};

/// An integer or fractional number literal.
pub const Numeral = union(enum) {
    Int: IntLiteral,
    Frac: FracLiteral,
};

test "base tests" {
    std.testing.refAllDecls(@import("byte_encoding.zig"));
    std.testing.refAllDecls(@import("CommonEnv.zig"));
    std.testing.refAllDecls(@import("ConcurrentU64.zig"));
    std.testing.refAllDecls(@import("DataSpan.zig"));
    std.testing.refAllDecls(@import("eval_stack.zig"));
    std.testing.refAllDecls(@import("death_test.zig"));
    if (StaleBorrowAllocator.available) std.testing.refAllDecls(@import("stale_borrow_test.zig"));
    std.testing.refAllDecls(@import("Ident.zig"));
    std.testing.refAllDecls(@import("ice_context.zig"));
    std.testing.refAllDecls(@import("in_progress.zig"));
    std.testing.refAllDecls(@import("InternedBytes.zig"));
    std.testing.refAllDecls(@import("LowLevel.zig"));
    std.testing.refAllDecls(@import("memory_fault.zig"));
    std.testing.refAllDecls(@import("module_identity.zig"));
    std.testing.refAllDecls(@import("SourceDigest.zig"));
    std.testing.refAllDecls(@import("parallel.zig"));
    std.testing.refAllDecls(post_check_task_executor);
    std.testing.refAllDecls(@import("Region.zig"));
    std.testing.refAllDecls(@import("RegionInfo.zig"));
    std.testing.refAllDecls(@import("rc_effect_rules.zig"));
    std.testing.refAllDecls(@import("signal_handler.zig"));
    std.testing.refAllDecls(@import("Scratch.zig"));
    std.testing.refAllDecls(@import("state_discipline.zig"));
    std.testing.refAllDecls(@import("expect_err_message.zig"));
    std.testing.refAllDecls(@import("SExprTree.zig"));
    std.testing.refAllDecls(@import("structural_observe.zig"));
    std.testing.refAllDecls(@import("SerialStringInterner.zig"));
    std.testing.refAllDecls(@import("SmallStringInterner.zig"));
    std.testing.refAllDecls(@import("SpecializationStrategy.zig"));
    std.testing.refAllDecls(@import("source_utils.zig"));
    std.testing.refAllDecls(@import("stack_overflow.zig"));
    std.testing.refAllDecls(@import("StringLiteral.zig"));
    std.testing.refAllDecls(@import("table_storage_death_test.zig"));
    std.testing.refAllDecls(@import("target.zig"));
    std.testing.refAllDecls(@import("annotation_positions.zig"));
    std.testing.refAllDecls(@import("url.zig"));
    std.testing.refAllDecls(@import("doc_comment.zig"));
}

/// A struct field's name and type, as `std.meta.fields` once reported them.
pub const StructFieldInfo = struct { name: [:0]const u8, type: type };

/// The fields of struct type `T` for comptime iteration.
pub fn structFields(comptime T: type) [@typeInfo(T).@"struct".field_names.len]StructFieldInfo {
    const info = @typeInfo(T).@"struct";
    var fields: [info.field_names.len]StructFieldInfo = undefined;
    for (info.field_names, info.field_types, 0..) |name, field_type, index| {
        fields[index] = .{ .name = name, .type = field_type };
    }
    return fields;
}
