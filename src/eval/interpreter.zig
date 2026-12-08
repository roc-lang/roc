//! Statement-only LIR interpreter.
//!
//! Evaluates proc-root, post-RC LIR directly, producing concrete runtime values.
//! All evaluation follows explicit `CFStmt` control flow and explicit RC ops.
//!
//! RC boundary:
//! - builtin/runtime callbacks in this file may perform primitive-internal RC
//! - explicit `.incref` / `.decref` / `.free` statement handlers may execute RC
//! - all ordinary eval paths are forbidden from deciding ownership policy

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const layout_mod = @import("layout");
const lir = @import("lir");
const LIR = lir.LIR;
const LirStore = lir.LirStore;
const GuardedList = LirStore.GuardedList;
const CheckedArithmetic = lir.CheckedArithmetic;
const lir_value = @import("value.zig");
const ValueStack = @import("value_stack.zig");
const rc_conformance = @import("rc_conformance.zig");
const backend = @import("backend");
const host_trampoline = @import("host_trampoline.zig");
const builtins = @import("builtins");
const boxy = @import("boxy_runtime");
const numeric_conversion = base.numeric_conversion;
const sljmp = @import("sljmp");
const build_options = @import("build_options");
const RocTarget = @import("roc_target").RocTarget;
const is_freestanding = builtin.target.os.tag == .freestanding;

/// Comptime-gated tracing for the interpreter eval loop.
/// Enabled via `-Dtrace-eval=true`. Zero cost when disabled.
const trace = struct {
    const enabled = if (@hasDecl(build_options, "trace_eval")) build_options.trace_eval else false;

    fn log(comptime fmt: []const u8, args: anytype) void {
        if (comptime enabled) {
            debugPrint("[interp] " ++ fmt ++ "\n", args);
        }
    }
};

/// Comptime-gated tracing for refcount operations.
/// Enabled via `-Dtrace-refcount=true`. Zero cost when disabled.
const trace_rc = struct {
    const enabled = if (@hasDecl(build_options, "trace_refcount")) build_options.trace_refcount else false;

    fn log(comptime fmt: []const u8, args: anytype) void {
        if (comptime enabled) {
            debugPrint("[rc] " ++ fmt ++ "\n", args);
        }
    }
};

const debugPrint = if (is_freestanding)
    struct {
        fn print(comptime _: []const u8, _: anytype) void {}
    }.print
else
    struct {
        fn print(comptime fmt: []const u8, args: anytype) void {
            std.debug.print(fmt, args);
        }
    }.print;

const Allocator = std.mem.Allocator;
const LirProcSpecId = LIR.LirProcSpecId;
const LirProcSpec = LIR.LirProcSpec;
const CFStmtId = LIR.CFStmtId;
const InlineScopeId = LIR.InlineScopeId;
const LocalId = LIR.LocalId;
const LocalSpan = LIR.LocalSpan;
const Layout = layout_mod.Layout;
const Value = lir_value.Value;
const LayoutHelper = lir_value.LayoutHelper;
const RocDec = builtins.dec.RocDec;
const dev_wrappers = builtins.dev_wrappers;

// Builtin types for direct dispatch
const RocStr = builtins.str.RocStr;
const RocList = builtins.list.RocList;
const RocOps = builtins.host_abi.RocOps;
const TypeDesc = boxy.TypeDesc;
const UpdateMode = builtins.utils.UpdateMode;
const crash_boundary_mod = @import("crash_boundary.zig");
const JmpBuf = sljmp.JmpBuf;
const setjmp = sljmp.setjmp;
const longjmp = sljmp.longjmp;

/// Failed inline `expect` observed during one interpreter evaluation.
pub const ExpectFailure = struct {
    message: []const u8,
    region: base.Region,
    /// Resolved location of the failing `expect` statement. Its file entry
    /// names the declaring module, so the failure is never rendered against
    /// another module's source (source inlined across modules, e.g. `??`
    /// field defaults materialized per specialization).
    loc: base.SourceLoc,
};

/// Environment for interpreter-managed RocOps forwarding.
///
/// These callbacks forward through the RocOps for the current host entry while
/// retaining local bookkeeping for crash and expect messages so hosts that care
/// can inspect the last message after evaluation. A retained interpreter
/// rebinds this pointer when the host invokes one of its callables later.
///
/// A Roc crash is never forwarded to the caller's `roc_crashed`: that callback
/// never returns, and the interpreter has to unwind its own state first. The
/// crash is recorded here and surfaces as `error.Crash`; whoever embeds the
/// interpreter decides how to deliver it.
const InterpreterRocEnv = struct {
    allocator: Allocator,
    crashed: bool = false,
    crash_message: ?[]const u8 = null,
    runtime_error_message: ?[]const u8 = null,
    expect_message: ?[]const u8 = null,
    expect_failures: std.ArrayList(ExpectFailure) = .empty,
    expect_err_message: ?[]const u8 = null,
    expect_err_region: ?base.Region = null,
    jmp_buf: JmpBuf = undefined,
    active_jmp_buf: ?*JmpBuf = null,
    caller_roc_ops: *RocOps,

    fn init(allocator: Allocator, caller_roc_ops: *RocOps) InterpreterRocEnv {
        return .{
            .allocator = allocator,
            .caller_roc_ops = caller_roc_ops,
        };
    }

    fn deinit(self: *InterpreterRocEnv) void {
        if (self.crash_message) |msg| self.allocator.free(msg);
        if (self.expect_message) |msg| self.allocator.free(msg);
        self.clearExpectFailures();
        self.expect_failures.deinit(self.allocator);
        if (self.expect_err_message) |msg| self.allocator.free(msg);
    }

    /// Reset the static buffer—call once at the start of a full evaluation.
    fn resetForEval(self: *InterpreterRocEnv) void {
        self.crashed = false;
        if (self.crash_message) |msg| self.allocator.free(msg);
        self.crash_message = null;
        self.runtime_error_message = null;
        if (self.expect_message) |msg| self.allocator.free(msg);
        self.expect_message = null;
        self.clearExpectFailures();
        if (self.expect_err_message) |msg| self.allocator.free(msg);
        self.expect_err_message = null;
        self.expect_err_region = null;
    }

    /// Reset just the crash state before calling a builtin that might crash.
    fn resetCrash(self: *InterpreterRocEnv) void {
        self.crashed = false;
    }

    fn installJumpBuf(self: *InterpreterRocEnv, jmp_buf: *JmpBuf) ?*JmpBuf {
        const prev = self.active_jmp_buf;
        self.active_jmp_buf = jmp_buf;
        return prev;
    }

    fn restoreJumpBuf(self: *InterpreterRocEnv, prev: ?*JmpBuf) void {
        self.active_jmp_buf = prev;
    }

    fn currentRocOps(self: *InterpreterRocEnv) *RocOps {
        return self.caller_roc_ops;
    }

    /// Record a Roc crash. A message that cannot be copied leaves
    /// `crash_message` null, which `LirInterpreter.crashError` reports as
    /// running out of memory.
    fn recordCrash(self: *InterpreterRocEnv, msg: []const u8) void {
        self.crashed = true;
        // A crash an erased callable re-delivers carries the recorded
        // message itself, so the copy is made before the old one is freed.
        const copy = self.allocator.dupe(u8, msg) catch null;
        if (self.crash_message) |old| self.allocator.free(old);
        self.crash_message = copy;
    }

    fn clearExpectFailures(self: *InterpreterRocEnv) void {
        for (self.expect_failures.items) |failure| {
            self.allocator.free(failure.message);
        }
        self.expect_failures.clearRetainingCapacity();
    }

    fn recordExpectFailure(self: *InterpreterRocEnv, msg: []const u8, region: base.Region, loc: base.SourceLoc) Allocator.Error!void {
        const owned_msg = try self.allocator.dupe(u8, msg);
        errdefer self.allocator.free(owned_msg);
        try self.expect_failures.append(self.allocator, .{
            .message = owned_msg,
            .region = region,
            .loc = loc,
        });
    }

    /// Report an allocation failure as a Roc crash and unwind to the eval
    /// boundary via the active jump buffer. A caller host whose allocator can
    /// fail reaches this through `OutOfMemoryUnwind`, because host allocation
    /// callbacks never return null (see `host_abi.RocOps.roc_alloc`).
    fn crashAllocationFailed(self: *InterpreterRocEnv) noreturn {
        self.recordCrash("ran out of memory");
        const active_jmp_buf = self.active_jmp_buf orelse {
            debugPrint(
                "LIR/interpreter invariant violated: allocation failed without an active jump buffer\n",
                .{},
            );
            if (is_freestanding) {
                @trap();
            } else {
                std.process.abort();
            }
        };
        self.active_jmp_buf = null;
        longjmp(active_jmp_buf, 1);
    }

    fn rocAllocFn(ops: *RocOps, length: usize, alignment: usize) callconv(.c) *anyopaque {
        const self: *InterpreterRocEnv = @ptrCast(@alignCast(ops.env));
        const caller_roc_ops = self.currentRocOps();
        const ptr = caller_roc_ops.roc_alloc(caller_roc_ops, length, alignment);
        trace_rc.log("alloc(fwd): ptr=0x{x} size={d} align={d}", .{ @intFromPtr(ptr), length, alignment });
        return ptr;
    }

    fn rocDeallocFn(ops: *RocOps, ptr: *anyopaque, alignment: usize) callconv(.c) void {
        const self: *InterpreterRocEnv = @ptrCast(@alignCast(ops.env));
        trace_rc.log("dealloc: ptr=0x{x} align={d}", .{ @intFromPtr(ptr), alignment });
        const caller_roc_ops = self.currentRocOps();
        caller_roc_ops.roc_dealloc(caller_roc_ops, ptr, alignment);
    }

    fn rocReallocFn(ops: *RocOps, ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
        const self: *InterpreterRocEnv = @ptrCast(@alignCast(ops.env));
        const caller_roc_ops = self.currentRocOps();
        const old_ptr = ptr;
        const new_ptr = caller_roc_ops.roc_realloc(caller_roc_ops, ptr, new_length, alignment);
        trace_rc.log("realloc(fwd): old=0x{x} new=0x{x} size={d}", .{ @intFromPtr(old_ptr), @intFromPtr(new_ptr), new_length });
        return new_ptr;
    }

    fn rocDbgFn(ops: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
        const self: *InterpreterRocEnv = @ptrCast(@alignCast(ops.env));
        const caller_roc_ops = self.currentRocOps();
        caller_roc_ops.roc_dbg(caller_roc_ops, bytes, len);
    }

    fn rocExpectFailedFn(ops: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
        const self: *InterpreterRocEnv = @ptrCast(@alignCast(ops.env));
        const caller_roc_ops = self.currentRocOps();
        caller_roc_ops.roc_expect_failed(caller_roc_ops, bytes, len);
        const source = bytes[0..len];
        if (self.expect_message == null) {
            self.expect_message = self.allocator.dupe(u8, source) catch null;
        }
    }

    fn rocCrashedFn(ops: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
        const self: *InterpreterRocEnv = @ptrCast(@alignCast(ops.env));
        self.deliverCrash(bytes[0..len]);
    }

    /// Record a Roc crash and unwind to the active jump buffer.
    fn deliverCrash(self: *InterpreterRocEnv, msg: []const u8) noreturn {
        self.recordCrash(msg);
        const active_jmp_buf = self.active_jmp_buf orelse {
            debugPrint(
                "LIR/interpreter invariant violated: roc_crashed fired without an active jump buffer\n",
                .{},
            );
            if (is_freestanding) {
                @trap();
            } else {
                std.process.abort();
            }
        };
        self.active_jmp_buf = null;
        longjmp(active_jmp_buf, 1);
    }
};

/// Lets a caller host whose allocator can fail turn that failure into a Roc
/// crash that unwinds this interpreter's current evaluation, since the host's
/// allocation callbacks must not return to Roc without an allocation.
pub const OutOfMemoryUnwind = struct {
    roc_env: *InterpreterRocEnv,

    pub fn unwind(self: OutOfMemoryUnwind) noreturn {
        self.roc_env.crashAllocationFailed();
    }
};

/// Interprets statement-only LIR procs directly.
pub const Interpreter = struct {
    const LirInterpreter = @This();
    /// Debug-build-only call-depth guard. Release builds of the compiler must
    /// never constrain what compile-time evaluation (or interpreted execution)
    /// can do, including how deeply it recurses—an arbitrary depth budget
    /// would make well-formed programs compile in Debug and fail in release,
    /// or vice versa. In release builds recursion is bounded only by actual
    /// native stack memory. Exhausting it is reported by whoever owns the
    /// executing thread: compile-time evaluation runs on compiler threads
    /// covered by the stack overflow guard in `src/base`, while runtime
    /// interpretation runs in the shim/app process, where stack-overflow
    /// reporting belongs to the platform host. The Debug check exists to turn
    /// runaway recursion into a deterministic Roc crash with this
    /// interpreter's context attached instead of a native fault. See
    /// design.md ("Compile-Time Evaluation And Static Storage").
    const max_call_depth: usize = 1024;
    const stack_overflow_message = crash_boundary_mod.STACK_OVERFLOW_MESSAGE;
    /// Debug value-shape validation stops descending past this many nested
    /// values; deeper structures are legal (TRMC builds arbitrarily long
    /// lists) but walking them would overflow the native stack.
    const max_debug_value_depth: usize = 64;
    /// ... and stops after visiting this many heap cells in one walk: a wide
    /// balanced tree fits entirely inside the depth cap, and re-walking it on
    /// every assignment turns O(n) programs quadratic.
    const max_debug_value_visits: usize = 16;
    pub const erased_callable_context_alignment: usize = builtins.erased_callable.capture_alignment;

    pub const ExpectObserver = struct {
        context: *anyopaque,
        observe: *const fn (*anyopaque, LIR.ExpectSiteId, bool) void,
    };

    const ErasedCallableCaptureDrop = enum(u8) {
        none,
        rc_helper,
        /// A dynamic capture record whose first word is its own descriptor.
        desc,
    };

    pub const ErasedCallableInterpreterContext = extern struct {
        owner: ?*Retained,
        interpreter: *LirInterpreter,
        proc_id: u32,
        drop_layout_plus_one: u32,
        capture_value_offset: u32,
        drop_kind: u8,
        padding: [3]u8,
    };

    pub const erased_callable_context_capture_offset: usize =
        std.mem.alignForward(usize, @sizeOf(ErasedCallableInterpreterContext), erased_callable_context_alignment);

    allocator: Allocator,
    store: *const LirStore,
    layout_store: *const layout_mod.Store,
    helper: LayoutHelper,
    /// Values a statement computes before it stores its result in a frame
    /// local. Each statement releases what earlier statements of its frame
    /// left here, so scratch use is bounded by the deepest chain of
    /// statements still running, not by how many statements have run.
    scratch: ValueStack,
    /// Frame storage: each procedure activation's locals and `ptr_alloca`
    /// cells, released when the activation ends.
    frame_stack: ValueStack,
    /// Owned copy of what the pending call (`pending_erased` or
    /// `pending_dyn`) reads, which outlives the statement and frame that
    /// deferred the call. Driving the call copies it out first, so the call
    /// it leaves pending can replace it.
    pending_storage: std.ArrayListAlignedUnmanaged(u8, .@"16") = .empty,
    /// The arguments of a frame-replacing call, between the frame that makes
    /// it ending and the callee's frame beginning.
    tail_call_storage: std.ArrayListAlignedUnmanaged(u8, .@"16") = .empty,
    /// Scratch of hosted calls: argument offsets and the C-ABI lowering. A
    /// host may call back into Roc and make further hosted calls, so the
    /// arena is reset, keeping its capacity, only when the outermost hosted
    /// call returns.
    hosted_call_arena: base.SingleThreadArena,
    hosted_call_depth: u32 = 0,
    /// RocOps environment for builtin dispatch.
    roc_env: *InterpreterRocEnv,
    roc_ops: RocOps,
    hosted_call_handler: ?HostedCallHandler,
    expect_observer: ?ExpectObserver = null,
    /// Borrowed literal backings. Values the interpreter returns point into
    /// these bytes, so their owner must outlive every such value, just as a
    /// native program's readonly data outlives its calls.
    static_strings: backend.StaticStringData.View,
    /// Resolved immutable values indexed directly by compact `StaticDataId`.
    static_data: []const usize,
    /// Direct slot lookup per entered procedure: a frame local's slot is
    /// `slot_of.get(id - base)`, absent for ids outside the frame.
    /// An index is built the first time a procedure is entered and is checked
    /// against the frame-local span it was built from, so a procedure whose
    /// frame locals are rewritten gets a fresh index.
    frame_slot_indexes: collections.DenseMap(LirProcSpecId, FrameSlotIndex),
    /// Debug-only validation state for `box_alloc_zeroed` cells while their
    /// payload is intentionally zero-filled during recursive value construction.
    inflight_zeroed_box_payloads: std.AutoHashMapUnmanaged(usize, void) = .{},
    /// Bound recursive function-call depth so the interpreter reports a Roc crash
    /// instead of overflowing the native stack.
    call_depth: usize = 0,
    /// An erased call a deferred tail call left for whoever awaits its
    /// procedure's result. It owns one reference to its closure.
    pending_erased: ?PendingErasedCall = null,
    /// A dynamic erased call a deferred tail call left pending, as the
    /// native runtime records one: its closure, one reference to which it
    /// owns, and a copy of its argument record in `pending_storage`.
    pending_dyn: ?PendingDynCall = null,
    /// Set while an erased call is entering its callee, so that callee can
    /// tell this caller, which makes pending calls, from any other.
    erased_caller_drives: bool = false,
    /// Active proc call stack for the current evaluation.
    call_stack: std.ArrayList(LirProcSpecId),
    /// Call stack captured at the first failed exit in the current evaluation.
    failed_call_stack: std.ArrayList(LirProcSpecId),
    active_proc_id: ?LirProcSpecId = null,
    /// The LIR statement currently being interpreted. Its source location,
    /// region, and inline scope are read from the store when needed.
    active_stmt_id: ?CFStmtId = null,
    /// Source location captured when the current evaluation first failed.
    failed_stmt_loc: base.SourceLoc = base.SourceLoc.none,
    /// Checked source region captured when the current evaluation first failed.
    failed_stmt_region: base.Region = base.Region.zero(),
    /// Virtual source frame captured with the failed statement location.
    failed_stmt_inline_scope: InlineScopeId = InlineScopeId.none,
    /// The crash statement that ended the current evaluation, if one did.
    failed_crash_stmt: ?LIR.CFStmtId = null,
    /// Heap-pinned owner used by host-facing integrations whose erased
    /// callables can outlive the evaluation that created them.
    retained_owner: ?*Retained = null,
    /// The result storage a call passes to a callee whose result is dynamic,
    /// between the call and the callee's activation binding it.
    pending_dyn_result: ?[*]u8 = null,
    /// The caller's active `ScopedArena` passed across a `pass_arena` call
    /// boundary until the callee's activation binds it.
    pending_arena: ?*builtins.scoped_arena.ScopedArena = null,
    /// Stack of frame-owned `ScopedArena`s currently alive in `frame_stack`,
    /// drained on `longjmp` crash unwind so arena slabs never leak.
    active_owned_arenas: std.ArrayListUnmanaged(*builtins.scoped_arena.ScopedArena) = .empty,
    /// Set once any `.stack_frame` or `.scoped_arena` allocation occurs during
    /// the current evaluation so debug `rc_conformance` never reads a missing
    /// heap refcount header before a non-heap pointer.
    has_non_heap_allocs: bool = false,

    pub const Error = @import("layout_runtime.zig").Error;

    /// Explicit hosted-call data produced by LIR and the interpreter's ABI
    /// packing. Integrations consume this without reconstructing hosted
    /// identities or guessing dispatch-table order. As at every hosted ABI
    /// boundary, the handler owns each refcounted argument. It must explicitly
    /// move, retain, or release that ownership; LIR ARC has already emitted the
    /// ownership transfer and the interpreter must not make another RC decision.
    pub const HostedCall = struct {
        symbol: []const u8,
        dispatch_index: u32,
        args: []const u8,
        arg_layouts: []const layout_mod.Idx,
        arg_offsets: []const u32,
        ret: []u8,
        ret_layout: layout_mod.Idx,
        layouts: *const layout_mod.Store,
    };

    pub const HostedCallHandler = struct {
        context: *anyopaque,
        dispatch: *const fn (*anyopaque, HostedCall) Error!void,
    };

    /// Runs the static erased callables of one interpreter static-data image.
    /// A caller of the erased-callable ABI supplies only its own RocOps and the
    /// capture pointer, so each callable reaches its owner through the
    /// `StaticCallableHeader` stored in its capture, never through the
    /// caller's RocOps.
    pub const StaticCallableOwner = struct {
        context: ?*anyopaque,
        call: *const fn (?*anyopaque, InterpretedCallable, *RocOps, ?[*]u8, ?[*]const u8, ?[*]u8, *?*const anyopaque) void,

        /// The owner of an image whose consumer has not yet named one.
        pub const unbound: StaticCallableOwner = .{ .context = null, .call = callUnbound };

        /// Run callables on `interpreter`, which outlives every holder of a
        /// value in the image.
        pub fn forInterpreter(interpreter: *LirInterpreter) StaticCallableOwner {
            return .{ .context = interpreter, .call = callOnInterpreter };
        }

        fn callUnbound(_: ?*anyopaque, _: InterpretedCallable, ops: *RocOps, _: ?[*]u8, _: ?[*]const u8, _: ?[*]u8, _: *?*const anyopaque) void {
            ops.crash("static interpreted callable's image has no owner");
        }

        fn callOnInterpreter(raw: ?*anyopaque, callable: InterpretedCallable, ops: *RocOps, ret: ?[*]u8, args: ?[*]const u8, reuse: ?[*]u8, out_desc: *?*const anyopaque) void {
            const interpreter: *LirInterpreter = @ptrCast(@alignCast(raw.?));
            interpreter.callInterpreterErasedCallable(callable, ops, ret, args, reuse, out_desc) catch |err| interpreter.crashErasedCallable(null, ops, err, .call);
        }
    };

    /// Owns static erased callables for a program whose interpreters are
    /// created per call, such as a platform host's shim: a host may invoke a
    /// callable after the provided root that returned it has finished. Each
    /// call runs on a fresh retained interpreter bound to the caller's RocOps.
    /// Everything this names must live as long as the image it owns.
    pub const StaticCallableProgram = struct {
        callable_owner: StaticCallableOwner,
        parts: Parts,

        pub const Parts = struct {
            allocator: Allocator,
            store: *const LirStore,
            layout_store: *const layout_mod.Store,
            static_strings: backend.StaticStringData.View,
            static_addresses: []const usize,
            synchronization_io: std.Io,
        };

        pub fn bind(self: *StaticCallableProgram, parts: Parts) void {
            self.* = .{ .callable_owner = .{ .context = self, .call = call }, .parts = parts };
        }

        fn call(raw: ?*anyopaque, callable: InterpretedCallable, ops: *RocOps, ret: ?[*]u8, args: ?[*]const u8, reuse: ?[*]u8, out_desc: *?*const anyopaque) void {
            const parts = &@as(*const StaticCallableProgram, @ptrCast(@alignCast(raw.?))).parts;
            const retained = Retained.create(
                parts.allocator,
                parts.store,
                parts.layout_store,
                parts.static_strings,
                ops,
                parts.synchronization_io,
            ) catch {
                ops.crash("static interpreted callable could not initialize the LIR interpreter");
            };
            retained.enter();
            const interpreter = &retained.interpreter;
            interpreter.setStaticData(parts.static_addresses);
            interpreter.callInterpreterErasedCallable(callable, ops, ret, args, reuse, out_desc) catch |err| interpreter.crashErasedCallable(retained, ops, err, .call);
            leaveAndReleaseErasedCallableOwner(retained);
        }
    };

    /// Interpreter-private ownership trailer inside a static callable's capture.
    pub const StaticCallableHeader = extern struct {
        owner: *const StaticCallableOwner,
        proc_id: u32,
        padding: u32 = 0,
    };

    /// Byte offset from a static erased callable's allocation start to its
    /// payload: the allocation's refcount header at payload alignment.
    pub const static_callable_payload_offset: usize =
        std.mem.alignForward(usize, @sizeOf(usize), builtins.erased_callable.payload_alignment);

    pub fn staticCallableHeader(capture_ptr: [*]u8) *const StaticCallableHeader {
        const payload = builtins.erased_callable.payloadPtr(capture_ptr - builtins.erased_callable.capture_offset);
        return @ptrCast(@alignCast(capture_ptr + payload.capture_size - @sizeOf(StaticCallableHeader)));
    }

    /// Native stack overflow is not caught here: see `max_call_depth`.
    const CrashBoundary = crash_boundary_mod.CrashBoundary(InterpreterRocEnv, false);

    fn enterCrashBoundary(self: *LirInterpreter) CrashBoundary {
        self.roc_env.resetCrash();
        return CrashBoundary.init(self.roc_env);
    }

    const LocalSlot = struct {
        /// Runtime-safety builds use `unassigned_value` until the local is assigned.
        val: Value = unassigned_value,

        /// No allocation and no zero-sized sentinel offset is ever at this
        /// address, so it marks a slot whose local has no value yet.
        const unassigned_value: Value = .{ .ptr = @ptrFromInt(1) };

        fn assigned(self: LocalSlot) bool {
            return self.val.ptr != unassigned_value.ptr;
        }
    };

    /// See `frame_slot_indexes`.
    const FrameSlotId = enum(u32) { _ };
    const FrameSlotColumn = collections.OptionalIndexColumn(FrameSlotId);

    const FrameSlotIndex = struct {
        /// The frame-local span this index was built from; absent while it
        /// is not built.
        span: collections.OptionalStruct(LIR.LocalSpan, "start"),
        base: u32,
        slot_of: FrameSlotColumn,
        /// The slots of the frame's zero-sized locals.
        zst_slots: []u32 = &.{},
        /// Per slot: where the local's bytes live in the frame's storage, and
        /// how many there are.
        storage_offsets: []u32 = &.{},
        storage_sizes: []u32 = &.{},
        storage_size: usize = 0,
        storage_alignment: layout_mod.RocAlignment = .@"1",
        /// The slots of the frame's `frame`- and `frame_callable`-storage
        /// dynamic locals, whose bytes the procedure's `frame_alloc` places.
        dyn_frame_slots: []u32 = &.{},
        /// The storage of each frame packing (`PackedErasedFnData.frame`),
        /// sorted by statement.
        frame_callables: []FrameCallableSlot = &.{},
        /// The reusable per-statement payload storage of each `.stack_frame`
        /// box allocation (`box_box` / `box_alloc_zeroed`), sorted by statement.
        stack_box_slots: []FrameCallableSlot = &.{},

        fn deinit(self: *FrameSlotIndex, allocator: Allocator) void {
            allocator.free(self.frame_callables);
            allocator.free(self.stack_box_slots);
            self.slot_of.deinit(allocator);
            allocator.free(self.zst_slots);
            allocator.free(self.dyn_frame_slots);
            allocator.free(self.storage_offsets);
            allocator.free(self.storage_sizes);
        }
    };

    /// Where in its frame's storage one frame packing builds its callable:
    /// the callable's refcount word sits just before `offset +
    /// frame_callable_prefix`, its data pointer.
    const FrameCallableSlot = struct {
        stmt: CFStmtId,
        offset: u32,
    };

    /// Bytes of frame-callable storage before the callable's data pointer,
    /// whose last word is the refcount word.
    const frame_callable_prefix: u32 = builtins.erased_callable.payload_alignment;

    const Frame = struct {
        proc_id: LirProcSpecId,
        ret_layout: layout_mod.Idx,
        /// Whether an erased call made this activation, which then makes
        /// whatever call the activation leaves pending.
        caller_drives: bool = false,
        /// The proc's frame locals, sorted by id; `slots` is parallel to it.
        locals: LirStore.StoreSpanBorrow(LocalId, "local_ids"),
        /// The proc's slot index (see `frame_slot_indexes`).
        slot_base: u32,
        slot_of: FrameSlotColumn.View,
        /// The proc's join points, sorted by id.
        join_points: LirStore.StoreSpanBorrow(LIR.JoinPoint, "join_points"),
        slots: []LocalSlot,
        /// Each local owns its bytes here, at the offset its slot names.
        /// Assigning a local copies the value in, so a local's value never
        /// depends on storage some other statement owns.
        storage: [*]u8,
        storage_offsets: []const u32,
        storage_sizes: []const u32,
        /// See `FrameSlotIndex.dyn_frame_slots`.
        dyn_frame_slots: []const u32,
        /// See `FrameSlotIndex.frame_callables`.
        frame_callables: []const FrameCallableSlot,
        /// See `FrameSlotIndex.stack_box_slots`.
        stack_box_slots: []const FrameCallableSlot,
        /// The result storage the caller passed, for a procedure whose result
        /// is dynamic (`LirProcSpec.dyn_result`).
        dyn_result: ?[*]u8 = null,
        /// Active `ScopedArena` for this activation (either caller-passed or
        /// frame-owned when `!takes_caller_arena and mark_count > 0`).
        arena: ?*builtins.scoped_arena.ScopedArena = null,
        /// True when this activation owns `arena` and must deinit it on exit.
        owns_arena: bool = false,
        /// Per-mark-slot snapshots captured by `arena_enter` and restored by
        /// `arena_exit`.
        marks: []builtins.scoped_arena.Mark = &.{},
        /// The top of `frame_stack` before this frame was pushed.
        stack_mark: ValueStack.Mark,

        fn findSlotIndex(self: *const Frame, local_id: LocalId) ?usize {
            const id = @backingInt(local_id);
            if (id < self.slot_base) return null;
            const offset = id - self.slot_base;
            if (offset >= self.slot_of.len()) return null;
            return if (self.slot_of.get(offset)) |slot| @backingInt(slot) else null;
        }

        fn joinPoint(self: *const Frame, join_point_id: LIR.JoinPointId) ?LIR.JoinPoint {
            var low: usize = 0;
            var high: usize = self.join_points.len;
            const target = @backingInt(join_point_id);
            while (low < high) {
                const mid = low + (high - low) / 2;
                const join_point = GuardedList.at(self.join_points, mid);
                const current = @backingInt(join_point.id);
                if (current == target) return join_point;
                if (current < target) {
                    low = mid + 1;
                } else {
                    high = mid;
                }
            }
            return null;
        }

        fn slotIndex(self: *const Frame, local_id: LocalId) usize {
            if (self.findSlotIndex(local_id)) |index| return index;
            base.invariant(
                "LIR/interpreter invariant violated: proc {d} frame does not contain local {d}",
                .{ @backingInt(self.proc_id), @backingInt(local_id) },
            );
        }

        fn isAssigned(self: *const Frame, local_id: LocalId) bool {
            return self.slots[self.slotIndex(local_id)].assigned();
        }

        fn setLocal(self: *Frame, local_id: LocalId, value: Value) void {
            const index = self.slotIndex(local_id);
            std.debug.assert(value.ptr != LocalSlot.unassigned_value.ptr);
            const size = self.storage_sizes[index];
            const stored = if (size == 0) value else stored: {
                const dest = Value{ .ptr = self.storage + self.storage_offsets[index] };
                // A zero-sized value stored at a layout with bytes reads as
                // zeroed bytes, as `materializeLocalValue` defines it.
                if (value.isZst()) {
                    @memset(dest.ptr[0..size], 0);
                } else if (value.ptr != dest.ptr) {
                    dest.copyFrom(value, size);
                }
                break :stored dest;
            };
            self.slots[index] = .{ .val = stored };
        }
    };

    const ExecOutcome = union(enum) {
        returned: LocalId,
        /// A frame-replacing call: the procedure's result is whatever this
        /// call returns, so its own frame ends before the callee's begins.
        tail_call: TailCall,
    };

    const TailCall = struct {
        proc: LirProcSpecId,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
        /// The ending activation's own result storage, which the callee's
        /// dynamic result is written to.
        dyn_result: ?[*]u8 = null,
        /// Arguments passed to dynamic parameters as addresses of bytes the
        /// ending frame owns. The bytes move with the call.
        relocations: []const TailCallRelocation = &.{},
        transfers_carry: bool = false,
        /// Caller's `ScopedArena` forwarded across a `pass_arena` tail call.
        arena: ?*builtins.scoped_arena.ScopedArena = null,
    };

    const TailCallRelocation = struct {
        arg: u32,
        size: u32,
        alignment: u32,
    };

    /// One procedure activation ends with its result, or with the call that
    /// replaces it.
    const ProcStep = union(enum) {
        result: EvalProcResult,
        tail_call: TailCall,
    };

    const EvalProcResult = struct {
        value: Value,
        /// The layout `value` has: the returned local's layout.
        layout: layout_mod.Idx,
    };

    pub const EvalResult = union(enum) {
        value: Value,
    };

    pub const EvalRequest = struct {
        proc_id: LirProcSpecId,
        arg_layouts: []const layout_mod.Idx = &.{},
        ret_layout: ?layout_mod.Idx = null,
        arg_ptr: ?*anyopaque = null,
        ret_ptr: ?*anyopaque = null,
    };

    /// Literal backing table a caller owns and lends to interpreters.
    pub const StaticStrings = backend.StaticStringData;

    /// Heap-pinned interpreter lifetime for host-facing execution. The root
    /// call owns the initial reference and every interpreter-created erased
    /// callable owns another. The recursive execution lock keeps reentrant
    /// host callbacks working while serializing calls from other threads into
    /// the same single-threaded interpreter state.
    pub const Retained = struct {
        allocator: Allocator,
        references: std.atomic.Value(usize),
        synchronization_io: std.Io,
        execution_mutex: std.Io.Mutex = .init,
        execution_owner: std.atomic.Value(std.Thread.Id) = .init(0),
        execution_depth: usize = 0,
        interpreter: LirInterpreter,

        pub fn create(
            allocator: Allocator,
            store: *const LirStore,
            layout_store: *const layout_mod.Store,
            static_strings: backend.StaticStringData.View,
            caller_roc_ops: *RocOps,
            synchronization_io: std.Io,
        ) Allocator.Error!*Retained {
            const self = try allocator.create(Retained);
            errdefer allocator.destroy(self);

            self.* = .{
                .allocator = allocator,
                .references = .init(1),
                .synchronization_io = synchronization_io,
                .interpreter = try LirInterpreter.init(
                    allocator,
                    store,
                    layout_store,
                    static_strings,
                    caller_roc_ops,
                ),
            };
            self.interpreter.retained_owner = self;
            return self;
        }

        pub fn retain(self: *Retained) void {
            const previous = self.references.fetchAdd(1, .monotonic);
            if (builtin.mode == .debug) std.debug.assert(previous > 0);
        }

        pub fn release(self: *Retained) void {
            const previous = self.references.fetchSub(1, .release);
            if (builtin.mode == .debug) std.debug.assert(previous > 0);
            if (previous != 1) return;
            _ = self.references.load(.acquire);
            if (builtin.mode == .debug) {
                std.debug.assert(self.execution_owner.load(.acquire) == 0);
                std.debug.assert(self.execution_depth == 0);
            }

            const allocator = self.allocator;
            self.interpreter.deinit();
            allocator.destroy(self);
        }

        fn currentThreadId() std.Thread.Id {
            // Linux default-platform executables have no TLS startup. Zig's
            // std.Thread caches gettid in TLS, so query the kernel directly.
            if (comptime builtin.os.tag == .linux and !builtin.link_libc) {
                return @intCast(std.os.linux.gettid());
            }
            return std.Thread.getCurrentId();
        }

        pub fn enter(self: *Retained) void {
            // Freestanding targets have no OS threads, and std.Thread cannot
            // produce an identity for them. Their only possible nesting is
            // same-thread reentrancy, so depth alone is the execution gate.
            if (comptime is_freestanding) {
                if (self.execution_depth == 0) self.interpreter.resetRetainedExecution();
                self.execution_depth += 1;
                return;
            }

            const thread_id = currentThreadId();
            if (self.execution_owner.load(.acquire) == thread_id) {
                self.execution_depth += 1;
                return;
            }

            self.execution_mutex.lockUncancelable(self.synchronization_io);
            if (builtin.mode == .debug) std.debug.assert(self.execution_owner.load(.monotonic) == 0);
            self.interpreter.resetRetainedExecution();
            self.execution_depth = 1;
            self.execution_owner.store(thread_id, .release);
        }

        pub fn leave(self: *Retained) void {
            if (comptime is_freestanding) {
                if (builtin.mode == .debug) std.debug.assert(self.execution_depth > 0);
                self.execution_depth -= 1;
                return;
            }

            if (builtin.mode == .debug) {
                std.debug.assert(self.execution_owner.load(.acquire) == currentThreadId());
                std.debug.assert(self.execution_depth > 0);
            }
            self.execution_depth -= 1;
            if (self.execution_depth != 0) return;

            self.execution_owner.store(0, .release);
            self.execution_mutex.unlock(self.synchronization_io);
        }
    };

    /// Build the literal backings for `store` in the native layout the
    /// interpreter evaluates with. The caller owns the table and must keep it
    /// alive for as long as any value the interpreter produces may be read.
    pub fn buildStaticStrings(allocator: Allocator, store: *const LirStore) Allocator.Error!backend.StaticStringData.Table {
        return backend.StaticStringData.build(allocator, store, RocTarget.detectNative());
    }

    pub fn init(
        allocator: Allocator,
        store: *const LirStore,
        layout_store: *const layout_mod.Store,
        static_strings: backend.StaticStringData.View,
        caller_roc_ops: *RocOps,
    ) Allocator.Error!LirInterpreter {
        return initWithHostedCallHandler(
            allocator,
            store,
            layout_store,
            static_strings,
            caller_roc_ops,
            null,
        );
    }

    /// Construct an interpreter with an optional hosted-call dependency.
    pub fn initWithHostedCallHandler(
        allocator: Allocator,
        store: *const LirStore,
        layout_store: *const layout_mod.Store,
        static_strings: backend.StaticStringData.View,
        caller_roc_ops: *RocOps,
        hosted_call_handler: ?HostedCallHandler,
    ) Allocator.Error!LirInterpreter {
        const roc_env = try allocator.create(InterpreterRocEnv);
        roc_env.* = InterpreterRocEnv.init(allocator, caller_roc_ops);
        errdefer {
            roc_env.deinit();
            allocator.destroy(roc_env);
        }

        return .{
            .allocator = allocator,
            .store = store,
            .layout_store = layout_store,
            .helper = LayoutHelper.init(layout_store),
            .scratch = ValueStack.init(allocator),
            .frame_stack = ValueStack.init(allocator),
            .hosted_call_arena = base.SingleThreadArena.init(allocator),
            .frame_slot_indexes = collections.DenseMap(LirProcSpecId, FrameSlotIndex).init(allocator),
            .roc_env = roc_env,
            .roc_ops = RocOps{
                .env = @ptrCast(roc_env),
                .roc_alloc = &InterpreterRocEnv.rocAllocFn,
                .roc_dealloc = &InterpreterRocEnv.rocDeallocFn,
                .roc_realloc = &InterpreterRocEnv.rocReallocFn,
                .roc_dbg = &InterpreterRocEnv.rocDbgFn,
                .roc_expect_failed = &InterpreterRocEnv.rocExpectFailedFn,
                .roc_crashed = &InterpreterRocEnv.rocCrashedFn,
                .hosted_fns = caller_roc_ops.hosted_fns,
            },
            .hosted_call_handler = hosted_call_handler,
            .expect_observer = null,
            .static_strings = static_strings,
            .static_data = &.{},
            .call_stack = .empty,
            .failed_call_stack = .empty,
        };
    }

    pub fn deinit(self: *LirInterpreter) void {
        self.deinitOwnedArenasDownTo(0);
        self.active_owned_arenas.deinit(self.allocator);
        self.failed_call_stack.deinit(self.allocator);
        self.call_stack.deinit(self.allocator);
        self.pending_storage.deinit(self.allocator);
        self.tail_call_storage.deinit(self.allocator);
        self.roc_env.deinit();
        self.allocator.destroy(self.roc_env);
        self.scratch.deinit();
        self.frame_stack.deinit();
        self.hosted_call_arena.deinit();
        self.inflight_zeroed_box_payloads.deinit(self.allocator);
        var slot_indexes = self.frame_slot_indexes.valueIterator();
        while (slot_indexes.next()) |index| {
            index.deinit(self.allocator);
        }
        self.frame_slot_indexes.deinit();
    }

    /// Install the explicit immutable data image that backs LIR static-data
    /// literals. The addresses must outlive every evaluation on this interpreter.
    pub fn setStaticData(self: *LirInterpreter, addresses: []const usize) void {
        self.static_data = addresses;
    }

    /// Install the test runner's per-site observation sink.
    pub fn setExpectObserver(self: *LirInterpreter, observer: ?ExpectObserver) void {
        self.expect_observer = observer;
    }

    /// Function address stored in the static erased-callable payloads of an
    /// interpreter static-data image. The callable's owner and procedure come
    /// from its `StaticCallableHeader`.
    pub fn staticErasedCallableTrampolineAddress() usize {
        return @intFromPtr(&staticErasedCallableTrampoline);
    }

    /// Function address stored in static erased-callable `on_drop` slots while
    /// interpreting in-process. Frozen capture graphs are rooted entirely in
    /// allocations marked `REFCOUNT_STATIC_DATA`, so their final-drop action is
    /// exactly a no-op.
    pub fn staticErasedCallableOnDropAddress() usize {
        return @intFromPtr(&staticErasedCallableOnDrop);
    }

    fn staticErasedCallableOnDrop(_: ?[*]u8, _: *RocOps) callconv(.c) void {}

    /// Frozen captures name immortal allocations, so retaining them is a no-op.
    pub fn staticErasedCallableOnCopyAddress() usize {
        return @intFromPtr(&staticErasedCallableOnCopy);
    }

    fn staticErasedCallableOnCopy(_: ?[*]u8, _: isize) callconv(.c) void {}

    fn evalAllocator(self: *LirInterpreter) Allocator {
        return self.scratch.allocator();
    }

    /// The unwind a caller host uses when it cannot satisfy an allocation
    /// made during this interpreter's evaluation.
    pub fn outOfMemoryUnwind(self: *const LirInterpreter) OutOfMemoryUnwind {
        return .{ .roc_env = self.roc_env };
    }

    /// The message of the Roc crash that ended the last evaluation with
    /// `error.Crash`. The message is owned by the interpreter and valid until
    /// the next eval or deinit.
    pub fn getCrashMessage(self: *const LirInterpreter) []const u8 {
        return self.roc_env.crash_message orelse self.invariantFailed(
            "LIR/interpreter invariant violated: crash message requested without a recorded crash",
            .{},
        );
    }

    pub fn getRuntimeErrorMessage(self: *const LirInterpreter) ?[]const u8 {
        return self.roc_env.runtime_error_message;
    }

    pub fn getExpectFailures(self: *const LirInterpreter) []const ExpectFailure {
        return self.roc_env.expect_failures.items;
    }

    /// The failure message from a `?` operator that evaluated an Err inside a
    /// top-level expect, if the last evaluation failed that way.
    /// Owned by the interpreter and valid until the next eval or deinit.
    pub fn getExpectErrMessage(self: *const LirInterpreter) ?[]const u8 {
        return self.roc_env.expect_err_message;
    }

    /// The source region of the `?` whose Err failed the expect.
    pub fn getExpectErrRegion(self: *const LirInterpreter) ?base.Region {
        return self.roc_env.expect_err_region;
    }

    /// The crash statement that ended the last evaluation, if one did.
    pub fn getFailedCrashStmt(self: *const LirInterpreter) ?LIR.CFStmtId {
        return self.failed_crash_stmt;
    }

    pub fn getFailedSourceLoc(self: *const LirInterpreter) ?base.SourceLoc {
        if (self.failed_stmt_loc.hasLocation()) return self.failed_stmt_loc;
        return null;
    }

    pub fn getFailedCheckedRegion(self: *const LirInterpreter) ?base.Region {
        if (self.failed_stmt_loc.hasLocation()) return self.failed_stmt_region;
        return null;
    }

    /// The source-file entry (display name plus package-qualified module
    /// identity) of the statement that first failed, resolved through the LIR
    /// store's explicit source-file table. The lowerer stamps every statement
    /// with its declaring module's file entry (including source inlined
    /// across modules, e.g. `??` field defaults materialized per
    /// specialization), so this is the failed region's owning module.
    pub fn getFailedSourceFile(self: *const LirInterpreter) ?base.SourceFileEntry {
        if (!self.failed_stmt_loc.hasLocation()) return null;
        return .{
            .name = self.store.sourceFileName(self.failed_stmt_loc.fileIndex()),
            .qualified_name = self.store.sourceFileQualifiedName(self.failed_stmt_loc.fileIndex()),
            .module_identity = self.store.sourceFileModuleIdentity(self.failed_stmt_loc.fileIndex()),
        };
    }

    /// The innermost virtual source frame of the failed statement. Callers can
    /// walk `LirStore.inlineScope(id).parent` to expand the complete inlined
    /// source stack without inferring it from physical procedures.
    pub fn getFailedInlineScope(self: *const LirInterpreter) ?InlineScopeId {
        if (self.failed_stmt_inline_scope != InlineScopeId.none) return self.failed_stmt_inline_scope;
        return null;
    }

    fn recordFailedCallStackIfUnset(self: *LirInterpreter) Allocator.Error!void {
        if (self.failed_call_stack.items.len != 0) return;
        try self.failed_call_stack.appendSlice(self.allocator, self.call_stack.items);
    }

    fn recordActiveFailureLocIfUnset(self: *LirInterpreter) void {
        if (self.failed_stmt_loc.hasLocation()) return;
        if (self.activeStmtLoc().hasLocation()) {
            self.failed_stmt_loc = self.activeStmtLoc();
            self.failed_stmt_region = self.activeStmtRegion();
            self.failed_stmt_inline_scope = self.activeStmtInlineScope();
        }
    }

    /// Source location of the LIR statement currently being interpreted.
    fn activeStmtLoc(self: *const LirInterpreter) base.SourceLoc {
        return self.store.stmtLoc(self.active_stmt_id orelse return base.SourceLoc.none);
    }

    /// Checked source region of the LIR statement currently being interpreted.
    fn activeStmtRegion(self: *const LirInterpreter) base.Region {
        return self.store.stmtRegion(self.active_stmt_id orelse return base.Region.zero());
    }

    /// Exact virtual source frame of the LIR statement currently being
    /// interpreted, independent of the physical proc call stack.
    fn activeStmtInlineScope(self: *const LirInterpreter) InlineScopeId {
        return self.store.stmtInlineScope(self.active_stmt_id orelse return InlineScopeId.none);
    }

    fn recordCallerFailureLocForSourcelessCallee(
        self: *LirInterpreter,
        call_loc: base.SourceLoc,
        call_region: base.Region,
        call_inline_scope: InlineScopeId,
    ) void {
        if (!call_loc.hasLocation()) return;
        if (!self.failed_stmt_loc.hasLocation()) {
            self.failed_stmt_loc = call_loc;
            self.failed_stmt_region = call_region;
            self.failed_stmt_inline_scope = call_inline_scope;
        }
    }

    fn recordCallerFailureLocForCalleeError(
        self: *LirInterpreter,
        call_loc: base.SourceLoc,
        call_region: base.Region,
        call_inline_scope: InlineScopeId,
        err: Error,
    ) void {
        switch (err) {
            error.Crash,
            error.DivisionByZero,
            error.RuntimeError,
            => self.recordCallerFailureLocForSourcelessCallee(call_loc, call_region, call_inline_scope),
            error.OutOfMemory,
            error.ExpectErr,
            error.UnsupportedHostedFunction,
            error.InvalidHostedFunctionSignature,
            => {},
        }
    }

    /// Release ownership of an evaluated result value.
    /// Decrements reference counts for any heap-allocated data (strings, lists, boxes)
    /// according to the value's layout. No-op for non-refcounted types (ints, bools, etc).
    pub fn dropValue(self: *LirInterpreter, val: Value, layout_idx: layout_mod.Idx) void {
        self.performInterpreterApiRc(.decref, val, layout_idx, 0);
    }

    fn runtimeError(self: *LirInterpreter, message: []const u8) error{RuntimeError} {
        self.recordActiveFailureLocIfUnset();
        self.roc_env.runtime_error_message = message;
        return error.RuntimeError;
    }

    fn triggerCrash(self: *LirInterpreter, message: []const u8) Error {
        self.recordActiveFailureLocIfUnset();
        self.roc_env.recordCrash(message);
        return self.crashError();
    }

    /// The error a recorded crash unwinds with: `error.Crash`, or
    /// `error.OutOfMemory` when the crash message could not be copied.
    fn crashError(self: *const LirInterpreter) Error {
        if (self.roc_env.crash_message == null) return error.OutOfMemory;
        return error.Crash;
    }

    fn invariantFailed(_: *const LirInterpreter, comptime fmt: []const u8, args: anytype) noreturn {
        base.invariant(fmt, args);
    }

    fn invariantFailedError(self: *const LirInterpreter, comptime fmt: []const u8, args: anytype) Error {
        self.invariantFailed(fmt, args);
    }

    fn layoutRuntime(self: *const LirInterpreter) @import("layout_runtime.zig").LayoutRuntime {
        return .{ .layout_store = self.layout_store, .helper = self.helper, .roc_ops = @constCast(&self.roc_ops), .scratch = self.allocator };
    }

    fn deinitOwnedArenasDownTo(self: *LirInterpreter, base_len: usize) void {
        while (self.active_owned_arenas.items.len > base_len) {
            const arena = self.active_owned_arenas.pop() orelse unreachable; // loop condition guarantees len > base_len
            arena.deinit(&self.roc_ops);
        }
    }

    /// Discard operation-local allocations between independent host entries.
    fn resetRetainedExecution(self: *LirInterpreter) void {
        self.deinitOwnedArenasDownTo(0);
        self.call_stack.clearRetainingCapacity();
        self.failed_call_stack.clearRetainingCapacity();
        self.scratch.reset();
        self.frame_stack.reset();
        self.pending_dyn_result = null;
        self.pending_arena = null;
        self.has_non_heap_allocs = false;

        self.roc_env.resetForEval();
        self.active_stmt_id = null;
        self.failed_stmt_loc = base.SourceLoc.none;
        self.failed_stmt_region = base.Region.zero();
        self.failed_stmt_inline_scope = InlineScopeId.none;
        self.failed_crash_stmt = null;
        if (builtin.mode == .debug) self.inflight_zeroed_box_payloads.clearRetainingCapacity();
    }

    /// Prepare for an evaluation unrelated to every earlier one: no value,
    /// frame, or activation an earlier evaluation left is live afterwards.
    /// Per-procedure caches are kept.
    pub fn resetBetweenEvaluations(self: *LirInterpreter) void {
        self.resetRetainedExecution();
        self.call_depth = 0;
        self.erased_caller_drives = false;
    }

    fn bindCallerRocOps(self: *LirInterpreter, caller_roc_ops: *RocOps) void {
        // A host-created callable can synchronously invoke this interpreter's
        // callable again with the interpreter's forwarding RocOps. Preserve
        // the ultimate host in that case instead of forwarding back to self.
        if (caller_roc_ops == &self.roc_ops) return;
        self.roc_env.caller_roc_ops = caller_roc_ops;
    }

    /// The interpreter services `LayoutRuntime` calls back into: scratch value
    /// allocation, refcounted heap allocation, and cached RC plan queries.
    const ValueHooks = struct {
        interp: *LirInterpreter,

        pub fn layoutContainsRc(self: ValueHooks, layout_idx: layout_mod.Idx) bool {
            return self.interp.layout_store.layoutContainsRefcounted(self.interp.layout_store.getLayout(layout_idx));
        }

        pub fn allocValue(self: ValueHooks, layout_idx: layout_mod.Idx) Error!Value {
            return self.interp.alloc(layout_idx);
        }

        pub fn allocValueUninit(self: ValueHooks, layout_idx: layout_mod.Idx) Error!Value {
            return self.interp.allocUninit(layout_idx);
        }

        pub fn allocRocDataWithRc(self: ValueHooks, data_bytes: usize, element_alignment: u32, elements_refcounted: bool) Error![*]u8 {
            return self.interp.allocRocDataWithRc(data_bytes, element_alignment, elements_refcounted);
        }

        pub fn rcPlanFor(self: ValueHooks, helper: layout_mod.RcHelperKey) layout_mod.RcHelperPlan {
            return self.interp.layout_store.rcHelperPlan(helper);
        }

        pub fn rcStructFieldPlan(self: ValueHooks, struct_plan: layout_mod.RcStructPlan, field_index: u32) ?layout_mod.RcFieldPlan {
            return self.interp.layout_store.rcHelperStructFieldPlan(struct_plan, field_index);
        }

        pub fn rcTagVariantPlan(self: ValueHooks, tag_plan: layout_mod.RcTagUnionPlan, variant_index: u32) ?layout_mod.RcHelperKey {
            return self.interp.layout_store.rcHelperTagUnionVariantPlan(tag_plan, variant_index);
        }
    };

    fn valueHooks(self: *LirInterpreter) ValueHooks {
        return .{ .interp = self };
    }

    fn currentRocOps(self: *LirInterpreter) *RocOps {
        return self.roc_env.currentRocOps();
    }

    /// Allocate memory for a value of the given layout.
    fn alloc(self: *LirInterpreter, layout_idx: layout_mod.Idx) Error!Value {
        const sa = self.helper.sizeAlignOf(layout_idx);
        if (sa.size == 0) return Value.zst;
        const slice = try self.allocAlignedByteSlice(sa.size, sa.alignment);
        return Value.fromSlice(slice);
    }

    fn allocAlignedBytes(self: *LirInterpreter, size: usize, alignment: layout_mod.RocAlignment) Error!Value {
        if (size == 0) return Value.zst;
        return Value.fromSlice(try self.allocAlignedByteSlice(size, alignment));
    }

    /// Storage for a value of `layout_idx` whose every byte the caller writes
    /// before reading, so it is not zeroed first.
    fn allocUninit(self: *LirInterpreter, layout_idx: layout_mod.Idx) Error!Value {
        const sa = self.helper.sizeAlignOf(layout_idx);
        if (sa.size == 0) return Value.zst;
        return Value.fromSlice(try self.allocAlignedByteSliceUninit(sa.size, sa.alignment));
    }

    fn allocAlignedByteSlice(self: *LirInterpreter, size: usize, alignment: layout_mod.RocAlignment) Error![]u8 {
        const slice = try self.allocAlignedByteSliceUninit(size, alignment);
        @memset(slice, 0);
        return slice;
    }

    fn allocAlignedByteSliceUninit(self: *LirInterpreter, size: usize, alignment: layout_mod.RocAlignment) Error![]u8 {
        return switch (alignment) {
            .@"1" => self.evalAllocator().alignedAlloc(u8, .@"1", size),
            .@"2" => self.evalAllocator().alignedAlloc(u8, .@"2", size),
            .@"4" => self.evalAllocator().alignedAlloc(u8, .@"4", size),
            .@"8" => self.evalAllocator().alignedAlloc(u8, .@"8", size),
            .@"16" => self.evalAllocator().alignedAlloc(u8, .@"16", size),
            _ => self.invariantFailed("LIR/interpreter invariant violated: layout alignment {d} exceeds 16 bytes", .{alignment.toByteUnits()}),
        } catch return error.OutOfMemory;
    }

    fn poisonUninitializedValue(self: *LirInterpreter, layout_idx: layout_mod.Idx) Error!Value {
        const sa = self.helper.sizeAlignOf(layout_idx);
        if (sa.size == 0) return Value.zst;
        const slice = try self.allocAlignedByteSlice(sa.size, sa.alignment);
        @memset(slice, 0xAA);
        return Value.fromSlice(slice);
    }

    fn maxRocAlignment(a: layout_mod.RocAlignment, b: layout_mod.RocAlignment) layout_mod.RocAlignment {
        return if (@backingInt(a) >= @backingInt(b)) a else b;
    }

    /// Allocate heap data through roc_ops with a refcount header.
    /// Use this for data that RocList.bytes or RocStr.bytes will point to,
    /// so builtins can safely call isUnique()/decref() on it.
    fn allocRocDataWithRc(self: *LirInterpreter, data_bytes: usize, element_alignment: u32, elements_refcounted: bool) Error![*]u8 {
        var crash_boundary = self.enterCrashBoundary();
        defer crash_boundary.deinit();
        if (crash_boundary.set() != 0) return self.crashError();
        return builtins.utils.allocateWithRefcount(data_bytes, element_alignment, elements_refcounted, &self.roc_ops);
    }

    fn marshalAbiArgs(self: *LirInterpreter, arg_ptr: ?*anyopaque, arg_layouts: []const layout_mod.Idx) Error![]Value {
        const arg_count = arg_layouts.len;
        if (arg_count == 0) return &.{};

        const args_buf = try self.evalAllocator().alloc(Value, arg_count);
        if (arg_ptr == null) {
            for (args_buf, arg_layouts) |*slot, arg_layout| {
                slot.* = if (self.helper.sizeOf(arg_layout) == 0)
                    Value.zst
                else
                    try self.alloc(arg_layout);
            }
            return args_buf;
        }

        const arg_bytes = @as([*]u8, @ptrCast(arg_ptr.?));
        var stack_first_buffer: [512]u8 align(@alignOf(usize)) = undefined;
        var stack_first = std.heap.BufferFirstAllocator.init(&stack_first_buffer, self.allocator);
        const offsets_allocator = stack_first.allocator();
        // The buffer is laid out by the code that wrote it (the LLVM backend's
        // entrypoint wrapper), so read it at that same layout.
        const arg_offsets = try offsets_allocator.alloc(u32, arg_count);
        defer offsets_allocator.free(arg_offsets);
        layout_mod.entrypoint_args.computeOffsets(self.helper.store, arg_layouts, arg_offsets);

        for (0..arg_count) |i| {
            const sa = self.helper.sizeAlignOf(arg_layouts[i]);
            if (sa.size == 0) {
                args_buf[i] = Value.zst;
                continue;
            }

            const copy = try self.allocAlignedBytes(sa.size, sa.alignment);
            @memcpy(copy.ptr[0..sa.size], arg_bytes[arg_offsets[i] .. arg_offsets[i] + sa.size]);
            args_buf[i] = copy;
        }
        return args_buf;
    }

    /// Look up the platform entrypoint by ordinal, build its argument layout
    /// list from the proc spec, and run it with the RocOps bound at init.
    ///
    /// Returns `error.EntrypointNotFound` if no entrypoint matches `ordinal`.
    /// Other errors come from `eval`.
    pub fn runEntrypoint(
        self: *LirInterpreter,
        view: *const lir.LirImage.ProgramView,
        ordinal: u32,
        arg_ptr: ?*anyopaque,
        ret_ptr: ?*anyopaque,
    ) (Error || error{EntrypointNotFound})!EvalResult {
        var entrypoint: ?lir.LirImage.PlatformEntrypoint = null;
        for (view.platform_entrypoints) |candidate| {
            if (candidate.ordinal == ordinal) {
                entrypoint = candidate;
                break;
            }
        }
        const selected = entrypoint orelse return error.EntrypointNotFound;

        const proc = view.store.getProcSpec(selected.root_proc);
        const arg_ids = view.store.getLocalSpan(proc.args);
        var arg_layouts_buffer: [16 * @sizeOf(layout_mod.Idx)]u8 align(@alignOf(layout_mod.Idx)) = undefined;
        var arg_layouts_storage = std.heap.BufferFirstAllocator.init(&arg_layouts_buffer, self.allocator);
        const arg_layouts_allocator = arg_layouts_storage.allocator();
        const arg_layouts = try arg_layouts_allocator.alloc(layout_mod.Idx, arg_ids.len);
        defer arg_layouts_allocator.free(arg_layouts);
        for (0..arg_ids.len) |i| {
            const local_id = GuardedList.at(arg_ids, i);
            arg_layouts[i] = view.store.getLocal(local_id).layout_idx;
        }

        return self.eval(.{
            .proc_id = selected.root_proc,
            .arg_layouts = arg_layouts,
            .ret_layout = proc.ret_layout,
            .arg_ptr = arg_ptr,
            .ret_ptr = ret_ptr,
        });
    }

    /// Evaluate a proc-root LIR program using the RocOps bound at initialization time.
    pub fn eval(self: *LirInterpreter, request: EvalRequest) Error!EvalResult {
        // Freestanding Linux programs own their signal handler and have no
        // TLS startup. Only the compiler's handler reads this diagnostic flag.
        const tracks_compiler_signals = builtin.os.tag != .linux or builtin.link_libc;
        const outer_interpreting = if (comptime tracks_compiler_signals) base.stack_overflow.interpreting_roc_program else false;
        if (comptime tracks_compiler_signals) base.stack_overflow.interpreting_roc_program = true;
        defer if (comptime tracks_compiler_signals) {
            base.stack_overflow.interpreting_roc_program = outer_interpreting;
        };
        // Crash reports are the compiler's; a platform build touches no
        // thread-local storage.
        const records_ice_context = comptime builtins.host_abi.host_role == .in_process;
        const ice = if (comptime records_ice_context)
            base.ice_context.enter(.{ .phase = .interpret, .proc = self.store.iceContextProc(request.proc_id) })
        else {};
        defer if (comptime records_ice_context) ice.leave();
        self.roc_env.resetForEval();
        self.call_stack.clearRetainingCapacity();
        self.failed_call_stack.clearRetainingCapacity();
        self.pending_dyn_result = null;
        self.pending_arena = null;
        self.has_non_heap_allocs = false;
        self.active_stmt_id = null;
        self.failed_stmt_loc = base.SourceLoc.none;
        self.failed_stmt_region = base.Region.zero();
        self.failed_stmt_inline_scope = InlineScopeId.none;
        self.failed_crash_stmt = null;
        if (builtin.mode == .debug) self.inflight_zeroed_box_payloads.clearRetainingCapacity();
        // The result is copied to scratch before the root's frame ends, so
        // every frame this evaluation pushes is released when it returns,
        // including frames a crash unwinds past.
        const frame_mark = self.frame_stack.mark();
        defer self.frame_stack.restore(frame_mark);
        // Drain any owned scoped arenas pushed during this call before
        // `frame_stack.restore` reclaims their `ScopedArena` structs (LIFO).
        const owned_arenas_base = self.active_owned_arenas.items.len;
        defer self.deinitOwnedArenasDownTo(owned_arenas_base);

        if (sljmp.supported) {
            var eval_jmp_buf: JmpBuf = undefined;
            const prev_jmp_buf = self.roc_env.installJumpBuf(&eval_jmp_buf);
            defer self.roc_env.restoreJumpBuf(prev_jmp_buf);
            const sj = setjmp(&eval_jmp_buf);
            if (sj != 0) {
                self.recordActiveFailureLocIfUnset();
                self.recordFailedCallStackIfUnset() catch {};
                return self.crashError();
            }
        }

        const args = try self.marshalAbiArgs(request.arg_ptr, request.arg_layouts);
        const proc_ret_layout = self.store.getProcSpecImmediate(request.proc_id).ret_layout;
        const result = try self.evalProcById(request.proc_id, args, request.arg_layouts);
        const ret_layout = request.ret_layout orelse proc_ret_layout;
        const normalized_result = try self.coerceExplicitRefValueToLayout(result.value, proc_ret_layout, ret_layout);

        if (request.ret_ptr) |ret_ptr| {
            const ret_size = self.helper.sizeOf(ret_layout);
            if (ret_size > 0 and !normalized_result.isZst()) {
                @memcpy(@as([*]u8, @ptrCast(ret_ptr))[0..ret_size], normalized_result.readBytes(ret_size));
            }
        }

        return .{ .value = normalized_result };
    }

    fn evalProcById(
        self: *LirInterpreter,
        proc_id: LirProcSpecId,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
    ) Error!EvalProcResult {
        const proc_spec = self.store.getProcSpec(proc_id);
        return self.evalProcSpec(proc_id, proc_spec, args, arg_layouts);
    }

    const DebugVisitedValue = struct {
        ptr: usize,
        layout_idx: layout_mod.Idx,
    };

    const DebugValuePathStep = union(enum) {
        box_payload: layout_mod.Idx,
        list_elem: struct {
            index: usize,
            elem_layout: layout_mod.Idx,
        },
        struct_field: struct {
            sorted_index: usize,
            semantic_index: u32,
            field_layout: layout_mod.Idx,
        },
        tag_payload: struct {
            tag_index: usize,
            payload_layout: layout_mod.Idx,
        },
    };

    /// A copied list descriptor does not read its allocation. New values and
    /// payload extractions additionally validate the items they produce.
    const DebugListValidation = enum { descriptor, items };

    fn setLocalChecked(
        self: *LirInterpreter,
        frame: *Frame,
        stmt_id: ?CFStmtId,
        local_id: LocalId,
        value: Value,
        allow_zeroed_box_payload_holes: bool,
    ) Error!void {
        return self.setLocalCheckedWithResidualShell(
            frame,
            stmt_id,
            local_id,
            value,
            allow_zeroed_box_payload_holes,
            .empty(),
            .items,
        );
    }

    fn setLocalCheckedWithResidualShell(
        self: *LirInterpreter,
        frame: *Frame,
        stmt_id: ?CFStmtId,
        local_id: LocalId,
        value: Value,
        allow_zeroed_box_payload_holes: bool,
        residual_shell_absent_fields: LIR.U32Span,
        root_list_validation: DebugListValidation,
    ) Error!void {
        frame.setLocal(local_id, value);

        if (builtin.mode == .debug) {
            var visited = std.ArrayList(DebugVisitedValue).empty;
            defer visited.deinit(self.evalAllocator());
            self.debugAssertValueMatchesLayout(
                frame.proc_id,
                stmt_id,
                local_id,
                frame.slots[frame.slotIndex(local_id)].val,
                self.store.getLocal(local_id).layout_idx,
                &visited,
                allow_zeroed_box_payload_holes,
                residual_shell_absent_fields,
                root_list_validation,
            );
        }
    }

    fn getLocalChecked(self: *LirInterpreter, frame: *const Frame, local_id: LocalId) Error!Value {
        const slot = frame.slots[frame.slotIndex(local_id)];
        if (std.debug.runtime_safety and !slot.assigned()) {
            if (comptime builtin.target.os.tag != .freestanding) {
                const proc = self.store.getProcSpec(frame.proc_id);
                debugPrint(
                    "LIR/interpreter unassigned local in proc {d}: name={d} body={any} stmt={any} region={any} local={d} layout={d}\n",
                    .{
                        @backingInt(frame.proc_id),
                        proc.name.raw(),
                        proc.body,
                        self.active_stmt_id,
                        if (self.active_stmt_id) |stmt_id| self.store.stmtRegion(stmt_id) else base.Region.zero(),
                        @backingInt(local_id),
                        @backingInt(self.store.getLocal(local_id).layout_idx),
                    },
                );
                if (self.active_stmt_id) |stmt_id| {
                    const loc = self.store.stmtLoc(stmt_id);
                    if (loc.hasLocation()) {
                        debugPrint("  source={s}:{d}:{d}\n", .{ self.store.sourceFileName(loc.fileIndex()), loc.line, loc.column });
                    }
                }
                const proc_loc = self.store.procLoc(frame.proc_id);
                if (proc_loc.hasLocation()) {
                    debugPrint("  proc_source={s}:{d}:{d}\n", .{ self.store.sourceFileName(proc_loc.fileIndex()), proc_loc.line, proc_loc.column });
                }
                const params = self.store.getLocalSpan(proc.args);
                debugPrint("  proc params:", .{});
                for (0..params.len) |i| {
                    const param = GuardedList.at(params, i);
                    debugPrint(" {d}:layout={d}", .{
                        @backingInt(param),
                        @backingInt(self.store.getLocal(param).layout_idx),
                    });
                }
                debugPrint("\n", .{});
                self.debugDumpProc(frame.proc_id);
            }
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: local {d} was used before assignment in proc {d}",
                .{ @backingInt(local_id), @backingInt(frame.proc_id) },
            );
        }
        return slot.val;
    }

    fn debugAssertValueMatchesLayout(
        self: *LirInterpreter,
        proc_id: LirProcSpecId,
        stmt_id: ?CFStmtId,
        local_id: LocalId,
        value: Value,
        layout_idx: layout_mod.Idx,
        visited: *std.ArrayList(DebugVisitedValue),
        allow_zeroed_box_payload_holes: bool,
        residual_shell_absent_fields: LIR.U32Span,
        root_list_validation: DebugListValidation,
    ) void {
        var path_buf: [96]DebugValuePathStep = undefined;
        self.debugAssertValueMatchesLayoutAt(
            proc_id,
            stmt_id,
            local_id,
            value,
            layout_idx,
            visited,
            &path_buf,
            0,
            allow_zeroed_box_payload_holes,
            residual_shell_absent_fields,
            root_list_validation,
        );
    }

    fn debugAssertValueMatchesLayoutAt(
        self: *LirInterpreter,
        proc_id: LirProcSpecId,
        stmt_id: ?CFStmtId,
        local_id: LocalId,
        value: Value,
        layout_idx: layout_mod.Idx,
        visited: *std.ArrayList(DebugVisitedValue),
        path_buf: []DebugValuePathStep,
        path_len: usize,
        allow_zeroed_box_payload_holes: bool,
        residual_shell_absent_fields: LIR.U32Span,
        root_list_validation: DebugListValidation,
    ) void {
        if (builtin.mode != .debug) return;
        if (comptime builtin.target.os.tag == .freestanding) return;
        // Bound the walk: stop descending into very deep structures
        // (e.g. long TRMC-built lists), since this walk recurses natively, and
        // stop after a bounded number of heap cells so wide structures don't
        // make every assignment O(structure size).
        if (path_len >= max_debug_value_depth) return;
        if (visited.items.len >= max_debug_value_visits) return;

        const layout_val = self.layout_store.getLayout(layout_idx);
        switch (layout_val.tag) {
            .scalar => {
                if (layout_idx == .str) {
                    const str = valueToRocStr(value);
                    if (!str.isSmallStr() and str.len() > 0 and str.bytes == null) {
                        self.debugValueShapePanicAt(
                            proc_id,
                            stmt_id,
                            local_id,
                            layout_idx,
                            path_buf[0..path_len],
                            "non-small RocStr had null bytes pointer",
                        );
                    }
                }
            },
            .zst, .hole, .box_of_zst => return,
            // Compiler-internal pointers (TRMC holes) are opaque here: the slot they
            // point at may be a not-yet-filled hole, so there is nothing to validate.
            .ptr, .dynamic => return,
            .box => {
                const data_ptr = self.readBoxedDataPointer(value) orelse {
                    // Inside a TRMC-transformed proc a null box pointer is a
                    // legal in-flight hole (zero-filled cells await their child
                    // value); everywhere else it is a real bug.
                    if (self.store.getProcSpecImmediate(proc_id).tail_transform == .trmc) return;
                    if (allow_zeroed_box_payload_holes and path_len > 0) return;
                    self.debugValueShapePanicAt(
                        proc_id,
                        stmt_id,
                        local_id,
                        layout_idx,
                        path_buf[0..path_len],
                        "boxed value had null data pointer",
                    );
                };

                const key = DebugVisitedValue{
                    .ptr = @intFromPtr(data_ptr),
                    .layout_idx = layout_idx,
                };
                for (visited.items) |entry| {
                    if (entry.ptr == key.ptr and entry.layout_idx == key.layout_idx) return;
                }
                visited.append(self.evalAllocator(), key) catch {
                    self.invariantFailed("LIR/interpreter invariant violated: out of memory while validating value shape", .{});
                };
                const allow_nested_zeroed_box_payload_holes =
                    allow_zeroed_box_payload_holes or
                    self.inflight_zeroed_box_payloads.contains(@intFromPtr(data_ptr));
                var next_len = path_len;
                if (next_len < path_buf.len) {
                    path_buf[next_len] = .{ .box_payload = layout_val.getIdx() };
                    next_len += 1;
                }
                self.debugAssertValueMatchesLayoutAt(
                    proc_id,
                    stmt_id,
                    local_id,
                    .{ .ptr = data_ptr },
                    layout_val.getIdx(),
                    visited,
                    path_buf,
                    next_len,
                    allow_nested_zeroed_box_payload_holes,
                    residual_shell_absent_fields,
                    root_list_validation,
                );
            },
            .erased_callable => {
                const data_ptr = self.readBoxedDataPointer(value) orelse {
                    // A zero-filled box payload awaiting its value (a
                    // recursive value's slot) holds null callables.
                    if (allow_zeroed_box_payload_holes and path_len > 0) return;
                    self.debugValueShapePanicAt(
                        proc_id,
                        stmt_id,
                        local_id,
                        layout_idx,
                        path_buf[0..path_len],
                        "boxed erased callable had null payload pointer",
                    );
                };
                _ = builtins.erased_callable.payloadPtr(data_ptr);
            },
            .list => {
                if (value.isZst()) {
                    self.debugValueShapePanicAt(
                        proc_id,
                        stmt_id,
                        local_id,
                        layout_idx,
                        path_buf[0..path_len],
                        "list value used ZST sentinel instead of RocList bytes",
                    );
                }
                const list = valueToRocList(value);
                if (list.len() > 0 and list.bytes == null) {
                    self.debugValueShapePanicAt(
                        proc_id,
                        stmt_id,
                        local_id,
                        layout_idx,
                        path_buf[0..path_len],
                        "non-empty list had null bytes pointer",
                    );
                }
                // Pure list copies preserve by-value metadata after ARC has
                // released the buffer. Validate that descriptor without making
                // the debug checker an extra allocation-dependent use.
                if (path_len == 0 and root_list_validation == .descriptor) return;
                if (list.len() == 0 or list.bytes == null) return;

                // The raw list child can be an unresolved layout; the runtime
                // buffer is laid out by the resolved element layout.
                const elem_layout = self.layout_store.runtimeRepresentationLayoutIdx(layout_val.getIdx());
                const elem_size = self.helper.sizeOf(elem_layout);
                if (elem_size == 0) return;

                for (0..list.len()) |i| {
                    var next_len = path_len;
                    if (next_len < path_buf.len) {
                        path_buf[next_len] = .{ .list_elem = .{
                            .index = i,
                            .elem_layout = elem_layout,
                        } };
                        next_len += 1;
                    }
                    self.debugAssertValueMatchesLayoutAt(
                        proc_id,
                        stmt_id,
                        local_id,
                        .{ .ptr = list.bytes.? + i * elem_size },
                        elem_layout,
                        visited,
                        path_buf,
                        next_len,
                        allow_zeroed_box_payload_holes,
                        residual_shell_absent_fields,
                        root_list_validation,
                    );
                }
            },
            .list_of_zst => {
                if (value.isZst()) {
                    self.debugValueShapePanicAt(
                        proc_id,
                        stmt_id,
                        local_id,
                        layout_idx,
                        path_buf[0..path_len],
                        "list_of_zst value used ZST sentinel instead of RocList bytes",
                    );
                }
            },
            .struct_ => {
                const struct_info = self.layout_store.getStructInfo(layout_val);
                const absent_fields = self.store.getU32Span(residual_shell_absent_fields);
                // Residual-shell metadata names ownership slots of the local's
                // own layout, so it applies only while the path from the local
                // to this struct runs through struct fields.
                const shell_base: ?u32 = if (absent_fields.len == 0) null else blk: {
                    var slot_base: u32 = 0;
                    var current = self.store.getLocal(local_id).layout_idx;
                    for (path_buf[0..path_len]) |step| {
                        switch (step) {
                            .struct_field => |field| {
                                slot_base += self.layout_store.ownershipSlotBase(current, field.semantic_index);
                                current = field.field_layout;
                            },
                            .box_payload, .list_elem, .tag_payload => break :blk null,
                        }
                    }
                    break :blk slot_base;
                };
                for (0..struct_info.fields.len) |i| {
                    const field = struct_info.fields.get(@intCast(i));
                    // Padding spacers hold uninitialized bytes; there is no value
                    // to validate against their (size-only) layout.
                    if (field.is_padding) continue;
                    if (shell_base) |slot_base| {
                        const field_layout = self.layout_store.getLayout(field.layout);
                        const expands = field_layout.tag == .struct_ and self.layout_store.layoutContainsRefcounted(field_layout);
                        if (!expands) {
                            const slot = slot_base + self.layout_store.ownershipSlotBase(layout_idx, field.index);
                            var is_absent = false;
                            for (0..absent_fields.len) |absent_index| {
                                if (GuardedList.at(absent_fields, absent_index) == slot) {
                                    is_absent = true;
                                    break;
                                }
                            }
                            if (is_absent) continue;
                        }
                    }
                    const field_offset = self.layout_store.getStructFieldOffset(layout_val.getStruct().idx, @intCast(i));
                    var next_len = path_len;
                    if (next_len < path_buf.len) {
                        path_buf[next_len] = .{ .struct_field = .{
                            .sorted_index = i,
                            .semantic_index = field.index,
                            .field_layout = field.layout,
                        } };
                        next_len += 1;
                    }
                    self.debugAssertValueMatchesLayoutAt(
                        proc_id,
                        stmt_id,
                        local_id,
                        value.offset(field_offset),
                        field.layout,
                        visited,
                        path_buf,
                        next_len,
                        allow_zeroed_box_payload_holes,
                        residual_shell_absent_fields,
                        root_list_validation,
                    );
                }
            },
            .tag_union => {
                if (value.isZst() and self.helper.sizeOf(layout_idx) > 0) {
                    self.debugValueShapePanicAt(
                        proc_id,
                        stmt_id,
                        local_id,
                        layout_idx,
                        path_buf[0..path_len],
                        "tag union value used ZST sentinel for nonzero tag layout",
                    );
                }
                const disc = self.helper.readTagDiscriminant(value, layout_idx);
                const tag_union_info = self.layout_store.getTagUnionInfo(layout_val);
                if (disc >= tag_union_info.variants.len) {
                    self.debugValueShapePanicAt(
                        proc_id,
                        stmt_id,
                        local_id,
                        layout_idx,
                        path_buf[0..path_len],
                        "tag union discriminant was out of range",
                    );
                }

                // A tag union local whose residual shell names its one slot
                // copies a payload whose stored unit has left; only its tag
                // is readable.
                if (path_len == 0 and residual_shell_absent_fields.len != 0) return;

                const payload_layout = tag_union_info.variants.get(disc).payload_layout;
                if (self.helper.sizeOf(payload_layout) == 0) return;

                var next_len = path_len;
                if (next_len < path_buf.len) {
                    path_buf[next_len] = .{ .tag_payload = .{
                        .tag_index = disc,
                        .payload_layout = payload_layout,
                    } };
                    next_len += 1;
                }
                self.debugAssertValueMatchesLayoutAt(
                    proc_id,
                    stmt_id,
                    local_id,
                    value,
                    payload_layout,
                    visited,
                    path_buf,
                    next_len,
                    allow_zeroed_box_payload_holes,
                    residual_shell_absent_fields,
                    root_list_validation,
                );
            },
            .closure => {
                self.debugValueShapePanicAt(
                    proc_id,
                    stmt_id,
                    local_id,
                    layout_idx,
                    path_buf[0..path_len],
                    "closure value reached interpreter recursive validator unexpectedly",
                );
            },
        }
    }

    fn debugValueShapePanicAt(
        self: *LirInterpreter,
        proc_id: LirProcSpecId,
        stmt_id: ?CFStmtId,
        local_id: LocalId,
        layout_idx: layout_mod.Idx,
        path: []const DebugValuePathStep,
        comptime reason: []const u8,
    ) noreturn {
        if (comptime builtin.target.os.tag == .freestanding) {
            @trap();
        } else {
            if (stmt_id) |id| {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: proc {d} stmt {d}={any} assigned local {d} layout {d} invalid value shape at path {any}: {s}",
                    .{
                        @backingInt(proc_id),
                        @backingInt(id),
                        self.store.getCFStmt(id),
                        @backingInt(local_id),
                        @backingInt(layout_idx),
                        path,
                        reason,
                    },
                );
            }

            self.invariantFailed(
                "LIR/interpreter invariant violated: proc {d} assigned local {d} layout {d} invalid value shape at path {any}: {s}",
                .{
                    @backingInt(proc_id),
                    @backingInt(local_id),
                    @backingInt(layout_idx),
                    path,
                    reason,
                },
            );
        }
    }

    /// Run a procedure to its result. A frame-replacing call ends the
    /// activation that made it before the callee's begins, so a chain of them
    /// runs in this one native frame.
    fn evalProcSpec(
        self: *LirInterpreter,
        proc_id: LirProcSpecId,
        proc_spec: LirProcSpec,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
    ) Error!EvalProcResult {
        const entry_mark = self.scratch.mark();
        var carry_end = entry_mark;
        var step = try self.evalProcActivation(proc_id, proc_spec, args, arg_layouts);
        while (true) switch (step) {
            .result => |result| return result,
            .tail_call => |saved| {
                // Only the incoming carry can survive a transfer. Staging
                // the next call above it never accumulates activation data.
                self.scratch.restore(if (saved.transfers_carry) carry_end else entry_mark);
                const call = try self.copyTailCallToScratch(saved, &carry_end);
                self.pending_dyn_result = call.dyn_result;
                self.pending_arena = call.arena;
                step = try self.evalProcActivation(call.proc, self.store.getProcSpec(call.proc), call.args, call.arg_layouts);
            },
        };
    }

    /// Copy a frame-replacing call's arguments out of the frame that makes
    /// it, which ends before the callee's frame begins.
    fn saveTailCall(self: *LirInterpreter, call: TailCall) Error!TailCall {
        const storage = &self.tail_call_storage;
        storage.clearRetainingCapacity();
        const values_offset: usize = 0;
        const layouts_offset = std.mem.alignForward(usize, values_offset + call.args.len * @sizeOf(Value), @alignOf(layout_mod.Idx));
        const relocations_offset = std.mem.alignForward(usize, layouts_offset + call.arg_layouts.len * @sizeOf(layout_mod.Idx), @alignOf(TailCallRelocation));
        var bytes_end = relocations_offset + call.relocations.len * @sizeOf(TailCallRelocation);
        const arg_offsets = try self.evalAllocator().alloc(usize, call.args.len);
        for (call.args, call.arg_layouts, arg_offsets) |arg, arg_layout, *arg_offset| {
            const sa = self.helper.sizeAlignOf(arg_layout);
            bytes_end = std.mem.alignForward(usize, bytes_end, sa.alignment.toByteUnits());
            arg_offset.* = bytes_end;
            if (!arg.isZst()) bytes_end += sa.size;
        }
        const moved_offsets = try self.evalAllocator().alloc(usize, call.relocations.len);
        for (call.relocations, moved_offsets) |relocation, *moved_offset| {
            bytes_end = std.mem.alignForward(usize, bytes_end, relocation.alignment);
            moved_offset.* = bytes_end;
            bytes_end += relocation.size;
        }
        try storage.resize(self.allocator, bytes_end);
        const base_ptr = storage.items.ptr;
        const values: [*]Value = @ptrCast(@alignCast(base_ptr + values_offset));
        const layouts: [*]layout_mod.Idx = @ptrCast(@alignCast(base_ptr + layouts_offset));
        const relocations: [*]TailCallRelocation = @ptrCast(@alignCast(base_ptr + relocations_offset));
        @memcpy(layouts[0..call.arg_layouts.len], call.arg_layouts);
        @memcpy(relocations[0..call.relocations.len], call.relocations);
        for (call.args, call.arg_layouts, arg_offsets, 0..) |arg, arg_layout, arg_offset, index| {
            values[index] = if (arg.isZst()) arg else copied: {
                const copy = Value{ .ptr = base_ptr + arg_offset };
                copy.copyFrom(arg, self.helper.sizeOf(arg_layout));
                break :copied copy;
            };
        }
        for (call.relocations, moved_offsets) |relocation, moved_offset| {
            const moved = base_ptr + moved_offset;
            const address_cell = values[relocation.arg];
            @memcpy(moved[0..relocation.size], readAddress(address_cell)[0..relocation.size]);
            address_cell.write(usize, @intFromPtr(moved));
        }
        return .{
            .proc = call.proc,
            .args = values[0..call.args.len],
            .arg_layouts = layouts[0..call.arg_layouts.len],
            .dyn_result = call.dyn_result,
            .relocations = relocations[0..call.relocations.len],
            .transfers_carry = call.transfers_carry,
            .arena = call.arena,
        };
    }

    /// Move a saved frame-replacing call into scratch, where it stays until
    /// the activation it starts ends.
    fn copyTailCallToScratch(self: *LirInterpreter, saved: TailCall, carry_end: *ValueStack.Mark) Error!TailCall {
        for (saved.relocations) |relocation| {
            const moved = try self.allocAlignedByteSliceUninit(relocation.size, .fromByteUnits(@intCast(relocation.alignment)));
            const cell = saved.args[relocation.arg];
            @memcpy(moved, readAddress(cell)[0..relocation.size]);
            cell.write(usize, @intFromPtr(moved.ptr));
        }
        carry_end.* = self.scratch.mark();
        const args = try self.evalAllocator().alloc(Value, saved.args.len);
        const arg_layouts = try self.evalAllocator().dupe(layout_mod.Idx, saved.arg_layouts);
        for (saved.args, saved.arg_layouts, args) |arg, arg_layout, *copy| {
            copy.* = if (arg.isZst()) arg else try self.materializeLocalValue(arg, arg_layout);
        }
        return .{ .proc = saved.proc, .args = args, .arg_layouts = arg_layouts, .dyn_result = saved.dyn_result, .arena = saved.arena };
    }

    fn evalProcActivation(
        self: *LirInterpreter,
        proc_id: LirProcSpecId,
        proc_spec: LirProcSpec,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
    ) Error!ProcStep {
        const dyn_result = self.pending_dyn_result;
        self.pending_dyn_result = null;
        const caller_arena = self.pending_arena;
        self.pending_arena = null;
        const proc_arena = self.store.procArenaInfo(proc_id);
        if ((proc_spec.dyn_result != .none) != (dyn_result != null)) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: proc {d} dynamic result storage presence differed from its caller's",
                .{@backingInt(proc_id)},
            );
        }
        if (proc_arena.takes_caller_arena != (caller_arena != null)) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: proc {d} caller arena presence differed from ProcArenaInfo",
                .{@backingInt(proc_id)},
            );
        }
        try self.call_stack.append(self.allocator, proc_id);
        defer _ = self.call_stack.pop();
        errdefer self.recordFailedCallStackIfUnset() catch {};

        if (comptime builtin.mode == .debug) {
            if (self.call_depth >= max_call_depth) {
                return self.triggerCrash(stack_overflow_message);
            }
        }
        if (args.len != arg_layouts.len) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: proc {d} received {d} args but {d} arg layouts",
                .{ proc_spec.name.raw(), args.len, arg_layouts.len },
            );
        }

        if (proc_spec.hosted.get()) |hosted| {
            const param_layouts = try self.localLayouts(self.store.getLocalSpan(proc_spec.args));
            if (args.len != param_layouts.len) {
                return self.invariantFailedError(
                    "LIR/interpreter invariant violated: hosted proc {d} received {d} args but has {d} param layouts",
                    .{ proc_spec.name.raw(), args.len, param_layouts.len },
                );
            }
            const normalized_args = try self.evalAllocator().alloc(Value, args.len);
            for (args, arg_layouts, param_layouts, 0..) |arg, arg_layout, param_layout, i| {
                normalized_args[i] = try self.coerceExplicitRefValueToLayout(arg, arg_layout, param_layout);
            }
            return .{ .result = .{
                .value = try self.callHostedProc(proc_id, hosted, normalized_args, param_layouts, proc_spec.ret_layout),
                .layout = proc_spec.ret_layout,
            } };
        }

        trace.log(
            "enter proc={d} name={d} depth={d} args={d} ret_layout={d}",
            .{
                @backingInt(proc_id),
                proc_spec.name.raw(),
                self.call_depth,
                args.len,
                @backingInt(proc_spec.ret_layout),
            },
        );
        self.call_depth += 1;
        defer self.call_depth -= 1;

        var frame = try self.initFrame(proc_id, proc_spec);
        defer self.leaveFrame(&frame);
        frame.caller_drives = self.erased_caller_drives;
        self.erased_caller_drives = false;
        if (proc_spec.dyn_result.get()) |result_local| {
            frame.dyn_result = dyn_result;
            bindDynAddress(&frame, result_local, dyn_result.?);
        }
        if (proc_arena.takes_caller_arena) {
            frame.arena = caller_arena;
        } else if (proc_arena.mark_count > 0) {
            const own_arena: *builtins.scoped_arena.ScopedArena = @ptrCast(@alignCast(try self.frame_stack.alloc(
                @sizeOf(builtins.scoped_arena.ScopedArena),
                .of(builtins.scoped_arena.ScopedArena),
            )));
            own_arena.* = builtins.scoped_arena.ScopedArena.init();
            try self.active_owned_arenas.append(self.allocator, own_arena);
            frame.arena = own_arena;
            frame.owns_arena = true;
        }
        if (proc_arena.mark_count > 0) {
            const marks_ptr: [*]builtins.scoped_arena.Mark = @ptrCast(@alignCast(try self.frame_stack.alloc(
                @as(usize, proc_arena.mark_count) * @sizeOf(builtins.scoped_arena.Mark),
                .of(builtins.scoped_arena.Mark),
            )));
            frame.marks = marks_ptr[0..proc_arena.mark_count];
        }

        const params = self.store.getLocalSpan(proc_spec.args);
        if (params.len != args.len) {
            if (builtin.mode == .debug) {
                debugPrint("debug_proc_arg_count_mismatch proc={d} params=", .{@backingInt(proc_id)});
                for (0..params.len) |i| {
                    const param = GuardedList.at(params, i);
                    debugPrint("{d}:{d} ", .{ @backingInt(param), @backingInt(self.store.getLocal(param).layout_idx) });
                }
                debugPrint(" args=", .{});
                for (arg_layouts, 0..) |arg_layout, i| {
                    debugPrint("{d}:{d} ", .{ i, @backingInt(arg_layout) });
                }
                debugPrint(" abi={s} hosted={}\n", .{ @tagName(proc_spec.abi), proc_spec.hosted.get() != null });
                self.debugDumpProc(proc_id);
            }
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: proc {d} expected {d} args but got {d}",
                .{ proc_spec.name.raw(), params.len, args.len },
            );
        }
        if (params.len != arg_layouts.len) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: proc {d} expected {d} arg layouts but got {d}",
                .{ proc_spec.name.raw(), params.len, arg_layouts.len },
            );
        }
        for (0..params.len) |i| {
            const param = GuardedList.at(params, i);
            const arg = args[i];
            const arg_layout = arg_layouts[i];
            const param_layout = self.store.getLocal(param).layout_idx;
            const is_erased_reuse_arg = proc_spec.erased_reuse_arg.get() == param;
            if (proc_spec.abi == .erased_callable and i + 2 == params.len) {
                if (param_layout != .opaque_ptr or arg_layout != .opaque_ptr) {
                    return self.invariantFailedError(
                        "LIR/interpreter invariant violated: erased callable proc {d} hidden capture parameter was not opaque_ptr",
                        .{@backingInt(proc_id)},
                    );
                }
            }

            if (builtin.mode == .debug and arg_layout != param_layout) {
                const actual_layout_val = self.layout_store.getLayout(arg_layout);
                const expected_layout_val = self.layout_store.getLayout(param_layout);
                if (actual_layout_val.tag == .struct_ or expected_layout_val.tag == .struct_ or
                    actual_layout_val.tag == .tag_union or expected_layout_val.tag == .tag_union or
                    (actual_layout_val.tag == .scalar and (expected_layout_val.tag == .box or expected_layout_val.tag == .box_of_zst)))
                {
                    debugPrint(
                        "LIR/interpreter invariant violated before proc arg coercion: proc={d} name={d} arg_index={d} actual_layout={d} ({s}) expected_layout={d} ({s}) param_local={d}\n",
                        .{
                            @backingInt(proc_id),
                            proc_spec.name.raw(),
                            i,
                            @backingInt(arg_layout),
                            @tagName(actual_layout_val.tag),
                            @backingInt(param_layout),
                            @tagName(expected_layout_val.tag),
                            @backingInt(param),
                        },
                    );
                    debugPrint("  call stack:", .{});
                    for (self.call_stack.items) |stack_proc| {
                        debugPrint(" {d}", .{@backingInt(stack_proc)});
                    }
                    debugPrint("\n", .{});
                    for (self.call_stack.items) |stack_proc| {
                        self.debugDumpProc(stack_proc);
                    }
                }
            }

            const coerced = try self.coerceExplicitRefValueToLayout(
                arg,
                arg_layout,
                param_layout,
            );
            if (is_erased_reuse_arg and (coerced.isZst() or self.readBoxedDataPointer(coerced) == null)) {
                // Null is valid only for this explicitly marked ABI ownership
                // input: it means the caller declined destination reuse.
                if (self.layout_store.getLayout(param_layout).tag != .erased_callable) {
                    return self.invariantFailedError(
                        "LIR/interpreter invariant violated: erased reuse parameter in proc {d} did not have erased_callable layout",
                        .{@backingInt(proc_id)},
                    );
                }
                frame.setLocal(param, coerced);
            } else {
                try self.setLocalChecked(&frame, null, param, coerced, false);
            }
        }
        const body = self.requireProcBody(proc_id, proc_spec);
        if (trace.enabled) self.debugDumpProc(proc_id);
        const outcome = try self.execStmtChain(&frame, body);
        return switch (outcome) {
            .tail_call => |call| .{ .tail_call = try self.saveTailCall(call) },
            .returned => |ret_local| blk: {
                trace.log(
                    "return proc={d} name={d} depth={d}",
                    .{ @backingInt(proc_id), proc_spec.name.raw(), self.call_depth },
                );
                if (frame.dyn_result) |result_storage| {
                    // The result is the caller's storage, which receives the
                    // returned bytes unless the procedure built them there.
                    // A procedure that left a call pending returns no value.
                    const returned = try self.localBytes(&frame, ret_local);
                    if (returned != result_storage and !self.hasPendingCall()) {
                        boxy.walk.copy(try self.localDesc(&frame, proc_spec.dyn_result.get().?), result_storage, returned);
                    }
                    break :blk .{ .result = .{ .value = Value.zst, .layout = proc_spec.ret_layout } };
                }
                const raw_result = try self.getLocalChecked(&frame, ret_local);
                const raw_layout = self.store.getLocal(ret_local).layout_idx;
                // A procedure that left a call pending returns no value; the
                // pending call produces the result.
                if (self.hasPendingCall()) break :blk .{ .result = .{
                    .value = try self.poisonUninitializedValue(raw_layout),
                    .layout = raw_layout,
                } };
                if (builtin.mode == .debug) {
                    var visited = std.ArrayList(DebugVisitedValue).empty;
                    defer visited.deinit(self.evalAllocator());
                    self.debugAssertValueMatchesLayout(proc_id, null, ret_local, raw_result, raw_layout, &visited, false, .empty(), .items);
                }
                const raw_layout_val = self.layout_store.getLayout(raw_layout);
                const coercion_unwraps = raw_layout != proc_spec.ret_layout and
                    (if (raw_layout_val.tag == .box)
                        raw_layout_val.getIdx() == proc_spec.ret_layout
                    else
                        raw_layout_val.tag == .box_of_zst and proc_spec.ret_layout == .zst);
                const coerced_result = try self.coerceExplicitRefValueToLayout(
                    raw_result,
                    raw_layout,
                    proc_spec.ret_layout,
                );
                if (builtin.mode == .debug) {
                    var visited = std.ArrayList(DebugVisitedValue).empty;
                    defer visited.deinit(self.evalAllocator());
                    self.debugAssertValueMatchesLayout(proc_id, null, ret_local, coerced_result, proc_spec.ret_layout, &visited, false, .empty(), .items);
                }
                // When the declared return layout merely relabels the returned
                // local's bytes, the result keeps the local's own layout.
                const result_layout = if (coercion_unwraps) proc_spec.ret_layout else raw_layout;
                break :blk .{ .result = .{
                    .value = try self.materializeLocalValue(coerced_result, result_layout),
                    .layout = result_layout,
                } };
            },
        };
    }

    fn initFrame(self: *LirInterpreter, proc_id: LirProcSpecId, proc_spec: LirProcSpec) Error!Frame {
        const locals = self.store.getLocalSpan(proc_spec.frame_locals);
        const slot_index = try self.frameSlotIndex(proc_id, proc_spec.frame_locals, locals);
        const stack_mark = self.frame_stack.mark();
        errdefer self.frame_stack.restore(stack_mark);
        const slots_ptr: [*]LocalSlot = @ptrCast(@alignCast(try self.frame_stack.alloc(
            locals.len * @sizeOf(LocalSlot),
            .of(LocalSlot),
        )));
        const slots = slots_ptr[0..locals.len];
        if (std.debug.runtime_safety) @memset(slots, .{});
        // A zero-sized local holds its only value from the start.
        for (slot_index.zst_slots) |slot| slots[slot].val = Value.zst;
        const storage = try self.frame_stack.alloc(
            slot_index.storage_size,
            .fromByteUnits(slot_index.storage_alignment.toByteUnits()),
        );

        return .{
            .proc_id = proc_id,
            .ret_layout = proc_spec.ret_layout,
            .locals = locals,
            .slot_base = slot_index.base,
            .slot_of = slot_index.slot_of.view(),
            .join_points = self.store.getJoinPointSpan(proc_spec.join_points),
            .slots = slots,
            .storage = storage,
            .storage_offsets = slot_index.storage_offsets,
            .storage_sizes = slot_index.storage_sizes,
            .dyn_frame_slots = slot_index.dyn_frame_slots,
            .frame_callables = slot_index.frame_callables,
            .stack_box_slots = slot_index.stack_box_slots,
            .stack_mark = stack_mark,
        };
    }

    /// The reusable payload pointer of a `.stack_frame`-promoted box
    /// statement in `frame`'s storage (O(1) across loop iterations).
    fn frameStackBoxData(frame: *const Frame, stmt: CFStmtId) [*]u8 {
        var low: usize = 0;
        var high: usize = frame.stack_box_slots.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            const slot = frame.stack_box_slots[mid];
            if (slot.stmt == stmt) return frame.storage + slot.offset;
            if (@backingInt(slot.stmt) < @backingInt(stmt)) low = mid + 1 else high = mid;
        }
        base.invariant("LIR/interpreter invariant violated: stack_frame box stmt {d} has no frame storage", .{@backingInt(stmt)});
    }

    /// The data pointer of the callable frame packing `stmt` builds in
    /// `frame`'s storage.
    fn frameCallableData(frame: *const Frame, stmt: CFStmtId) [*]u8 {
        var low: usize = 0;
        var high: usize = frame.frame_callables.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            const slot = frame.frame_callables[mid];
            if (slot.stmt == stmt) return frame.storage + slot.offset + frame_callable_prefix;
            if (@backingInt(slot.stmt) < @backingInt(stmt)) low = mid + 1 else high = mid;
        }
        base.invariant("LIR/interpreter invariant violated: frame packing {d} has no frame storage", .{@backingInt(stmt)});
    }

    /// End `frame`: in a debug build, retire its frame callables first, so a
    /// callable that outlived its frame fails when anything retains,
    /// releases or calls it.
    fn leaveFrame(self: *LirInterpreter, frame: *const Frame) void {
        if (frame.owns_arena) {
            const popped = self.active_owned_arenas.pop() orelse unreachable; // frame.owns_arena was set only after appending to active_owned_arenas
            std.debug.assert(popped == frame.arena.?);
            popped.deinit(&self.roc_ops);
        }
        if (std.debug.runtime_safety) {
            for (frame.frame_callables) |slot| builtins.erased_callable.retireFrame(frame.storage + slot.offset + frame_callable_prefix);
        }
        self.frame_stack.restore(frame.stack_mark);
    }

    /// The bytes one frame packing's storage takes: the refcount prefix, the
    /// erased-callable header and the capture, as `evalPackedErasedFn`
    /// lays them out.
    fn frameCallableBytes(self: *LirInterpreter, data: LIR.PackedErasedFnData) usize {
        const capture_value_size: usize = if (data.capture_layout.get()) |capture_layout| self.helper.sizeOf(capture_layout) else 0;
        return frame_callable_prefix + builtins.erased_callable.payloadSize(erased_callable_context_capture_offset + capture_value_size);
    }

    /// The bytes a frame closure whose capture record `desc` describes takes
    /// in the dynamic frame region, laid out as `allocInterpreterClosure`
    /// lays out a heap one, after the refcount prefix.
    fn frameClosureBytes(desc: *const boxy.TypeDesc) usize {
        return frame_callable_prefix + builtins.erased_callable.payloadSize(erased_callable_context_capture_offset + desc.size);
    }

    /// The frame packings of `proc_id`'s body, sorted by statement.
    fn collectFramePackings(self: *LirInterpreter, proc_id: LirProcSpecId) Allocator.Error![]const CFStmtId {
        const spec = self.store.getProcSpecImmediate(proc_id);
        if (!spec.shapes.erased_pack) return &.{};
        const body = spec.body.get() orelse return &.{};
        var packs = std.ArrayList(CFStmtId).empty;
        errdefer packs.deinit(self.allocator);
        var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(self.store, body, self.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = self.store.getCFStmt(stmt_id);
            if (stmt != .assign_packed_erased_fn) continue;
            if (self.store.stmtRow(stmt.assign_packed_erased_fn.data).frame) try packs.append(self.allocator, stmt_id);
        }
        std.mem.sort(CFStmtId, packs.items, {}, struct {
            fn lessThan(_: void, a: CFStmtId, b: CFStmtId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.lessThan);
        return packs.toOwnedSlice(self.allocator);
    }

    /// The `.stack_frame`-promoted box statements (`box_box` /
    /// `box_alloc_zeroed` with `.box` target layout) of `proc_id`'s body,
    /// sorted by statement id.
    fn collectStackFrameBoxes(self: *LirInterpreter, proc_id: LirProcSpecId) Allocator.Error![]const CFStmtId {
        const spec = self.store.getProcSpecImmediate(proc_id);
        const body = spec.body.get() orelse return &.{};
        var stmts = std.ArrayList(CFStmtId).empty;
        errdefer stmts.deinit(self.allocator);
        var walk = try lir.BodyClone.ReachableStmts.initWithAllocator(self.store, body, self.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = self.store.getCFStmt(stmt_id);
            if (stmt != .assign_low_level) continue;
            const ll = stmt.assign_low_level;
            if (ll.op != .box_box and ll.op != .box_alloc_zeroed) continue;
            if (self.store.stmtRowOrDefault(ll.extra).alloc_storage != .stack_frame) continue;
            if (self.layout_store.getLayout(self.store.getLocal(ll.target).layout_idx).tag != .box) continue;
            try stmts.append(self.allocator, stmt_id);
        }
        std.mem.sort(CFStmtId, stmts.items, {}, struct {
            fn lessThan(_: void, a: CFStmtId, b: CFStmtId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.lessThan);
        return stmts.toOwnedSlice(self.allocator);
    }

    /// The slot index of `proc_id`, built from its sorted frame locals on
    /// first entry and rebuilt when the frame-local span changes.
    fn frameSlotIndex(
        self: *LirInterpreter,
        proc_id: LirProcSpecId,
        span: LIR.LocalSpan,
        locals: LirStore.StoreSpanBorrow(LocalId, "local_ids"),
    ) Allocator.Error!FrameSlotIndex {
        const entry = try self.frame_slot_indexes.getOrPut(proc_id);
        if (entry.found_existing) {
            if (entry.value_ptr.span.get()) |built| {
                if (built.start == span.start and built.len == span.len) return entry.value_ptr.*;
            }
            entry.value_ptr.deinit(self.allocator);
        }
        // Until the index is built, the entry names no span, so a failed
        // build is rebuilt on the next entry.
        entry.value_ptr.* = .{ .span = .none, .base = 0, .slot_of = .{} };
        if (locals.len == 0) {
            entry.value_ptr.span = .some(span);
            return entry.value_ptr.*;
        }
        const base_id = @backingInt(GuardedList.at(locals, 0));
        const last_id = @backingInt(GuardedList.at(locals, locals.len - 1));
        var slot_of = try FrameSlotColumn.initFilled(self.allocator, @as(usize, last_id - base_id) + 1);
        errdefer slot_of.deinit(self.allocator);
        var zst_count: usize = 0;
        var dyn_frame_count: usize = 0;
        var has_box_local = false;
        for (0..locals.len) |slot| {
            const local_id = GuardedList.at(locals, slot);
            slot_of.set(@backingInt(local_id) - base_id, @fromBackingInt(@intCast(slot)));
            const local = self.store.getLocal(local_id);
            const layout_tag = self.layout_store.getLayout(local.layout_idx).tag;
            if (layout_tag == .zst) zst_count += 1;
            if (layout_tag == .box) has_box_local = true;
            if (local.dyn) |dyn| {
                if (dyn.storage == .frame or dyn.storage == .frame_callable) dyn_frame_count += 1;
            }
        }
        const zst_slots = try self.allocator.alloc(u32, zst_count);
        errdefer self.allocator.free(zst_slots);
        const dyn_frame_slots = try self.allocator.alloc(u32, dyn_frame_count);
        errdefer self.allocator.free(dyn_frame_slots);
        var next_dyn_frame: usize = 0;
        const storage_offsets = try self.allocator.alloc(u32, locals.len);
        errdefer self.allocator.free(storage_offsets);
        const storage_sizes = try self.allocator.alloc(u32, locals.len);
        errdefer self.allocator.free(storage_sizes);
        var next_zst: usize = 0;
        var storage_size: usize = 0;
        var storage_alignment: layout_mod.RocAlignment = .@"1";
        for (0..locals.len) |slot| {
            const local_id = GuardedList.at(locals, slot);
            const layout_idx = self.store.getLocal(local_id).layout_idx;
            if (self.layout_store.getLayout(layout_idx).tag == .zst) {
                zst_slots[next_zst] = @intCast(slot);
                next_zst += 1;
            }
            if (self.store.getLocal(local_id).dyn) |dyn| {
                if (dyn.storage == .frame or dyn.storage == .frame_callable) {
                    dyn_frame_slots[next_dyn_frame] = @intCast(slot);
                    next_dyn_frame += 1;
                }
            }
            const sa = self.helper.sizeAlignOf(layout_idx);
            storage_size = std.mem.alignForward(usize, storage_size, sa.alignment.toByteUnits());
            storage_offsets[slot] = std.math.cast(u32, storage_size) orelse return error.OutOfMemory;
            storage_sizes[slot] = std.math.cast(u32, sa.size) orelse return error.OutOfMemory;
            storage_size += sa.size;
            storage_alignment = maxRocAlignment(storage_alignment, sa.alignment);
        }
        const packs = try self.collectFramePackings(proc_id);
        defer self.allocator.free(packs);
        const frame_callables = try self.allocator.alloc(FrameCallableSlot, packs.len);
        errdefer self.allocator.free(frame_callables);
        if (packs.len != 0) {
            const callable_alignment: layout_mod.RocAlignment = .fromByteUnits(builtins.erased_callable.payload_alignment);
            storage_alignment = maxRocAlignment(storage_alignment, callable_alignment);
            for (packs, frame_callables) |pack, *slot| {
                storage_size = std.mem.alignForward(usize, storage_size, builtins.erased_callable.payload_alignment);
                slot.* = .{ .stmt = pack, .offset = std.math.cast(u32, storage_size) orelse return error.OutOfMemory };
                storage_size += self.frameCallableBytes(self.store.stmtRow(self.store.getCFStmtImmediate(pack).assign_packed_erased_fn.data));
            }
        }
        const box_stmts = if (has_box_local) try self.collectStackFrameBoxes(proc_id) else &.{};
        defer if (box_stmts.len != 0) self.allocator.free(box_stmts);
        const stack_box_slots = try self.allocator.alloc(FrameCallableSlot, box_stmts.len);
        errdefer self.allocator.free(stack_box_slots);
        for (box_stmts, stack_box_slots) |stmt_id, *slot| {
            const target_layout = self.store.getLocal(self.store.getCFStmtImmediate(stmt_id).assign_low_level.target).layout_idx;
            const box_abi = self.layout_store.builtinBoxAbi(target_layout);
            const elem_align: usize = @max(@as(usize, box_abi.elem_alignment), 1);
            const elem_size: usize = @max(@as(usize, box_abi.elem_size), 1);
            storage_alignment = maxRocAlignment(storage_alignment, .fromByteUnits(@intCast(elem_align)));
            storage_size = std.mem.alignForward(usize, storage_size, elem_align);
            slot.* = .{ .stmt = stmt_id, .offset = std.math.cast(u32, storage_size) orelse return error.OutOfMemory };
            storage_size += elem_size;
        }
        entry.value_ptr.* = .{
            .span = .some(span),
            .base = base_id,
            .slot_of = slot_of,
            .zst_slots = zst_slots,
            .storage_offsets = storage_offsets,
            .storage_sizes = storage_sizes,
            .storage_size = storage_size,
            .storage_alignment = storage_alignment,
            .dyn_frame_slots = dyn_frame_slots,
            .frame_callables = frame_callables,
            .stack_box_slots = stack_box_slots,
        };
        return entry.value_ptr.*;
    }

    fn requireProcBody(self: *LirInterpreter, proc_id: LirProcSpecId, proc_spec: LirProcSpec) CFStmtId {
        return proc_spec.body.get() orelse self.invariantFailed(
            "LIR/interpreter invariant violated: non-hosted proc {d} missing statement body",
            .{@backingInt(proc_id)},
        );
    }

    fn execStmtChain(
        self: *LirInterpreter,
        frame: *Frame,
        start_stmt: CFStmtId,
    ) Error!ExecOutcome {
        var current = start_stmt;
        // Every statement stores what it computes in frame locals, so what
        // earlier statements left in scratch is dead once the next begins.
        const chain_mark = self.scratch.mark();
        while (true) {
            self.scratch.restore(chain_mark);
            self.active_proc_id = frame.proc_id;
            self.active_stmt_id = current;
            switch (self.store.getCFStmtImmediate(current).*) {
                .assign_ref => |assign| {
                    if (assign.op.kind == .field and self.store.getLocal(assign.op.source).dyn != null) {
                        const record_desc = self.store.getLocal(assign.op.source).dyn.?.desc;
                        try self.execDyn(frame, current, assign.target, .{ .field_addr = .{ .base = assign.op.source, .desc = record_desc, .field_index = .{ .immediate = assign.op.index } } });
                        // Release the slot a stamped field take left
                        // (`LIR.RefExtra.releases_recursion_box`).
                        if (self.store.stmtRowOrDefault(assign.extra).releases_recursion_box) {
                            boxy.compiled.fieldReleaseBox(try self.descAt(frame, record_desc), try self.localBytes(frame, assign.op.source), assign.op.index, &self.roc_ops);
                        }
                        current = assign.next;
                        continue;
                    }
                    if (assign.op.kind == .tag_payload_struct and self.store.getLocal(assign.op.source).dyn != null) {
                        try self.execDyn(frame, current, assign.target, .{ .tag_payload_addr = .{ .base = assign.op.source, .desc = self.store.getLocal(assign.op.source).dyn.?.desc, .payload_index = 0 } });
                        if (self.store.stmtRowOrDefault(assign.extra).releases_recursion_box) {
                            boxy.compiled.tagPayloadReleaseBox(try self.descAt(frame, self.store.getLocal(assign.op.source).dyn.?.desc), try self.localBytes(frame, assign.op.source), &self.roc_ops);
                        }
                        current = assign.next;
                        continue;
                    }
                    if (assign.op.kind == .local and self.store.getLocal(assign.target).dyn != null) {
                        try self.execDyn(frame, current, assign.target, .{ .copy = .{ .src = assign.op.source, .desc = self.store.getLocal(assign.target).dyn.?.desc } });
                        current = assign.next;
                        continue;
                    }
                    const target_layout = self.store.getLocal(assign.target).layout_idx;
                    const value = try self.evalAssignRef(frame, assign.op, target_layout);
                    try self.setLocalCheckedWithResidualShell(
                        frame,
                        current,
                        assign.target,
                        value,
                        false,
                        self.store.stmtRowOrDefault(assign.extra).residual_shell_absent_fields,
                        switch (assign.op.kind) {
                            .local, .list_reinterpret, .nominal => .descriptor,
                            .field, .tag_payload, .tag_payload_struct, .discriminant => .items,
                        },
                    );
                    current = assign.next;
                },
                .assign_literal => |assign| {
                    try self.setLocalChecked(frame, current, assign.target, try self.evalLiteral(assign.value, self.store.getLocal(assign.target).layout_idx), false);
                    current = assign.next;
                },
                .init_uninitialized => |uninit| {
                    // A dynamic local's storage exists once its address is
                    // set; its bytes are undefined until written.
                    if (self.store.getLocal(uninit.target).dyn != null) {
                        current = uninit.next;
                        continue;
                    }
                    frame.setLocal(
                        uninit.target,
                        try self.poisonUninitializedValue(self.store.getLocal(uninit.target).layout_idx),
                    );
                    current = uninit.next;
                },
                .assign_call => |assign| {
                    const extra = self.store.stmtRowOrDefault(assign.extra);
                    const callee = self.store.getProcSpecImmediate(assign.proc);
                    const call_args = try self.prepareCallArgs(frame, callee, self.store.getLocalSpan(assign.args), extra.frame_call);
                    const arg_values = call_args.values;
                    const arg_layouts = call_args.layouts;
                    if (extra.frame_call != .ordinary) {
                        if (extra.pass_arena) {
                            std.debug.assert(!frame.owns_arena);
                        }
                        return .{ .tail_call = .{
                            .proc = assign.proc,
                            .args = arg_values,
                            .arg_layouts = arg_layouts,
                            .dyn_result = if (callee.dyn_result == .none) null else frame.dyn_result orelse return self.invariantFailedError(
                                "LIR/interpreter invariant violated: proc {d} replaces its frame with a dynamic-result call but has no result storage",
                                .{@backingInt(frame.proc_id)},
                            ),
                            .relocations = call_args.relocations,
                            .transfers_carry = extra.frame_call == .transfer,
                            .arena = if (extra.pass_arena) frame.arena else null,
                        } };
                    }
                    const result_storage: ?[*]u8 = if (callee.dyn_result == .none) null else try self.callResultStorage(frame, assign.target);
                    const call_loc = self.activeStmtLoc();
                    const call_region = self.activeStmtRegion();
                    const call_inline_scope = self.activeStmtInlineScope();
                    self.pending_dyn_result = result_storage;
                    self.pending_arena = if (extra.pass_arena) frame.arena else null;
                    const result = self.evalProcById(assign.proc, arg_values, arg_layouts) catch |err| {
                        self.recordCallerFailureLocForCalleeError(call_loc, call_region, call_inline_scope, err);
                        return err;
                    };
                    if (self.hasPendingCall()) {
                        if (!drivesHere(frame, extra.drive)) {
                            // The pending call produces this statement's
                            // value; this procedure returns to whoever makes
                            // it without reading the value.
                            if (self.store.getLocal(assign.target).dyn == null) frame.setLocal(assign.target, result.value);
                            current = assign.next;
                            continue;
                        }
                        const storage = try self.targetStorage(frame, assign.target);
                        try self.drivePendingInto(storage, try self.targetSize(frame, assign.target));
                        try self.finishResultStorage(frame, current, assign.target, storage);
                        current = assign.next;
                        continue;
                    }
                    if (result_storage) |storage| {
                        try self.finishResultStorage(frame, current, assign.target, storage);
                        current = assign.next;
                        continue;
                    }
                    if (self.store.getLocal(assign.target).dyn != null) {
                        try self.writeDynLocal(frame, assign.target, result.value.ptr);
                        current = assign.next;
                        continue;
                    }
                    const target_layout = self.store.getLocal(assign.target).layout_idx;
                    try self.checkCallResultLayout(result.layout, target_layout);
                    try self.setLocalChecked(
                        frame,
                        current,
                        assign.target,
                        result.value,
                        false,
                    );
                    current = assign.next;
                },
                .assign_call_erased => |assign_stmt| {
                    const assign = self.store.stmtRow(assign_stmt.data);
                    const arg_locals = self.store.getLocalSpan(assign.args);
                    const arg_values = try self.collectLocalValues(frame, arg_locals);
                    const arg_layouts = try self.evalAllocator().alloc(layout_mod.Idx, arg_locals.len);
                    for (arg_layouts, 0..) |*item, i| item.* = self.layout_store.runtimeRepresentationLayoutIdx(self.store.getLocal(GuardedList.at(arg_locals, i)).layout_idx);
                    const call_loc = self.activeStmtLoc();
                    const call_region = self.activeStmtRegion();
                    const call_inline_scope = self.activeStmtInlineScope();
                    const target_layout = self.store.getLocal(assign_stmt.target).layout_idx;
                    const result = if (assign.deferred) deferred: {
                        if (self.hasPendingCall()) {
                            return self.invariantFailedError(
                                "LIR/interpreter invariant violated: deferred an erased call while another was pending",
                                .{},
                            );
                        }
                        self.pending_erased = try self.ownPendingErasedCall(.{
                            .closure = try self.getLocalChecked(frame, assign.closure),
                            .closure_layout = self.store.getLocal(assign.closure).layout_idx,
                            .args = arg_values,
                            .arg_layouts = arg_layouts,
                            .arg_plan = assign.arg_plan,
                            .site_layout = target_layout,
                            .transfer = assign.reuse_closure,
                        });
                        if (!drivesHere(frame, assign.drive)) {
                            frame.setLocal(assign_stmt.target, try self.poisonUninitializedValue(target_layout));
                            current = assign_stmt.next;
                            continue;
                        }
                        break :deferred self.drivePendingValue(target_layout) catch |err| {
                            self.recordCallerFailureLocForCalleeError(call_loc, call_region, call_inline_scope, err);
                            return err;
                        };
                    } else self.evalErasedCall(
                        frame,
                        assign.closure,
                        arg_values,
                        arg_layouts,
                        assign.arg_plan,
                        target_layout,
                        assign.reuse_closure,
                    ) catch |err| {
                        self.recordCallerFailureLocForCalleeError(call_loc, call_region, call_inline_scope, err);
                        return err;
                    };
                    try self.checkCallResultLayout(result.layout, target_layout);
                    try self.setLocalChecked(
                        frame,
                        current,
                        assign_stmt.target,
                        result.value,
                        false,
                    );
                    current = assign_stmt.next;
                },
                .assign_packed_erased_fn => |assign_stmt| {
                    const assign = self.store.stmtRow(assign_stmt.data);
                    try self.setLocalChecked(
                        frame,
                        current,
                        assign_stmt.target,
                        try self.evalPackedErasedFn(frame, current, assign, self.store.getLocal(assign_stmt.target).layout_idx),
                        false,
                    );
                    current = assign_stmt.next;
                },
                .assign_low_level => |assign| {
                    if (self.store.stmtRowOrDefault(assign.extra).dyn_elem_desc) {
                        try self.execDynElemLowLevel(frame, current, assign);
                        current = assign.next;
                        continue;
                    }
                    const arg_locals = self.store.getLocalSpan(assign.args);
                    // Low-level operations read their arguments only for the
                    // duration of `evalLowLevel`, so short argument lists live
                    // in stack buffers rather than in the evaluation arena,
                    // which is not released until the evaluation ends.
                    var value_buffer: [low_level_inline_args]Value = undefined;
                    var layout_buffer: [low_level_inline_args]layout_mod.Idx = undefined;
                    const inline_args = arg_locals.len <= low_level_inline_args;
                    const arg_values = if (inline_args)
                        try self.collectLocalValuesInto(frame, arg_locals, value_buffer[0..arg_locals.len])
                    else
                        try self.collectLocalValues(frame, arg_locals);
                    const arg_layouts = if (inline_args)
                        self.localLayoutsInto(arg_locals, layout_buffer[0..arg_locals.len])
                    else
                        try self.localLayouts(arg_locals);
                    const ret_layout = self.store.getLocal(assign.target).layout_idx;
                    const ll_extra = self.store.stmtRowOrDefault(assign.extra);
                    const observation = if (ll_extra.alloc_storage == .heap and frame.arena == null and !self.has_non_heap_allocs)
                        rc_conformance.beginStatement(assign.op, arg_values.len)
                    else
                        null;
                    if (observation) |obs| self.conformanceSnapshotArgs(obs, arg_values, arg_layouts);
                    const value = try self.evalLowLevel(.{
                        .op = assign.op,
                        .args = arg_values,
                        .arg_layouts = arg_layouts,
                        .ret_layout = ret_layout,
                        .callable_proc = null,
                        .unique_args = ll_extra.unique_args,
                        .interchangeable = ll_extra.interchangeable,
                        .alloc_storage = ll_extra.alloc_storage,
                        .arena = frame.arena,
                        .stack_box_ptr = if (ll_extra.alloc_storage == .stack_frame and
                            (assign.op == .box_box or assign.op == .box_alloc_zeroed) and
                            self.layout_store.getLayout(ret_layout).tag == .box)
                            frameStackBoxData(frame, current)
                        else
                            null,
                    });
                    if (observation) |obs| {
                        self.conformanceSnapshotResult(obs, value, ret_layout);
                        rc_conformance.endStatement(obs);
                    }
                    try self.setLocalChecked(frame, current, assign.target, value, assign.op == .box_alloc_zeroed);
                    current = assign.next;
                },
                .assign_list => |assign| {
                    try self.setLocalChecked(frame, current, assign.target, try self.evalListLiteral(frame, assign.elems, self.store.getLocal(assign.target).layout_idx, assign.storage), false);
                    current = assign.next;
                },
                .assign_struct => |assign| {
                    try self.setLocalChecked(frame, current, assign.target, try self.evalStructLiteral(frame, assign.fields, self.store.getLocal(assign.target).layout_idx), false);
                    current = assign.next;
                },
                .assign_tag => |assign| {
                    const tag_value = try self.evalTagLiteral(
                        frame,
                        assign.variant_index,
                        assign.discriminant,
                        assign.payload,
                        self.store.getLocal(assign.target).layout_idx,
                    );
                    try self.setLocalChecked(frame, current, assign.target, tag_value, false);
                    current = assign.next;
                },
                .store_struct => |assign| {
                    const dest = try self.getLocalChecked(frame, assign.dest);
                    const value = try self.evalStructLiteral(frame, assign.fields, assign.struct_layout);
                    _ = try self.evalPtrStore(dest, value, assign.struct_layout);
                    current = assign.next;
                },
                .store_tag => |assign| {
                    const dest = try self.getLocalChecked(frame, assign.dest);
                    const value = try self.evalTagLiteral(
                        frame,
                        assign.variant_index,
                        assign.discriminant,
                        assign.payload,
                        assign.tag_layout,
                    );
                    _ = try self.evalPtrStore(dest, value, assign.tag_layout);
                    current = assign.next;
                },
                .set_local => |assign| {
                    if (self.store.getLocal(assign.target).dyn != null or self.store.getLocal(assign.value).dyn != null) {
                        try self.copyLocalBytes(frame, current, assign.target, assign.value);
                        current = assign.next;
                        continue;
                    }
                    const target_layout = self.store.getLocal(assign.target).layout_idx;
                    const normalized = try self.coerceExplicitRefValueToLayout(
                        try self.getLocalChecked(frame, assign.value),
                        self.store.getLocal(assign.value).layout_idx,
                        target_layout,
                    );
                    try self.setLocalChecked(
                        frame,
                        current,
                        assign.target,
                        normalized,
                        false,
                    );
                    current = assign.next;
                },
                .dyn => |dyn_stmt| {
                    try self.execDyn(frame, current, dyn_stmt.target, self.store.stmtRow(dyn_stmt.data));
                    current = dyn_stmt.next;
                },
                .debug => |debug_stmt| {
                    self.roc_ops.dbg(self.readRocStr(try self.getLocalChecked(frame, debug_stmt.message)));
                    current = debug_stmt.next;
                },
                .expect => |expect_stmt| {
                    const cond_local = expect_stmt.condition;
                    const cond_value = try self.layoutRuntime().readSwitchValue(
                        try self.getLocalChecked(frame, cond_local),
                        self.store.getLocal(cond_local).layout_idx,
                    );
                    if (expect_stmt.site) |site| {
                        const observer = self.expect_observer orelse
                            self.invariantFailed("test expect reached the interpreter without an observer", .{});
                        observer.observe(observer.context, site, cond_value != 0);
                    } else if (cond_value == 0) {
                        try self.roc_env.recordExpectFailure("expect failed", self.store.stmtRegion(current), self.store.stmtLoc(current));
                        self.roc_ops.expectFailed("expect failed");
                    }
                    current = expect_stmt.next;
                },
                .runtime_error => {
                    if (builtin.mode == .debug) {
                        debugPrint(
                            "debug_runtime_error proc={d} stmt={d}\n",
                            .{ @backingInt(frame.proc_id), @backingInt(current) },
                        );
                        debugPrint("  call stack:", .{});
                        for (self.call_stack.items) |stack_proc| {
                            debugPrint(" {d}", .{@backingInt(stack_proc)});
                        }
                        debugPrint("\n", .{});
                        self.debugDumpProc(frame.proc_id);
                    }
                    return self.runtimeError("RuntimeError");
                },
                .comptime_exhaustiveness_failed => {
                    self.failed_crash_stmt = current;
                    return self.triggerCrash(LIR.comptime_exhaustiveness_failure_message);
                },
                .incref => |inc| {
                    if (builtin.mode == .debug and !frame.isAssigned(inc.value)) {
                        debugPrint(
                            "LIR/interpreter invariant violated before incref: local {d} unassigned in proc {d} at stmt {d}\n",
                            .{ @backingInt(inc.value), @backingInt(frame.proc_id), @backingInt(current) },
                        );
                        self.debugDumpProc(frame.proc_id);
                    }
                    trace_rc.log("stmt incref: proc={d} stmt={d} local={d} layout={d} count={d} ptr=0x{x} rc={any}", .{
                        @backingInt(frame.proc_id),
                        @backingInt(current),
                        @backingInt(inc.value),
                        @backingInt(self.store.getLocal(inc.value).layout_idx),
                        inc.count,
                        @intFromPtr((try self.getLocalChecked(frame, inc.value)).ptr),
                        self.store.rcHelper(inc.rc),
                    });
                    if (self.store.getLocal(inc.value).dyn != null) {
                        try self.dynIncref(frame, inc.value, inc.count);
                        current = inc.next;
                        continue;
                    }
                    const inc_value = try self.getLocalChecked(frame, inc.value);
                    try self.performExplicitRcStmt(
                        self.store.rcHelper(inc.rc),
                        inc_value,
                        inc.count,
                        inc.atomicity,
                    );
                    current = inc.next;
                },
                .decref => |dec| {
                    if (builtin.mode == .debug and !frame.isAssigned(dec.value)) {
                        debugPrint(
                            "LIR/interpreter invariant violated before decref: local {d} unassigned in proc {d} at stmt {d}\n",
                            .{ @backingInt(dec.value), @backingInt(frame.proc_id), @backingInt(current) },
                        );
                        self.debugDumpProc(frame.proc_id);
                    }
                    trace_rc.log("stmt decref: proc={d} stmt={d} local={d} layout={d} ptr=0x{x} rc={any}", .{
                        @backingInt(frame.proc_id),
                        @backingInt(current),
                        @backingInt(dec.value),
                        @backingInt(self.store.getLocal(dec.value).layout_idx),
                        @intFromPtr((try self.getLocalChecked(frame, dec.value)).ptr),
                        self.store.rcHelper(dec.rc),
                    });
                    if (self.store.getLocal(dec.value).dyn != null) {
                        try self.dynDecref(frame, dec.value);
                        current = dec.next;
                        continue;
                    }
                    const dec_value = try self.getLocalChecked(frame, dec.value);
                    try self.performExplicitRcStmt(
                        self.store.rcHelper(dec.rc),
                        dec_value,
                        0,
                        dec.atomicity,
                    );
                    current = dec.next;
                },
                .decref_if_initialized => |dec_stmt| {
                    const dec = self.store.stmtRow(dec_stmt.data);
                    const cond_value = try self.layoutRuntime().readSwitchValue(
                        try self.getLocalChecked(frame, dec_stmt.cond),
                        self.store.getLocal(dec_stmt.cond).layout_idx,
                    );
                    if ((cond_value & dec.cond_mask) == dec.cond_mask) {
                        if (builtin.mode == .debug and !frame.isAssigned(dec_stmt.value)) {
                            debugPrint(
                                "LIR/interpreter invariant violated before decref_if_initialized: local {d} unassigned in proc {d} at stmt {d}\n",
                                .{ @backingInt(dec_stmt.value), @backingInt(frame.proc_id), @backingInt(current) },
                            );
                            self.debugDumpProc(frame.proc_id);
                        }
                        trace_rc.log("stmt decref_if_initialized: proc={d} stmt={d} cond={d} mask=0x{x} local={d} layout={d} ptr=0x{x}", .{
                            @backingInt(frame.proc_id),
                            @backingInt(current),
                            @backingInt(dec_stmt.cond),
                            dec.cond_mask,
                            @backingInt(dec_stmt.value),
                            @backingInt(self.store.getLocal(dec_stmt.value).layout_idx),
                            @intFromPtr((try self.getLocalChecked(frame, dec_stmt.value)).ptr),
                        });
                        if (self.store.getLocal(dec_stmt.value).dyn != null) {
                            try self.dynDecref(frame, dec_stmt.value);
                        } else {
                            try self.performExplicitRcStmt(
                                dec.rc,
                                try self.getLocalChecked(frame, dec_stmt.value),
                                0,
                                dec.atomicity,
                            );
                        }
                    }
                    current = dec_stmt.next;
                },
                .arena_enter => |ae| {
                    const arena = frame.arena orelse return self.invariantFailedError(
                        "LIR/interpreter invariant violated: arena_enter in proc {d} without active arena",
                        .{@backingInt(frame.proc_id)},
                    );
                    frame.marks[ae.mark_slot] = arena.mark();
                    current = ae.next;
                },
                .arena_exit => |ax| {
                    const arena = frame.arena orelse return self.invariantFailedError(
                        "LIR/interpreter invariant violated: arena_exit in proc {d} without active arena",
                        .{@backingInt(frame.proc_id)},
                    );
                    switch (ax.mode) {
                        .reset => arena.reset(frame.marks[ax.mark_slot], &self.roc_ops),
                        .reset_retaining_first_slab => arena.resetRetainingFirstSlab(frame.marks[ax.mark_slot], &self.roc_ops),
                        .deinit => arena.deinit(&self.roc_ops),
                    }
                    current = ax.next;
                },
                .free => |free_stmt| {
                    if (self.store.getLocal(free_stmt.value).dyn != null) {
                        return self.invariantFailedError(
                            "LIR/interpreter invariant violated: free of dynamic local {d} in proc {d}",
                            .{ @backingInt(free_stmt.value), @backingInt(frame.proc_id) },
                        );
                    }
                    if (builtin.mode == .debug and !frame.isAssigned(free_stmt.value)) {
                        debugPrint(
                            "LIR/interpreter invariant violated before free: local {d} unassigned in proc {d} at stmt {d}\n",
                            .{ @backingInt(free_stmt.value), @backingInt(frame.proc_id), @backingInt(current) },
                        );
                        self.debugDumpProc(frame.proc_id);
                    }
                    trace_rc.log("stmt free: proc={d} stmt={d} local={d} layout={d} ptr=0x{x}", .{
                        @backingInt(frame.proc_id),
                        @backingInt(current),
                        @backingInt(free_stmt.value),
                        @backingInt(self.store.getLocal(free_stmt.value).layout_idx),
                        @intFromPtr((try self.getLocalChecked(frame, free_stmt.value)).ptr),
                    });
                    try self.performExplicitRcStmt(
                        self.store.rcHelper(free_stmt.rc),
                        try self.getLocalChecked(frame, free_stmt.value),
                        0,
                        free_stmt.atomicity,
                    );
                    current = free_stmt.next;
                },
                .switch_stmt => |switch_stmt| {
                    const cond_value = try self.layoutRuntime().readSwitchValue(
                        try self.getLocalChecked(frame, switch_stmt.cond),
                        self.store.getLocal(switch_stmt.cond).layout_idx,
                    );
                    const branches = self.store.getCFSwitchBranches(switch_stmt.branches);
                    if (trace.enabled) {
                        trace.log(
                            "switch: cond_local={d} layout={any} value={d} branches={d} default={d}",
                            .{
                                @backingInt(switch_stmt.cond),
                                self.store.getLocal(switch_stmt.cond).layout_idx,
                                cond_value,
                                branches.len,
                                @backingInt(switch_stmt.default_branch),
                            },
                        );
                        for (0..branches.len) |i| {
                            const branch = GuardedList.at(branches, i);
                            trace.log("  branch value={d} body={d}", .{ branch.value, @backingInt(branch.body) });
                        }
                    }
                    var target = switch_stmt.default_branch;
                    for (0..branches.len) |i| {
                        const branch = GuardedList.at(branches, i);
                        if (branch.value == cond_value) {
                            target = branch.body;
                            break;
                        }
                    }
                    current = target;
                },
                .switch_initialized_payload => |switch_stmt| {
                    const cond_value = try self.layoutRuntime().readSwitchValue(
                        try self.getLocalChecked(frame, switch_stmt.cond),
                        self.store.getLocal(switch_stmt.cond).layout_idx,
                    );
                    if (trace.enabled) {
                        trace.log(
                            "switch_initialized_payload: cond_local={d} mask=0x{x} payload_local={d} value={d} initialized={d} uninitialized={d}",
                            .{
                                @backingInt(switch_stmt.cond),
                                switch_stmt.cond_mask,
                                @backingInt(switch_stmt.payload),
                                cond_value,
                                @backingInt(switch_stmt.initialized_branch),
                                @backingInt(switch_stmt.uninitialized_branch),
                            },
                        );
                    }
                    current = if ((cond_value & switch_stmt.cond_mask) == switch_stmt.cond_mask)
                        switch_stmt.initialized_branch
                    else
                        switch_stmt.uninitialized_branch;
                },
                .str_match => |str_match| {
                    current = try self.execStrMatch(frame, current, str_match);
                },
                .str_match_set => |str_match_set| {
                    current = try self.execStrMatchSet(frame, current, str_match_set);
                },
                .join => |join_stmt| {
                    current = join_stmt.remainder;
                },
                .jump => |jump_stmt| {
                    const join_point = frame.joinPoint(jump_stmt.target) orelse self.invariantFailed(
                        "LIR/interpreter invariant violated: missing join point {d} in proc {d}",
                        .{ @backingInt(jump_stmt.target), @backingInt(frame.proc_id) },
                    );
                    current = join_point.body;
                },
                .ret => |ret_stmt| return .{ .returned = ret_stmt.value },
                .crash => |crash_stmt| {
                    self.failed_crash_stmt = current;
                    switch (crash_stmt.msg) {
                        .literal => |literal| return self.triggerCrash(self.store.getString(literal)),
                        .local => |message_local| {
                            const message_value = try self.getLocalChecked(frame, message_local);
                            const message = self.readRocStr(message_value);
                            self.recordActiveFailureLocIfUnset();
                            self.roc_env.recordCrash(message);
                            self.dropValue(message_value, self.store.getLocal(message_local).layout_idx);
                            return self.crashError();
                        },
                    }
                },
                .expect_err => |expect_err_stmt| {
                    const message_value = try self.getLocalChecked(frame, expect_err_stmt.message);
                    const message = self.readRocStr(message_value);
                    if (self.roc_env.expect_err_message) |old| self.roc_env.allocator.free(old);
                    self.roc_env.expect_err_message = self.roc_env.allocator.dupe(u8, message) catch null;
                    self.roc_env.expect_err_region = expect_err_stmt.region;
                    // The statement consumes the message's ownership unit.
                    self.dropValue(message_value, self.store.getLocal(expect_err_stmt.message).layout_idx);
                    return error.ExpectErr;
                },
            }
        }
    }

    fn debugDumpProc(self: *LirInterpreter, proc_id: LirProcSpecId) void {
        if (comptime builtin.target.os.tag == .freestanding) return;
        var buffer: std.Io.Writer.Allocating = .init(self.evalAllocator());
        defer buffer.deinit();
        lir.DebugPrint.writeProc(self.evalAllocator(), self.store, self.layout_store, proc_id, &buffer.writer) catch return;
        debugPrint("{s}", .{buffer.written()});
    }

    /// Argument count up to which a low-level statement's argument arrays
    /// live on the stack.
    const low_level_inline_args = 8;

    fn collectLocalValues(self: *LirInterpreter, frame: *const Frame, locals: anytype) Error![]Value {
        if (locals.len == 0) return &.{};
        return try self.collectLocalValuesInto(frame, locals, try self.evalAllocator().alloc(Value, locals.len));
    }

    fn collectLocalValuesInto(self: *LirInterpreter, frame: *const Frame, locals: anytype, values: []Value) Error![]Value {
        for (0..locals.len) |i| {
            const local_id = GuardedList.at(locals, i);
            values[i] = try self.getLocalChecked(frame, local_id);
        }
        return values;
    }

    fn localLayouts(self: *LirInterpreter, locals: anytype) Error![]layout_mod.Idx {
        if (locals.len == 0) return &.{};
        return self.localLayoutsInto(locals, try self.evalAllocator().alloc(layout_mod.Idx, locals.len));
    }

    fn localLayoutsInto(self: *LirInterpreter, locals: anytype, layouts: []layout_mod.Idx) []layout_mod.Idx {
        for (0..locals.len) |i| {
            const local_id = GuardedList.at(locals, i);
            layouts[i] = self.store.getLocal(local_id).layout_idx;
        }
        return layouts;
    }

    const ErasedCallResult = struct {
        value: Value,
        layout: layout_mod.Idx,
    };

    const PendingErasedCall = struct {
        closure: Value,
        closure_layout: layout_mod.Idx,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
        arg_plan: LIR.ErasedCallArgsPlanId,
        /// The layout the deferring statement calls with.
        site_layout: layout_mod.Idx,
        transfer: bool,
    };

    /// Whether calls pending after a statement are made in this frame.
    fn drivesHere(frame: *const Frame, drive: LIR.PendingDrive) bool {
        return switch (drive) {
            .none, .handed_up => false,
            .always => true,
            .unless_caller_drives => !frame.caller_drives,
        };
    }

    /// A dynamic erased call left pending (`pending_dyn`).
    const PendingDynCall = struct {
        closure: [*]u8,
        args: ?[]const u8,
        /// The driven call passes the reference this record owns on to the
        /// callee as its reuse input (an owned deferred call).
        transfer: bool,
    };

    /// Whether an erased call is pending.
    fn hasPendingCall(self: *const LirInterpreter) bool {
        return self.pending_erased != null or self.pending_dyn != null;
    }

    /// The size of a statement target's bytes.
    fn targetSize(self: *LirInterpreter, frame: *const Frame, target: LocalId) Error!usize {
        if (self.store.getLocal(target).dyn != null) return (try self.localDesc(frame, target)).size;
        return self.helper.sizeOf(self.store.getLocal(target).layout_idx);
    }

    /// Make every pending erased call in turn, each exactly as its statement
    /// wrote it, and leave the result of the one that leaves none pending in
    /// a fresh value of `layout`.
    fn drivePendingValue(self: *LirInterpreter, layout_idx: layout_mod.Idx) Error!ErasedCallResult {
        const size = self.helper.sizeOf(layout_idx);
        if (size == 0) {
            try self.drivePendingInto(null, 0);
            return .{ .value = Value.zst, .layout = layout_idx };
        }
        const value = try self.alloc(layout_idx);
        try self.drivePendingInto(value.ptr, size);
        return .{ .value = value, .layout = layout_idx };
    }

    /// Make every pending erased call in turn, each exactly as its statement
    /// wrote it. The call that leaves none pending writes its result, of
    /// `ret_size` bytes, to `ret`; a dynamic call writes it there itself.
    fn drivePendingInto(self: *LirInterpreter, ret: ?[*]u8, ret_size: usize) Error!void {
        // Only the last call of a chain produces the result, so each call
        // that leaves another pending leaves nothing in scratch the next
        // needs.
        const chain_mark = self.scratch.mark();
        while (self.hasPendingCall()) {
            self.scratch.restore(chain_mark);
            if (self.pending_dyn) |pending| {
                self.pending_dyn = null;
                // The call may leave another pending, which replaces the
                // owned copy, so it reads its arguments from scratch.
                const args: ?[*]const u8 = if (pending.args) |owned| copy: {
                    const copy = try self.evalAllocator().alignedAlloc(u8, .@"16", owned.len);
                    @memcpy(copy, owned);
                    break :copy copy.ptr;
                } else null;
                try self.invokeErasedInto(pending.closure, if (ret_size == 0) null else ret, args, if (pending.transfer) pending.closure else null);
                // ARC explicitly transferred this reference to the pending
                // call: an owned call's callee consumed it, and every other
                // is released here.
                if (!pending.transfer) builtins.erased_callable.decref(pending.closure, &self.roc_ops);
                continue;
            }
            // The call may leave another pending, which replaces the owned
            // copy, so this one is read from scratch.
            const call = try self.copyPendingErasedCall(self.pending_erased.?, self.evalAllocator());
            self.pending_erased = null;
            const raw = try self.evalErasedCallOnce(call.closure, null, call.args, call.arg_layouts, call.arg_plan, call.site_layout, call.transfer);
            if (!self.hasPendingCall()) {
                try self.checkCallResultLayout(raw.layout, call.site_layout);
                if (ret_size != 0) @memcpy(ret.?[0..ret_size], raw.value.ptr[0..ret_size]);
            }
            if (!call.transfer) builtins.erased_callable.decref(self.readBoxedDataPointer(call.closure), &self.roc_ops);
        }
    }

    /// Call the erased callable `closure` in the uniform erased-callable
    /// ABI, as the native erased-call runtime does: an interpreted callee
    /// learns that its caller makes the calls it leaves pending.
    /// A fresh closure of `proc` whose descriptor-described capture record
    /// is a copy of `record`, with the record's size as its capture
    /// capacity; the callable takes over the record's references.
    fn allocInterpreterClosure(self: *LirInterpreter, proc: LirProcSpecId, record: [*]const u8, record_desc: *const boxy.TypeDesc) Error![*]u8 {
        const capture_size = erased_callable_context_capture_offset + record_desc.size;
        const data_ptr = try self.allocRocDataWithRc(
            builtins.erased_callable.payloadSize(capture_size),
            builtins.erased_callable.payload_alignment,
            builtins.erased_callable.allocation_has_refcounted_children,
        );
        if (self.retained_owner) |owner| owner.retain();
        self.writeInterpreterClosure(data_ptr, proc, record, record_desc, self.retained_owner);
        return data_ptr;
    }

    /// Write the header, context and capture of an interpreter closure whose
    /// capture is the dynamic record `record` into `data_ptr`. A frame
    /// closure holds no owner.
    fn writeInterpreterClosure(self: *LirInterpreter, data_ptr: [*]u8, proc: LirProcSpecId, record: [*]const u8, record_desc: *const boxy.TypeDesc, owner: ?*Retained) void {
        const capture_size = erased_callable_context_capture_offset + record_desc.size;
        builtins.erased_callable.payloadPtr(data_ptr).* = .{
            .callable_fn_ptr = &interpreterErasedCallableTrampoline,
            .on_drop = &interpreterErasedCallableOnDrop,
            .on_copy = &interpreterErasedCallableOnCopy,
            .capture_size = capture_size,
        };
        erasedCallableInterpreterContextFromPayload(data_ptr).* = .{
            .owner = owner,
            .interpreter = self,
            .proc_id = @backingInt(proc),
            .drop_layout_plus_one = 0,
            .capture_value_offset = @intCast(erased_callable_context_capture_offset),
            .drop_kind = @backingInt(ErasedCallableCaptureDrop.desc),
            .padding = .{ 0, 0, 0 },
        };
        const capture = erasedCallableInterpreterCaptureValuePtr(data_ptr);
        @memcpy(capture[0..record_desc.size], record[0..record_desc.size]);
        @as(*align(1) usize, @ptrCast(capture + @sizeOf(usize))).* = record_desc.size;
    }

    /// Invoke `closure` with its own capture; `reuse` is the allocation an
    /// owned call transfers to it, which is `closure` or null.
    fn invokeErasedInto(self: *LirInterpreter, closure: [*]u8, ret: ?[*]u8, args: ?[*]const u8, reuse: ?[*]u8) Error!void {
        if (std.debug.runtime_safety) {
            const count = @as(*const isize, @ptrCast(@alignCast(closure - @sizeOf(usize)))).*;
            if (count == builtins.utils.POISON_VALUE) self.invariantFailed("LIR/interpreter invariant violated: a frame callable was called after its frame returned", .{});
        }
        var out_desc: ?*const anyopaque = null;
        if (interpretedCallable(closure)) |callable| {
            self.erased_caller_drives = true;
            try self.callInterpreterErasedCallable(callable, &self.roc_ops, ret, args, reuse, &out_desc);
        } else {
            builtins.erased_callable.payloadPtr(closure).callable_fn_ptr(&self.roc_ops, ret, args, builtins.erased_callable.capturePtr(closure), reuse, &out_desc);
        }
    }

    /// Copy the values a deferred erased call reads into storage that
    /// outlives the statement and frame deferring it.
    fn ownPendingErasedCall(self: *LirInterpreter, call: PendingErasedCall) Error!PendingErasedCall {
        self.pending_storage.clearRetainingCapacity();
        return try self.copyPendingErasedCall(call, null);
    }

    /// Copy a pending erased call's values into `allocator`, or into
    /// `pending_storage` when `allocator` is null.
    fn copyPendingErasedCall(self: *LirInterpreter, call: PendingErasedCall, allocator: ?Allocator) Error!PendingErasedCall {
        const layouts_offset = call.args.len * @sizeOf(Value);
        const closure_sa = self.helper.sizeAlignOf(call.closure_layout);
        var end = std.mem.alignForward(usize, layouts_offset + call.arg_layouts.len * @sizeOf(layout_mod.Idx), closure_sa.alignment.toByteUnits());
        const closure_offset = end;
        end += closure_sa.size;
        var inline_arg_offsets: [low_level_inline_args]usize = undefined;
        const arg_offsets = if (call.args.len <= inline_arg_offsets.len)
            inline_arg_offsets[0..call.args.len]
        else
            try self.evalAllocator().alloc(usize, call.args.len);
        for (call.args, call.arg_layouts, arg_offsets) |arg, arg_layout, *arg_offset| {
            const sa = self.helper.sizeAlignOf(arg_layout);
            end = std.mem.alignForward(usize, end, sa.alignment.toByteUnits());
            arg_offset.* = end;
            if (!arg.isZst()) end += sa.size;
        }
        const bytes: [*]align(16) u8 = if (allocator) |a|
            (try a.alignedAlloc(u8, .@"16", @max(end, 1))).ptr
        else blk: {
            try self.pending_storage.resize(self.allocator, end);
            break :blk self.pending_storage.items.ptr;
        };
        const args: [*]Value = @ptrCast(bytes);
        const layouts: [*]layout_mod.Idx = @ptrCast(@alignCast(bytes + layouts_offset));
        @memcpy(layouts[0..call.arg_layouts.len], call.arg_layouts);
        for (call.args, call.arg_layouts, arg_offsets, 0..) |arg, arg_layout, arg_offset, index| {
            args[index] = if (arg.isZst()) arg else copied: {
                const copy = Value{ .ptr = bytes + arg_offset };
                copy.copyFrom(arg, self.helper.sizeOf(arg_layout));
                break :copied copy;
            };
        }
        var copied = call;
        copied.args = args[0..call.args.len];
        copied.arg_layouts = layouts[0..call.arg_layouts.len];
        if (!call.closure.isZst()) {
            copied.closure = .{ .ptr = bytes + closure_offset };
            copied.closure.copyFrom(call.closure, closure_sa.size);
        }
        return copied;
    }

    fn materializeLocalValue(
        self: *LirInterpreter,
        value: Value,
        target_layout: layout_mod.Idx,
    ) Error!Value {
        return try self.layoutRuntime().materializeLocalValue(self.valueHooks(), value, target_layout);
    }

    fn evalAssignRef(
        self: *LirInterpreter,
        frame: *const Frame,
        op: LIR.RefOp,
        target_layout: layout_mod.Idx,
    ) Error!Value {
        return switch (op.kind) {
            .local => blk: {
                const source_layout = self.store.getLocal(op.source).layout_idx;
                const local_value = try self.coerceExplicitRefValueToLayout(
                    try self.getLocalChecked(frame, op.source),
                    source_layout,
                    target_layout,
                );
                break :blk local_value;
            },
            .field => blk: {
                const source_val = try self.getLocalChecked(frame, op.source);
                const source_layout = self.store.getLocal(op.source).layout_idx;
                const struct_base = self.resolveStructBaseValue(source_val, source_layout);
                const struct_layout_val = self.layout_store.getLayout(struct_base.layout);
                const field_offset = self.layout_store.getStructFieldOffsetByOriginalIndex(
                    struct_layout_val.getStruct().idx,
                    op.index,
                );
                const actual_field_layout = self.layout_store.getStructFieldLayoutByOriginalIndex(
                    struct_layout_val.getStruct().idx,
                    op.index,
                );
                const field_value = try self.coerceExplicitRefValueToLayout(
                    struct_base.value.offset(field_offset),
                    actual_field_layout,
                    target_layout,
                );
                const target_layout_val = self.layout_store.getLayout(target_layout);
                if (builtin.mode == .debug and
                    self.helper.sizeOf(target_layout) > 0 and
                    target_layout_val.tag != .box_of_zst and
                    field_value.isZst())
                {
                    self.invariantFailed(
                        "LIR/interpreter invariant violated: field projection source_local={d} source_layout={d} base_layout={d} field_idx={d} actual_field_layout={d} target_layout={d} normalized to ZST",
                        .{
                            @backingInt(op.source),
                            @backingInt(source_layout),
                            @backingInt(struct_base.layout),
                            op.index,
                            @backingInt(actual_field_layout),
                            @backingInt(target_layout),
                        },
                    );
                }
                break :blk field_value;
            },
            .tag_payload => blk: {
                const source_val = try self.getLocalChecked(frame, op.source);
                const source_layout = self.store.getLocal(op.source).layout_idx;
                const tag_base = self.layoutRuntime().resolveTagUnionBaseValue(source_val, source_layout);
                const disc = self.helper.readTagDiscriminant(tag_base.value, tag_base.layout);
                if (builtin.mode == .debug and disc != op.tag_discriminant) {
                    self.invariantFailed(
                        "LIR/interpreter invariant violated: tag payload access expected discriminant {d} but observed {d}",
                        .{ op.tag_discriminant, disc },
                    );
                }
                const actual_payload_layout = self.layoutRuntime().tagPayloadLayout(source_layout, op.variant_index);
                const payload_layout_val = self.layout_store.getLayout(actual_payload_layout);
                switch (payload_layout_val.tag) {
                    .struct_ => {
                        const field_offset = self.layout_store.getStructFieldOffsetByOriginalIndex(
                            payload_layout_val.getStruct().idx,
                            op.index,
                        );
                        const actual_field_layout = self.layout_store.getStructFieldLayoutByOriginalIndex(
                            payload_layout_val.getStruct().idx,
                            op.index,
                        );
                        const payload_value = try self.coerceExplicitRefValueToLayout(
                            tag_base.value.offset(field_offset),
                            actual_field_layout,
                            target_layout,
                        );
                        break :blk payload_value;
                    },
                    .scalar,
                    .box,
                    .box_of_zst,
                    .list,
                    .list_of_zst,
                    .closure,
                    .erased_callable,
                    .zst,
                    .hole,
                    .tag_union,
                    .ptr,
                    .dynamic,
                    => {
                        if (builtin.mode == .debug and op.index != 0) {
                            self.invariantFailed(
                                "LIR/interpreter invariant violated: scalar tag payload access requested payload_idx {d} from non-struct payload layout {d}",
                                .{ op.index, @backingInt(actual_payload_layout) },
                            );
                        }
                        const payload_value = try self.coerceExplicitRefValueToLayout(tag_base.value, actual_payload_layout, target_layout);
                        break :blk payload_value;
                    },
                }
            },
            .tag_payload_struct => blk: {
                const source_val = try self.getLocalChecked(frame, op.source);
                const source_layout = self.store.getLocal(op.source).layout_idx;
                const tag_base = self.layoutRuntime().resolveTagUnionBaseValue(source_val, source_layout);
                const disc = self.helper.readTagDiscriminant(tag_base.value, tag_base.layout);
                if (builtin.mode == .debug and disc != op.tag_discriminant) {
                    self.invariantFailed(
                        "LIR/interpreter invariant violated: tag payload struct access expected discriminant {d} but observed {d}",
                        .{ op.tag_discriminant, disc },
                    );
                }
                const actual_payload_layout = self.layoutRuntime().tagPayloadLayout(source_layout, op.variant_index);
                const payload_value = try self.coerceExplicitRefValueToLayout(tag_base.value, actual_payload_layout, target_layout);
                break :blk payload_value;
            },
            .list_reinterpret => blk: {
                const reinterpreted = try self.layoutRuntime().coerceExplicitListValueToLayout(try self.getLocalChecked(frame, op.source), self.store.getLocal(op.source).layout_idx, target_layout);
                break :blk reinterpreted;
            },
            .nominal => blk: {
                const reinterpreted = try self.layoutRuntime().coerceExplicitNominalValueToLayout(self.valueHooks(), try self.getLocalChecked(frame, op.source), self.store.getLocal(op.source).layout_idx, target_layout);
                break :blk reinterpreted;
            },
            .discriminant => blk: {
                const source_val = try self.getLocalChecked(frame, op.source);
                const source_layout = self.store.getLocal(op.source).layout_idx;
                const tag_base = self.layoutRuntime().resolveTagUnionBaseValue(source_val, source_layout);
                const disc = self.helper.readTagDiscriminant(tag_base.value, tag_base.layout);
                const disc_value = try self.alloc(target_layout);
                switch (self.helper.sizeOf(target_layout)) {
                    1 => disc_value.write(u8, @intCast(disc)),
                    2 => disc_value.write(u16, @intCast(disc)),
                    4 => disc_value.write(u32, disc),
                    8 => disc_value.write(u64, disc),
                    else => self.invariantFailed(
                        "LIR/interpreter invariant violated: discriminant local has unsupported layout {d}",
                        .{@backingInt(target_layout)},
                    ),
                }
                break :blk disc_value;
            },
        };
    }

    fn evalLiteral(self: *LirInterpreter, literal: LIR.LiteralValue, target_layout: layout_mod.Idx) Error!Value {
        return switch (literal) {
            .i64_literal => |lit| self.evalI64Literal(lit.value, lit.layout_idx),
            .i128_literal => |lit_id| blk_lit: {
                const lit = self.store.stmtRow(lit_id);
                break :blk_lit self.layoutRuntime().i128LiteralValue(self.valueHooks(), lit.value, lit.layout_idx);
            },
            .f64_literal => |value| self.evalF64Literal(value),
            .f32_literal => |value| self.evalF32Literal(value),
            .dec_literal => |value| self.evalDecLiteral(value),
            .str_literal => |idx| self.evalStrLiteral(idx),
            .bytes_literal => |idx| self.evalBytesLiteral(idx, target_layout),
            .proc_ref => |proc_id| self.evalProcRefLiteral(proc_id),
            .static_data => |read| self.evalStaticDataLiteral(read.id, target_layout),
        };
    }

    fn evalProcRefLiteral(self: *LirInterpreter, proc_id: LIR.LirProcSpecId) Error!Value {
        const val = try self.alloc(.opaque_ptr);
        const encoded: usize = @backingInt(proc_id) + 1;
        switch (self.layout_store.targetUsize()) {
            .u32 => val.write(u32, @intCast(encoded)),
            .u64 => val.write(usize, encoded),
        }
        return val;
    }

    fn evalStaticDataLiteral(self: *LirInterpreter, id: LIR.StaticDataId, target_layout: layout_mod.Idx) Error!Value {
        const index: usize = @backingInt(id);
        if (index >= self.static_data.len) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: static data value {d} has no image address",
                .{index},
            );
        }
        const result = try self.alloc(target_layout);
        const size = self.helper.sizeOf(target_layout);
        if (size != 0) {
            const source: [*]const u8 = @ptrFromInt(self.static_data[index]);
            @memcpy(result.ptr[0..size], source[0..size]);
        }
        return result;
    }

    pub const InterpretedCallable = struct {
        proc: LIR.LirProcSpecId,
        capture_ptr: [*]u8,
    };

    /// Decode only the explicit static-header or interpreter-context ABI.
    pub fn interpretedCallable(data_ptr: [*]u8) ?InterpretedCallable {
        const payload = builtins.erased_callable.payloadPtr(data_ptr);
        const code = @intFromPtr(payload.callable_fn_ptr);
        if (code == staticErasedCallableTrampolineAddress()) {
            const capture = builtins.erased_callable.capturePtr(data_ptr);
            return .{ .proc = @fromBackingInt(staticCallableHeader(capture).proc_id), .capture_ptr = capture };
        }
        if (code != @intFromPtr(&interpreterErasedCallableTrampoline)) return null;
        const context = erasedCallableInterpreterContextFromPayload(data_ptr);
        return .{ .proc = @fromBackingInt(@intCast(context.proc_id)), .capture_ptr = erasedCallableInterpreterCaptureValuePtr(data_ptr) };
    }

    fn staticErasedCallableTrampoline(ops: *RocOps, ret: ?[*]u8, args: ?[*]const u8, capture: ?[*]u8, reuse: ?[*]u8, out_desc: *?*const anyopaque) callconv(.c) void {
        const capture_ptr = capture orelse {
            ops.crash("static interpreted callable omitted its capture address");
        };
        const header = staticCallableHeader(capture_ptr);
        header.owner.call(header.owner.context, .{ .proc = @fromBackingInt(header.proc_id), .capture_ptr = capture_ptr }, ops, ret, args, reuse, out_desc);
    }

    pub fn erasedCallableInterpreterContextFromCapture(capture_ptr: ?[*]u8) *ErasedCallableInterpreterContext {
        const non_null_capture = capture_ptr orelse
            base.invariant("LIR/interpreter invariant violated: interpreter erased callable had no capture address", .{});
        return @ptrCast(@alignCast(non_null_capture));
    }

    pub fn erasedCallableInterpreterContextFromPayload(data_ptr: [*]u8) *ErasedCallableInterpreterContext {
        return erasedCallableInterpreterContextFromCapture(builtins.erased_callable.capturePtr(data_ptr));
    }

    pub fn erasedCallableInterpreterProcId(data_ptr: [*]u8) LIR.LirProcSpecId {
        const context = erasedCallableInterpreterContextFromPayload(data_ptr);
        return @fromBackingInt(@intCast(context.proc_id));
    }

    pub fn erasedCallableInterpreterCaptureValuePtr(data_ptr: [*]u8) [*]u8 {
        const context = erasedCallableInterpreterContextFromPayload(data_ptr);
        return builtins.erased_callable.capturePtr(data_ptr) + context.capture_value_offset;
    }

    fn interpreterErasedCallableTrampoline(
        ops: *RocOps,
        ret: ?[*]u8,
        args: ?[*]const u8,
        capture: ?[*]u8,
        reuse: ?[*]u8,
        out_desc: *?*const anyopaque,
    ) callconv(.c) void {
        const context = erasedCallableInterpreterContextFromCapture(capture);
        const capture_ptr = capture orelse unreachable; // erasedCallableInterpreterContextFromCapture rejected a null capture above
        const owner = context.owner;
        if (owner) |retained| {
            retained.retain();
            retained.enter();
        }
        context.interpreter.callInterpreterErasedCallable(.{ .proc = @fromBackingInt(@intCast(context.proc_id)), .capture_ptr = capture_ptr + context.capture_value_offset }, ops, ret, args, reuse, out_desc) catch |err| context.interpreter.crashErasedCallable(owner, ops, err, .call);
        leaveAndReleaseErasedCallableOwner(owner);
    }

    const ErasedCallableEntry = enum { call, drop };

    /// Deliver an erased-callable failure to the host, which never returns.
    /// A Roc crash's message lives in this interpreter, so for `error.Crash`
    /// the owner's reference stays held and only its execution lock is left.
    fn crashErasedCallable(self: *const LirInterpreter, owner: ?*Retained, ops: *RocOps, err: Error, comptime entry: ErasedCallableEntry) noreturn {
        const prefix = switch (entry) {
            .call => "LIR/interpreter erased callable trampoline ",
            .drop => "LIR/interpreter erased callable capture drop ",
        };
        const message = switch (err) {
            error.Crash => {
                if (owner) |retained| retained.leave();
                ops.crash(self.getCrashMessage());
            },
            error.OutOfMemory => prefix ++ "ran out of memory",
            error.RuntimeError => prefix ++ "hit runtime error",
            error.DivisionByZero => prefix ++ "hit division by zero",
            error.UnsupportedHostedFunction => prefix ++ "reached an unsupported hosted function",
            error.InvalidHostedFunctionSignature => prefix ++ "reached an invalid hosted function signature",
            error.ExpectErr => unreachable, // expect_err statements occur only in top-level expect test roots, not callable bodies
        };
        leaveAndReleaseErasedCallableOwner(owner);
        ops.crash(message);
    }

    fn leaveAndReleaseErasedCallableOwner(owner: ?*Retained) void {
        if (owner) |retained| {
            retained.leave();
            retained.release();
        }
    }

    fn interpreterErasedCallableOnDrop(capture: ?[*]u8, roc_ops: *RocOps) callconv(.c) void {
        const context = erasedCallableInterpreterContextFromCapture(capture);
        const owner = context.owner;
        if (owner) |retained| retained.enter();
        context.interpreter.bindCallerRocOps(roc_ops);

        context.interpreter.dropInterpreterErasedCallableCapture(context, capture) catch |err| context.interpreter.crashErasedCallable(owner, roc_ops, err, .drop);
        leaveAndReleaseErasedCallableOwner(owner);
    }

    fn interpreterErasedCallableOnCopy(capture: ?[*]u8, amount: isize) callconv(.c) void {
        const context = erasedCallableInterpreterContextFromCapture(capture);
        if (context.owner) |owner| {
            owner.enter();
            for (0..@intCast(amount)) |_| owner.retain();
        }
        defer if (context.owner) |owner| owner.leave();
        const ptr = capture.? + context.capture_value_offset;
        switch (@as(ErasedCallableCaptureDrop, @fromBackingInt(@intCast(context.drop_kind)))) {
            .none => {},
            .desc => boxy.walk.captureIncref(ptr, amount, &context.interpreter.roc_ops),
            .rc_helper => context.interpreter.performRcHelperRequired(
                .{ .op = .incref, .layout_idx = @fromBackingInt(@intCast(context.drop_layout_plus_one - 1)) },
                .{ .ptr = ptr },
                @intCast(amount),
                .atomic,
            ),
        }
    }

    fn dropInterpreterErasedCallableCapture(
        self: *LirInterpreter,
        context: *ErasedCallableInterpreterContext,
        capture: ?[*]u8,
    ) Error!void {
        const drop_kind: ErasedCallableCaptureDrop = @fromBackingInt(@intCast(context.drop_kind));
        if (drop_kind == .none) return;
        if (drop_kind == .desc) {
            const capture_ptr = capture orelse unreachable; // interpreterErasedCallableOnDrop derived context from this capture, which rejects null
            boxy.walk.captureDrop(capture_ptr + context.capture_value_offset, &self.roc_ops);
            return;
        }
        const scratch_mark = self.scratch.mark();
        defer self.scratch.restore(scratch_mark);
        const capture_layout: layout_mod.Idx = if (context.drop_layout_plus_one == 0)
            self.invariantFailed(
                "LIR/interpreter invariant violated: erased callable capture drop lacked a layout",
                .{},
            )
        else
            @fromBackingInt(@intCast(context.drop_layout_plus_one - 1));
        const capture_ptr = capture orelse unreachable; // interpreterErasedCallableOnDrop derived context from this capture, which rejects null
        const capture_value_ptr = capture_ptr + context.capture_value_offset;
        switch (drop_kind) {
            .none, .desc => unreachable, // these drop kinds returned above
            .rc_helper => self.performRcHelperRequired(
                .{ .op = .decref, .layout_idx = capture_layout },
                .{ .ptr = capture_value_ptr },
                1,
                .atomic,
            ),
        }
    }

    fn callInterpreterErasedCallable(
        self: *LirInterpreter,
        callable: InterpretedCallable,
        ops: *RocOps,
        ret: ?[*]u8,
        args: ?[*]const u8,
        reuse_ptr: ?[*]u8,
        out_desc: *?*const anyopaque,
    ) Error!void {
        self.bindCallerRocOps(ops);
        // The result is copied to `ret`, so nothing the call leaves in the
        // interpreter's stacks outlives it, including after a crash unwinds
        // past the frames that would release their own storage.
        const scratch_mark = self.scratch.mark();
        defer self.scratch.restore(scratch_mark);
        const frame_mark = self.frame_stack.mark();
        defer self.frame_stack.restore(frame_mark);
        // Drain any owned scoped arenas pushed during this call before
        // `frame_stack.restore` reclaims their `ScopedArena` structs (LIFO).
        const owned_arenas_base = self.active_owned_arenas.items.len;
        defer self.deinitOwnedArenasDownTo(owned_arenas_base);
        if (sljmp.supported) {
            var call_jmp_buf: JmpBuf = undefined;
            const prev_jmp_buf = self.roc_env.installJumpBuf(&call_jmp_buf);
            defer self.roc_env.restoreJumpBuf(prev_jmp_buf);
            const sj = setjmp(&call_jmp_buf);
            if (sj != 0) {
                self.recordActiveFailureLocIfUnset();
                self.recordFailedCallStackIfUnset() catch {};
                return self.crashError();
            }
        }

        const proc_id = callable.proc;
        const proc_spec = self.store.getProcSpec(proc_id);
        if (proc_spec.abi == .erased_record) {
            out_desc.* = null;
            return self.callErasedRecordProc(proc_id, proc_spec, callable.capture_ptr, ret, args, reuse_ptr);
        }
        const proc_arg_locals = self.store.getLocalSpan(proc_spec.args);
        if (proc_arg_locals.len < 2) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: erased callable proc {d} lacks hidden capture/reuse arguments",
                .{@backingInt(proc_id)},
            );
        }

        const explicit_arg_count = proc_arg_locals.len - 2;
        var proc_args = try self.evalAllocator().alloc(Value, proc_arg_locals.len);
        var proc_arg_layouts = try self.evalAllocator().alloc(layout_mod.Idx, proc_arg_locals.len);
        const arg_plan = self.store.getErasedCallArgsPlan(proc_spec.erased_call_args.get() orelse {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: erased callable proc {d} has no argument plan",
                .{@backingInt(proc_id)},
            );
        });
        const arg_offsets = self.store.getErasedCallArgOffsets(arg_plan);
        if (arg_offsets.len != explicit_arg_count) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: erased callable proc {d} argument plan had {d} offsets for {d} arguments",
                .{ @backingInt(proc_id), arg_offsets.len, explicit_arg_count },
            );
        }

        for (0..explicit_arg_count) |i| {
            const local = GuardedList.at(proc_arg_locals, i);
            const arg_layout = self.store.getLocal(local).layout_idx;
            proc_arg_layouts[i] = arg_layout;
            const size = self.helper.sizeOf(arg_layout);
            if (size == 0) {
                proc_args[i] = Value.zst;
            } else {
                const raw_args = args orelse {
                    return self.invariantFailedError(
                        "LIR/interpreter invariant violated: erased callable proc {d} expected args payload",
                        .{@backingInt(proc_id)},
                    );
                };
                proc_args[i] = .{ .ptr = @constCast(raw_args + GuardedList.at(arg_offsets, i)) };
            }
        }

        const capture_value_ptr = callable.capture_ptr;
        // The hidden arguments are copied into the callee's frame when it
        // begins, while these cells are live.
        var capture_cell: PointerIntCell = .{};
        var reuse_cell: PointerIntCell = .{};
        proc_args[explicit_arg_count] = self.pointerIntCellValue(&capture_cell, @intFromPtr(capture_value_ptr));
        proc_arg_layouts[explicit_arg_count] = .opaque_ptr;
        const reuse_index = explicit_arg_count + 1;
        proc_args[reuse_index] = self.pointerIntCellValue(&reuse_cell, if (reuse_ptr) |ptr| @intFromPtr(ptr) else 0);
        proc_arg_layouts[reuse_index] = self.store.getLocal(GuardedList.at(proc_arg_locals, reuse_index)).layout_idx;

        const result = try self.evalProcById(proc_id, proc_args, proc_arg_layouts);
        out_desc.* = null;
        const ret_size = self.helper.sizeOf(proc_spec.ret_layout);
        if (ret_size > 0) {
            const ret_ptr = ret orelse {
                return self.invariantFailedError(
                    "LIR/interpreter invariant violated: erased callable proc {d} returned non-ZST result without result storage",
                    .{@backingInt(proc_id)},
                );
            };
            @memcpy(ret_ptr[0..ret_size], result.value.ptr[0..ret_size]);
        }
    }

    /// Make an erased call and then every call it leaves pending, as the
    /// native erased-call runtime does.
    fn evalErasedCall(
        self: *LirInterpreter,
        frame: *Frame,
        closure_local: LocalId,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
        arg_plan: LIR.ErasedCallArgsPlanId,
        ret_layout: layout_mod.Idx,
        reuse_closure: bool,
    ) Error!ErasedCallResult {
        const closure_layout = self.store.getLocal(closure_local).layout_idx;
        if (self.layout_store.getLayout(closure_layout).tag != .erased_callable) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: erased call closure local {d} does not have erased_callable layout",
                .{@backingInt(closure_local)},
            );
        }
        const closure_value = try self.getLocalChecked(frame, closure_local);
        const first = try self.evalErasedCallOnce(closure_value, closure_local, args, arg_layouts, arg_plan, ret_layout, reuse_closure);
        if (!self.hasPendingCall()) return first;
        return try self.drivePendingValue(ret_layout);
    }

    fn evalErasedCallOnce(
        self: *LirInterpreter,
        closure_value: Value,
        closure_local: ?LocalId,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
        arg_plan: LIR.ErasedCallArgsPlanId,
        ret_layout: layout_mod.Idx,
        reuse_closure: bool,
    ) Error!ErasedCallResult {
        const closure_ptr = self.readBoxedDataPointer(closure_value) orelse {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: erased call closure local {?d} has null payload",
                .{if (closure_local) |local| @backingInt(local) else null},
            );
        };

        const payload = builtins.erased_callable.payloadPtr(closure_ptr);
        // A `.boxy` worker takes the uniform record ABI, which the packed
        // call below supplies through its trampoline.
        if (interpretedCallable(closure_ptr)) |callable| interpreted: {
            if (self.store.getProcSpecImmediate(callable.proc).abi == .erased_record) break :interpreted;
            const proc_id = callable.proc;
            const proc_spec = self.store.getProcSpec(proc_id);
            const proc_params = self.store.getLocalSpan(proc_spec.args);
            if (proc_params.len == 0) {
                return self.invariantFailedError(
                    "LIR/interpreter invariant violated: erased callable proc {d} had no hidden capture parameter",
                    .{@backingInt(proc_id)},
                );
            }
            const capture_param = proc_spec.erased_capture_arg.get() orelse {
                return self.invariantFailedError(
                    "LIR/interpreter invariant violated: erased callable proc {d} had no capture parameter metadata",
                    .{@backingInt(proc_id)},
                );
            };
            const explicit_arg_count = self.store.getErasedCallArgsPlan(proc_spec.erased_call_args.get().?).offsets.len;
            if (proc_params.len != explicit_arg_count + 2) {
                return self.invariantFailedError(
                    "LIR/interpreter invariant violated: erased callable proc {d} had {d} parameters for {d} explicit arguments plus capture/reuse",
                    .{ @backingInt(proc_id), proc_params.len, explicit_arg_count },
                );
            }
            if (args.len != explicit_arg_count or arg_layouts.len != explicit_arg_count) {
                return self.invariantFailedError(
                    "LIR/interpreter invariant violated: erased callable proc {d} expected {d} explicit args but call provided {d} values and {d} layouts",
                    .{ @backingInt(proc_id), explicit_arg_count, args.len, arg_layouts.len },
                );
            }
            const proc_args = try self.evalAllocator().alloc(Value, proc_params.len);
            const proc_arg_layouts = try self.evalAllocator().alloc(layout_mod.Idx, proc_params.len);
            @memset(proc_args, undefined);
            @memset(proc_arg_layouts, undefined);
            for (args, arg_layouts, 0..) |arg, arg_layout, index| {
                const param_layout = self.store.getLocal(GuardedList.at(proc_params, index)).layout_idx;
                if (arg_layout != self.layout_store.runtimeRepresentationLayoutIdx(param_layout)) {
                    return self.invariantFailedError("LIR/interpreter invariant violated: erased callable argument ABI differs from its worker", .{});
                }
                proc_args[index] = arg;
                proc_arg_layouts[index] = arg_layout;
            }
            if (GuardedList.at(proc_params, explicit_arg_count) != capture_param) {
                return self.invariantFailedError(
                    "LIR/interpreter invariant violated: erased capture parameter was not the first hidden argument",
                    .{},
                );
            }
            // The hidden arguments are copied into the callee's frame when it
            // begins, while these cells are live.
            var capture_cell: PointerIntCell = .{};
            var reuse_cell: PointerIntCell = .{};
            proc_args[explicit_arg_count] = self.pointerIntCellValue(&capture_cell, @intFromPtr(callable.capture_ptr));
            proc_arg_layouts[explicit_arg_count] = .opaque_ptr;

            const reuse_index = explicit_arg_count + 1;
            const reuse_param = proc_spec.erased_reuse_arg.get() orelse return self.invariantFailedError(
                "LIR/interpreter invariant violated: erased callable proc had no reuse parameter metadata",
                .{},
            );
            if (GuardedList.at(proc_params, reuse_index) != reuse_param) {
                return self.invariantFailedError(
                    "LIR/interpreter invariant violated: erased reuse parameter was not the final argument",
                    .{},
                );
            }
            proc_args[reuse_index] = self.pointerIntCellValue(&reuse_cell, if (reuse_closure) @intFromPtr(closure_ptr) else 0);
            proc_arg_layouts[reuse_index] = self.store.getLocal(reuse_param).layout_idx;

            self.erased_caller_drives = true;
            const proc_result = try self.evalProcById(proc_id, proc_args, proc_arg_layouts);
            return .{
                .value = proc_result.value,
                .layout = proc_spec.ret_layout,
            };
        }

        const call_plan = self.store.getErasedCallArgsPlan(arg_plan);
        const arg_offsets = self.store.getErasedCallArgOffsets(call_plan);
        if (arg_offsets.len != args.len) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: erased call argument plan had {d} offsets for {d} arguments",
                .{ arg_offsets.len, args.len },
            );
        }
        const arg_bytes = if (args.len == 0)
            null
        else blk: {
            const bytes = try self.evalAllocator().alloc(u8, @max(call_plan.size, 1));
            for (args, arg_layouts, 0..) |arg_value, arg_layout, index| {
                const size_align = self.helper.sizeAlignOf(arg_layout);
                if (size_align.size > 0) {
                    const offset = GuardedList.at(arg_offsets, index);
                    @memcpy(bytes[offset..][0..size_align.size], arg_value.ptr[0..size_align.size]);
                }
            }
            break :blk bytes;
        };

        const call_ret_layout = ret_layout;
        const result = try self.alloc(call_ret_layout);
        const ret_size = self.helper.sizeOf(call_ret_layout);
        const ret_ptr: ?[*]u8 = if (ret_size == 0) null else result.ptr;

        var out_desc: ?*const anyopaque = null;
        payload.callable_fn_ptr(
            &self.roc_ops,
            ret_ptr,
            if (arg_bytes) |bytes| @ptrCast(bytes.ptr) else null,
            builtins.erased_callable.capturePtr(closure_ptr),
            if (reuse_closure) closure_ptr else null,
            &out_desc,
        );

        return .{
            .value = if (ret_size == 0) Value.zst else result,
            .layout = call_ret_layout,
        };
    }

    fn evalPackedErasedFn(
        self: *LirInterpreter,
        frame: *Frame,
        stmt_id: CFStmtId,
        assign: anytype,
        target_layout: layout_mod.Idx,
    ) Error!Value {
        const has_capture = assign.capture != .none;
        if (has_capture != (assign.capture_layout != .none)) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: packed erased fn capture/layout presence differed",
                .{},
            );
        }

        const capture_value_size: usize = if (assign.capture_layout.get()) |capture_layout|
            self.helper.sizeOf(capture_layout)
        else
            0;
        if (assign.capture_layout.get()) |capture_layout| {
            const capture_align = self.helper.sizeAlignOf(capture_layout).alignment.toByteUnits();
            if (capture_align > builtins.erased_callable.capture_alignment) {
                return self.invariantFailedError(
                    "LIR/interpreter invariant violated: erased callable capture layout alignment {d} exceeds fixed capture alignment {d}",
                    .{ capture_align, builtins.erased_callable.capture_alignment },
                );
            }
        }
        const result = try self.alloc(target_layout);
        const capture_size = erased_callable_context_capture_offset + capture_value_size;
        const data_ptr = if (assign.frame) blk: {
            // The callable lives in this frame; its refcount word is the
            // frame marker, so retains and releases of it do nothing.
            const data = frameCallableData(frame, stmt_id);
            @as(*isize, @ptrCast(@alignCast(data - @sizeOf(usize)))).* = builtins.utils.REFCOUNT_FRAME;
            break :blk data;
        } else if (assign.reuse.get()) |reuse_local| blk: {
            const reuse_value = try self.getLocalChecked(frame, reuse_local);
            if (self.readBoxedDataPointer(reuse_value)) |reuse_ptr| {
                if (builtins.erased_callable.payloadPtr(reuse_ptr).capture_size >= capture_size and
                    (assign.reuse_unique or builtins.utils.isUnique(reuse_ptr, &self.roc_ops)))
                {
                    self.layoutRuntime().performErasedCallableFinalDrop(reuse_ptr, .decref, 1);
                    break :blk reuse_ptr;
                }

                const fresh = try self.allocRocDataWithRc(
                    builtins.erased_callable.payloadSize(capture_size),
                    builtins.erased_callable.payload_alignment,
                    builtins.erased_callable.allocation_has_refcounted_children,
                );
                builtins.erased_callable.decref(reuse_ptr, &self.roc_ops);
                break :blk fresh;
            }

            break :blk try self.allocRocDataWithRc(
                builtins.erased_callable.payloadSize(capture_size),
                builtins.erased_callable.payload_alignment,
                builtins.erased_callable.allocation_has_refcounted_children,
            );
        } else try self.allocRocDataWithRc(
            builtins.erased_callable.payloadSize(capture_size),
            builtins.erased_callable.payload_alignment,
            builtins.erased_callable.allocation_has_refcounted_children,
        );

        const capture_drop_kind: ErasedCallableCaptureDrop = switch (assign.on_drop) {
            .none => .none,
            .rc_helper => .rc_helper,
        };
        const drop_layout: ?layout_mod.Idx = switch (assign.on_drop) {
            .none => null,
            .rc_helper => |helper| helper.layout_idx,
        };
        // A frame callable is never dropped: the procedure releases its
        // capture record, and it holds no owner.
        const owner = if (assign.frame) null else self.retained_owner;
        const on_drop: ?builtins.erased_callable.OnDropFn = if (owner != null or capture_drop_kind != .none)
            &interpreterErasedCallableOnDrop
        else
            null;
        const payload = builtins.erased_callable.payloadPtr(data_ptr);
        payload.* = .{
            .callable_fn_ptr = &interpreterErasedCallableTrampoline,
            .on_drop = on_drop,
            .on_copy = &interpreterErasedCallableOnCopy,
            .capture_size = capture_size,
        };

        const context = erasedCallableInterpreterContextFromPayload(data_ptr);
        const capture_value = if (assign.capture.get()) |capture_local|
            try self.getLocalChecked(frame, capture_local)
        else
            null;
        if (owner) |retained| retained.retain();
        context.* = .{
            .owner = owner,
            .interpreter = self,
            .proc_id = @backingInt(assign.proc),
            .drop_layout_plus_one = if (drop_layout) |layout_idx| @backingInt(layout_idx) + 1 else 0,
            .capture_value_offset = @intCast(erased_callable_context_capture_offset),
            .drop_kind = @backingInt(capture_drop_kind),
            .padding = .{ 0, 0, 0 },
        };

        if (capture_value) |value| {
            const capture_layout = assign.capture_layout.get() orelse self.invariantFailed(
                "LIR/interpreter invariant violated: erased callable proc {d} has a capture but no capture layout",
                .{@backingInt(assign.proc)},
            );
            const capture_ptr = erasedCallableInterpreterCaptureValuePtr(data_ptr);
            const size = self.helper.sizeOf(capture_layout);
            if (size > 0) {
                @memcpy(capture_ptr[0..size], value.ptr[0..size]);
            }
        }

        self.writeBoxedDataPointer(result, data_ptr);
        return result;
    }

    const AllocatedStruct = struct {
        outer: Value,
        base: Value,
        base_layout: layout_mod.Idx,
    };

    fn allocStructValue(self: *LirInterpreter, struct_layout: layout_mod.Idx) Error!AllocatedStruct {
        const struct_layout_val = self.layout_store.getLayout(struct_layout);
        switch (struct_layout_val.tag) {
            .zst, .hole => return .{
                .outer = Value.zst,
                .base = Value.zst,
                .base_layout = .zst,
            },
            .box_of_zst => return .{
                .outer = try self.layoutRuntime().allocBoxOfZstValue(self.valueHooks(), struct_layout),
                .base = Value.zst,
                .base_layout = .zst,
            },
            .box => {
                const box_info = self.layoutRuntime().boxAllocInfo(self.valueHooks(), struct_layout_val);
                const data_ptr = try self.allocRocDataWithRc(
                    box_info.elem_size,
                    box_info.elem_alignment,
                    box_info.contains_rc,
                );
                @memset(data_ptr[0..box_info.elem_size], 0);
                const boxed = try self.alloc(struct_layout);
                if (self.layout_store.targetUsize().size() == 8) {
                    boxed.write(usize, @intFromPtr(data_ptr));
                } else {
                    boxed.write(u32, @intCast(@intFromPtr(data_ptr)));
                }
                return .{
                    .outer = boxed,
                    .base = .{ .ptr = data_ptr },
                    .base_layout = struct_layout_val.getIdx(),
                };
            },
            .struct_ => {
                const outer = try self.alloc(struct_layout);
                return .{
                    .outer = outer,
                    .base = outer,
                    .base_layout = struct_layout,
                };
            },
            .scalar,
            .list,
            .list_of_zst,
            .closure,
            .erased_callable,
            .tag_union,
            .ptr,
            .dynamic,
            => self.invariantFailed(
                "LIR/interpreter invariant violated: assign_struct target layout {d} is not a struct or boxed struct",
                .{@backingInt(struct_layout)},
            ),
        }
    }

    fn evalStructLiteral(self: *LirInterpreter, frame: *const Frame, fields: LocalSpan, struct_layout: layout_mod.Idx) Error!Value {
        const field_locals = self.store.getLocalSpan(fields);
        const allocated = try self.allocStructValue(struct_layout);
        const base_layout_val = self.layout_store.getLayout(allocated.base_layout);
        if (base_layout_val.tag != .struct_) {
            for (0..field_locals.len) |index| {
                const field_local = GuardedList.at(field_locals, index);
                const field_layout = self.store.getLocal(field_local).layout_idx;
                if (self.helper.sizeOf(field_layout) != 0) {
                    self.invariantFailed(
                        "LIR/interpreter invariant violated: boxed/zst struct literal for layout {d} had non-ZST field {d}",
                        .{ @backingInt(struct_layout), index },
                    );
                }
            }
            return allocated.outer;
        }
        const expected_info = self.layout_store.getStructInfo(base_layout_val);
        var expected_field_count: usize = 0;
        for (0..expected_info.fields.len) |i| {
            const field = expected_info.fields.get(@intCast(i));
            // Padding spacers carry indices past every named field and are never
            // constructed, so they must not raise the expected named-field count.
            if (field.is_padding) continue;
            expected_field_count = @max(expected_field_count, @as(usize, @intCast(field.index)) + 1);
        }
        if (builtin.mode == .debug and field_locals.len < expected_field_count) {
            self.invariantFailed(
                "LIR/interpreter invariant violated: struct literal for layout {d} had {d} fields but layout expects {d}",
                .{ @backingInt(struct_layout), field_locals.len, expected_field_count },
            );
        }
        for (0..field_locals.len) |i| {
            const field_local = GuardedList.at(field_locals, i);
            const field_size = self.layout_store.getStructFieldSizeByOriginalIndex(
                base_layout_val.getStruct().idx,
                @intCast(i),
            );
            if (field_size == 0) continue;
            const field_layout = self.layout_store.getStructFieldLayoutByOriginalIndex(
                base_layout_val.getStruct().idx,
                @intCast(i),
            );
            const field_offset = self.layout_store.getStructFieldOffsetByOriginalIndex(
                base_layout_val.getStruct().idx,
                @intCast(i),
            );
            const source_value = try self.getLocalChecked(frame, field_local);
            const source_layout = self.store.getLocal(field_local).layout_idx;
            const field_value = try self.coerceExplicitRefValueToLayout(
                source_value,
                source_layout,
                field_layout,
            );
            if (builtin.mode == .debug and field_value.isZst()) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: struct field local {d} in proc {d} had ZST value for non-ZST layout {d} (local_layout={d}, local_layout_data={any}, field_layout_data={any}, struct_layout_data={any}, field index {d} of struct layout {d})",
                    .{
                        @backingInt(field_local),
                        @backingInt(frame.proc_id),
                        @backingInt(field_layout),
                        @backingInt(self.store.getLocal(field_local).layout_idx),
                        self.layout_store.getLayout(self.store.getLocal(field_local).layout_idx),
                        self.layout_store.getLayout(field_layout),
                        self.layout_store.getLayout(struct_layout),
                        i,
                        @backingInt(struct_layout),
                    },
                );
            }
            allocated.base.offset(field_offset).copyFrom(field_value, field_size);
        }
        return allocated.outer;
    }

    fn evalTagLiteral(
        self: *LirInterpreter,
        frame: *const Frame,
        variant_index: u32,
        discriminant: u32,
        payload_local: ?LocalId,
        union_layout: layout_mod.Idx,
    ) Error!Value {
        const allocated = try self.layoutRuntime().allocTagValue(self.valueHooks(), union_layout);
        if (self.helper.sizeOf(allocated.base_layout) > 0) {
            self.helper.writeTagDiscriminant(allocated.base, allocated.base_layout, discriminant);
        } else if (builtin.mode == .debug and discriminant != 0) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: nonzero discriminant {d} for zero-sized tag layout {d}",
                .{ discriminant, @backingInt(allocated.base_layout) },
            );
        }

        const payload_layout = self.layoutRuntime().tagPayloadLayout(union_layout, variant_index);
        if (payload_local) |local| {
            const payload_size = self.helper.sizeOf(payload_layout);
            if (payload_size > 0) {
                const source_value = try self.getLocalChecked(frame, local);
                const source_layout = self.store.getLocal(local).layout_idx;
                const payload_value = try self.coerceExplicitRefValueToLayout(
                    source_value,
                    source_layout,
                    payload_layout,
                );
                allocated.base.copyFrom(payload_value, payload_size);
            }
        }

        return allocated.outer;
    }

    fn allocFromScopedArena(
        self: *LirInterpreter,
        maybe_arena: ?*builtins.scoped_arena.ScopedArena,
        size: usize,
        alignment: usize,
    ) Error![*]u8 {
        const arena = maybe_arena orelse return self.invariantFailedError(
            "LIR/interpreter invariant violated: scoped_arena allocation without active arena",
            .{},
        );
        self.has_non_heap_allocs = true;
        var crash_boundary = self.enterCrashBoundary();
        defer crash_boundary.deinit();
        if (crash_boundary.set() != 0) return self.crashError();
        return arena.alloc(size, @max(alignment, 1), &self.roc_ops);
    }

    fn evalListLiteral(self: *LirInterpreter, frame: *const Frame, elems: LocalSpan, list_layout: layout_mod.Idx, storage: LIR.AllocStorage) Error!Value {
        const elem_layout = self.layoutRuntime().listElemLayout(list_layout);
        const elem_size = self.helper.sizeOf(elem_layout);
        const elem_locals = self.store.getLocalSpan(elems);
        if (elem_locals.len == 0) {
            return self.rocListToValue(canonicalZstList(0), list_layout);
        }
        if (elem_size == 0) {
            return self.rocListToValue(canonicalZstList(elem_locals.len), list_layout);
        }

        const total_elem_bytes = elem_size * elem_locals.len;
        const sa = self.helper.sizeAlignOf(elem_layout);
        const elem_alignment: u32 = @intCast(sa.alignment.toByteUnits());
        const elems_rc = self.builtinInternalContainsRefcounted("interpreter.assign_list.elem_rc", elem_layout);
        const elem_data = switch (storage) {
            .heap => try self.allocRocDataWithRc(total_elem_bytes, elem_alignment, elems_rc),
            .scoped_arena => try self.allocFromScopedArena(frame.arena, total_elem_bytes, @max(@as(usize, elem_alignment), @alignOf(usize))),
            .stack_frame => unreachable, // arena_lower never assigns .stack_frame to assign_list
        };
        const elem_layout_val = self.layout_store.getLayout(elem_layout);
        for (0..elem_locals.len) |i| {
            const elem_local = GuardedList.at(elem_locals, i);
            const offset = i * elem_size;
            const elem_value = try self.coerceExplicitRefValueToLayout(
                try self.getLocalChecked(frame, elem_local),
                self.store.getLocal(elem_local).layout_idx,
                elem_layout,
            );
            if (builtin.mode == .debug and elem_layout_val.tag == .box and self.readBoxedDataPointer(elem_value) == null) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: list literal source local {d} in proc {d} had null boxed element for list elem layout {d}",
                    .{ @backingInt(elem_local), @backingInt(frame.proc_id), @backingInt(elem_layout) },
                );
            }
            @memcpy(elem_data[offset..][0..elem_size], elem_value.readBytes(elem_size));
            if (builtin.mode == .debug and elem_layout_val.tag == .box and self.readBoxedDataPointer(.{ .ptr = elem_data + offset }) == null) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: list literal wrote null boxed element at index {d} from local {d} in proc {d} for elem layout {d}",
                    .{ i, @backingInt(elem_local), @backingInt(frame.proc_id), @backingInt(elem_layout) },
                );
            }
        }

        return self.rocListToValue(.{
            .bytes = elem_data,
            .length = elem_locals.len,
            .capacity_or_alloc_ptr = builtins.list.RocList.encodeCapacity(elem_locals.len),
        }, list_layout);
    }

    fn callHostedProc(
        self: *LirInterpreter,
        proc_id: LirProcSpecId,
        hosted: LIR.HostedProc,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
        ret_layout: layout_mod.Idx,
    ) Error!Value {
        // Pack arguments into a buffer in Roc layout order, recording each argument's offset
        // so the C-ABI trampoline can scatter them into registers.
        var total_args_size: usize = 0;
        var args_alignment: layout_mod.RocAlignment = .@"1";
        self.hosted_call_depth += 1;
        defer {
            self.hosted_call_depth -= 1;
            if (self.hosted_call_depth == 0) _ = self.hosted_call_arena.reset(.retain_capacity);
        }
        const arg_offsets = try self.hosted_call_arena.allocator().alloc(u32, arg_layouts.len);
        for (arg_layouts, arg_offsets) |arg_layout, *arg_offset| {
            const sa = self.helper.sizeAlignOf(arg_layout);
            args_alignment = maxRocAlignment(args_alignment, sa.alignment);
            total_args_size = std.mem.alignForward(usize, total_args_size, sa.alignment.toByteUnits());
            arg_offset.* = @intCast(total_args_size);
            total_args_size += sa.size;
        }

        const args_buf_size = @max(total_args_size, 8);
        const args_buf = try self.allocAlignedByteSlice(args_buf_size, args_alignment);

        for (args, arg_layouts, arg_offsets) |arg, arg_layout, arg_offset| {
            const sa = self.helper.sizeAlignOf(arg_layout);
            if (sa.size > 0 and !arg.isZst()) {
                @memcpy(args_buf[arg_offset .. arg_offset + sa.size], arg.readBytes(sa.size));
            }
        }

        const ret_sa = self.helper.sizeAlignOf(ret_layout);
        const ret_buf = try self.allocAlignedByteSlice(@max(ret_sa.size, 1), ret_sa.alignment);

        var crash_boundary = self.enterCrashBoundary();
        defer crash_boundary.deinit();
        if (crash_boundary.set() != 0) return self.crashError();

        if (self.hosted_call_handler) |handler| {
            try handler.dispatch(handler.context, .{
                .symbol = self.store.getString(hosted.symbol),
                .dispatch_index = hosted.dispatch_index,
                .args = args_buf,
                .arg_layouts = arg_layouts,
                .arg_offsets = arg_offsets,
                .ret = ret_buf,
                .ret_layout = ret_layout,
                .layouts = self.layout_store,
            });
        } else if (hosted.dispatch_index >= self.roc_ops.hosted_fns.count) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: hosted call index {d} out of bounds for proc {d}",
                .{ hosted.dispatch_index, @backingInt(proc_id) },
            );
        } else if (comptime host_trampoline.available) {
            const hosted_fn = self.roc_ops.hosted_fns.fns[hosted.dispatch_index];
            // Call the hosted function with the platform C ABI via the fixed register-image
            // trampoline (no runtime code generation).
            host_trampoline.call(
                self.layout_store,
                self.hosted_call_arena.allocator(),
                @ptrCast(hosted_fn),
                arg_layouts,
                ret_layout,
                args_buf.ptr,
                arg_offsets,
                ret_buf.ptr,
            ) catch |err| switch (err) {
                error.OutOfMemory => return error.OutOfMemory,
                error.UnsupportedArch => unreachable, // this branch is compiled only where the trampoline is available
            };
        } else {
            const hosted_fn = self.roc_ops.hosted_fns.fns[hosted.dispatch_index];
            // Architectures without a register-image trampoline (e.g. wasm32, where
            // a dynamic-signature call cannot be synthesized) call hosted functions
            // through a uniform `(args_buf, ret_buf)` ABI instead. The arguments are
            // already packed contiguously above in Roc layout order, so the host reads
            // each one from `args_buf` at its layout offset and writes the return value
            // into `ret_buf`. Platforms register their hosted functions in this shape
            // when `host_trampoline.available` is false (see the echo platform).
            const uniform: *const fn ([*]u8, [*]u8) callconv(.c) void = @ptrCast(hosted_fn);
            uniform(args_buf.ptr, ret_buf.ptr);
        }

        if (self.roc_env.crashed) return self.crashError();
        if (ret_sa.size == 0) return Value.zst;

        const result = try self.alloc(ret_layout);
        @memcpy(result.ptr[0..ret_sa.size], ret_buf[0..ret_sa.size]);
        return result;
    }

    // Literals

    fn evalI64Literal(self: *LirInterpreter, value: i64, layout_idx: layout_mod.Idx) Error!Value {
        const val = try self.alloc(layout_idx);
        const size = self.helper.sizeOf(layout_idx);
        const bits: u64 = @bitCast(value);
        switch (size) {
            1 => val.write(u8, @truncate(bits)),
            2 => val.write(u16, @truncate(bits)),
            4 => val.write(u32, @truncate(bits)),
            8 => val.write(u64, bits),
            else => return error.RuntimeError,
        }
        return val;
    }

    fn evalF64Literal(self: *LirInterpreter, value: f64) Error!Value {
        const val = try self.alloc(.f64);
        val.write(f64, value);
        return val;
    }

    fn evalF32Literal(self: *LirInterpreter, value: f32) Error!Value {
        const val = try self.alloc(.f32);
        val.write(f32, value);
        return val;
    }

    fn evalDecLiteral(self: *LirInterpreter, value: i128) Error!Value {
        const val = try self.alloc(.dec);
        val.write(i128, value);
        return val;
    }

    fn evalStrLiteral(self: *LirInterpreter, literal: LIR.StrLiteral) Error!Value {
        return self.makeStaticRocStrLiteralView(
            self.staticStringBacking(literal.backing),
            literal.offset,
            literal.len,
        );
    }

    fn evalBytesLiteral(self: *LirInterpreter, literal: LIR.ListLiteral, target_layout: layout_mod.Idx) Error!Value {
        return self.makeStaticRocListLiteralView(
            self.staticStringBacking(literal.bytes.backing),
            literal.bytes.offset,
            literal.bytes.len,
            literal.len,
            target_layout,
        );
    }

    // String helpers (RocStr construction)

    fn staticStringBacking(self: *const LirInterpreter, backing: base.StringLiteral.Idx) []const u8 {
        if (self.static_strings.find(backing)) |entry| return entry.bytes;
        self.invariantFailed(
            "LIR/interpreter invariant violated: string literal {d} has no runtime static backing",
            .{@backingInt(backing)},
        );
    }

    fn makeStaticRocStrLiteralView(self: *LirInterpreter, backing: []const u8, offset: u32, len: u32) Error!Value {
        const offset_usize: usize = offset;
        const len_usize: usize = len;
        if (offset_usize > backing.len or len_usize > backing.len - offset_usize) {
            self.invariantFailed("LIR/interpreter invariant violated: string literal view exceeded backing bytes", .{});
        }

        const bytes = backing[offset_usize..][0..len_usize];
        const whole_backing = offset_usize == 0 and len_usize == backing.len;
        if (backing.len < @sizeOf(RocStr) and RocStr.fitsInSmallStr(bytes.len)) {
            const small = RocStr.fromSliceSmall(bytes);
            return self.rocStrToValue(small, .str);
        }

        if (builtin.mode == .debug) {
            const data_addr = @intFromPtr(backing.ptr);
            if (data_addr % @alignOf(isize) != 0) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: static string literal backing is not refcount-aligned",
                    .{},
                );
            }
            const refcount_ptr: *const isize = @ptrCast(@alignCast(backing.ptr - @sizeOf(isize)));
            if (refcount_ptr.* != builtins.utils.REFCOUNT_STATIC_DATA) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: static string literal missing static refcount",
                    .{},
                );
            }
        }

        const rs = RocStr{
            .bytes = @ptrCast(@constCast(bytes.ptr)),
            .capacity_or_alloc_ptr = if (whole_backing)
                RocStr.encodeCapacity(bytes.len)
            else
                RocStr.encodeSliceAllocationPtr(@ptrCast(@constCast(backing.ptr))),
            .length = bytes.len,
        };
        return self.rocStrToValue(rs, .str);
    }

    fn makeStaticRocListLiteralView(
        self: *LirInterpreter,
        backing: []const u8,
        offset: u32,
        byte_len: u32,
        elem_len: u32,
        target_layout: layout_mod.Idx,
    ) Error!Value {
        const offset_usize: usize = offset;
        const byte_len_usize: usize = byte_len;
        if (offset_usize > backing.len or byte_len_usize > backing.len - offset_usize) {
            self.invariantFailed("LIR/interpreter invariant violated: byte-list literal view exceeded backing bytes", .{});
        }

        if (byte_len_usize == 0) {
            return self.rocListToValue(.{ .bytes = null, .length = elem_len, .capacity_or_alloc_ptr = RocList.encodeCapacity(elem_len) }, target_layout);
        }

        if (builtin.mode == .debug) {
            const data_addr = @intFromPtr(backing.ptr);
            if (data_addr % @alignOf(isize) != 0) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: static byte-list literal backing is not refcount-aligned",
                    .{},
                );
            }
            const refcount_ptr: *const isize = @ptrCast(@alignCast(backing.ptr - @sizeOf(isize)));
            if (refcount_ptr.* != builtins.utils.REFCOUNT_STATIC_DATA) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: static byte-list literal missing static refcount",
                    .{},
                );
            }
        }

        const bytes = backing[offset_usize..][0..byte_len_usize];
        const whole_backing = offset_usize == 0 and byte_len_usize == backing.len;
        const rl = RocList{
            .bytes = @ptrCast(@constCast(bytes.ptr)),
            .length = elem_len,
            .capacity_or_alloc_ptr = if (whole_backing)
                RocList.encodeCapacity(elem_len)
            else
                RocList.encodeSliceAllocationPtr(@ptrCast(@constCast(backing.ptr))),
        };
        return self.rocListToValue(rl, target_layout);
    }

    fn makeRocStr(self: *LirInterpreter, bytes: []const u8) Error!Value {
        const rs = builtins.str.RocStr.fromSlice(bytes, &self.roc_ops);
        return self.rocStrToValue(rs, .str);
    }

    fn readRocStr(_: *LirInterpreter, val: Value) []const u8 {
        const rs = valueToRocStr(val);
        if (rs.isSmallStr()) return val.ptr[0..rs.len()];
        return rs.asSlice();
    }

    fn execStrMatch(
        self: *LirInterpreter,
        frame: *Frame,
        stmt_id: CFStmtId,
        str_match: @FieldType(LIR.CFStmt, "str_match"),
    ) Error!CFStmtId {
        const source_value = try self.getLocalChecked(frame, str_match.source);
        const source_rs = valueToRocStr(source_value);
        const source_bytes = self.readRocStr(source_value);
        return if (try self.execStrMatchArm(frame, stmt_id, source_rs, source_bytes, self.store.stmtRow(str_match.data)))
            str_match.on_match
        else
            str_match.on_miss;
    }

    fn execStrMatchSet(
        self: *LirInterpreter,
        frame: *Frame,
        stmt_id: CFStmtId,
        str_match_set: anytype,
    ) Error!CFStmtId {
        const source_value = try self.getLocalChecked(frame, str_match_set.source);
        const source_rs = valueToRocStr(source_value);
        const source_bytes = self.readRocStr(source_value);
        const arms = self.store.getStrMatchArms(str_match_set.arms);
        for (0..arms.len) |i| {
            const arm = GuardedList.at(arms, i);
            if (try self.execStrMatchArm(frame, stmt_id, source_rs, source_bytes, arm)) {
                return arm.on_match;
            }
        }
        return str_match_set.on_miss;
    }

    fn execStrMatchArm(
        self: *LirInterpreter,
        frame: *Frame,
        stmt_id: CFStmtId,
        source_rs: RocStr,
        source_bytes: []const u8,
        arm: anytype,
    ) Error!bool {
        const prefix = self.store.getStringLiteral(arm.prefix);
        if (!LIR.strMatchPrefixMatches(source_bytes, prefix)) return false;

        var cursor: usize = prefix.len;
        const steps = self.store.getStrMatchSteps(arm.steps);
        for (0..steps.len) |step_i| {
            const step = GuardedList.at(steps, step_i);
            const delimiter = self.store.getStringLiteral(step.delimiter);
            const is_final_tail_capture = arm.end == .tail and step_i + 1 == steps.len and delimiter.len == 0;
            const result = LIR.strMatchStep(source_bytes, cursor, delimiter, is_final_tail_capture) orelse return false;
            cursor = result.next_cursor;

            switch (step.capture) {
                .discard => {},
                .view => |local| {
                    try self.setLocalChecked(
                        frame,
                        stmt_id,
                        local,
                        try self.makeStrCaptureValue(source_rs, source_bytes, result.capture_start, result.capture_end),
                        false,
                    );
                },
            }
        }

        return LIR.strMatchEndMatches(source_bytes.len, cursor, arm.end);
    }

    fn makeStrCaptureValue(
        self: *LirInterpreter,
        source_rs: RocStr,
        source_bytes: []const u8,
        start: usize,
        end: usize,
    ) Error!Value {
        if (start > end or end > source_bytes.len) {
            self.invariantFailed(
                "LIR/interpreter invariant violated: str_match capture range [{d}, {d}) outside source length {d}",
                .{ start, end, source_bytes.len },
            );
        }

        if (source_rs.isSmallStr()) {
            return self.rocStrToValue(RocStr.fromSliceSmall(source_bytes[start..end]), .str);
        }

        const source_ptr = source_rs.bytes orelse self.invariantFailed(
            "LIR/interpreter invariant violated: non-small str_match source had null bytes",
            .{},
        );
        const alloc_ptr = if (source_rs.isSeamlessSlice())
            source_rs.capacity_or_alloc_ptr
        else
            RocStr.encodeSliceAllocationPtr(source_ptr);
        return self.rocStrToValue(.{
            .bytes = source_ptr + start,
            .capacity_or_alloc_ptr = alloc_ptr,
            .length = end - start,
        }, .str);
    }

    // Function calls—all go through the stack-safe engine via enterFunction/evalProcStackSafe.

    // Reference counting

    const RcOp = layout_mod.RcOp;
    const RcAtomicity = builtins.utils.RcAtomicity;

    fn runtimeRcAtomicity(atomicity: LIR.RcAtomicity) RcAtomicity {
        return switch (atomicity) {
            .atomic => .atomic,
            .single_thread => .single_thread,
        };
    }

    fn performRawRc(self: *LirInterpreter, op: RcOp, val: Value, layout_idx: layout_mod.Idx, count: u32) void {
        trace.log("performRawRc: op={s} layout={any} val.ptr={*} count={d}", .{ @tagName(op), layout_idx, val.ptr, count });
        const helper = self.layoutRuntime().rcHelperForLayout(op, layout_idx);
        self.layoutRuntime().performRcHelperIfNeeded(self.valueHooks(), helper, val, count, .atomic);
    }

    fn performExplicitRcStmt(
        self: *LirInterpreter,
        helper: LIR.RcHelper,
        val: Value,
        count: u32,
        atomicity: LIR.RcAtomicity,
    ) Error!void {
        switch (helper) {
            .concrete => |concrete| self.performRcHelperRequired(concrete, val, count, runtimeRcAtomicity(atomicity)),
        }
    }

    fn performBuiltinInternalRc(
        self: *LirInterpreter,
        comptime _: []const u8,
        op: RcOp,
        val: Value,
        layout_idx: layout_mod.Idx,
        count: u32,
    ) void {
        self.performRawRc(op, val, layout_idx, count);
    }

    fn performInterpreterApiRc(self: *LirInterpreter, op: RcOp, val: Value, layout_idx: layout_mod.Idx, count: u32) void {
        self.performRawRc(op, val, layout_idx, count);
    }

    fn builtinInternalContainsRefcounted(self: *LirInterpreter, comptime _: []const u8, layout_idx: layout_mod.Idx) bool {
        return self.layout_store.layoutContainsRefcounted(self.layout_store.getLayout(layout_idx));
    }

    fn performRcHelperRequired(self: *LirInterpreter, helper: layout_mod.RcHelper, val: Value, count: u32, atomicity: RcAtomicity) void {
        const plan = self.layout_store.rcHelperPlan(helper);
        if (plan == .noop) {
            self.invariantFailed(
                "LIR/interpreter invariant violated: explicit RC statement used noop helper for layout {d}",
                .{@backingInt(helper.layout_idx)},
            );
        }
        self.layoutRuntime().performRcPlan(self.valueHooks(), plan, val, count, atomicity, null);
    }

    // ── RcEffect conformance observation (debug builds only) ──
    //
    // These read the same layout-driven RC plans the retain/release handlers
    // execute, but only to look: they name the allocations a value owns or
    // reaches, so `rc_conformance` can compare what a low-level op did to what
    // its `RcEffect` row says it does. Nothing here adjusts a count.

    /// How deep the reachability walk descends before giving up. Depth only
    /// limits what the alias rules can see; they fire on allocations found,
    /// never on ones missed.
    const rc_conformance_max_depth = 8;

    /// The allocation a value owns directly, if its layout has one.
    fn conformanceOuterAllocation(
        self: *LirInterpreter,
        val: Value,
        layout_idx: layout_mod.Idx,
    ) ?rc_conformance.Allocation {
        if (self.layout_store.layoutHoldsHole(layout_idx)) return self.conformanceHoleAllocation(val, layout_idx);
        return switch (self.conformanceRcPlan(layout_idx)) {
            .str_decref => blk: {
                const rs = valueToRocStr(val);
                if (rs.isSmallStr()) break :blk null;
                break :blk rc_conformance.allocationAt(rs.getAllocationPtr());
            },
            .list_decref, .list_decref_queued => rc_conformance.allocationAt(valueToRocList(val).getAllocationDataPtr(&self.roc_ops)),
            .box_decref, .box_decref_queued, .erased_callable_decref => rc_conformance.allocationAt(val.read(?[*]u8)),
            .noop,
            .str_incref,
            .str_free,
            .list_incref,
            .list_free,
            .list_free_queued,
            .box_incref,
            .box_free,
            .box_free_queued,
            .erased_callable_incref,
            .erased_callable_free,
            .struct_,
            .tag_union,
            .closure,
            => null,
        };
    }

    fn conformanceRcPlan(self: *LirInterpreter, layout_idx: layout_mod.Idx) layout_mod.RcHelperPlan {
        return self.layout_store.rcHelperPlan(.{ .op = .decref, .layout_idx = layout_idx });
    }

    /// The allocation a value holding a demand hole owns. Such a value is a
    /// list or box header whose items no code reads (design.md
    /// "Specialization By Demand"): it has no refcount plan, it owns exactly
    /// its own allocation, and the observer cannot name anything behind it.
    fn conformanceHoleAllocation(
        self: *LirInterpreter,
        val: Value,
        layout_idx: layout_mod.Idx,
    ) ?rc_conformance.Allocation {
        return switch (self.layout_store.getLayout(layout_idx).tag) {
            .list => rc_conformance.allocationAt(valueToRocList(val).getAllocationDataPtr(&self.roc_ops)),
            .box => rc_conformance.allocationAt(val.read(?[*]u8)),
            .hole, .scalar, .box_of_zst, .list_of_zst, .struct_, .closure, .erased_callable, .zst, .tag_union, .ptr, .dynamic => self.invariantFailed(
                "LIR/interpreter invariant violated: a value holding a demand hole had layout {d} ({s}), not a list or box",
                .{ @backingInt(layout_idx), @tagName(self.layout_store.getLayout(layout_idx).tag) },
            ),
        };
    }

    /// Collect every refcounted allocation reachable from a value.
    fn conformanceCollectAllocations(
        self: *LirInterpreter,
        val: Value,
        layout_idx: layout_mod.Idx,
        sink: *rc_conformance.AllocationSet,
    ) void {
        if (self.layout_store.layoutHoldsHole(layout_idx)) {
            if (self.conformanceHoleAllocation(val, layout_idx)) |found| sink.add(found.rc_addr);
            return;
        }
        self.conformanceCollectPlan(self.conformanceRcPlan(layout_idx), val, sink, 0);
    }

    fn conformanceCollectPlan(
        self: *LirInterpreter,
        plan: layout_mod.RcHelperPlan,
        val: Value,
        sink: *rc_conformance.AllocationSet,
        depth: u32,
    ) void {
        if (depth > rc_conformance_max_depth) return;
        switch (plan) {
            // The walk always asks for decref plans, so the incref and free
            // shapes of each plan never reach here.
            .noop, .str_incref, .list_incref, .box_incref, .erased_callable_incref, .str_free, .list_free, .list_free_queued, .box_free, .box_free_queued, .erased_callable_free => {},
            .str_decref => {
                const rs = valueToRocStr(val);
                if (rs.isSmallStr()) return;
                if (rc_conformance.allocationAt(rs.getAllocationPtr())) |found| sink.add(found.rc_addr);
            },
            inline .list_decref, .list_decref_queued => |list_plan| {
                const rl = valueToRocList(val);
                if (rc_conformance.allocationAt(rl.getAllocationDataPtr(&self.roc_ops))) |found| sink.add(found.rc_addr);
                const child_key = @as(?layout_mod.RcHelperKey, list_plan.child) orelse return;
                const bytes = rl.bytes orelse return;
                const child_plan = self.layout_store.rcHelperPlan(child_key);
                for (0..rl.len()) |index| {
                    const elem = Value{ .ptr = bytes + index * list_plan.elem_width };
                    self.conformanceCollectPlan(child_plan, elem, sink, depth + 1);
                }
            },
            inline .box_decref, .box_decref_queued => |box_plan| {
                const alloc_ptr = val.read(?[*]u8);
                if (rc_conformance.allocationAt(alloc_ptr)) |found| sink.add(found.rc_addr);
                const child_key = @as(?layout_mod.RcHelperKey, box_plan.child) orelse return;
                const data_ptr = self.readBoxedDataPointer(val) orelse return;
                self.conformanceCollectPlan(self.layout_store.rcHelperPlan(child_key), .{ .ptr = data_ptr }, sink, depth + 1);
            },
            .erased_callable_decref => {
                if (rc_conformance.allocationAt(val.read(?[*]u8))) |found| sink.add(found.rc_addr);
            },
            .struct_ => |struct_plan| {
                const field_count = self.layout_store.rcHelperStructFieldCount(struct_plan);
                var index: u32 = 0;
                while (index < field_count) : (index += 1) {
                    const field_plan = self.layout_store.rcHelperStructFieldPlan(struct_plan, index) orelse continue;
                    const field_val = Value{ .ptr = val.ptr + field_plan.offset };
                    self.conformanceCollectPlan(self.layout_store.rcHelperPlan(field_plan.child), field_val, sink, depth + 1);
                }
            },
            .tag_union => |tag_plan| {
                const variant_count = self.layout_store.rcHelperTagUnionVariantCount(tag_plan);
                if (variant_count == 0) return;
                const tu_data = self.layout_store.getTagUnionData(tag_plan.tag_union_idx);
                const disc_offset = tu_data.discriminant_offset.get(self.layout_store.targetUsize());
                const disc: u32 = switch (tu_data.discriminant_size) {
                    0 => 0,
                    1 => val.offset(disc_offset).read(u8),
                    2 => val.offset(disc_offset).read(u16),
                    4 => val.offset(disc_offset).read(u32),
                    else => unreachable, // a u32 variant count needs at most 4 bytes
                };
                if (disc >= variant_count) return;
                const child_key = self.layout_store.rcHelperTagUnionVariantPlan(tag_plan, disc) orelse return;
                self.conformanceCollectPlan(self.layout_store.rcHelperPlan(child_key), val, sink, depth + 1);
            },
            .closure => |child_key| {
                self.conformanceCollectPlan(self.layout_store.rcHelperPlan(child_key), val, sink, depth + 1);
            },
        }
    }

    /// Snapshot the arguments a low-level op is about to receive.
    fn conformanceSnapshotArgs(
        self: *LirInterpreter,
        observation: *rc_conformance.Observation,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
    ) void {
        const positions = @min(@min(args.len, arg_layouts.len), rc_conformance.max_observed_args);
        for (0..positions) |index| {
            observation.args[index] = .{
                .outer = self.conformanceOuterAllocation(args[index], arg_layouts[index]),
            };
        }
    }

    /// Snapshot what the op left behind, then judge it against its row.
    fn conformanceSnapshotResult(
        self: *LirInterpreter,
        observation: *rc_conformance.Observation,
        result: Value,
        ret_layout: layout_mod.Idx,
    ) void {
        const window = rc_conformance.endEventWindow();
        observation.allocated = window.allocated;
        observation.adjusted_counts = window.adjusted_counts;
        observation.events_incomplete = window.incomplete;

        const positions = @min(observation.arg_count, rc_conformance.max_observed_args);
        for (observation.args[0..positions]) |*arg| {
            const outer = arg.outer orelse continue;
            if (window.incomplete) {
                // Without a complete event log there is no way to know whether
                // reading this count would touch freed memory.
                arg.count_after = outer.count;
                continue;
            }
            if (rc_conformance.wasFreedInWindow(outer.rc_addr)) {
                arg.count_after = null;
                continue;
            }
            const rc_ptr: *const isize = @ptrFromInt(outer.rc_addr);
            arg.count_after = rc_ptr.*;
        }

        observation.result_outer = self.conformanceOuterAllocation(result, ret_layout);
        self.conformanceCollectAllocations(result, ret_layout, &observation.result_reachable);
    }

    // ── Value ↔ RocStr/RocList marshaling ──

    const valueToRocStr = @import("layout_runtime.zig").valueToRocStr;

    const PrefixParseSource = union(enum) { str: RocStr, utf8: RocList };
    const PrefixParseOut = struct { err: [*]u8, rest: [*]u8, value: [*]u8 };

    /// Store a prefix-parse result into its `{ err, rest, value }` record.
    /// `rest` is built by the same runtime helpers the compiled wrappers use,
    /// so it is owned (a retained slice of the borrowed source) or empty.
    fn writePrefixParse(self: *LirInterpreter, comptime T: type, out: PrefixParseOut, source: PrefixParseSource, result: builtins.num.NumPrefixParseResult(T)) void {
        const value_bytes = std.mem.asBytes(&result.value);
        @memcpy(out.value[0..value_bytes.len], value_bytes);
        out.err[0] = result.errorcode;
        const consumed: usize = @intCast(result.consumed);
        switch (source) {
            .str => |rs| {
                const rest = if (result.errorcode == 0) builtins.str.strFromStrPrefixRest(rs, consumed, &self.roc_ops) else RocStr.empty();
                @memcpy(out.rest[0..@sizeOf(RocStr)], std.mem.asBytes(&rest));
            },
            .utf8 => |rl| {
                const rest = if (result.errorcode == 0) builtins.list.listFromUtf8PrefixRest(rl, consumed, &self.roc_ops) else RocList.empty();
                @memcpy(out.rest[0..@sizeOf(RocList)], std.mem.asBytes(&rest));
            },
        }
    }

    fn rocStrToValue(self: *LirInterpreter, rs: RocStr, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        @memcpy(val.ptr[0..@sizeOf(RocStr)], std.mem.asBytes(&rs));
        return val;
    }

    const valueToRocList = @import("layout_runtime.zig").valueToRocList;

    fn valueToRocListForLayout(
        self: *LirInterpreter,
        list_val: Value,
        list_layout: layout_mod.Idx,
    ) RocList {
        return self.layoutRuntime().valueToRocListForLayout(list_val, list_layout);
    }

    fn rocListToValue(self: *LirInterpreter, rl: RocList, ret_layout: layout_mod.Idx) Error!Value {
        return try self.layoutRuntime().rocListToValue(self.valueHooks(), rl, ret_layout);
    }

    const ListElemInfo = struct { alignment: u32, width: usize };

    /// Where a list operation reads its element facts: the list's static
    /// layout, or the element descriptor a `.boxy` generic body passes.
    const ListElemSource = union(enum) {
        list_layout: layout_mod.Idx,
        desc: *const TypeDesc,
    };

    const ListElementRcContext = struct {
        interp: *LirInterpreter,
        elem: union(enum) {
            layout: layout_mod.Idx,
            desc: *const TypeDesc,
        },
    };

    fn listElemSource(ll: LowLevelEvalInput, list_layout: layout_mod.Idx) ListElemSource {
        return if (ll.elem_desc) |desc| .{ .desc = desc } else .{ .list_layout = list_layout };
    }

    fn listElemInfo(self: *LirInterpreter, source: ListElemSource) ListElemInfo {
        const list_layout = switch (source) {
            .desc => |desc| return .{ .alignment = if (desc.size == 0) 1 else desc.alignment, .width = desc.size },
            .list_layout => |list_layout| list_layout,
        };
        const resolved_layout = self.layout_store.resolvedListLayoutIdx(list_layout) orelse self.invariantFailed(
            "LIR/interpreter invariant violated: expected explicit resolved list layout for layout {d}",
            .{@backingInt(list_layout)},
        );
        const l = self.layout_store.getLayout(resolved_layout);
        if (l.tag == .list) {
            const elem_idx = l.getIdx();
            const sa = self.helper.sizeAlignOf(elem_idx);
            return .{
                .alignment = @intCast(sa.alignment.toByteUnits()),
                .width = sa.size,
            };
        }
        return .{ .alignment = 1, .width = 0 };
    }

    fn builtinListElemRc(self: *LirInterpreter, source: ListElemSource) bool {
        return switch (source) {
            .desc => |desc| desc.containsRefcounted(),
            .list_layout => |list_layout| self.builtinInternalContainsRefcounted("interpreter.builtinListElemRc", self.layoutRuntime().listElemLayout(list_layout)),
        };
    }

    /// A list operand: a statically laid out list value, or a list's bytes.
    fn listValue(self: *LirInterpreter, source: ListElemSource, list_val: Value) RocList {
        return switch (source) {
            .desc => valueToRocList(list_val),
            .list_layout => |list_layout| self.valueToRocListForLayout(list_val, list_layout),
        };
    }

    /// A list result: a value of the result layout, or a dynamic list's bytes.
    fn listResult(self: *LirInterpreter, ll: LowLevelEvalInput, rl: RocList) Error!Value {
        if (self.layout_store.getLayout(ll.ret_layout).tag != .dynamic) return self.rocListToValue(rl, ll.ret_layout);
        const val = try self.allocAlignedBytes(@sizeOf(RocList), .fromByteUnits(@alignOf(RocList)));
        @memcpy(val.ptr[0..@sizeOf(RocList)], std.mem.asBytes(&rl));
        return val;
    }

    /// Storage for an element result: a value of the result layout, or a
    /// dynamic element's bytes.
    fn listElemResult(self: *LirInterpreter, ll: LowLevelEvalInput, info: ListElemInfo) Error!Value {
        if (self.layout_store.getLayout(ll.ret_layout).tag != .dynamic) return self.alloc(ll.ret_layout);
        return self.allocAlignedBytes(info.width, .fromByteUnits(@intCast(info.alignment)));
    }

    const ListReplaceResultShape = struct {
        value: Value,
        list_offset: u32,
        value_offset: u32,
    };

    /// The `{ list : List(a), value : a }` result of `list_replace_unsafe`,
    /// from its static layout or its descriptor.
    fn listReplaceResultShape(self: *LirInterpreter, ll: LowLevelEvalInput) Error!ListReplaceResultShape {
        if (ll.ret_desc) |ret_desc| {
            const record = backingDesc(ret_desc);
            if (record.kind != .record or record.count != 2) {
                return self.invariantFailedError("LIR/interpreter invariant violated: list_replace_unsafe result descriptor is not a two-field record", .{});
            }
            const first = record.fieldBySemanticIndex(0);
            const second = record.fieldBySemanticIndex(1);
            const first_is_list = first.desc.kind == .list;
            return .{
                .value = try self.allocAlignedBytes(record.size, .fromByteUnits(@intCast(record.alignment))),
                .list_offset = if (first_is_list) first.offset else second.offset,
                .value_offset = if (first_is_list) second.offset else first.offset,
            };
        }
        // Disambiguate the two fields by their layout tag (one is a list, one is the element).
        const ret_layout_val = self.layout_store.getLayout(ll.ret_layout);
        if (ret_layout_val.tag != .struct_) return self.runtimeError("list_replace_unsafe: expected struct return layout");
        const rec_idx = ret_layout_val.getStruct().idx;
        const f0_layout = self.layout_store.getStructFieldLayoutByOriginalIndex(rec_idx, 0);
        const f0_layout_val = self.layout_store.getLayout(f0_layout);
        const f0_offset = self.layout_store.getStructFieldOffsetByOriginalIndex(rec_idx, 0);
        const f1_offset = self.layout_store.getStructFieldOffsetByOriginalIndex(rec_idx, 1);
        const f0_is_list = f0_layout_val.tag == .list or f0_layout_val.tag == .list_of_zst;
        return .{
            .value = try self.alloc(ll.ret_layout),
            .list_offset = if (f0_is_list) f0_offset else f1_offset,
            .value_offset = if (f0_is_list) f1_offset else f0_offset,
        };
    }

    /// A list of `len` zero-sized items and no spare capacity. A list of
    /// zero-sized items holds no allocation, so its capacity is a count alone
    /// (design.md "Static Lists And Strings Keep Their Capacity").
    fn canonicalZstList(len: usize) RocList {
        return RocList.zeroSized(len, len);
    }

    fn zstSublistLen(size: usize, start_u64: u64, len_u64: u64) usize {
        if (size == 0 or len_u64 == 0 or start_u64 >= @as(u64, @intCast(size))) return 0;

        const start: usize = @intCast(start_u64);
        const size_minus_start = size - start;
        return @as(usize, @intCast(@min(len_u64, @as(u64, @intCast(size_minus_start)))));
    }

    fn listElementIncref(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
        if (element == null) return;
        const ctx_ptr = context orelse unreachable; // every list op that passes this callback passes its ListElementRcContext with it
        const ctx: *const ListElementRcContext = @ptrCast(@alignCast(ctx_ptr));
        switch (ctx.elem) {
            .layout => |elem_layout| ctx.interp.performBuiltinInternalRc("interpreter.listElementIncref", .incref, .{ .ptr = element.? }, elem_layout, 1),
            .desc => |desc| boxy.walk.incref(desc, element.?, 1, &ctx.interp.roc_ops),
        }
    }

    fn listElementDecref(context: ?*anyopaque, element: ?[*]u8) callconv(.c) void {
        if (element == null) return;
        const ctx_ptr = context orelse unreachable; // every list op that passes this callback passes its ListElementRcContext with it
        const ctx: *const ListElementRcContext = @ptrCast(@alignCast(ctx_ptr));
        switch (ctx.elem) {
            .layout => |elem_layout| ctx.interp.performBuiltinInternalRc("interpreter.listElementDecref", .decref, .{ .ptr = element.? }, elem_layout, 1),
            .desc => |desc| boxy.walk.decref(desc, element.?, &ctx.interp.roc_ops),
        }
    }

    /// Call a unary string builtin whose first argument carries the op's
    /// runtime uniqueness check; `.InPlace` skips it.
    fn callBuiltinStr1(self: *LirInterpreter, comptime func: anytype, a: RocStr, update_mode: UpdateMode, ret_layout: layout_mod.Idx) Error!Value {
        var crash_boundary = self.enterCrashBoundary();
        defer crash_boundary.deinit();
        if (crash_boundary.set() != 0) return self.crashError();
        const result = func(a, update_mode, &self.roc_ops);
        return self.rocStrToValue(result, ret_layout);
    }

    fn callBuiltinStr2(self: *LirInterpreter, comptime func: anytype, a: RocStr, b: RocStr, ret_layout: layout_mod.Idx) Error!Value {
        var crash_boundary = self.enterCrashBoundary();
        defer crash_boundary.deinit();
        if (crash_boundary.set() != 0) return self.crashError();
        const result = func(a, b, &self.roc_ops);
        return self.rocStrToValue(result, ret_layout);
    }

    /// Call a binary string builtin whose first argument carries the op's
    /// runtime uniqueness check; `.InPlace` skips it.
    fn callBuiltinStr2Mode(self: *LirInterpreter, comptime func: anytype, a: RocStr, b: RocStr, update_mode: UpdateMode, ret_layout: layout_mod.Idx) Error!Value {
        var crash_boundary = self.enterCrashBoundary();
        defer crash_boundary.deinit();
        if (crash_boundary.set() != 0) return self.crashError();
        const result = func(a, b, update_mode, &self.roc_ops);
        return self.rocStrToValue(result, ret_layout);
    }

    const LowLevelEvalInput = struct {
        op: LIR.LowLevel,
        args: []const Value,
        arg_layouts: []const layout_mod.Idx,
        ret_layout: layout_mod.Idx,
        callable_proc: ?LirProcSpecId = null,
        /// The statement's statically-proven-unique argument mask; bit i set
        /// means argument i's runtime uniqueness check is redundant and the
        /// in-place path may be taken unconditionally.
        unique_args: u64 = 0,
        /// For `list_map_can_reuse`: per-width interchangeability of the input
        /// and output element layouts. On a width whose bit is false the
        /// in-place branch is statically dead, so the op yields 0 without the
        /// runtime uniqueness check. Ignored by every other op.
        interchangeable: layout_mod.WidthValues(bool) = layout_mod.WidthValues(bool).both(true, true),
        /// The element descriptor of a list operation a `.boxy` generic body
        /// emits (`LowLevelExtra.dyn_elem_desc`). Its list arguments and
        /// results, and element results, are then the values' bytes.
        elem_desc: ?*const TypeDesc = null,
        /// The descriptor of a dynamic result, for an operation whose result
        /// layout is a record the static layout store does not have.
        ret_desc: ?*const TypeDesc = null,
        /// Explicit storage region chosen by `arena_lower` for allocating ops.
        alloc_storage: LIR.AllocStorage = .heap,
        /// Active `ScopedArena` for the enclosing frame, if any.
        arena: ?*builtins.scoped_arena.ScopedArena = null,
        /// Reusable per-statement payload storage for `.stack_frame`-promoted
        /// boxes (`box_box` / `box_alloc_zeroed`).
        stack_box_ptr: ?[*]u8 = null,
    };

    fn listElementRcContext(self: *LirInterpreter, source: ListElemSource) ListElementRcContext {
        return .{
            .interp = self,
            .elem = switch (source) {
                .desc => |desc| .{ .desc = desc },
                .list_layout => |list_layout| .{ .layout = self.layoutRuntime().listElemLayout(list_layout) },
            },
        };
    }

    fn lowLevelArgLayout(self: *const LirInterpreter, ll: LowLevelEvalInput, index: usize) Error!layout_mod.Idx {
        if (index < ll.arg_layouts.len) return ll.arg_layouts[index];

        return self.invariantFailedError(
            "LIR/interpreter invariant violated: low-level op {s} missing arg layout {d}",
            .{ @tagName(ll.op), index },
        );
    }

    fn writeHasherValue(self: *LirInterpreter, ret_layout: layout_mod.Idx, seed: u64) Error!Value {
        const val = try self.alloc(ret_layout);
        val.write(u64, seed);
        return val;
    }

    fn byteListSlice(self: *LirInterpreter, list_val: Value, list_layout: layout_mod.Idx) Error![]const u8 {
        const list = self.valueToRocListForLayout(list_val, list_layout);
        if (list.bytes) |bytes| return bytes[0..list.len()];
        if (list.len() == 0) return &.{};

        return self.invariantFailedError(
            "LIR/interpreter invariant violated: non-empty byte list had null bytes",
            .{},
        );
    }

    /// Select the update mode for a builtin whose first argument carries the
    /// op's runtime uniqueness check: `.InPlace` when ARC emission proved the
    /// check redundant, `.Immutable` (checked) otherwise.
    fn updateModeForArg0(unique_args: u64) UpdateMode {
        return if ((unique_args & 1) != 0) .InPlace else .Immutable;
    }

    /// Like `updateModeForArg0`, for the op's second checked argument.
    fn updateModeForArg1(unique_args: u64) UpdateMode {
        return if ((unique_args & 2) != 0) .InPlace else .Immutable;
    }

    /// Evaluate `list_reserve` or `list_reserve_for_append` through `reserve`,
    /// the builtin that picks the grown capacity.
    fn evalListReserve(self: *LirInterpreter, ll: LowLevelEvalInput, list_elems: ListElemSource, comptime reserve: anytype) Error!Value {
        const info = self.listElemInfo(list_elems);
        const elems_rc = self.builtinListElemRc(list_elems);
        const list_val = self.listValue(list_elems, ll.args[0]);
        if (info.width == 0) {
            return self.listResult(ll, list_val.zeroSizedReserving(ll.args[1].read(u64)));
        }
        switch (ll.alloc_storage) {
            .heap => {},
            .scoped_arena => {
                const spare = ll.args[1].read(u64);
                const spare_usize = std.math.cast(usize, spare) orelse return self.triggerCrash("List capacity overflowed address space");
                const needed = std.math.add(usize, list_val.length, spare_usize) catch return self.triggerCrash("List capacity overflowed address space");
                const is_in_place = (ll.unique_args & 1) != 0;
                if (is_in_place and !list_val.isSeamlessSlice() and list_val.bytes != null and list_val.getCapacity() >= needed) {
                    return self.listResult(ll, list_val);
                }
                if (needed == 0) return self.listResult(ll, RocList.empty());
                const grown: usize = if (ll.op == .list_reserve_for_append and spare_usize > 0) blk: {
                    const growth_base: usize = if (is_in_place and !list_val.isSeamlessSlice()) list_val.getCapacity() else list_val.length;
                    break :blk @max(needed, builtins.utils.geometricGrowth(growth_base, info.width));
                } else needed;
                if (grown > RocList.max_zero_sized_capacity) return self.triggerCrash("List capacity overflowed capacity word");
                const total_bytes = std.math.mul(usize, grown, info.width) catch return self.triggerCrash("List allocation size overflowed address space");
                const new_bytes = try self.allocFromScopedArena(ll.arena, total_bytes, @max(@as(usize, info.alignment), @alignOf(usize)));
                if (list_val.length > 0) {
                    const copy_bytes = list_val.length * info.width;
                    @memcpy(new_bytes[0..copy_bytes], list_val.bytes.?[0..copy_bytes]);
                }
                return self.listResult(ll, .{
                    .bytes = new_bytes,
                    .length = list_val.length,
                    .capacity_or_alloc_ptr = RocList.encodeCapacity(grown),
                });
            },
            .stack_frame => unreachable, // arena_lower never assigns .stack_frame to list_reserve
        }
        var crash_boundary = self.enterCrashBoundary();
        defer crash_boundary.deinit();
        if (crash_boundary.set() != 0) return error.Crash;
        var elem_rc_ctx = self.listElementRcContext(list_elems);
        const result = reserve(
            list_val,
            info.alignment,
            ll.args[1].read(u64),
            info.width,
            elems_rc,
            if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
            if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
            if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
            if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
            updateModeForArg0(ll.unique_args),
            &self.roc_ops,
        );
        return self.listResult(ll, result);
    }

    fn evalLowLevel(self: *LirInterpreter, ll: LowLevelEvalInput) Error!Value {
        const args = ll.args;

        // Determine argument layout for numeric ops (operand type, not return type)
        const arg_layout: layout_mod.Idx = if (ll.arg_layouts.len > 0)
            ll.arg_layouts[0]
        else
            ll.ret_layout;
        const list_elems = listElemSource(ll, arg_layout);

        return switch (ll.op) {
            .num_plus, .num_minus, .num_times => unreachable, // lowering resolves source-policy arithmetic to a family member, and verifyArithmeticBoundary rejects it in LIR
            .list_prefetched => unreachable, // LIR lowering splits this into an alias and `list_prefetch`
            // ── String ops ──
            .str_is_eq => blk: {
                const result = builtins.str.strEqual(valueToRocStr(args[0]), valueToRocStr(args[1]));
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, if (result) 1 else 0);
                break :blk val;
            },
            .str_is_eq_static_small => blk: {
                const result = builtins.str.strEqualStaticSmall(
                    valueToRocStr(args[0]),
                    args[1].read(u64),
                    args[2].read(u64),
                    args[3].read(u64),
                    args[4].read(u64),
                );
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, if (result) 1 else 0);
                break :blk val;
            },
            .str_static_small_word_eq => blk: {
                const result = builtins.str.strStaticSmallWordEq(
                    valueToRocStr(args[0]),
                    args[1].read(u64),
                    args[2].read(u64),
                    args[3].read(u64),
                );
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, if (result) 1 else 0);
                break :blk val;
            },
            .str_static_small_word_caseless_eq => blk: {
                const result = builtins.str.strStaticSmallWordCaselessEq(
                    valueToRocStr(args[0]),
                    args[1].read(u64),
                    args[2].read(u64),
                    args[3].read(u64),
                );
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, if (result) 1 else 0);
                break :blk val;
            },
            .str_concat, .str_append => switch (ll.alloc_storage) {
                .heap => self.callBuiltinStr2Mode(builtins.str.strConcatC, valueToRocStr(args[0]), valueToRocStr(args[1]), updateModeForArg0(ll.unique_args), ll.ret_layout),
                .scoped_arena => blk: {
                    const a = valueToRocStr(args[0]);
                    const b = valueToRocStr(args[1]);
                    const a_slice = a.asSlice();
                    const b_slice = b.asSlice();
                    const total_len = std.math.add(usize, a_slice.len, b_slice.len) catch return self.triggerCrash("Str concat length overflowed address space");
                    const is_in_place = (ll.unique_args & 1) != 0;
                    if (is_in_place and !a.isSmallStr() and !a.isSeamlessSlice() and a.bytes != null and a.getCapacity() >= total_len) {
                        if (b_slice.len > 0) @memcpy(a.bytes.?[a_slice.len..total_len], b_slice);
                        break :blk self.rocStrToValue(.{
                            .bytes = a.bytes,
                            .capacity_or_alloc_ptr = a.capacity_or_alloc_ptr,
                            .length = total_len,
                        }, ll.ret_layout);
                    }
                    if (total_len < @sizeOf(RocStr)) {
                        var small_bytes: [@sizeOf(RocStr)]u8 = @splat(0);
                        if (a_slice.len > 0) @memcpy(small_bytes[0..a_slice.len], a_slice);
                        if (b_slice.len > 0) @memcpy(small_bytes[a_slice.len..total_len], b_slice);
                        small_bytes[@sizeOf(RocStr) - 1] = RocStr.smallStrFlagByte(total_len);
                        var out_str: RocStr = undefined;
                        @memcpy(std.mem.asBytes(&out_str), &small_bytes);
                        break :blk self.rocStrToValue(out_str, ll.ret_layout);
                    }
                    const max_str_capacity: usize = std.math.maxInt(usize) >> 1;
                    const growth_base: usize = if (is_in_place and !a.isSmallStr() and !a.isSeamlessSlice()) a.getCapacity() else a_slice.len;
                    const new_cap: usize = if (ll.op == .str_append and b_slice.len > 0) @max(total_len, builtins.utils.geometricGrowth(growth_base, 1)) else total_len;
                    if (new_cap > max_str_capacity) return self.triggerCrash("Str capacity overflowed capacity word");
                    const new_bytes = try self.allocFromScopedArena(ll.arena, new_cap, @sizeOf(usize));
                    if (a_slice.len > 0) @memcpy(new_bytes[0..a_slice.len], a_slice);
                    if (b_slice.len > 0) @memcpy(new_bytes[a_slice.len..total_len], b_slice);
                    break :blk self.rocStrToValue(.{
                        .bytes = new_bytes,
                        .capacity_or_alloc_ptr = RocStr.encodeCapacity(new_cap),
                        .length = total_len,
                    }, ll.ret_layout);
                },
                .stack_frame => unreachable, // arena_lower never assigns .stack_frame to str_concat/str_append
            },
            .str_contains => blk: {
                const result = builtins.str.strContains(valueToRocStr(args[0]), valueToRocStr(args[1]));
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, if (result) 1 else 0);
                break :blk val;
            },
            .str_starts_with => blk: {
                const result = builtins.str.startsWith(valueToRocStr(args[0]), valueToRocStr(args[1]));
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, if (result) 1 else 0);
                break :blk val;
            },
            .str_ends_with => blk: {
                const result = builtins.str.endsWith(valueToRocStr(args[0]), valueToRocStr(args[1]));
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, if (result) 1 else 0);
                break :blk val;
            },
            .str_trim => blk: {
                const input = valueToRocStr(args[0]);
                const result = builtins.str.strTrim(input, updateModeForArg0(ll.unique_args), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_trim_start => self.callBuiltinStr1(builtins.str.strTrimStart, valueToRocStr(args[0]), updateModeForArg0(ll.unique_args), ll.ret_layout),
            .str_trim_end => self.callBuiltinStr1(builtins.str.strTrimEnd, valueToRocStr(args[0]), updateModeForArg0(ll.unique_args), ll.ret_layout),
            .str_with_ascii_lowercased => self.callBuiltinStr1(builtins.str.strWithAsciiLowercased, valueToRocStr(args[0]), updateModeForArg0(ll.unique_args), ll.ret_layout),
            .str_with_ascii_uppercased => self.callBuiltinStr1(builtins.str.strWithAsciiUppercased, valueToRocStr(args[0]), updateModeForArg0(ll.unique_args), ll.ret_layout),
            .str_caseless_ascii_equals => blk: {
                const result = builtins.str.strCaselessAsciiEquals(valueToRocStr(args[0]), valueToRocStr(args[1]));
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, if (result) 1 else 0);
                break :blk val;
            },
            .str_repeat => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.repeatC(valueToRocStr(args[0]), args[1].read(u64), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_drop_prefix => self.callBuiltinStr2(builtins.str.strDropPrefix, valueToRocStr(args[0]), valueToRocStr(args[1]), ll.ret_layout),
            .str_drop_suffix => self.callBuiltinStr2(builtins.str.strDropSuffix, valueToRocStr(args[0]), valueToRocStr(args[1]), ll.ret_layout),
            .str_split_first => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.splitFirst(valueToRocStr(args[0]), valueToRocStr(args[1]), &self.roc_ops);

                const layout_val = self.layout_store.getLayout(ll.ret_layout);
                if (layout_val.tag != .struct_) {
                    return self.runtimeError("str_split_first expected a record return layout");
                }
                const record_idx = layout_val.getStruct().idx;
                const fields = self.layout_store.struct_fields.sliceRange(self.layout_store.getStructData(record_idx).getFields());
                if (fields.len != 3 or
                    self.layout_store.getStructFieldLayoutByOriginalIndex(record_idx, 0) != .str or
                    self.layout_store.getStructFieldLayoutByOriginalIndex(record_idx, 1) != .str or
                    self.layout_store.getStructFieldLayoutByOriginalIndex(record_idx, 2) != .bool)
                {
                    return self.runtimeError("str_split_first expected fields after Str, before Str, found Bool");
                }

                const val = try self.alloc(ll.ret_layout);
                @memcpy(val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 0)).ptr[0..@sizeOf(RocStr)], std.mem.asBytes(&result.after));
                @memcpy(val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 1)).ptr[0..@sizeOf(RocStr)], std.mem.asBytes(&result.before));
                val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 2)).write(u8, if (result.found) 1 else 0);
                break :blk val;
            },
            .str_split_last => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.splitLast(valueToRocStr(args[0]), valueToRocStr(args[1]), &self.roc_ops);

                const layout_val = self.layout_store.getLayout(ll.ret_layout);
                if (layout_val.tag != .struct_) {
                    return self.runtimeError("str_split_last expected a record return layout");
                }
                const record_idx = layout_val.getStruct().idx;
                const fields = self.layout_store.struct_fields.sliceRange(self.layout_store.getStructData(record_idx).getFields());
                if (fields.len != 3 or
                    self.layout_store.getStructFieldLayoutByOriginalIndex(record_idx, 0) != .str or
                    self.layout_store.getStructFieldLayoutByOriginalIndex(record_idx, 1) != .str or
                    self.layout_store.getStructFieldLayoutByOriginalIndex(record_idx, 2) != .bool)
                {
                    return self.runtimeError("str_split_last expected fields after Str, before Str, found Bool");
                }

                const val = try self.alloc(ll.ret_layout);
                @memcpy(val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 0)).ptr[0..@sizeOf(RocStr)], std.mem.asBytes(&result.after));
                @memcpy(val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 1)).ptr[0..@sizeOf(RocStr)], std.mem.asBytes(&result.before));
                val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 2)).write(u8, if (result.found) 1 else 0);
                break :blk val;
            },
            .str_drop_prefix_caseless_ascii => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.strDropPrefixCaselessAscii(valueToRocStr(args[0]), valueToRocStr(args[1]), &self.roc_ops);

                const layout_val = self.layout_store.getLayout(ll.ret_layout);
                if (layout_val.tag != .struct_) {
                    return self.runtimeError("str_drop_prefix_caseless_ascii expected a record return layout");
                }
                const record_idx = layout_val.getStruct().idx;
                const fields = self.layout_store.struct_fields.sliceRange(self.layout_store.getStructData(record_idx).getFields());
                if (fields.len != 2 or
                    self.layout_store.getStructFieldLayoutByOriginalIndex(record_idx, 0) != .str or
                    self.layout_store.getStructFieldLayoutByOriginalIndex(record_idx, 1) != .bool)
                {
                    return self.runtimeError("str_drop_prefix_caseless_ascii expected fields after Str, found Bool");
                }

                const val = try self.alloc(ll.ret_layout);
                @memcpy(val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 0)).ptr[0..@sizeOf(RocStr)], std.mem.asBytes(&result.after));
                val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 1)).write(u8, if (result.found) 1 else 0);
                break :blk val;
            },
            .str_count_utf8_bytes => blk: {
                const result = builtins.str.countUtf8Bytes(valueToRocStr(args[0]));
                const val = try self.alloc(ll.ret_layout);
                val.write(u64, result);
                break :blk val;
            },
            .str_get_utf8_byte_unsafe => blk: {
                const result = builtins.str.getUnsafeC(valueToRocStr(args[0]), args[1].read(u64));
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, result);
                break :blk val;
            },
            .str_substring_unsafe => blk: {
                const result = builtins.str.substringUnsafeC(
                    valueToRocStr(args[0]),
                    args[1].read(u64),
                    args[2].read(u64),
                    &self.roc_ops,
                );
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_to_utf8 => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.strToUtf8C(valueToRocStr(args[0]), &self.roc_ops);
                break :blk self.rocListToValue(result, ll.ret_layout);
            },
            .str_from_utf8 => blk: {
                // str_from_utf8(list) -> Try(Str, { index : U64, problem : Utf8Problem })
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.fromUtf8C(self.valueToRocListForLayout(args[0], arg_layout), UpdateMode.Immutable, &self.roc_ops);

                const ret_layout_val = self.layout_store.getLayout(ll.ret_layout);
                if (ret_layout_val.tag != .tag_union) {
                    return self.invariantFailedError("str_from_utf8 expected a Try return layout", .{});
                }
                const tu_data = self.layout_store.getTagUnionData(ret_layout_val.getTagUnion().idx);
                // `Try`'s `Err` is discriminant 0 and `Ok` is 1; `Err`'s payload is the error record.
                const err_payload = self.layout_store.getTagUnionVariants(tu_data).get(0).payload_layout;
                const err_layout = self.layout_store.getLayout(self.layoutRuntime().unwrapSingleFieldPayloadLayout(err_payload) orelse err_payload);
                if (err_layout.tag != .struct_) {
                    return self.invariantFailedError("str_from_utf8's error was not a record", .{});
                }
                const rec_idx = err_layout.getStruct().idx;

                const val = try self.alloc(ll.ret_layout);
                @memset(val.ptr[0..tu_data.size.get(self.layout_store.targetUsize())], 0);
                if (result.is_ok) {
                    @memcpy(val.ptr[0..@sizeOf(RocStr)], std.mem.asBytes(&result.string));
                    self.helper.writeTagDiscriminant(val, ll.ret_layout, 1);
                } else {
                    val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(rec_idx, 0)).write(u64, result.byte_index);
                    val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(rec_idx, 1)).write(u8, @backingInt(result.problem_code));
                    self.helper.writeTagDiscriminant(val, ll.ret_layout, 0);
                }
                break :blk val;
            },
            .str_from_utf8_validated => blk: {
                const result = builtins.str.fromUtf8Validated(self.valueToRocListForLayout(args[0], arg_layout), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_from_utf16_le_short => blk: {
                const result = builtins.str.fromUtf16LeShort(self.valueToRocListForLayout(args[0], arg_layout), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_from_utf16_be_short => blk: {
                const result = builtins.str.fromUtf16BeShort(self.valueToRocListForLayout(args[0], arg_layout), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_from_utf32_le_short => blk: {
                const result = builtins.str.fromUtf32LeShort(self.valueToRocListForLayout(args[0], arg_layout), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_from_utf32_be_short => blk: {
                const result = builtins.str.fromUtf32BeShort(self.valueToRocListForLayout(args[0], arg_layout), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_from_utf8_lossy => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.fromUtf8Lossy(self.valueToRocListForLayout(args[0], arg_layout), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_split_on => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.strSplitOn(valueToRocStr(args[0]), valueToRocStr(args[1]), &self.roc_ops);
                break :blk self.rocListToValue(result, ll.ret_layout);
            },
            .str_join_with => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.strJoinWithC(self.valueToRocListForLayout(args[0], arg_layout), valueToRocStr(args[1]), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_from_parts => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const parts = try self.allocator.alloc(RocStr, args.len);
                defer self.allocator.free(parts);
                for (args, parts) |arg, *part| part.* = valueToRocStr(arg);
                const result = builtins.str.strFromParts(parts, &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },
            .str_with_capacity => blk: {
                const cap = args[0].read(u64);
                switch (ll.alloc_storage) {
                    .heap => {
                        var crash_boundary = self.enterCrashBoundary();
                        defer crash_boundary.deinit();
                        if (crash_boundary.set() != 0) return self.crashError();
                        const result = builtins.str.withCapacityC(cap, &self.roc_ops);
                        break :blk self.rocStrToValue(result, ll.ret_layout);
                    },
                    .scoped_arena => {
                        if (cap < @sizeOf(RocStr)) {
                            break :blk self.rocStrToValue(RocStr.empty(), ll.ret_layout);
                        }
                        const cap_usize = std.math.cast(usize, cap) orelse return self.triggerCrash("Str capacity overflowed address space");
                        const max_str_capacity: usize = std.math.maxInt(usize) >> 1;
                        if (cap_usize > max_str_capacity) return self.triggerCrash("Str capacity overflowed capacity word");
                        const bytes = try self.allocFromScopedArena(ll.arena, cap_usize, @sizeOf(usize));
                        break :blk self.rocStrToValue(.{
                            .bytes = bytes,
                            .capacity_or_alloc_ptr = RocStr.encodeCapacity(cap_usize),
                            .length = 0,
                        }, ll.ret_layout);
                    },
                    .stack_frame => unreachable, // arena_lower never assigns .stack_frame to str_with_capacity
                }
            },
            .str_reserve => blk: {
                switch (ll.alloc_storage) {
                    .heap => {
                        var crash_boundary = self.enterCrashBoundary();
                        defer crash_boundary.deinit();
                        if (crash_boundary.set() != 0) return self.crashError();
                        const result = builtins.str.reserveC(valueToRocStr(args[0]), args[1].read(u64), updateModeForArg0(ll.unique_args), &self.roc_ops);
                        break :blk self.rocStrToValue(result, ll.ret_layout);
                    },
                    .scoped_arena => {
                        const s = valueToRocStr(args[0]);
                        const spare = args[1].read(u64);
                        const s_slice = s.asSlice();
                        const spare_usize = std.math.cast(usize, spare) orelse return self.triggerCrash("Str capacity overflowed address space");
                        const needed = std.math.add(usize, s_slice.len, spare_usize) catch return self.triggerCrash("Str capacity overflowed address space");
                        if ((ll.unique_args & 1) != 0 and !s.isSmallStr() and !s.isSeamlessSlice() and s.bytes != null and s.getCapacity() >= needed) {
                            break :blk self.rocStrToValue(s, ll.ret_layout);
                        }
                        if (needed < @sizeOf(RocStr)) {
                            var small_bytes: [@sizeOf(RocStr)]u8 = @splat(0);
                            if (s_slice.len > 0) @memcpy(small_bytes[0..s_slice.len], s_slice);
                            small_bytes[@sizeOf(RocStr) - 1] = RocStr.smallStrFlagByte(s_slice.len);
                            var out_str: RocStr = undefined;
                            @memcpy(std.mem.asBytes(&out_str), &small_bytes);
                            break :blk self.rocStrToValue(out_str, ll.ret_layout);
                        }
                        const max_str_capacity: usize = std.math.maxInt(usize) >> 1;
                        if (needed > max_str_capacity) return self.triggerCrash("Str capacity overflowed capacity word");
                        const new_bytes = try self.allocFromScopedArena(ll.arena, needed, @sizeOf(usize));
                        if (s_slice.len > 0) @memcpy(new_bytes[0..s_slice.len], s_slice);
                        break :blk self.rocStrToValue(.{
                            .bytes = new_bytes,
                            .capacity_or_alloc_ptr = RocStr.encodeCapacity(needed),
                            .length = s_slice.len,
                        }, ll.ret_layout);
                    },
                    .stack_frame => unreachable, // arena_lower never assigns .stack_frame to str_reserve
                }
            },
            .str_release_excess_capacity => self.callBuiltinStr1(builtins.str.strReleaseExcessCapacity, valueToRocStr(args[0]), updateModeForArg0(ll.unique_args), ll.ret_layout),
            .str_inspect => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = builtins.str.strEscapeAndQuote(valueToRocStr(args[0]), &self.roc_ops);
                break :blk self.rocStrToValue(result, ll.ret_layout);
            },

            // ── Numeric to_str ops ──
            .i64_to_str => blk: {
                trace.log("i64_to_str: arg={d} ret_layout={any}", .{ args[0].read(i64), ll.ret_layout });
                break :blk self.numberToString(comptime numeric_conversion.getStringConversionSpec(.i64_to_str).?, args[0], ll.ret_layout);
            },
            inline .u8_to_str,
            .i8_to_str,
            .u16_to_str,
            .i16_to_str,
            .u32_to_str,
            .i32_to_str,
            .u64_to_str,
            .u128_to_str,
            .i128_to_str,
            .dec_to_str,
            .f32_to_str,
            .f64_to_str,
            => |op| self.numberToString(comptime numeric_conversion.getStringConversionSpec(op).?, args[0], ll.ret_layout),
            .f32_to_bits => blk: {
                const val = try self.alloc(ll.ret_layout);
                val.write(u32, builtins.float_bits.normalizeF32NanBits(@bitCast(args[0].read(f32))));
                break :blk val;
            },
            .f32_from_bits => blk: {
                const val = try self.alloc(ll.ret_layout);
                val.write(f32, @bitCast(args[0].read(u32)));
                break :blk val;
            },
            .f64_to_bits => blk: {
                const val = try self.alloc(ll.ret_layout);
                val.write(u64, builtins.float_bits.normalizeF64NanBits(@bitCast(args[0].read(f64))));
                break :blk val;
            },
            .f64_from_bits => blk: {
                const val = try self.alloc(ll.ret_layout);
                val.write(f64, @bitCast(args[0].read(u64)));
                break :blk val;
            },
            .dec_from_attos, .dec_to_attos => blk: {
                const val = try self.alloc(ll.ret_layout);
                val.write(i128, args[0].read(i128));
                break :blk val;
            },

            // ── List ops ──
            // A hint only: nothing to do, and nothing to return.
            .list_prefetch => Value.zst,
            .list_len => blk: {
                const rl = self.listValue(list_elems, args[0]);
                const val = try self.alloc(ll.ret_layout);
                val.write(u64, @intCast(rl.len()));
                break :blk val;
            },
            .list_capacity => blk: {
                const rl = self.listValue(list_elems, args[0]);
                const val = try self.alloc(ll.ret_layout);
                val.write(u64, @intCast(rl.getCapacity()));
                break :blk val;
            },
            .list_slack_unique => blk: {
                const rl = self.listValue(list_elems, args[0]);
                const val = try self.alloc(ll.ret_layout);
                val.write(u64, builtins.list.listSlackUnique(rl, &self.roc_ops));
                break :blk val;
            },
            .list_owned_unique => blk: {
                const rl = self.listValue(list_elems, args[0]);
                const val = try self.alloc(ll.ret_layout);
                val.write(u64, builtins.list.listOwnedUnique(rl, &self.roc_ops));
                break :blk val;
            },
            .list_get_unsafe => blk: {
                const rl = self.listValue(list_elems, args[0]);
                const idx = args[1].read(u64);
                const info = self.listElemInfo(list_elems);
                if (info.width == 0 or rl.bytes == null) break :blk try self.listElemResult(ll, info);
                const elem_ptr = rl.bytes.? + @as(usize, @intCast(idx)) * info.width;
                const val = try self.listElemResult(ll, info);
                @memcpy(val.ptr[0..info.width], elem_ptr[0..info.width]);
                break :blk val;
            },
            .list_append_unsafe => blk: {
                const info = self.listElemInfo(list_elems);
                const list_val = self.listValue(list_elems, args[0]);
                if (info.width == 0) {
                    break :blk self.listResult(ll, list_val.zeroSizedKeeping(list_val.len() + 1));
                }
                const result = builtins.list.listAppendUnsafe(
                    list_val,
                    @ptrCast(args[1].ptr),
                    info.width,
                    &builtins.list.copy_fallback,
                );
                break :blk self.listResult(ll, result);
            },
            .list_concat => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const list_a = self.listValue(list_elems, args[0]);
                const list_b = self.listValue(list_elems, args[1]);
                if (info.width == 0) {
                    const total_len = list_a.len() + list_b.len();
                    break :blk self.listResult(ll, list_a.zeroSizedKeeping(total_len));
                }
                switch (ll.alloc_storage) {
                    .heap => {},
                    .scoped_arena => {
                        const total_len = std.math.add(usize, list_a.length, list_b.length) catch return self.triggerCrash("List concat length overflowed address space");
                        if (total_len > RocList.max_zero_sized_capacity) return self.triggerCrash("List concat length overflowed capacity word");
                        const a_unique = (ll.unique_args & 1) != 0;
                        const b_unique = (ll.unique_args & 2) != 0;
                        const a_byte_len = list_a.length * info.width;
                        const b_byte_len = list_b.length * info.width;
                        if (a_unique and !list_a.isSeamlessSlice() and list_a.bytes != null and list_a.getCapacity() >= total_len) {
                            if (b_byte_len > 0) @memcpy(list_a.bytes.?[a_byte_len .. a_byte_len + b_byte_len], list_b.bytes.?[0..b_byte_len]);
                            break :blk self.listResult(ll, .{
                                .bytes = list_a.bytes,
                                .length = total_len,
                                .capacity_or_alloc_ptr = list_a.capacity_or_alloc_ptr,
                            });
                        }
                        if (list_a.length == 0 and b_unique and !list_b.isSeamlessSlice() and list_b.bytes != null) {
                            break :blk self.listResult(ll, list_b);
                        }
                        if (total_len == 0) break :blk self.listResult(ll, RocList.empty());
                        const total_bytes = std.math.mul(usize, total_len, info.width) catch return self.triggerCrash("List concat allocation size overflowed address space");
                        const new_bytes = try self.allocFromScopedArena(ll.arena, total_bytes, @max(@as(usize, info.alignment), @alignOf(usize)));
                        if (a_byte_len > 0) @memcpy(new_bytes[0..a_byte_len], list_a.bytes.?[0..a_byte_len]);
                        if (b_byte_len > 0) @memcpy(new_bytes[a_byte_len .. a_byte_len + b_byte_len], list_b.bytes.?[0..b_byte_len]);
                        break :blk self.listResult(ll, .{
                            .bytes = new_bytes,
                            .length = total_len,
                            .capacity_or_alloc_ptr = RocList.encodeCapacity(total_len),
                        });
                    },
                    .stack_frame => unreachable, // arena_lower never assigns .stack_frame to list_concat
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                const sj = crash_boundary.set();
                if (sj != 0) {
                    return self.crashError();
                }
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listConcat(
                    list_a,
                    list_b,
                    info.alignment,
                    info.width,
                    elems_rc,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    updateModeForArg0(ll.unique_args),
                    updateModeForArg1(ll.unique_args),
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_append_range_within => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const list_val = self.listValue(list_elems, args[0]);
                const count = args[2].read(u64);
                if (info.width == 0) {
                    break :blk self.listResult(ll, list_val.zeroSizedKeeping(list_val.len() + @as(usize, @intCast(count))));
                }
                if (count == 0) {
                    break :blk self.listResult(ll, list_val);
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listAppendRangeWithin(
                    list_val,
                    args[1].read(u64),
                    count,
                    info.alignment,
                    info.width,
                    elems_rc,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    updateModeForArg0(ll.unique_args),
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_copy_range_within => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const list_val = self.listValue(list_elems, args[0]);
                const count = args[3].read(u64);
                if (info.width == 0 or count == 0) {
                    break :blk self.listResult(ll, list_val);
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listCopyRangeWithin(
                    list_val,
                    args[1].read(u64),
                    args[2].read(u64),
                    count,
                    info.alignment,
                    info.width,
                    elems_rc,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_append_range_within_unsafe => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const list_val = self.listValue(list_elems, args[0]);
                const count = args[2].read(u64);
                if (info.width == 0) {
                    break :blk self.listResult(ll, list_val.zeroSizedKeeping(list_val.len() + @as(usize, @intCast(count))));
                }
                if (count == 0) {
                    break :blk self.listResult(ll, list_val);
                }
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listAppendRangeWithinUnsafe(
                    list_val,
                    args[1].read(u64),
                    count,
                    info.width,
                    elems_rc,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_append_le_bytes, .list_append_le_bytes_unsafe => blk: {
                const list_val = self.listValue(list_elems, args[0]);
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                // The unchecked variant's list is already proven unique with
                // the spare word, so the builtin runs in place.
                const result = builtins.list.listAppendLeBytes(
                    list_val,
                    args[1].read(u64),
                    args[2].read(u64),
                    1,
                    if (ll.op == .list_append_le_bytes_unsafe) .InPlace else updateModeForArg0(ll.unique_args),
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_append_sublist => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const list_val = self.listValue(list_elems, args[0]);
                const src_val = self.listValue(list_elems, args[1]);
                const count = args[3].read(u64);
                if (info.width == 0) {
                    break :blk self.listResult(ll, list_val.zeroSizedKeeping(list_val.len() + @as(usize, @intCast(count))));
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listAppendSublist(
                    list_val,
                    src_val,
                    args[2].read(u64),
                    count,
                    info.alignment,
                    info.width,
                    elems_rc,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    updateModeForArg0(ll.unique_args),
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_prepend => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const list_val = self.listValue(list_elems, args[0]);
                if (info.width == 0) {
                    break :blk self.listResult(ll, list_val.zeroSizedKeeping(list_val.len() + 1));
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listPrepend(
                    list_val,
                    info.alignment,
                    @ptrCast(args[1].ptr),
                    info.width,
                    elems_rc,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    updateModeForArg0(ll.unique_args),
                    &builtins.list.copy_fallback,
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_swap => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const list_val = self.listValue(list_elems, args[0]);
                if (info.width == 0) {
                    // ZST elements: swap is a no-op on observable contents; length unchanged.
                    break :blk self.listResult(ll, list_val.zeroSizedKeeping(list_val.len()));
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listSwap(
                    list_val,
                    info.alignment,
                    info.width,
                    args[1].read(u64),
                    args[2].read(u64),
                    elems_rc,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    updateModeForArg0(ll.unique_args),
                    &builtins.list.copy_fallback,
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_map_prepare_reuse => args[0],
            .list_map_can_reuse => blk: {
                const val = try self.alloc(ll.ret_layout);
                if (!ll.interchangeable.get(self.layout_store.targetUsize())) {
                    // The in-place branch is statically dead on this width.
                    val.write(u8, 0);
                    break :blk val;
                }
                const rl = self.listValue(list_elems, args[0]);
                val.write(u8, if (builtins.list.listMapCanReuse(rl, &self.roc_ops)) 1 else 0);
                break :blk val;
            },
            .list_item_size_at_most => blk: {
                const fits = self.listElemInfo(list_elems).width <= args[1].read(u64);
                const val = try self.alloc(ll.ret_layout);
                val.write(u8, @as(u8, @intFromBool(fits)));
                break :blk val;
            },
            .list_map_cast_unsafe => blk: {
                const rl = self.listValue(list_elems, args[0]);
                break :blk self.listResult(ll, rl);
            },
            .list_map_extract_unsafe, .list_move_out_unsafe => blk: {
                // Same data movement as list_get_unsafe; ownership of the
                // element transfers out of the buffer, which is RC metadata
                // rather than runtime behavior.
                const rl = self.listValue(list_elems, args[0]);
                const idx = args[1].read(u64);
                const info = self.listElemInfo(list_elems);
                if (info.width == 0) break :blk try self.listElemResult(ll, info);
                const elem_ptr = rl.bytes.? + @as(usize, @intCast(idx)) * info.width;
                const val = try self.listElemResult(ll, info);
                @memcpy(val.ptr[0..info.width], elem_ptr[0..info.width]);
                break :blk val;
            },
            .list_map_write_unsafe => blk: {
                const rl = self.listValue(list_elems, args[0]);
                const idx = args[1].read(u64);
                const info = self.listElemInfo(list_elems);
                if (info.width == 0) break :blk self.listResult(ll, rl);
                const elem_ptr = rl.bytes.? + @as(usize, @intCast(idx)) * info.width;
                @memcpy(elem_ptr[0..info.width], args[2].ptr[0..info.width]);
                break :blk self.listResult(ll, rl);
            },
            .list_sublist, .list_sublist_borrowed => blk: {
                if (args.len != 2 or ll.arg_layouts.len != 2) {
                    return self.runtimeError("list_sublist expected 2 arguments");
                }

                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const record_layout = ll.arg_layouts[1];
                const record_layout_val = self.layout_store.getLayout(record_layout);
                if (record_layout_val.tag != .struct_) {
                    return self.runtimeError("list_sublist expected a { start, len } record");
                }

                const record_idx = record_layout_val.getStruct().idx;
                const len_field_off = self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 0);
                const start_field_off = self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 1);
                const start = args[1].offset(start_field_off).read(u64);
                const len = args[1].offset(len_field_off).read(u64);
                const source_list = self.listValue(list_elems, args[0]);
                if (info.width == 0) {
                    const result_len = zstSublistLen(source_list.len(), start, len);
                    break :blk self.listResult(ll, canonicalZstList(result_len));
                }

                if (ll.op == .list_sublist_borrowed) {
                    const result = builtins.list.listSublistBorrowed(source_list, info.width, start, len, elems_rc, &self.roc_ops);
                    break :blk self.listResult(ll, result);
                }

                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listSublist(
                    source_list,
                    info.alignment,
                    info.width,
                    elems_rc,
                    start,
                    len,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    updateModeForArg0(ll.unique_args),
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_drop_at => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const source_list = self.listValue(list_elems, args[0]);
                if (info.width == 0) {
                    const len = source_list.len();
                    const drop_index = args[1].read(u64);
                    const result_len = if (drop_index >= @as(u64, @intCast(len))) len else len -| 1;
                    break :blk self.listResult(ll, source_list.zeroSizedKeeping(result_len));
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listDropAt(
                    source_list,
                    info.alignment,
                    info.width,
                    elems_rc,
                    args[1].read(u64),
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    updateModeForArg0(ll.unique_args),
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_replace_unsafe => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);

                // The result is the record { list : List(a), value : a }.
                const shape = try self.listReplaceResultShape(ll);
                const list_field_off = shape.list_offset;
                const value_field_off = shape.value_offset;
                const val = shape.value;

                if (info.width == 0) {
                    // ZST element: list is unchanged, value field is zero-sized so we don't write to it.
                    const source_list = self.listValue(list_elems, args[0]);
                    const unchanged = source_list.zeroSizedKeeping(source_list.len());
                    @memcpy(val.offset(list_field_off).ptr[0..@sizeOf(RocList)], std.mem.asBytes(&unchanged));
                    break :blk val;
                }

                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);

                // listReplace writes the displaced (old) element into the out_element slot.
                // Aim that slot directly at the value field of the result record.
                const value_dest_ptr: [*]u8 = @ptrCast(val.offset(value_field_off).ptr);

                const result_list = if (updateModeForArg0(ll.unique_args) == .InPlace)
                    builtins.list.listReplaceInPlace(
                        self.listValue(list_elems, args[0]),
                        args[1].read(u64),
                        @ptrCast(args[2].ptr),
                        info.width,
                        value_dest_ptr,
                        &builtins.list.copy_fallback,
                    )
                else
                    builtins.list.listReplace(
                        self.listValue(list_elems, args[0]),
                        info.alignment,
                        args[1].read(u64),
                        @ptrCast(args[2].ptr),
                        info.width,
                        elems_rc,
                        if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                        if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                        if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                        if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                        value_dest_ptr,
                        &builtins.list.copy_fallback,
                        &self.roc_ops,
                    );

                // Write the resulting list into the list field of the record.
                @memcpy(val.offset(list_field_off).ptr[0..@sizeOf(RocList)], std.mem.asBytes(&result_list));

                break :blk val;
            },
            .list_set, .list_set_in_place_unsafe => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                if (info.width == 0) {
                    const source_list = self.listValue(list_elems, args[0]);
                    break :blk self.listResult(ll, source_list.zeroSizedKeeping(source_list.len()));
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                // listReplace moves the old element into a scratch slot. list_set does not
                // return that ownership unit, so release it after the replacement.
                const old_elem = try self.allocAlignedBytes(info.width, layout_mod.RocAlignment.fromByteUnits(@intCast(info.alignment)));
                const result = if (ll.op == .list_set_in_place_unsafe or updateModeForArg0(ll.unique_args) == .InPlace)
                    builtins.list.listReplaceInPlace(
                        self.listValue(list_elems, args[0]),
                        args[1].read(u64),
                        @ptrCast(args[2].ptr),
                        info.width,
                        @ptrCast(old_elem.ptr),
                        &builtins.list.copy_fallback,
                    )
                else
                    builtins.list.listReplace(
                        self.listValue(list_elems, args[0]),
                        info.alignment,
                        args[1].read(u64),
                        @ptrCast(args[2].ptr),
                        info.width,
                        elems_rc,
                        if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                        if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                        if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                        if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                        @ptrCast(old_elem.ptr),
                        &builtins.list.copy_fallback,
                        &self.roc_ops,
                    );
                if (elems_rc) {
                    listElementDecref(@ptrCast(&elem_rc_ctx), @ptrCast(old_elem.ptr));
                }
                break :blk self.listResult(ll, result);
            },
            .list_with_capacity => blk: {
                const result_elems = listElemSource(ll, ll.ret_layout);
                const info = self.listElemInfo(result_elems);
                const cap = args[0].read(u64);
                if (info.width == 0) {
                    break :blk self.listResult(ll, RocList.zeroSized(0, cap));
                }
                switch (ll.alloc_storage) {
                    .heap => {
                        const elems_rc = self.builtinListElemRc(result_elems);
                        var crash_boundary = self.enterCrashBoundary();
                        defer crash_boundary.deinit();
                        if (crash_boundary.set() != 0) return self.crashError();
                        const result = builtins.list.listWithCapacity(
                            cap,
                            info.alignment,
                            info.width,
                            elems_rc,
                            null,
                            &builtins.utils.rcNone,
                            &self.roc_ops,
                        );
                        break :blk self.listResult(ll, result);
                    },
                    .scoped_arena => {
                        if (cap == 0) {
                            break :blk self.listResult(ll, RocList.empty());
                        }
                        const cap_usize = std.math.cast(usize, cap) orelse return self.triggerCrash("List capacity overflowed address space");
                        if (cap_usize > RocList.max_zero_sized_capacity) return self.triggerCrash("List capacity overflowed capacity word");
                        const total_bytes = std.math.mul(usize, cap_usize, info.width) catch return self.triggerCrash("List allocation size overflowed address space");
                        const bytes = try self.allocFromScopedArena(ll.arena, total_bytes, @max(@as(usize, info.alignment), @alignOf(usize)));
                        break :blk self.listResult(ll, .{
                            .bytes = bytes,
                            .length = 0,
                            .capacity_or_alloc_ptr = RocList.encodeCapacity(cap_usize),
                        });
                    },
                    .stack_frame => unreachable, // arena_lower never assigns .stack_frame to list_with_capacity
                }
            },
            .list_reserve => try self.evalListReserve(ll, list_elems, builtins.list.listReserve),
            .list_reserve_for_append => try self.evalListReserve(ll, list_elems, builtins.list.listReserveForAppend),
            .list_clear => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const source_list = self.listValue(list_elems, args[0]);
                if (info.width == 0) {
                    break :blk self.listResult(ll, source_list.zeroSizedKeeping(0));
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listClear(
                    source_list,
                    info.alignment,
                    info.width,
                    elems_rc,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    updateModeForArg0(ll.unique_args),
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_release_excess_capacity => blk: {
                const info = self.listElemInfo(list_elems);
                const elems_rc = self.builtinListElemRc(list_elems);
                const list_val = self.listValue(list_elems, args[0]);
                if (info.width == 0) {
                    break :blk self.listResult(ll, canonicalZstList(list_val.len()));
                }
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                var elem_rc_ctx = self.listElementRcContext(list_elems);
                const result = builtins.list.listReleaseExcessCapacity(
                    list_val,
                    info.alignment,
                    info.width,
                    elems_rc,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
                    if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
                    if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
                    updateModeForArg0(ll.unique_args),
                    &self.roc_ops,
                );
                break :blk self.listResult(ll, result);
            },
            .list_reverse => self.evalListReverse(ll, list_elems, args[0], updateModeForArg0(ll.unique_args)),

            // ── Arithmetic ──
            .num_int_add_wrap,
            .num_int_add_crash_on_overflow,
            .num_int_add_overflows,
            .num_int_add_proven_cannot_overflow,
            .num_int_sub_wrap,
            .num_int_sub_crash_on_overflow,
            .num_int_sub_overflows,
            .num_int_sub_proven_cannot_overflow,
            .num_int_mul_wrap,
            .num_int_mul_crash_on_overflow,
            .num_int_mul_overflows,
            .num_int_mul_proven_cannot_overflow,
            => self.evalIntegerFamily(ll.op, args[0], args[1], ll.ret_layout, arg_layout),
            .num_float_add => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .add, null),
            .num_float_sub => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .sub, null),
            .num_float_mul, .dec_mul => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .mul, null),
            .dec_mul_saturated => blk: {
                const val = try self.alloc(ll.ret_layout);
                const a = RocDec{ .num = args[0].read(i128) };
                const b = RocDec{ .num = args[1].read(i128) };
                val.write(i128, a.mulSaturated(b).num);
                break :blk val;
            },
            .num_div_by => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .div, null),
            .num_div_by_checked => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .div, .num_div_by_checked),
            .num_div_trunc_by => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .div_trunc, null),
            .num_div_trunc_by_checked => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .div_trunc, .num_div_trunc_by_checked),
            .num_rem_by => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .rem, null),
            .num_rem_by_checked => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .rem, .num_rem_by_checked),
            .num_mod_by => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .mod, null),
            .num_mod_by_checked => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .mod, .num_mod_by_checked),
            .num_negate => self.numUnaryOp(args[0], ll.ret_layout, arg_layout, .negate, null),
            .num_negate_checked => self.numUnaryOp(args[0], ll.ret_layout, arg_layout, .negate, .num_negate_checked),
            .num_abs => self.numUnaryOp(args[0], ll.ret_layout, arg_layout, .abs, null),
            .num_abs_checked => self.numUnaryOp(args[0], ll.ret_layout, arg_layout, .abs, .num_abs_checked),
            .num_abs_diff => self.numBinOp(args[0], args[1], ll.ret_layout, arg_layout, .abs_diff, null),
            .num_pow => self.evalFracMath(.pow, args[0], args[1], ll.ret_layout, arg_layout),
            .num_atan2 => self.evalFracMath(.atan2, args[0], args[1], ll.ret_layout, arg_layout),
            .num_sqrt => self.evalFracMath(.sqrt, args[0], args[0], ll.ret_layout, arg_layout),
            .num_sin => self.evalFracMath(.sin, args[0], args[0], ll.ret_layout, arg_layout),
            .num_cos => self.evalFracMath(.cos, args[0], args[0], ll.ret_layout, arg_layout),
            .num_tan => self.evalFracMath(.tan, args[0], args[0], ll.ret_layout, arg_layout),
            .num_asin => self.evalFracMath(.asin, args[0], args[0], ll.ret_layout, arg_layout),
            .num_acos => self.evalFracMath(.acos, args[0], args[0], ll.ret_layout, arg_layout),
            .num_atan => self.evalFracMath(.atan, args[0], args[0], ll.ret_layout, arg_layout),
            .num_floor => self.evalFracMath(.floor, args[0], args[0], ll.ret_layout, arg_layout),
            .num_ceiling => self.evalFracMath(.ceiling, args[0], args[0], ll.ret_layout, arg_layout),

            // ── Bitwise shifts ──
            .num_shift_left_by => self.numShiftOp(args[0], args[1], ll.ret_layout, arg_layout, .shl),
            .num_shift_right_by => self.numShiftOp(args[0], args[1], ll.ret_layout, arg_layout, .shr),
            .num_shift_right_zf_by => self.numShiftOp(args[0], args[1], ll.ret_layout, arg_layout, .shr_zf),

            // ── Bitwise logical ──
            .num_bitwise_and => self.numBitwiseOp(args[0], args[1], ll.ret_layout, arg_layout, .@"and"),
            .num_bitwise_or => self.numBitwiseOp(args[0], args[1], ll.ret_layout, arg_layout, .@"or"),
            .num_bitwise_xor => self.numBitwiseOp(args[0], args[1], ll.ret_layout, arg_layout, .xor),
            .num_bitwise_not => self.numBitwiseOp(args[0], args[0], ll.ret_layout, arg_layout, .not),

            // ── Bit counting (result is always U8) ──
            .num_count_one_bits => self.numBitCountOp(args[0], ll.ret_layout, arg_layout, .count_ones),
            .num_count_leading_zero_bits => self.numBitCountOp(args[0], ll.ret_layout, arg_layout, .count_leading_zeros),
            .num_count_trailing_zero_bits => self.numBitCountOp(args[0], ll.ret_layout, arg_layout, .count_trailing_zeros),

            // ── Fixed-width integer SIMD ──
            .num_from_le_bytes_unchecked => self.evalNumFromLeBytes(ll),
            .simd_load_16_unchecked => self.evalSimdLoad(ll),
            .simd_store_16_unchecked => self.evalSimdStore(ll),
            .simd_store_16_in_place_unchecked => self.evalSimdStoreInPlace(ll),
            .simd_append_16 => self.evalSimdAppend(ll),
            .simd_splat,
            .simd_get_lane_unchecked,
            .simd_with_lane_unchecked,
            .simd_to_u128_bits,
            .simd_from_u128_bits,
            .simd_add_wrap,
            .simd_sub_wrap,
            .simd_add_sat,
            .simd_sub_sat,
            .simd_neg_wrap,
            .simd_abs_wrap,
            .simd_min,
            .simd_max,
            .simd_abs_diff,
            .simd_avg_rounded,
            .simd_mul_wrap,
            .simd_mul_high,
            .simd_mul_q15_sat,
            .simd_mul_wide_lo,
            .simd_mul_wide_hi,
            .simd_dot_pairs,
            .simd_dot_pairs_sat,
            .simd_sad,
            .simd_and,
            .simd_or,
            .simd_xor,
            .simd_not,
            .simd_bit_select,
            .simd_eq_lanes,
            .simd_gt_lanes,
            .simd_gte_lanes,
            .simd_bitmask,
            .simd_shl_wrap,
            .simd_shr_wrap,
            .simd_shr_zf_wrap,
            .simd_shr_rounded,
            .simd_interleave_lo,
            .simd_interleave_hi,
            .simd_even_lanes,
            .simd_odd_lanes,
            .simd_reverse_lanes,
            .simd_table_lookup,
            .simd_concat_shift_bytes,
            .simd_widen_lo,
            .simd_widen_hi,
            .simd_pairwise_add_widen,
            .simd_narrow_wrap,
            .simd_narrow_sat,
            .simd_sum_lanes,
            .simd_sum_lanes_wrap,
            .simd_clmul_lo,
            .simd_clmul_hi,
            .simd_fadd,
            .simd_fsub,
            .simd_fmul,
            .simd_fdiv,
            .simd_fneg,
            .simd_fabs,
            .simd_fsqrt,
            => self.evalSimd(ll),
            // ── Comparison ──
            .num_is_eq => self.numCmpOp(args[0], args[1], arg_layout, .eq),
            .num_is_lt => self.numCmpOp(args[0], args[1], arg_layout, .lt),
            .num_is_lte => self.numCmpOp(args[0], args[1], arg_layout, .lte),
            .num_is_gt => self.numCmpOp(args[0], args[1], arg_layout, .gt),
            .num_is_gte => self.numCmpOp(args[0], args[1], arg_layout, .gte),
            .compare => self.evalCompare(args[0], args[1], arg_layout, ll.ret_layout),

            // ── Boolean ──
            .bool_not => blk: {
                const val = try self.alloc(.bool);
                val.write(u8, if (args[0].read(u8) == 0) 1 else 0);
                break :blk val;
            },
            .bool_likely => blk: {
                const val = try self.alloc(.bool);
                val.write(u8, args[0].read(u8));
                break :blk val;
            },

            // ── Hasher ──
            .dict_pseudo_seed => self.writeHasherValue(ll.ret_layout, builtins.utils.dictPseudoSeed()),
            .hasher_finish => self.writeHasherValue(ll.ret_layout, builtins.hash.hasher_finish(args[0].read(u64))),
            .hasher_write_bool => blk: {
                const seed = args[0].read(u64);
                const value: u64 = if (try self.readBoolValue(args[1], try self.lowLevelArgLayout(ll, 1))) 1 else 0;
                const next = builtins.hash.hasher_write_u64(seed, @backingInt(lir.hasherDomain(ll.op)), value, lir.hasherU64Width(ll.op));
                break :blk self.writeHasherValue(ll.ret_layout, next);
            },
            .hasher_write_u8,
            .hasher_write_u16,
            .hasher_write_u32,
            .hasher_write_u64,
            .hasher_write_i8,
            .hasher_write_i16,
            .hasher_write_i32,
            .hasher_write_i64,
            => blk: {
                const seed = args[0].read(u64);
                const value: u64 = if (ll.op == .hasher_write_u8)
                    args[1].read(u8)
                else if (ll.op == .hasher_write_u16)
                    args[1].read(u16)
                else if (ll.op == .hasher_write_u32)
                    args[1].read(u32)
                else if (ll.op == .hasher_write_u64)
                    args[1].read(u64)
                else if (ll.op == .hasher_write_i8)
                    @as(u64, @as(u8, @bitCast(args[1].read(i8))))
                else if (ll.op == .hasher_write_i16)
                    @as(u64, @as(u16, @bitCast(args[1].read(i16))))
                else if (ll.op == .hasher_write_i32)
                    @as(u64, @as(u32, @bitCast(args[1].read(i32))))
                else
                    @bitCast(args[1].read(i64));
                const next = builtins.hash.hasher_write_u64(seed, @backingInt(lir.hasherDomain(ll.op)), value, lir.hasherU64Width(ll.op));
                break :blk self.writeHasherValue(ll.ret_layout, next);
            },
            .hasher_write_f32 => blk: {
                const seed = args[0].read(u64);
                const bits: u32 = @bitCast(args[1].read(f32));
                const next = builtins.hash.hasher_write_f32_bits(seed, bits);
                break :blk self.writeHasherValue(ll.ret_layout, next);
            },
            .hasher_write_f64 => blk: {
                const seed = args[0].read(u64);
                const bits: u64 = @bitCast(args[1].read(f64));
                const next = builtins.hash.hasher_write_f64_bits(seed, bits);
                break :blk self.writeHasherValue(ll.ret_layout, next);
            },
            .hasher_write_u128,
            .hasher_write_i128,
            .hasher_write_dec,
            => blk: {
                const seed = args[0].read(u64);
                const bits: u128 = @bitCast(args[1].read(i128));
                const low: u64 = @truncate(bits);
                const high: u64 = @truncate(bits >> 64);
                const next = builtins.hash.hasher_write_u128(seed, @backingInt(lir.hasherDomain(ll.op)), low, high);
                break :blk self.writeHasherValue(ll.ret_layout, next);
            },
            .hasher_write_bytes => blk: {
                const seed = args[0].read(u64);
                const bytes = try self.byteListSlice(args[1], try self.lowLevelArgLayout(ll, 1));
                const next = builtins.hash.hasher_write_bytes(seed, @backingInt(lir.hasherDomain(ll.op)), bytes.ptr, bytes.len);
                break :blk self.writeHasherValue(ll.ret_layout, next);
            },
            .hasher_write_str => blk: {
                const seed = args[0].read(u64);
                var str = valueToRocStr(args[1]);
                const bytes = str.asSlice();
                const next = builtins.hash.hasher_write_bytes(seed, @backingInt(lir.hasherDomain(ll.op)), bytes.ptr, bytes.len);
                break :blk self.writeHasherValue(ll.ret_layout, next);
            },

            // ── Crypto ──
            .crypto_sha256_hash_bytes,
            .crypto_blake3_hash_bytes,
            => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const bytes = try self.byteListSlice(args[0], try self.lowLevelArgLayout(ll, 0));
                const result = if (ll.op == .crypto_sha256_hash_bytes)
                    builtins.crypto.sha256HashBytes(bytes.ptr, bytes.len, &self.roc_ops)
                else
                    builtins.crypto.blake3HashBytes(bytes.ptr, bytes.len, &self.roc_ops);
                break :blk self.rocListToValue(result, ll.ret_layout);
            },
            .crypto_sha256_hasher_empty,
            .crypto_blake3_hasher_empty,
            => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const result = if (ll.op == .crypto_sha256_hasher_empty)
                    builtins.crypto.sha256HasherEmpty(&self.roc_ops)
                else
                    builtins.crypto.blake3HasherEmpty(&self.roc_ops);
                break :blk self.rocListToValue(result, ll.ret_layout);
            },
            .crypto_sha256_hasher_write,
            .crypto_blake3_hasher_write,
            => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const state = try self.byteListSlice(args[0], try self.lowLevelArgLayout(ll, 0));
                const bytes = try self.byteListSlice(args[1], try self.lowLevelArgLayout(ll, 1));
                const result = if (ll.op == .crypto_sha256_hasher_write)
                    builtins.crypto.sha256HasherWrite(state.ptr, state.len, bytes.ptr, bytes.len, &self.roc_ops)
                else
                    builtins.crypto.blake3HasherWrite(state.ptr, state.len, bytes.ptr, bytes.len, &self.roc_ops);
                break :blk self.rocListToValue(result, ll.ret_layout);
            },
            .crypto_sha256_hasher_finish,
            .crypto_blake3_hasher_finish,
            => blk: {
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const state = try self.byteListSlice(args[0], try self.lowLevelArgLayout(ll, 0));
                const result = if (ll.op == .crypto_sha256_hasher_finish)
                    builtins.crypto.sha256HasherFinish(state.ptr, state.len, &self.roc_ops)
                else
                    builtins.crypto.blake3HasherFinish(state.ptr, state.len, &self.roc_ops);
                break :blk self.rocListToValue(result, ll.ret_layout);
            },

            // ── Numeric parsing ──
            .u8_from_str,
            .i8_from_str,
            .u16_from_str,
            .i16_from_str,
            .u32_from_str,
            .i32_from_str,
            .u64_from_str,
            .i64_from_str,
            .u128_from_str,
            .i128_from_str,
            .dec_from_str,
            .f32_from_str,
            .f64_from_str,
            => blk: {
                const parse_spec = numeric_conversion.getNumericParseSpec(ll.op) orelse
                    return self.runtimeError("typed from_str low-level missing numeric parse spec");
                const ret_layout_val = self.layout_store.getLayout(ll.ret_layout);
                if (ret_layout_val.tag != .tag_union) {
                    return self.runtimeError("typed from_str expected a tag union return layout");
                }

                const tu_data = self.layout_store.getTagUnionData(ret_layout_val.getTagUnion().idx);
                const result = try self.alloc(ll.ret_layout);
                const roc_str = valueToRocStr(args[0]);

                switch (parse_spec) {
                    .dec => dev_wrappers.roc_builtins_dec_from_str(
                        result.ptr,
                        roc_str.bytes,
                        roc_str.length,
                        roc_str.capacity_or_alloc_ptr,
                        tu_data.discriminant_offset.get(self.layout_store.targetUsize()),
                    ),
                    .float => |float| dev_wrappers.roc_builtins_float_from_str(
                        result.ptr,
                        roc_str.bytes,
                        roc_str.length,
                        roc_str.capacity_or_alloc_ptr,
                        float.width_bytes,
                        tu_data.discriminant_offset.get(self.layout_store.targetUsize()),
                    ),
                    .int => |int| dev_wrappers.roc_builtins_int_from_str(
                        result.ptr,
                        roc_str.bytes,
                        roc_str.length,
                        roc_str.capacity_or_alloc_ptr,
                        int.width_bytes,
                        int.signed,
                        tu_data.discriminant_offset.get(self.layout_store.targetUsize()),
                    ),
                }
                break :blk result;
            },

            .u8_from_str_prefix,
            .u8_from_utf8_prefix,
            .i8_from_str_prefix,
            .i8_from_utf8_prefix,
            .u16_from_str_prefix,
            .u16_from_utf8_prefix,
            .i16_from_str_prefix,
            .i16_from_utf8_prefix,
            .u32_from_str_prefix,
            .u32_from_utf8_prefix,
            .i32_from_str_prefix,
            .i32_from_utf8_prefix,
            .u64_from_str_prefix,
            .u64_from_utf8_prefix,
            .i64_from_str_prefix,
            .i64_from_utf8_prefix,
            .u128_from_str_prefix,
            .u128_from_utf8_prefix,
            .i128_from_str_prefix,
            .i128_from_utf8_prefix,
            .dec_from_str_prefix,
            .dec_from_utf8_prefix,
            .f32_from_str_prefix,
            .f32_from_utf8_prefix,
            .f64_from_str_prefix,
            .f64_from_utf8_prefix,
            => blk: {
                const spec = numeric_conversion.getNumericPrefixParseSpec(ll.op) orelse
                    return self.runtimeError("prefix parse low-level missing numeric prefix parse spec");
                const layout_val = self.layout_store.getLayout(ll.ret_layout);
                if (layout_val.tag != .struct_) {
                    return self.runtimeError("prefix parse expected a record return layout");
                }
                const record_idx = layout_val.getStruct().idx;
                const fields = self.layout_store.struct_fields.sliceRange(self.layout_store.getStructData(record_idx).getFields());
                if (fields.len != 3 or self.layout_store.getStructFieldLayoutByOriginalIndex(record_idx, 0) != .u8) {
                    return self.runtimeError("prefix parse expected fields err : U8, rest, value");
                }

                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();

                const source: PrefixParseSource = switch (spec.source) {
                    .str => .{ .str = valueToRocStr(args[0]) },
                    .utf8 => .{ .utf8 = self.valueToRocListForLayout(args[0], try self.lowLevelArgLayout(ll, 0)) },
                };
                const bytes: []const u8 = switch (source) {
                    .str => |rs| rs.asSlice(),
                    .utf8 => |rl| if (rl.bytes) |ptr| ptr[0..rl.length] else &.{},
                };
                const val = try self.alloc(ll.ret_layout);
                const out = PrefixParseOut{
                    .err = val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 0)).ptr,
                    .rest = val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 1)).ptr,
                    .value = val.offset(self.layout_store.getStructFieldOffsetByOriginalIndex(record_idx, 2)).ptr,
                };
                switch (spec.parse) {
                    .int => |int| switch (int.width_bytes) {
                        1 => if (int.signed) self.writePrefixParse(i8, out, source, builtins.num.parseIntPrefix(i8, bytes)) else self.writePrefixParse(u8, out, source, builtins.num.parseIntPrefix(u8, bytes)),
                        2 => if (int.signed) self.writePrefixParse(i16, out, source, builtins.num.parseIntPrefix(i16, bytes)) else self.writePrefixParse(u16, out, source, builtins.num.parseIntPrefix(u16, bytes)),
                        4 => if (int.signed) self.writePrefixParse(i32, out, source, builtins.num.parseIntPrefix(i32, bytes)) else self.writePrefixParse(u32, out, source, builtins.num.parseIntPrefix(u32, bytes)),
                        8 => if (int.signed) self.writePrefixParse(i64, out, source, builtins.num.parseIntPrefix(i64, bytes)) else self.writePrefixParse(u64, out, source, builtins.num.parseIntPrefix(u64, bytes)),
                        16 => if (int.signed) self.writePrefixParse(i128, out, source, builtins.num.parseIntPrefix(i128, bytes)) else self.writePrefixParse(u128, out, source, builtins.num.parseIntPrefix(u128, bytes)),
                        else => return self.runtimeError("prefix parse: unexpected integer width"),
                    },
                    .float => |float| switch (float.width_bytes) {
                        4 => self.writePrefixParse(f32, out, source, builtins.num.parseFloatPrefix(f32, bytes)),
                        8 => self.writePrefixParse(f64, out, source, builtins.num.parseFloatPrefix(f64, bytes)),
                        else => return self.runtimeError("prefix parse: unexpected float width"),
                    },
                    .dec => self.writePrefixParse(i128, out, source, builtins.dec.parsePrefix(bytes)),
                }
                break :blk val;
            },

            // ── Box ops ──
            .box_box => try self.evalBoxBox(args[0], ll.ret_layout, ll.alloc_storage, ll.arena, ll.stack_box_ptr),
            .box_unbox, .box_unbox_borrowed => try self.evalBoxUnbox(args[0], ll.ret_layout),
            .box_prepare_update => try self.evalBoxPrepareUpdate(args[0], ll.ret_layout, ll.unique_args),
            .box_prepare_overwrite => try self.evalBoxPrepareOverwrite(args[0], ll.ret_layout, ll.unique_args),
            .erased_capture_load, .erased_capture_load_borrowed => try self.evalErasedCaptureLoad(args[0], ll.ret_layout),
            .erased_capture_take => blk: {
                const value = try self.evalErasedCaptureLoad(args[0], ll.ret_layout);
                if (self.readBoxedDataPointer(args[1])) |owner| {
                    if (builtins.utils.isUnique(owner, &self.roc_ops)) {
                        // Only the child units moved. The final drop of the
                        // context still releases its retained interpreter.
                        const payload = builtins.erased_callable.payloadPtr(owner);
                        if (@intFromPtr(payload.callable_fn_ptr) == staticErasedCallableTrampolineAddress()) {
                            // A host can copy a frozen step into a heap
                            // allocation. Its owner trailer is not a context.
                            payload.on_drop = null;
                            payload.on_copy = null;
                        } else {
                            std.debug.assert(payload.callable_fn_ptr == &interpreterErasedCallableTrampoline);
                            const context = erasedCallableInterpreterContextFromPayload(owner);
                            context.drop_kind = @backingInt(ErasedCallableCaptureDrop.none);
                        }
                        break :blk value;
                    }
                }
                self.performRcHelperRequired(.{ .op = .incref, .layout_idx = ll.ret_layout }, value, 1, .atomic);
                break :blk value;
            },
            .ptr_alloca => try self.evalPtrAlloca(ll.ret_layout),
            .box_alloc_zeroed => try self.evalBoxAllocZeroed(ll.ret_layout, ll.alloc_storage, ll.arena, ll.stack_box_ptr),
            .ptr_store => try self.evalPtrStore(args[0], args[1], ll.arg_layouts[1]),
            .ptr_load => try self.evalPtrLoad(args[0], ll.ret_layout),
            .ptr_cast => try self.evalPtrCast(args[0], ll.ret_layout),

            // ── Crash ──
            .crash => return self.triggerCrash("Roc crashed"),

            // ── Numeric conversions ──
            // Every op that no arm above names must be a numeric conversion;
            // anything else fails to compile here.
            inline .u8_to_i8_wrap,
            .u8_to_i8_try,
            .u8_to_i16,
            .u8_to_i32,
            .u8_to_i64,
            .u8_to_i128,
            .u8_to_u16,
            .u8_to_u32,
            .u8_to_u64,
            .u8_to_u128,
            .u8_to_f32,
            .u8_to_f64,
            .u8_to_dec,
            .i8_to_i16,
            .i8_to_i32,
            .i8_to_i64,
            .i8_to_i128,
            .i8_to_u8_wrap,
            .i8_to_u8_try,
            .i8_to_u16_wrap,
            .i8_to_u16_try,
            .i8_to_u32_wrap,
            .i8_to_u32_try,
            .i8_to_u64_wrap,
            .i8_to_u64_try,
            .i8_to_u128_wrap,
            .i8_to_u128_try,
            .i8_to_f32,
            .i8_to_f64,
            .i8_to_dec,
            .u16_to_i8_wrap,
            .u16_to_i8_try,
            .u16_to_i16_wrap,
            .u16_to_i16_try,
            .u16_to_i32,
            .u16_to_i64,
            .u16_to_i128,
            .u16_to_u8_wrap,
            .u16_to_u8_try,
            .u16_to_u32,
            .u16_to_u64,
            .u16_to_u128,
            .u16_to_f32,
            .u16_to_f64,
            .u16_to_dec,
            .i16_to_i8_wrap,
            .i16_to_i8_try,
            .i16_to_i32,
            .i16_to_i64,
            .i16_to_i128,
            .i16_to_u8_wrap,
            .i16_to_u8_try,
            .i16_to_u16_wrap,
            .i16_to_u16_try,
            .i16_to_u32_wrap,
            .i16_to_u32_try,
            .i16_to_u64_wrap,
            .i16_to_u64_try,
            .i16_to_u128_wrap,
            .i16_to_u128_try,
            .i16_to_f32,
            .i16_to_f64,
            .i16_to_dec,
            .u32_to_i8_wrap,
            .u32_to_i8_try,
            .u32_to_i16_wrap,
            .u32_to_i16_try,
            .u32_to_i32_wrap,
            .u32_to_i32_try,
            .u32_to_i64,
            .u32_to_i128,
            .u32_to_u8_wrap,
            .u32_to_u8_try,
            .u32_to_u16_wrap,
            .u32_to_u16_try,
            .u32_to_u64,
            .u32_to_u128,
            .u32_to_f32,
            .u32_to_f64,
            .u32_to_dec,
            .i32_to_i8_wrap,
            .i32_to_i8_try,
            .i32_to_i16_wrap,
            .i32_to_i16_try,
            .i32_to_i64,
            .i32_to_i128,
            .i32_to_u8_wrap,
            .i32_to_u8_try,
            .i32_to_u16_wrap,
            .i32_to_u16_try,
            .i32_to_u32_wrap,
            .i32_to_u32_try,
            .i32_to_u64_wrap,
            .i32_to_u64_try,
            .i32_to_u128_wrap,
            .i32_to_u128_try,
            .i32_to_f32,
            .i32_to_f64,
            .i32_to_dec,
            .u64_to_i8_wrap,
            .u64_to_i8_try,
            .u64_to_i16_wrap,
            .u64_to_i16_try,
            .u64_to_i32_wrap,
            .u64_to_i32_try,
            .u64_to_i64_wrap,
            .u64_to_i64_try,
            .u64_to_i128,
            .u64_to_u8_wrap,
            .u64_to_u8_try,
            .u64_to_u16_wrap,
            .u64_to_u16_try,
            .u64_to_u32_wrap,
            .u64_to_u32_try,
            .u64_to_u128,
            .u64_to_f32,
            .u64_to_f64,
            .u64_to_dec,
            .i64_to_i8_wrap,
            .i64_to_i8_try,
            .i64_to_i16_wrap,
            .i64_to_i16_try,
            .i64_to_i32_wrap,
            .i64_to_i32_try,
            .i64_to_i128,
            .i64_to_u8_wrap,
            .i64_to_u8_try,
            .i64_to_u16_wrap,
            .i64_to_u16_try,
            .i64_to_u32_wrap,
            .i64_to_u32_try,
            .i64_to_u64_wrap,
            .i64_to_u64_try,
            .i64_to_u128_wrap,
            .i64_to_u128_try,
            .i64_to_f32,
            .i64_to_f64,
            .i64_to_dec,
            .u128_to_i8_wrap,
            .u128_to_i8_try,
            .u128_to_i16_wrap,
            .u128_to_i16_try,
            .u128_to_i32_wrap,
            .u128_to_i32_try,
            .u128_to_i64_wrap,
            .u128_to_i64_try,
            .u128_to_i128_wrap,
            .u128_to_i128_try,
            .u128_to_u8_wrap,
            .u128_to_u8_try,
            .u128_to_u16_wrap,
            .u128_to_u16_try,
            .u128_to_u32_wrap,
            .u128_to_u32_try,
            .u128_to_u64_wrap,
            .u128_to_u64_try,
            .u128_to_f32,
            .u128_to_f64,
            .u128_to_dec_try_unsafe,
            .i128_to_i8_wrap,
            .i128_to_i8_try,
            .i128_to_i16_wrap,
            .i128_to_i16_try,
            .i128_to_i32_wrap,
            .i128_to_i32_try,
            .i128_to_i64_wrap,
            .i128_to_i64_try,
            .i128_to_u8_wrap,
            .i128_to_u8_try,
            .i128_to_u16_wrap,
            .i128_to_u16_try,
            .i128_to_u32_wrap,
            .i128_to_u32_try,
            .i128_to_u64_wrap,
            .i128_to_u64_try,
            .i128_to_u128_wrap,
            .i128_to_u128_try,
            .i128_to_f32,
            .i128_to_f64,
            .i128_to_dec_try_unsafe,
            .f32_to_i8_trunc,
            .f32_to_i8_try_unsafe,
            .f32_to_i16_trunc,
            .f32_to_i16_try_unsafe,
            .f32_to_i32_trunc,
            .f32_to_i32_try_unsafe,
            .f32_to_i64_trunc,
            .f32_to_i64_try_unsafe,
            .f32_to_i128_trunc,
            .f32_to_i128_try_unsafe,
            .f32_to_u8_trunc,
            .f32_to_u8_try_unsafe,
            .f32_to_u16_trunc,
            .f32_to_u16_try_unsafe,
            .f32_to_u32_trunc,
            .f32_to_u32_try_unsafe,
            .f32_to_u64_trunc,
            .f32_to_u64_try_unsafe,
            .f32_to_u128_trunc,
            .f32_to_u128_try_unsafe,
            .f32_to_f64,
            .f64_to_i8_trunc,
            .f64_to_i8_try_unsafe,
            .f64_to_i16_trunc,
            .f64_to_i16_try_unsafe,
            .f64_to_i32_trunc,
            .f64_to_i32_try_unsafe,
            .f64_to_i64_trunc,
            .f64_to_i64_try_unsafe,
            .f64_to_i128_trunc,
            .f64_to_i128_try_unsafe,
            .f64_to_u8_trunc,
            .f64_to_u8_try_unsafe,
            .f64_to_u16_trunc,
            .f64_to_u16_try_unsafe,
            .f64_to_u32_trunc,
            .f64_to_u32_try_unsafe,
            .f64_to_u64_trunc,
            .f64_to_u64_try_unsafe,
            .f64_to_u128_trunc,
            .f64_to_u128_try_unsafe,
            .f64_to_f32_wrap,
            .f64_to_f32_try_unsafe,
            .dec_to_i8_trunc,
            .dec_to_i8_try_unsafe,
            .dec_to_i16_trunc,
            .dec_to_i16_try_unsafe,
            .dec_to_i32_trunc,
            .dec_to_i32_try_unsafe,
            .dec_to_i64_trunc,
            .dec_to_i64_try_unsafe,
            .dec_to_i128_trunc,
            .dec_to_u8_trunc,
            .dec_to_u8_try_unsafe,
            .dec_to_u16_trunc,
            .dec_to_u16_try_unsafe,
            .dec_to_u32_trunc,
            .dec_to_u32_try_unsafe,
            .dec_to_u64_trunc,
            .dec_to_u64_try_unsafe,
            .dec_to_u128_trunc,
            .dec_to_u128_try_unsafe,
            .dec_to_f32_wrap,
            .dec_to_f32_try_unsafe,
            .dec_to_f64,
            => |op| self.numericConversion(
                comptime numeric_conversion.getConversionSpec(op) orelse @compileError("unhandled low-level op " ++ @tagName(op)),
                args[0],
                ll.ret_layout,
            ),
        };
    }

    fn writeStructFieldValue(
        self: *LirInterpreter,
        struct_base: Value,
        field_offset: usize,
        expected_layout: layout_mod.Idx,
        actual_value: Value,
        actual_layout: layout_mod.Idx,
    ) Error!void {
        try self.layoutRuntime().writeStructFieldValue(self.valueHooks(), struct_base, field_offset, expected_layout, actual_value, actual_layout);
    }

    const NumOp = enum { add, sub, mul, div, div_trunc, rem, mod, negate, abs, abs_diff };
    const CmpOp = enum { eq, lt, lte, gt, gte };
    const ShiftOp = enum { shl, shr, shr_zf };
    const BitwiseOp = enum { @"and", @"or", xor, not };
    const BitCountOp = enum { count_ones, count_leading_zeros, count_trailing_zeros };
    /// Bit width of an integer operand.
    const IntWidth = enum(u16) { w8 = 8, w16 = 16, w32 = 32, w64 = 64, w128 = 128 };
    /// Bit width of a float operand.
    const FloatWidth = enum(u16) { w32 = 32, w64 = 64 };

    /// The unsigned integer type a numeric operand of `width` is read as.
    fn UInt(comptime width: IntWidth) type {
        return @Int(.unsigned, @backingInt(width));
    }

    /// The signed integer type a numeric operand of `width` is read as.
    fn SInt(comptime width: IntWidth) type {
        return @Int(.signed, @backingInt(width));
    }

    /// The float type a numeric operand of `width` is read as.
    fn Float(comptime width: FloatWidth) type {
        return switch (width) {
            .w32 => f32,
            .w64 => f64,
        };
    }

    const NumericOperandKind = union(enum) {
        unsigned_int: IntWidth,
        signed_int: IntWidth,
        float: FloatWidth,
        dec,
    };

    fn simdKind(self: *LirInterpreter, layout_idx: layout_mod.Idx) ?builtins.simd.Kind {
        const value_layout = self.layout_store.getLayout(layout_idx);
        if (value_layout.tag != .scalar or value_layout.getScalar().tag != .vector) return null;
        return switch (value_layout.getScalar().getVector()) {
            .u8x16 => .u8x16,
            .i8x16 => .i8x16,
            .u16x8 => .u16x8,
            .i16x8 => .i16x8,
            .u32x4 => .u32x4,
            .i32x4 => .i32x4,
            .u64x2 => .u64x2,
            .i64x2 => .i64x2,
            .f32x4 => .f32x4,
            .f64x2 => .f64x2,
        };
    }

    fn readLowBits(self: *LirInterpreter, value: Value, layout_idx: layout_mod.Idx) u128 {
        var bits: u128 = 0;
        const byte_count = @min(self.helper.sizeOf(layout_idx), @sizeOf(u128));
        @memcpy(std.mem.asBytes(&bits)[0..byte_count], value.ptr[0..byte_count]);
        return bits;
    }

    fn evalSimd(self: *LirInterpreter, ll: LowLevelEvalInput) Error!Value {
        var arg_kind: ?builtins.simd.Kind = null;
        for (ll.arg_layouts) |arg_layout_idx| {
            arg_kind = self.simdKind(arg_layout_idx) orelse continue;
            break;
        }
        const ret_kind = self.simdKind(ll.ret_layout);
        const source_kind = arg_kind orelse ret_kind orelse return self.invariantFailedError(
            "LIR/interpreter invariant violated: SIMD op {s} has no vector argument or result",
            .{@tagName(ll.op)},
        );
        const destination_kind = ret_kind orelse source_kind;
        var operands = [_]u128{ 0, 0, 0 };
        for (0..@min(ll.args.len, operands.len)) |i| {
            operands[i] = self.readLowBits(ll.args[i], try self.lowLevelArgLayout(ll, i));
        }
        const simd_index = ll.op.simdOpIndex() orelse unreachable; // evalLowLevel dispatches evalSimd only for simd_* ops, which form simdOpIndex's contiguous range
        const simd_op: builtins.simd.Op = @fromBackingInt(@intCast(simd_index));
        const result_bits = builtins.simd.eval(simd_op, source_kind, destination_kind, operands[0], operands[1], operands[2]);
        const result = try self.alloc(ll.ret_layout);
        const result_size = @min(self.helper.sizeOf(ll.ret_layout), @sizeOf(u128));
        @memcpy(result.ptr[0..result_size], std.mem.asBytes(&result_bits)[0..result_size]);
        return result;
    }

    /// Read a little-endian integer out of a byte list. The result layout gives
    /// the width; the bounds check already happened in the Roc wrapper. The
    /// bytes are assembled least-significant-first regardless of host
    /// endianness, so this agrees with every backend on every target.
    fn evalNumFromLeBytes(self: *LirInterpreter, ll: LowLevelEvalInput) Error!Value {
        const list = self.valueToRocListForLayout(ll.args[0], try self.lowLevelArgLayout(ll, 0));
        const index: usize = @intCast(ll.args[1].read(u64));
        const result = try self.alloc(ll.ret_layout);
        const width = self.layout_store.layoutSize(self.layout_store.getLayout(ll.ret_layout));
        var value: u128 = 0;
        for (0..width) |byte| {
            value |= @as(u128, list.bytes.?[index + byte]) << @intCast(byte * 8);
        }
        @memcpy(result.ptr[0..width], std.mem.asBytes(&std.mem.nativeToLittle(u128, value))[0..width]);
        return result;
    }

    fn evalSimdLoad(self: *LirInterpreter, ll: LowLevelEvalInput) Error!Value {
        const list_layout = try self.lowLevelArgLayout(ll, 0);
        const list = self.valueToRocListForLayout(ll.args[0], list_layout);
        const abi = self.layout_store.builtinListAbi(list_layout);
        const index: usize = @intCast(ll.args[1].read(u64));
        const offset = index * abi.elem_size;
        const result = try self.alloc(ll.ret_layout);
        @memcpy(result.ptr[0..16], list.bytes.?[offset..][0..16]);
        return result;
    }

    fn evalSimdStore(self: *LirInterpreter, ll: LowLevelEvalInput) Error!Value {
        var list = self.valueToRocListForLayout(ll.args[1], try self.lowLevelArgLayout(ll, 1));
        if (updateModeForArg1(ll.unique_args) == .Immutable) {
            list = builtins.list.listClone(list, 1, 1, false, null, builtins.utils.rcNone, null, builtins.utils.rcNone, &self.roc_ops);
        }
        const index: usize = @intCast(ll.args[2].read(u64));
        @memcpy(list.bytes.?[index..][0..16], ll.args[0].ptr[0..16]);
        return self.rocListToValue(list, ll.ret_layout);
    }

    fn evalSimdStoreInPlace(self: *LirInterpreter, ll: LowLevelEvalInput) Error!Value {
        const list_layout = try self.lowLevelArgLayout(ll, 1);
        const list = self.valueToRocListForLayout(ll.args[1], list_layout);
        const abi = self.layout_store.builtinListAbi(list_layout);
        std.debug.assert(abi.elem_size == 1 or abi.elem_size == 2 or abi.elem_size == 4 or abi.elem_size == 8);
        const index: usize = @intCast(ll.args[2].read(u64));
        const offset = index * abi.elem_size;
        @memcpy(list.bytes.?[offset..][0..16], ll.args[0].ptr[0..16]);
        return self.rocListToValue(list, ll.ret_layout);
    }

    fn evalSimdAppend(self: *LirInterpreter, ll: LowLevelEvalInput) Error!Value {
        var list = self.valueToRocListForLayout(ll.args[1], try self.lowLevelArgLayout(ll, 1));
        list = builtins.list.listReserveForAppend(
            list,
            1,
            16,
            1,
            false,
            null,
            builtins.utils.rcNone,
            null,
            builtins.utils.rcNone,
            updateModeForArg1(ll.unique_args),
            &self.roc_ops,
        );
        for (ll.args[0].readBytes(16)) |*byte| {
            list = builtins.list.listAppendUnsafe(list, @ptrCast(@constCast(byte)), 1, &builtins.list.copy_fallback);
        }
        return self.rocListToValue(list, ll.ret_layout);
    }

    fn numericOperandKind(self: *LirInterpreter, layout_idx: layout_mod.Idx) Error!NumericOperandKind {
        if (layout_idx == .u8) return .{ .unsigned_int = .w8 };
        if (layout_idx == .u16) return .{ .unsigned_int = .w16 };
        if (layout_idx == .u32) return .{ .unsigned_int = .w32 };
        if (layout_idx == .u64) return .{ .unsigned_int = .w64 };
        if (layout_idx == .u128) return .{ .unsigned_int = .w128 };
        if (layout_idx == .i8) return .{ .signed_int = .w8 };
        if (layout_idx == .i16) return .{ .signed_int = .w16 };
        if (layout_idx == .i32) return .{ .signed_int = .w32 };
        if (layout_idx == .i64) return .{ .signed_int = .w64 };
        if (layout_idx == .i128) return .{ .signed_int = .w128 };
        if (layout_idx == .f32) return .{ .float = .w32 };
        if (layout_idx == .f64) return .{ .float = .w64 };
        if (layout_idx == .dec) return .dec;
        return self.invariantFailedError(
            "LIR/interpreter invariant violated: numeric low-level op used non-numeric layout {d} ({s})",
            .{ @backingInt(layout_idx), @tagName(self.layout_store.getLayout(layout_idx).tag) },
        );
    }

    fn numBinOp(self: *LirInterpreter, a: Value, b: Value, ret_layout: layout_mod.Idx, arg_layout: layout_mod.Idx, op: NumOp, checked_op: ?LIR.LowLevel) Error!Value {
        const val = try self.alloc(ret_layout);
        const kind = try self.numericOperandKind(arg_layout);
        const is_division_like = op == .div or op == .div_trunc or op == .rem or op == .mod;

        trace.log("numBinOp: op={s} arg_layout={any} ret_layout={any}", .{
            @tagName(op),
            arg_layout,
            ret_layout,
        });

        if (checked_op != null and is_division_like) {
            switch (kind) {
                .unsigned_int => |width| switch (width) {
                    inline .w8,
                    .w16,
                    .w32,
                    .w64,
                    .w128,
                    => |w| if (b.read(UInt(w)) == 0) return self.checkedZeroDenominator(checked_op.?, arg_layout),
                },
                .signed_int => |width| switch (width) {
                    inline .w8,
                    .w16,
                    .w32,
                    .w64,
                    .w128,
                    => |w| if (b.read(SInt(w)) == 0) return self.checkedZeroDenominator(checked_op.?, arg_layout),
                },
                .dec, .float => return self.invariantFailedError(
                    "LIR/interpreter invariant violated: checked integer op used non-integer layout {d}",
                    .{@backingInt(arg_layout)},
                ),
            }
        }

        switch (kind) {
            .unsigned_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| val.write(UInt(w), try self.intBinOp(UInt(w), a.read(UInt(w)), b.read(UInt(w)), op, checked_op)),
            },
            .signed_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| val.write(SInt(w), try self.intBinOp(SInt(w), a.read(SInt(w)), b.read(SInt(w)), op, checked_op)),
            },
            .float => |width| switch (width) {
                inline .w32,
                .w64,
                => |w| val.write(Float(w), floatBinOp(Float(w), a.read(Float(w)), b.read(Float(w)), op)),
            },
            .dec => val.write(i128, try self.decBinOp(a.read(i128), b.read(i128), op, checked_op)),
        }
        return val;
    }

    fn evalIntegerFamily(
        self: *LirInterpreter,
        low_level: LIR.LowLevel,
        a: Value,
        b: Value,
        ret_layout: layout_mod.Idx,
        arg_layout: layout_mod.Idx,
    ) Error!Value {
        const entry = CheckedArithmetic.classify(low_level) orelse unreachable; // evalLowLevel dispatches here only for integer family ops
        if (entry.mode == .overflows) {
            return self.evalIntegerOverflows(a, b, ret_layout, arg_layout, entry.operation);
        }

        const op: NumOp = switch (entry.operation) {
            .add => .add,
            .sub => .sub,
            .mul => .mul,
        };
        if (builtin.mode == .debug and entry.mode == .proven_cannot_overflow) {
            if (try self.integerOperationOverflows(a, b, arg_layout, entry.operation)) {
                return self.invariantFailedError("range prover emitted {s} for overflowing operands", .{@tagName(low_level)});
            }
        }
        const checked_op: ?LIR.LowLevel = if (entry.mode == .crash_on_overflow) low_level else null;
        return self.numBinOp(a, b, ret_layout, arg_layout, op, checked_op);
    }

    fn evalIntegerOverflows(
        self: *LirInterpreter,
        a: Value,
        b: Value,
        ret_layout: layout_mod.Idx,
        arg_layout: layout_mod.Idx,
        operation: CheckedArithmetic.Operation,
    ) Error!Value {
        const overflowed = try self.integerOperationOverflows(a, b, arg_layout, operation);
        const value = try self.alloc(ret_layout);
        value.write(u8, @intFromBool(overflowed));
        return value;
    }

    fn integerOperationOverflows(
        self: *LirInterpreter,
        a: Value,
        b: Value,
        arg_layout: layout_mod.Idx,
        operation: CheckedArithmetic.Operation,
    ) Error!bool {
        return switch (try self.numericOperandKind(arg_layout)) {
            .unsigned_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| intBinOverflows(UInt(w), a.read(UInt(w)), b.read(UInt(w)), operation),
            },
            .signed_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| intBinOverflows(SInt(w), a.read(SInt(w)), b.read(SInt(w)), operation),
            },
            .dec => if (operation == .mul)
                return self.invariantFailedError("LIR/interpreter invariant violated: Dec multiplication used the integer arithmetic family", .{})
            else
                intBinOverflows(i128, a.read(i128), b.read(i128), operation),
            .float => return self.invariantFailedError("LIR/interpreter invariant violated: integer arithmetic predicate used a float layout", .{}),
        };
    }

    fn numUnaryOp(self: *LirInterpreter, a: Value, ret_layout: layout_mod.Idx, arg_layout: layout_mod.Idx, op: NumOp, checked_op: ?LIR.LowLevel) Error!Value {
        return self.numBinOp(a, a, ret_layout, arg_layout, op, checked_op);
    }

    fn numCmpOp(self: *LirInterpreter, a: Value, b: Value, arg_layout: layout_mod.Idx, op: CmpOp) Error!Value {
        const val = try self.alloc(.bool);
        const layout_val = self.layout_store.getLayout(arg_layout);

        if (op == .eq and switch (layout_val.tag) {
            .zst, .hole, .struct_, .list, .list_of_zst, .tag_union => true,
            .scalar => layout_val.getScalar().tag == .str,
            .box, .box_of_zst, .closure, .erased_callable, .ptr, .dynamic => false,
        }) {
            val.write(u8, if (try self.layoutRuntime().valuesEqual(a, b, arg_layout)) 1 else 0);
            return val;
        }

        const result: bool = switch (try self.numericOperandKind(arg_layout)) {
            .unsigned_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| cmpOp(UInt(w), a.read(UInt(w)), b.read(UInt(w)), op),
            },
            .signed_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| cmpOp(SInt(w), a.read(SInt(w)), b.read(SInt(w)), op),
            },
            .float => |width| switch (width) {
                inline .w32,
                .w64,
                => |w| cmpOp(Float(w), a.read(Float(w)), b.read(Float(w)), op),
            },
            .dec => cmpOp(i128, a.read(i128), b.read(i128), op),
        };
        val.write(u8, if (result) 1 else 0);
        return val;
    }

    fn evalCompare(self: *LirInterpreter, a: Value, b: Value, arg_layout: layout_mod.Idx, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        // Runtime tag order for [Before, Same, After]: After=0, Before=1, Same=2.
        const result: u8 = switch (try self.numericOperandKind(arg_layout)) {
            .unsigned_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| cmpOrder(UInt(w), a.read(UInt(w)), b.read(UInt(w))),
            },
            .signed_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| cmpOrder(SInt(w), a.read(SInt(w)), b.read(SInt(w))),
            },
            .float => |width| switch (width) {
                inline .w32,
                .w64,
                => |w| cmpOrder(Float(w), a.read(Float(w)), b.read(Float(w))),
            },
            .dec => cmpOrder(i128, a.read(i128), b.read(i128)),
        };
        val.write(u8, result);
        return val;
    }

    fn numShiftOp(self: *LirInterpreter, a: Value, b: Value, ret_layout: layout_mod.Idx, arg_layout: layout_mod.Idx, op: ShiftOp) Error!Value {
        const val = try self.alloc(ret_layout);
        switch (try self.numericOperandKind(arg_layout)) {
            .unsigned_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| val.write(UInt(w), shiftOp(UInt(w), a.read(UInt(w)), b.read(u8), op)),
            },
            .signed_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| val.write(SInt(w), shiftOp(SInt(w), a.read(SInt(w)), b.read(u8), op)),
            },
            .float, .dec => return self.invariantFailedError(
                "LIR/interpreter invariant violated: shift used non-integer layout {d}",
                .{@backingInt(arg_layout)},
            ),
        }
        return val;
    }

    fn numBitwiseOp(self: *LirInterpreter, a: Value, b: Value, ret_layout: layout_mod.Idx, arg_layout: layout_mod.Idx, op: BitwiseOp) Error!Value {
        const val = try self.alloc(ret_layout);
        switch (try self.numericOperandKind(arg_layout)) {
            .unsigned_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| val.write(UInt(w), bitwiseOp(UInt(w), a.read(UInt(w)), b.read(UInt(w)), op)),
            },
            .signed_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| val.write(SInt(w), bitwiseOp(SInt(w), a.read(SInt(w)), b.read(SInt(w)), op)),
            },
            .float, .dec => return self.invariantFailedError(
                "LIR/interpreter invariant violated: bitwise used non-integer layout {d}",
                .{@backingInt(arg_layout)},
            ),
        }
        return val;
    }

    /// Count one/leading-zero/trailing-zero bits of an integer operand. The
    /// result is always a U8, independent of the operand width. Zig's
    /// `@clz`/`@ctz` return the bit width for a zero input, matching the spec
    /// (leading/trailing-zero of 0 == the operand's bit width).
    fn numBitCountOp(self: *LirInterpreter, a: Value, ret_layout: layout_mod.Idx, arg_layout: layout_mod.Idx, op: BitCountOp) Error!Value {
        const val = try self.alloc(ret_layout);
        const count: u8 = switch (try self.numericOperandKind(arg_layout)) {
            // Bit counting reads the two's-complement bit pattern, so the
            // operand's signedness does not affect the result; read each width
            // as its unsigned counterpart.
            .unsigned_int, .signed_int => |width| switch (width) {
                inline .w8,
                .w16,
                .w32,
                .w64,
                .w128,
                => |w| bitCount(UInt(w), a.read(UInt(w)), op),
            },
            .float, .dec => return self.invariantFailedError(
                "LIR/interpreter invariant violated: bit count used non-integer layout {d}",
                .{@backingInt(arg_layout)},
            ),
        };
        val.write(u8, count);
        return val;
    }

    /// Fractional math low-level ops. Integers never reach these: lowering
    /// rejects them. Dec `floor`/`ceiling` are likewise lowered away.
    const FracMathOp = enum {
        pow,
        atan2,
        sqrt,
        sin,
        cos,
        tan,
        asin,
        acos,
        atan,
        floor,
        ceiling,

        fn float(comptime op: FracMathOp, comptime F: type, a: F, b: F) F {
            const math = if (F == f32) builtins.float_math_f32 else builtins.float_math_f64;
            return switch (op) {
                .pow => math.pow(a, b),
                .atan2 => math.atan2(a, b),
                .sqrt => @sqrt(a),
                .sin => math.sin(a),
                .cos => math.cos(a),
                .tan => math.tan(a),
                .asin => math.asin(a),
                .acos => math.acos(a),
                .atan => math.atan(a),
                .floor => @floor(a),
                .ceiling => @ceil(a),
            };
        }

        /// Whether a Dec operand can reach this op at all.
        fn hasDec(comptime op: FracMathOp) bool {
            return switch (op) {
                .floor, .ceiling => false,
                .pow,
                .atan2,
                .sqrt,
                .sin,
                .cos,
                .tan,
                .asin,
                .acos,
                .atan,
                => true,
            };
        }

        /// The Dec builtin for this op.
        fn dec(comptime op: FracMathOp, a: RocDec, b: RocDec, roc_ops: *RocOps) i128 {
            return switch (op) {
                .pow => builtins.dec.powC(a, b, roc_ops),
                .atan2 => builtins.dec.atan2C(a, b, roc_ops),
                .sqrt => builtins.dec.sqrtC(a, roc_ops),
                .sin => builtins.dec.sinC(a, roc_ops),
                .cos => builtins.dec.cosC(a, roc_ops),
                .tan => builtins.dec.tanC(a, roc_ops),
                .asin => builtins.dec.asinC(a, roc_ops),
                .acos => builtins.dec.acosC(a, roc_ops),
                .atan => builtins.dec.atanC(a, roc_ops),
                .floor, .ceiling => unreachable, // evalFracMath returns before calling dec for ops whose hasDec is false
            };
        }

        /// Whether the Dec builtin runs inside a crash boundary.
        fn decCrashBoundary(comptime op: FracMathOp) bool {
            return op != .atan2;
        }
    };

    fn evalFracMath(self: *LirInterpreter, comptime op: FracMathOp, a: Value, b: Value, ret_layout: layout_mod.Idx, arg_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        switch (try self.numericOperandKind(arg_layout)) {
            .dec => {
                if (comptime !op.hasDec()) return self.invariantFailedError(
                    "LIR/interpreter invariant violated: Dec num_{s} survived lowering for layout {d}",
                    .{ @tagName(op), @backingInt(arg_layout) },
                );
                if (comptime op.decCrashBoundary()) {
                    var crash_boundary = self.enterCrashBoundary();
                    defer crash_boundary.deinit();
                    if (crash_boundary.set() != 0) return self.crashError();
                    val.write(i128, op.dec(RocDec{ .num = a.read(i128) }, RocDec{ .num = b.read(i128) }, &self.roc_ops));
                } else {
                    val.write(i128, op.dec(RocDec{ .num = a.read(i128) }, RocDec{ .num = b.read(i128) }, &self.roc_ops));
                }
            },
            .float => |width| switch (width) {
                inline .w32,
                .w64,
                => |w| val.write(Float(w), op.float(Float(w), a.read(Float(w)), b.read(Float(w)))),
            },
            .signed_int, .unsigned_int => return self.invariantFailedError(
                "LIR/interpreter invariant violated: integer num_{s} survived lowering for layout {d}",
                .{ @tagName(op), @backingInt(arg_layout) },
            ),
        }
        return val;
    }

    // ── Numeric conversion helpers ──

    fn numWiden(self: *LirInterpreter, comptime Src: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        const ret_size = self.helper.sizeOf(ret_layout);
        const sv = arg.read(Src);
        switch (ret_size) {
            1 => val.write(if (@typeInfo(Src).int.signedness == .signed) i8 else u8, @intCast(sv)),
            2 => val.write(if (@typeInfo(Src).int.signedness == .signed) i16 else u16, @intCast(sv)),
            4 => val.write(if (@typeInfo(Src).int.signedness == .signed) i32 else u32, @intCast(sv)),
            8 => val.write(if (@typeInfo(Src).int.signedness == .signed) i64 else u64, @intCast(sv)),
            16 => val.write(if (@typeInfo(Src).int.signedness == .signed) i128 else u128, @intCast(sv)),
            else => return self.invariantFailedError(
                "LIR/interpreter invariant violated: numeric widen target layout {d} has unsupported size {d}",
                .{ @backingInt(ret_layout), ret_size },
            ),
        }
        return val;
    }

    fn numTruncate(self: *LirInterpreter, comptime Src: type, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        const sv = arg.read(Src);
        // Truncate to same-width as Dst, then bitcast if signedness differs
        const DstBits = @typeInfo(Dst).int.bits;
        std.debug.assert(@typeInfo(Src).int.bits >= DstBits);
        const SameSigned = @Int(@typeInfo(Src).int.signedness, DstBits);
        const truncated: SameSigned = @truncate(sv);
        val.write(Dst, @bitCast(truncated));
        return val;
    }

    fn numTruncateWiden(self: *LirInterpreter, comptime Src: type, comptime Mid: type, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        const mid: Mid = @intCast(arg.read(Src));
        val.write(Dst, @bitCast(mid));
        return val;
    }

    fn numTry(self: *LirInterpreter, comptime Src: type, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        const sv = arg.read(Src);
        const dst_size = @sizeOf(Dst);
        if (std.math.cast(Dst, sv)) |dv| {
            val.write(Dst, dv);
            val.offset(dst_size).write(u8, 1); // is_ok = true
        } else {
            val.offset(dst_size).write(u8, 0); // is_ok = false
        }
        return val;
    }

    const LowLevelTryRecord = struct {
        success_offset: u32,
        value_offset: u32,
    };

    fn readBoolValue(self: *LirInterpreter, value: Value, bool_layout: layout_mod.Idx) Error!bool {
        if (bool_layout == .bool) return value.read(u8) != 0;

        const layout_val = self.layout_store.getLayout(bool_layout);
        if (layout_val.tag == .tag_union) {
            return self.helper.readTagDiscriminant(value, bool_layout) != 0;
        }

        return self.invariantFailedError(
            "LIR/interpreter invariant violated: Bool value used layout {d} ({s})",
            .{ @backingInt(bool_layout), @tagName(layout_val.tag) },
        );
    }

    fn lowLevelTryRecord(self: *LirInterpreter, ret_layout: layout_mod.Idx) Error!LowLevelTryRecord {
        const layout_val = self.layout_store.getLayout(ret_layout);
        if (layout_val.tag != .struct_) {
            return self.runtimeError("low-level try record expected a struct return layout");
        }

        const struct_idx = layout_val.getStruct().idx;
        const struct_info = self.layout_store.getStructInfo(layout_val);
        if (struct_info.fields.len != 2) {
            return self.runtimeError("low-level try record expected exactly two fields");
        }

        return .{
            .success_offset = self.layout_store.getStructFieldOffsetByOriginalIndex(struct_idx, 0),
            .value_offset = self.layout_store.getStructFieldOffsetByOriginalIndex(struct_idx, 1),
        };
    }

    fn writeLowLevelTryRecord(self: *LirInterpreter, comptime Payload: type, ret_layout: layout_mod.Idx, maybe_payload: ?Payload) Error!Value {
        const val = try self.alloc(ret_layout);
        const size = self.helper.sizeOf(ret_layout);
        if (size > 0) {
            @memset(val.ptr[0..size], 0);
        }
        const fields = try self.lowLevelTryRecord(ret_layout);
        if (maybe_payload) |payload| {
            val.offset(fields.value_offset).write(Payload, payload);
            val.offset(fields.success_offset).write(u8, 1);
        } else {
            val.offset(fields.success_offset).write(u8, 0);
        }
        return val;
    }

    fn intToFloat(self: *LirInterpreter, comptime Src: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        const ret_size = self.helper.sizeOf(ret_layout);
        const sv = arg.read(Src);
        if (ret_size == 4)
            val.write(f32, @floatFromInt(sv))
        else
            val.write(f64, @floatFromInt(sv));
        return val;
    }

    fn intToDec(self: *LirInterpreter, comptime Src: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        const sv = arg.read(Src);
        const scale: i128 = RocDec.one_point_zero_i128;
        val.write(i128, @as(i128, @intCast(sv)) *% scale);
        return val;
    }

    fn floatToInt(self: *LirInterpreter, comptime Src: type, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        val.write(Dst, builtins.numeric_conversions.floatToIntWrap(Src, Dst, arg.read(Src)));
        return val;
    }

    fn floatToIntTry(self: *LirInterpreter, comptime Src: type, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const sv = arg.read(Src);
        if (builtins.numeric_conversions.floatToIntTry(Src, Dst, sv)) |value| {
            return self.writeLowLevelTryRecord(Dst, ret_layout, value);
        }
        return self.writeLowLevelTryRecord(Dst, ret_layout, null);
    }

    fn floatWiden(self: *LirInterpreter, comptime Src: type, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        val.write(Dst, @as(Dst, arg.read(Src)));
        return val;
    }

    fn floatNarrow(self: *LirInterpreter, comptime Src: type, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        val.write(Dst, @floatCast(arg.read(Src)));
        return val;
    }

    fn decToInt(self: *LirInterpreter, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const val = try self.alloc(ret_layout);
        const dec = RocDec{ .num = arg.read(i128) };
        val.write(Dst, builtins.dec.toIntWrap(Dst, dec));
        return val;
    }

    fn decToIntTry(self: *LirInterpreter, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const dec = RocDec{ .num = arg.read(i128) };
        if (builtins.dec.toIntTry(Dst, dec)) |dv| {
            return self.writeLowLevelTryRecord(Dst, ret_layout, dv);
        } else {
            return self.writeLowLevelTryRecord(Dst, ret_layout, null);
        }
    }

    fn intToDecTry(self: *LirInterpreter, comptime Src: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const sv = arg.read(Src);
        const maybe_dec = switch (@typeInfo(Src).int.signedness) {
            .signed => RocDec.fromWholeInt(@intCast(sv)),
            .unsigned => blk: {
                if (sv > @as(Src, @intCast(std.math.maxInt(i128)))) break :blk null;
                break :blk RocDec.fromWholeInt(@intCast(sv));
            },
        };
        if (maybe_dec) |dec| {
            return self.writeLowLevelTryRecord(i128, ret_layout, dec.num);
        }
        return self.writeLowLevelTryRecord(i128, ret_layout, null);
    }

    fn floatNarrowTry(self: *LirInterpreter, comptime Src: type, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        if (Src != f64 or Dst != f32) @compileError("f64 to f32 is the only narrowing that can fail");
        const sv = arg.read(f64);
        const narrowed: ?f32 = if (builtins.numeric_conversions.f64FitsF32(sv)) @floatCast(sv) else null;
        return self.writeLowLevelTryRecord(f32, ret_layout, narrowed);
    }

    fn decToFloat(self: *LirInterpreter, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const dec = RocDec{ .num = arg.read(i128) };
        const val = try self.alloc(ret_layout);
        if (Dst == f32) {
            val.write(f32, builtins.dec.toF32(dec));
        } else if (Dst == f64) {
            val.write(f64, dec.toF64());
        } else {
            @compileError("Dec converts only to f32 and f64");
        }
        return val;
    }

    fn decToFloatTry(self: *LirInterpreter, comptime Dst: type, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        if (Dst != f32) @compileError("f32 is the only float Dec can fail to reach");
        const dec = RocDec{ .num = arg.read(i128) };
        return self.writeLowLevelTryRecord(f32, ret_layout, builtins.dec.toF32Try(dec));
    }

    /// Perform a conversion. Routes on the source and destination classes;
    /// each leaf switches on the mode.
    fn numericConversion(self: *LirInterpreter, comptime spec: numeric_conversion.Conversion, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        return switch (comptime spec.src.class()) {
            .int => self.intToNumeric(spec, arg, ret_layout),
            .float => self.floatToNumeric(spec, arg, ret_layout),
            .dec => self.decToNumeric(spec, arg, ret_layout),
        };
    }

    fn intToNumeric(self: *LirInterpreter, comptime spec: numeric_conversion.Conversion, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const Src = comptime spec.src.ZigType();
        return switch (comptime spec.dst.class()) {
            .int => switch (comptime spec.mode) {
                .exact => self.numWiden(Src, arg, ret_layout),
                // A signed source widening to an unsigned destination sign-extends
                // first, so it reinterprets the full-width value.
                .wrap => if (comptime spec.src.bits() >= spec.dst.bits())
                    self.numTruncate(Src, spec.dst.ZigType(), arg, ret_layout)
                else
                    self.numTruncateWiden(Src, @Int(.signed, spec.dst.bits()), spec.dst.ZigType(), arg, ret_layout),
                .@"try" => self.numTry(Src, spec.dst.ZigType(), arg, ret_layout),
                .trunc, .try_unsafe => unreachable, // no LowLevel int-to-int conversion op has these modes
            },
            .float => switch (comptime spec.mode) {
                .exact => self.intToFloat(Src, arg, ret_layout),
                .wrap, .trunc, .@"try", .try_unsafe => unreachable, // every LowLevel int-to-float conversion op is exact
            },
            .dec => switch (comptime spec.mode) {
                .exact => self.intToDec(Src, arg, ret_layout),
                .try_unsafe => self.intToDecTry(Src, arg, ret_layout),
                .wrap, .trunc, .@"try" => unreachable, // no LowLevel int-to-Dec conversion op has these modes
            },
        };
    }

    fn floatToNumeric(self: *LirInterpreter, comptime spec: numeric_conversion.Conversion, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        const Src = comptime spec.src.ZigType();
        return switch (comptime spec.dst.class()) {
            .int => switch (comptime spec.mode) {
                .trunc => self.floatToInt(Src, spec.dst.ZigType(), arg, ret_layout),
                .try_unsafe => self.floatToIntTry(Src, spec.dst.ZigType(), arg, ret_layout),
                .exact, .wrap, .@"try" => unreachable, // no LowLevel float-to-int conversion op has these modes
            },
            .float => switch (comptime spec.mode) {
                .exact => self.floatWiden(Src, spec.dst.ZigType(), arg, ret_layout),
                .wrap => self.floatNarrow(Src, spec.dst.ZigType(), arg, ret_layout),
                .try_unsafe => self.floatNarrowTry(Src, spec.dst.ZigType(), arg, ret_layout),
                .trunc, .@"try" => unreachable, // no LowLevel float-to-float conversion op has these modes
            },
            .dec => unreachable, // no LowLevel conversion op converts a float to Dec
        };
    }

    fn decToNumeric(self: *LirInterpreter, comptime spec: numeric_conversion.Conversion, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        return switch (comptime spec.dst.class()) {
            .int => switch (comptime spec.mode) {
                .trunc => self.decToInt(spec.dst.ZigType(), arg, ret_layout),
                .try_unsafe => self.decToIntTry(spec.dst.ZigType(), arg, ret_layout),
                .exact, .wrap, .@"try" => unreachable, // no LowLevel Dec-to-int conversion op has these modes
            },
            .float => switch (comptime spec.mode) {
                .exact, .wrap => self.decToFloat(spec.dst.ZigType(), arg, ret_layout),
                .try_unsafe => self.decToFloatTry(spec.dst.ZigType(), arg, ret_layout),
                .trunc, .@"try" => unreachable, // no LowLevel Dec-to-float conversion op has these modes
            },
            .dec => unreachable, // no LowLevel conversion op converts Dec to Dec
        };
    }

    /// Render a number as its decimal text.
    fn numberToString(self: *LirInterpreter, comptime spec: numeric_conversion.StringConversion, arg: Value, ret_layout: layout_mod.Idx) Error!Value {
        comptime std.debug.assert(spec.direction == .to_str);
        return switch (comptime spec.num.class()) {
            .int => self.numToStr(spec.num.ZigType(), arg, ret_layout),
            .float => blk: {
                const is_f32 = comptime spec.num == .f32;
                const bits: u64 = if (is_f32) @as(u32, @bitCast(arg.read(f32))) else @bitCast(arg.read(f64));
                break :blk self.rocStrToValue(builtins.str.floatToStrFromBits(bits, is_f32, &self.roc_ops), ret_layout);
            },
            .dec => blk: {
                const dec = RocDec{ .num = arg.read(i128) };
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                break :blk self.rocStrToValue(builtins.dec.to_str(dec, &self.roc_ops), ret_layout);
            },
        };
    }

    fn numToStr(self: *LirInterpreter, comptime T: type, arg: Value, _: layout_mod.Idx) Error!Value {
        comptime std.debug.assert(@typeInfo(T) == .int and @bitSizeOf(T) <= 128);
        var buffer: [40]u8 = undefined;
        const formatted = std.fmt.bufPrint(&buffer, "{d}", .{arg.read(T)}) catch unreachable; // an integer of at most 128 bits has at most 39 digits and a sign
        return try self.makeRocStr(formatted);
    }

    // ── List operation helpers ──

    fn evalListReverse(self: *LirInterpreter, ll: LowLevelEvalInput, list_elems: ListElemSource, list_arg: Value, update_mode: UpdateMode) Error!Value {
        const rl = self.listValue(list_elems, list_arg);
        const info = self.listElemInfo(list_elems);
        const elems_rc = self.builtinListElemRc(list_elems);
        if (info.width == 0) return self.listResult(ll, rl.zeroSizedKeeping(rl.len()));
        var crash_boundary = self.enterCrashBoundary();
        defer crash_boundary.deinit();
        if (crash_boundary.set() != 0) return self.crashError();
        var elem_rc_ctx = self.listElementRcContext(list_elems);
        const result = builtins.list.listReverse(
            rl,
            info.alignment,
            info.width,
            elems_rc,
            if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
            if (elems_rc) &listElementIncref else &builtins.utils.rcNone,
            if (elems_rc) @ptrCast(&elem_rc_ctx) else null,
            if (elems_rc) &listElementDecref else &builtins.utils.rcNone,
            update_mode,
            &builtins.list.copy_fallback,
            &self.roc_ops,
        );
        return self.listResult(ll, result);
    }

    /// Generic integer binary operation.
    fn intBinOp(self: *LirInterpreter, comptime T: type, av: T, bv: T, op: NumOp, checked_op: ?LIR.LowLevel) Error!T {
        return switch (op) {
            .add => if (checked_op) |op_tag|
                checkedIntAdd(T, av, bv) orelse return self.checkedOverflow(op_tag)
            else
                av +% bv,
            .sub => if (checked_op) |op_tag|
                checkedIntSub(T, av, bv) orelse return self.checkedOverflow(op_tag)
            else
                av -% bv,
            .mul => if (checked_op) |op_tag|
                checkedIntMul(T, av, bv) orelse return self.checkedOverflow(op_tag)
            else
                av *% bv,
            .negate => if (checked_op) |op_tag|
                checkedIntNegate(T, av) orelse return self.checkedOverflow(op_tag)
            else
                -%av,
            .abs => if (@typeInfo(T).int.signedness == .signed)
                if (av < 0) (if (checked_op) |op_tag|
                    checkedIntNegate(T, av) orelse return self.checkedOverflow(op_tag)
                else
                    -%av) else av
            else
                av,
            .abs_diff => if (@typeInfo(T).int.signedness == .signed)
                (if (av > bv) av -% bv else bv -% av)
            else
                (if (av > bv) av - bv else bv - av),
            .div, .div_trunc => if (bv != 0) (if (signedMinDivOverflow(T, av, bv)) blk: {
                if (checked_op) |op_tag| return self.checkedOverflow(op_tag);
                break :blk av;
            } else @divTrunc(av, bv)) else 0,
            .rem => if (bv != 0) (if (signedMinDivOverflow(T, av, bv)) 0 else @rem(av, bv)) else 0,
            .mod => if (bv != 0) (if (signedMinDivOverflow(T, av, bv)) 0 else @mod(av, bv)) else 0,
        };
    }

    fn checkedIntAdd(comptime T: type, av: T, bv: T) ?T {
        const result = @addWithOverflow(av, bv);
        if (result[1] != 0) return null;
        return result[0];
    }

    fn checkedIntSub(comptime T: type, av: T, bv: T) ?T {
        const result = @subWithOverflow(av, bv);
        if (result[1] != 0) return null;
        return result[0];
    }

    fn checkedIntMul(comptime T: type, av: T, bv: T) ?T {
        const result = @mulWithOverflow(av, bv);
        if (result[1] != 0) return null;
        return result[0];
    }

    fn intBinOverflows(comptime T: type, av: T, bv: T, operation: CheckedArithmetic.Operation) bool {
        return switch (operation) {
            .add => @addWithOverflow(av, bv)[1] != 0,
            .sub => @subWithOverflow(av, bv)[1] != 0,
            .mul => @mulWithOverflow(av, bv)[1] != 0,
        };
    }

    fn checkedIntNegate(comptime T: type, av: T) ?T {
        const result = @subWithOverflow(@as(T, 0), av);
        if (result[1] != 0) return null;
        return result[0];
    }

    fn signedMinDivOverflow(comptime T: type, av: T, bv: T) bool {
        if (@typeInfo(T).int.signedness != .signed) return false;
        return av == std.math.minInt(T) and bv == -1;
    }

    fn checkedOverflow(self: *LirInterpreter, op: LIR.LowLevel) Error {
        const message = CheckedArithmetic.overflowMessage(op) orelse
            return self.invariantFailedError("LIR/interpreter invariant violated: checked op has no overflow message {s}", .{@tagName(op)});
        return self.triggerCrash(message);
    }

    fn checkedZeroDenominator(self: *LirInterpreter, op: LIR.LowLevel, layout_idx: layout_mod.Idx) Error {
        const message = CheckedArithmetic.zeroDenominatorMessage(op, layout_idx) orelse
            return self.invariantFailedError("LIR/interpreter invariant violated: checked op has no zero denominator message {s}", .{@tagName(op)});
        return self.triggerCrash(message);
    }

    /// Generic float binary operation.
    fn floatBinOp(comptime T: type, av: T, bv: T, op: NumOp) T {
        return switch (op) {
            .add => av + bv,
            .sub => av - bv,
            .mul => av * bv,
            .negate => -av,
            .abs => @abs(av),
            .abs_diff => @abs(av - bv),
            .div => av / bv,
            .div_trunc => @trunc(av / bv),
            .rem, .mod => @rem(av, bv),
        };
    }

    fn callDecBinaryBuiltin(self: *LirInterpreter, comptime func: anytype, av: i128, bv: i128) Error!i128 {
        var crash_boundary = self.enterCrashBoundary();
        defer crash_boundary.deinit();
        if (crash_boundary.set() != 0) return self.crashError();
        return func(RocDec{ .num = av }, RocDec{ .num = bv }, &self.roc_ops);
    }

    /// Dec (fixed-point i128 with 10^18 scale) binary operation.
    fn decBinOp(self: *LirInterpreter, av: i128, bv: i128, op: NumOp, checked_op: ?LIR.LowLevel) Error!i128 {
        return switch (op) {
            .add => if (checked_op) |op_tag|
                checkedIntAdd(i128, av, bv) orelse return self.checkedOverflow(op_tag)
            else
                av +% bv,
            .sub => if (checked_op) |op_tag|
                checkedIntSub(i128, av, bv) orelse return self.checkedOverflow(op_tag)
            else
                av -% bv,
            .negate => -%av,
            .abs => blk: {
                if (checked_op != null and av == std.math.minInt(i128)) {
                    const message = CheckedArithmetic.overflowMessageForLayout(checked_op.?, .dec) orelse unreachable; // the only checked abs op is num_abs_checked, which has a Dec overflow message
                    return self.triggerCrash(message);
                }
                break :blk if (av < 0) -%av else av;
            },
            .abs_diff => if (av > bv) av -% bv else bv -% av,
            .mul => blk: {
                const result = RocDec.mulWithOverflow(RocDec{ .num = av }, RocDec{ .num = bv });
                if (result.has_overflowed) return self.triggerCrash("Decimal multiplication overflowed!");
                break :blk result.value.num;
            },
            .div => self.callDecBinaryBuiltin(builtins.dec.divC, av, bv),
            .div_trunc => self.callDecBinaryBuiltin(builtins.dec.divTruncC, av, bv),
            .rem => self.callDecBinaryBuiltin(builtins.dec.remC, av, bv),
            .mod => self.callDecBinaryBuiltin(builtins.dec.modC, av, bv),
        };
    }

    /// Generic comparison operation.
    fn cmpOp(comptime T: type, av: T, bv: T, op: CmpOp) bool {
        return switch (op) {
            .eq => av == bv,
            .lt => av < bv,
            .lte => av <= bv,
            .gt => av > bv,
            .gte => av >= bv,
        };
    }

    fn cmpOrder(comptime T: type, av: T, bv: T) u8 {
        if (av == bv) return 2; // Same
        if (av < bv) return 1; // Before
        return 0; // After
    }

    fn shiftOp(comptime T: type, av: T, amount: u8, op: ShiftOp) T {
        const Bits = std.math.Log2Int(T);
        const max_bits = @typeInfo(T).int.bits;
        // The shift count is taken modulo the bit width, matching every backend.
        const shift: Bits = @intCast(amount % max_bits);
        return switch (op) {
            .shl => av << shift,
            .shr => av >> shift,
            .shr_zf => blk: {
                const U = @Int(.unsigned, max_bits);
                break :blk @bitCast(@as(U, @bitCast(av)) >> shift);
            },
        };
    }

    fn bitwiseOp(comptime T: type, av: T, bv: T, op: BitwiseOp) T {
        return switch (op) {
            .@"and" => av & bv,
            .@"or" => av | bv,
            .xor => av ^ bv,
            .not => ~av,
        };
    }

    fn bitCount(comptime T: type, av: T, op: BitCountOp) u8 {
        return switch (op) {
            .count_ones => @popCount(av),
            .count_leading_zeros => @clz(av),
            .count_trailing_zeros => @ctz(av),
        };
    }

    // String operations

    // Layout helpers

    fn readPointerInt(self: *const LirInterpreter, value: Value) usize {
        return self.layoutRuntime().readPointerInt(value);
    }

    /// Storage for one pointer-sized integer outside interpreter scratch, for
    /// a value that is copied into frame storage while the cell is live.
    const PointerIntCell = struct {
        bytes: [@sizeOf(usize)]u8 align(@alignOf(usize)) = undefined,
    };

    fn pointerIntCellValue(self: *const LirInterpreter, cell: *PointerIntCell, raw_ptr: usize) Value {
        const value = Value{ .ptr = &cell.bytes };
        self.layoutRuntime().writePointerInt(value, raw_ptr);
        return value;
    }

    fn readBoxedDataPointer(self: *const LirInterpreter, boxed: Value) ?[*]u8 {
        return self.layoutRuntime().readBoxedDataPointer(boxed);
    }

    fn writeBoxedDataPointer(self: *const LirInterpreter, boxed: Value, data_ptr: ?[*]u8) void {
        self.layoutRuntime().writeBoxedDataPointer(boxed, data_ptr);
    }

    const ResolvedStructBase = struct {
        value: Value,
        layout: layout_mod.Idx,
    };

    fn resolveStructBaseValue(
        self: *LirInterpreter,
        struct_val: Value,
        struct_layout: layout_mod.Idx,
    ) ResolvedStructBase {
        const struct_layout_val = self.layout_store.getLayout(struct_layout);
        switch (struct_layout_val.tag) {
            .box => {
                const inner_layout = struct_layout_val.getIdx();
                const inner_layout_val = self.layout_store.getLayout(inner_layout);
                if (inner_layout_val.tag != .struct_) {
                    self.invariantFailed(
                        "LIR/interpreter invariant violated: field projection source layout {d} boxes non-struct layout {d}",
                        .{ @backingInt(struct_layout), @backingInt(inner_layout) },
                    );
                }
                const data_ptr = self.readBoxedDataPointer(struct_val) orelse self.invariantFailed(
                    "LIR/interpreter invariant violated: boxed struct layout {d} had null data pointer for inner layout {d}",
                    .{ @backingInt(struct_layout), @backingInt(inner_layout) },
                );
                return .{
                    .value = .{ .ptr = data_ptr },
                    .layout = inner_layout,
                };
            },
            .struct_ => return .{
                .value = struct_val,
                .layout = struct_layout,
            },
            .scalar,
            .box_of_zst,
            .list,
            .list_of_zst,
            .closure,
            .erased_callable,
            .zst,
            .hole,
            .tag_union,
            .ptr,
            .dynamic,
            => self.invariantFailed(
                "LIR/interpreter invariant violated: field projection source layout {d} is not a struct or boxed struct",
                .{@backingInt(struct_layout)},
            ),
        }
    }

    /// Callers and workers share an exact ABI: a call's result already has
    /// the representation of the statement's target.
    fn checkCallResultLayout(self: *LirInterpreter, actual_layout: layout_mod.Idx, expected_layout: layout_mod.Idx) Error!void {
        const actual = self.layout_store.runtimeRepresentationLayoutIdx(actual_layout);
        const expected = self.layout_store.runtimeRepresentationLayoutIdx(expected_layout);
        if (actual != expected and !try self.layout_store.acceptsAtHoles(self.allocator, actual, expected))
            return self.invariantFailedError("call result ABI differs from its worker: {d} to {d}", .{ @backingInt(actual), @backingInt(expected) });
    }

    fn coerceExplicitRefValueToLayout(
        self: *LirInterpreter,
        value: Value,
        actual_layout: layout_mod.Idx,
        expected_layout: layout_mod.Idx,
    ) Error!Value {
        return try self.layoutRuntime().coerceExplicitRefValueToLayout(self.valueHooks(), value, actual_layout, expected_layout);
    }

    fn getLayout(self: *LirInterpreter, idx: layout_mod.Idx) Layout {
        return self.layout_store.getLayout(idx);
    }

    fn evalBoxUnbox(self: *LirInterpreter, boxed: Value, ret_layout: layout_mod.Idx) Error!Value {
        if (ret_layout == .zst) return Value.zst;

        const data_ptr = self.readBoxedDataPointer(boxed) orelse return Value.zst;
        const result = try self.alloc(ret_layout);
        const size = self.helper.sizeOf(ret_layout);
        if (size > 0) {
            result.copyFrom(.{ .ptr = data_ptr }, size);
        }

        return result;
    }

    fn evalBoxPrepareUpdate(self: *LirInterpreter, boxed: Value, ret_layout: layout_mod.Idx, unique_args: u64) Error!Value {
        const ret_layout_val = self.layout_store.getLayout(ret_layout);
        switch (ret_layout_val.tag) {
            .box_of_zst => return try self.layoutRuntime().allocBoxOfZstValue(self.valueHooks(), ret_layout),
            .box => {
                const box_info = self.layoutRuntime().boxAllocInfo(self.valueHooks(), ret_layout_val);
                const data_ptr = self.readBoxedDataPointer(boxed) orelse {
                    const result = try self.alloc(ret_layout);
                    self.writeBoxedDataPointer(result, null);
                    return result;
                };

                if (box_info.elem_size == 0 or (unique_args & 1) != 0 or builtins.utils.isUnique(data_ptr, &self.roc_ops)) {
                    const result = try self.alloc(ret_layout);
                    self.writeBoxedDataPointer(result, data_ptr);
                    return result;
                }

                const fresh = try self.allocRocDataWithRc(
                    box_info.elem_size,
                    box_info.elem_alignment,
                    box_info.contains_rc,
                );
                @memcpy(fresh[0..box_info.elem_size], data_ptr[0..box_info.elem_size]);

                if (box_info.contains_rc) {
                    self.performBuiltinInternalRc(
                        "interpreter.box_prepare_update.payload_incref",
                        .incref,
                        .{ .ptr = fresh },
                        box_info.elem_layout,
                        1,
                    );
                }

                self.performBuiltinInternalRc(
                    "interpreter.box_prepare_update.input_decref",
                    .decref,
                    boxed,
                    ret_layout,
                    1,
                );

                const result = try self.alloc(ret_layout);
                self.writeBoxedDataPointer(result, fresh);
                return result;
            },
            .scalar,
            .list,
            .list_of_zst,
            .struct_,
            .closure,
            .erased_callable,
            .zst,
            .hole,
            .tag_union,
            .ptr,
            .dynamic,
            => return error.RuntimeError,
        }
    }

    fn evalBoxPrepareOverwrite(self: *LirInterpreter, boxed: Value, ret_layout: layout_mod.Idx, unique_args: u64) Error!Value {
        const ret_layout_val = self.layout_store.getLayout(ret_layout);
        switch (ret_layout_val.tag) {
            .box_of_zst => return try self.layoutRuntime().allocBoxOfZstValue(self.valueHooks(), ret_layout),
            .box => {
                const box_info = self.layoutRuntime().boxAllocInfo(self.valueHooks(), ret_layout_val);
                const data_ptr = self.readBoxedDataPointer(boxed) orelse {
                    const result = try self.alloc(ret_layout);
                    self.writeBoxedDataPointer(result, null);
                    return result;
                };

                if (box_info.elem_size == 0 or (unique_args & 1) != 0 or builtins.utils.isUnique(data_ptr, &self.roc_ops)) {
                    if (box_info.elem_size != 0 and box_info.contains_rc) {
                        self.performBuiltinInternalRc(
                            "interpreter.box_prepare_overwrite.payload_decref",
                            .decref,
                            .{ .ptr = data_ptr },
                            box_info.elem_layout,
                            1,
                        );
                    }
                    const result = try self.alloc(ret_layout);
                    self.writeBoxedDataPointer(result, data_ptr);
                    return result;
                }

                self.performBuiltinInternalRc(
                    "interpreter.box_prepare_overwrite.input_decref",
                    .decref,
                    boxed,
                    ret_layout,
                    1,
                );

                const fresh = try self.allocRocDataWithRc(
                    box_info.elem_size,
                    box_info.elem_alignment,
                    box_info.contains_rc,
                );

                const result = try self.alloc(ret_layout);
                self.writeBoxedDataPointer(result, fresh);
                return result;
            },
            .scalar,
            .list,
            .list_of_zst,
            .struct_,
            .closure,
            .erased_callable,
            .zst,
            .hole,
            .tag_union,
            .ptr,
            .dynamic,
            => return error.RuntimeError,
        }
    }

    fn evalErasedCaptureLoad(self: *LirInterpreter, capture_ptr: Value, ret_layout: layout_mod.Idx) Error!Value {
        if (ret_layout == .zst) return Value.zst;

        const result = try self.alloc(ret_layout);
        const size = self.helper.sizeOf(ret_layout);
        if (size > 0) {
            const raw_capture_ptr = self.readPointerInt(capture_ptr);
            if (builtin.mode == .debug and raw_capture_ptr == 0) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: erased capture load received a null capture pointer for non-ZST layout {d}",
                    .{@backingInt(ret_layout)},
                );
            }
            result.copyFrom(.{ .ptr = @ptrFromInt(raw_capture_ptr) }, size);
        }

        return result;
    }

    /// ptr_alloca: reserve a zeroed cell for the ptr layout's element and
    /// yield its address. The running frame is the top of `frame_stack`, so
    /// the cell is released with that frame, the procedure lifetime LIR gives
    /// `ptr_alloca` cells.
    fn evalPtrAlloca(self: *LirInterpreter, ret_layout: layout_mod.Idx) Error!Value {
        const ret_layout_val = self.layout_store.getLayout(ret_layout);
        if (builtin.mode == .debug and ret_layout_val.tag != .ptr) {
            self.invariantFailed(
                "LIR/interpreter invariant violated: ptr_alloca target had layout {s}, expected ptr",
                .{@tagName(ret_layout_val.tag)},
            );
        }
        const sa = self.helper.sizeAlignOf(ret_layout_val.getIdx());
        const cell_size = @max(sa.size, 1);
        const slot = (try self.frame_stack.alloc(cell_size, .fromByteUnits(sa.alignment.toByteUnits())))[0..cell_size];
        // Zero-filled, so the cell reads as null holes until written.
        @memset(slot, 0);
        const result = try self.alloc(ret_layout);
        self.layoutRuntime().writePointerInt(result, @intFromPtr(slot.ptr));
        return result;
    }

    /// box_box: copy payload into heap (rc=1), frame stack, or scoped arena
    /// according to explicit `alloc_storage`.
    fn evalBoxBox(
        self: *LirInterpreter,
        arg: Value,
        ret_layout: layout_mod.Idx,
        alloc_storage: LIR.AllocStorage,
        arena: ?*builtins.scoped_arena.ScopedArena,
        stack_box_ptr: ?[*]u8,
    ) Error!Value {
        if (alloc_storage == .heap) {
            return self.layoutRuntime().boxBox(self.valueHooks(), arg, ret_layout);
        }
        const ret_layout_val = self.layout_store.getLayout(ret_layout);
        if (ret_layout_val.tag == .box_of_zst) return try self.layoutRuntime().allocBoxOfZstValue(self.valueHooks(), ret_layout);
        const box_info = self.layoutRuntime().boxAllocInfo(self.valueHooks(), ret_layout_val);
        const data_ptr = switch (alloc_storage) {
            .heap => unreachable, // handled above
            .stack_frame => blk: {
                self.has_non_heap_allocs = true;
                break :blk stack_box_ptr orelse unreachable; // frameSlotIndex pre-reserves a reusable slot for every .stack_frame box statement
            },
            .scoped_arena => try self.allocFromScopedArena(arena, @max(box_info.elem_size, 1), @max(box_info.elem_alignment, 1)),
        };
        if (box_info.elem_size > 0) {
            @memcpy(data_ptr[0..box_info.elem_size], arg.ptr[0..box_info.elem_size]);
        }
        const boxed = try self.alloc(ret_layout);
        self.writeBoxedDataPointer(boxed, data_ptr);
        return boxed;
    }

    /// box_alloc_zeroed: a box_box whose payload is all zeroes—cell in heap
    /// (rc=1), frame stack, or scoped arena with a zero-filled payload (so any
    /// box fields inside read as null).
    fn evalBoxAllocZeroed(
        self: *LirInterpreter,
        ret_layout: layout_mod.Idx,
        alloc_storage: LIR.AllocStorage,
        arena: ?*builtins.scoped_arena.ScopedArena,
        stack_box_ptr: ?[*]u8,
    ) Error!Value {
        const ret_layout_val = self.layout_store.getLayout(ret_layout);
        if (ret_layout_val.tag == .box_of_zst) return try self.layoutRuntime().allocBoxOfZstValue(self.valueHooks(), ret_layout);

        const box_info = self.layoutRuntime().boxAllocInfo(self.valueHooks(), ret_layout_val);
        const data_ptr = switch (alloc_storage) {
            .heap => try self.allocRocDataWithRc(box_info.elem_size, box_info.elem_alignment, box_info.contains_rc),
            .stack_frame => blk: {
                self.has_non_heap_allocs = true;
                break :blk stack_box_ptr orelse unreachable; // frameSlotIndex pre-reserves a reusable slot for every .stack_frame box statement
            },
            .scoped_arena => try self.allocFromScopedArena(arena, @max(box_info.elem_size, 1), @max(box_info.elem_alignment, 1)),
        };
        if (box_info.elem_size > 0) {
            @memset(data_ptr[0..box_info.elem_size], 0);
        }
        if (builtin.mode == .debug) {
            try self.inflight_zeroed_box_payloads.put(self.allocator, @intFromPtr(data_ptr), {});
        }
        const boxed = try self.alloc(ret_layout);
        self.writeBoxedDataPointer(boxed, data_ptr);
        return boxed;
    }

    /// ptr_store: copy sizeOf(value layout) bytes from the value into *ptr.
    fn evalPtrStore(self: *LirInterpreter, ptr_val: Value, value: Value, value_layout: layout_mod.Idx) Error!Value {
        const size = self.helper.sizeOf(value_layout);
        if (size > 0) {
            const raw_ptr = self.readPointerInt(ptr_val);
            if (builtin.mode == .debug and raw_ptr == 0) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: ptr_store received a null pointer for non-ZST layout {d}",
                    .{@backingInt(value_layout)},
                );
            }
            const dest: [*]u8 = @ptrFromInt(raw_ptr);
            @memcpy(dest[0..size], value.ptr[0..size]);
            if (builtin.mode == .debug) {
                _ = self.inflight_zeroed_box_payloads.remove(raw_ptr);
            }
        }
        return Value.zst;
    }

    /// ptr_load: copy sizeOf(target layout) bytes out of *ptr.
    fn evalPtrLoad(self: *LirInterpreter, ptr_val: Value, ret_layout: layout_mod.Idx) Error!Value {
        if (ret_layout == .zst) return Value.zst;

        const result = try self.alloc(ret_layout);
        const size = self.helper.sizeOf(ret_layout);
        if (size > 0) {
            const raw_ptr = self.readPointerInt(ptr_val);
            if (builtin.mode == .debug and raw_ptr == 0) {
                self.invariantFailed(
                    "LIR/interpreter invariant violated: ptr_load received a null pointer for non-ZST layout {d}",
                    .{@backingInt(ret_layout)},
                );
            }
            result.copyFrom(.{ .ptr = @ptrFromInt(raw_ptr) }, size);
        }
        return result;
    }

    /// ptr_cast: identity bits (box(T) -> ptr(T) or ptr -> ptr).
    fn evalPtrCast(self: *LirInterpreter, ptr_val: Value, ret_layout: layout_mod.Idx) Error!Value {
        const result = try self.alloc(ret_layout);
        self.layoutRuntime().writePointerInt(result, self.readPointerInt(ptr_val));
        return result;
    }

    // ── `.boxy` dynamic values (design.md "`.boxy` Runtime Lowering") ──
    //
    // A dynamic local's slot holds the address of its bytes, which its
    // descriptor describes. Everything except the operations below treats it
    // as that one pointer-sized word.

    fn readAddress(value: Value) [*]u8 {
        return @ptrFromInt(value.read(usize));
    }

    /// Set dynamic local `local`'s address.
    fn bindDynAddress(frame: *Frame, local: LocalId, address: [*]u8) void {
        var cell: usize = @intFromPtr(address);
        frame.setLocal(local, .{ .ptr = @ptrCast(&cell) });
    }

    /// The address of dynamic local `local`'s bytes.
    fn dynAddress(self: *LirInterpreter, frame: *const Frame, local: LocalId) Error![*]u8 {
        return readAddress(try self.getLocalChecked(frame, local));
    }

    /// The address of a local's bytes: a dynamic local's storage, or a
    /// closed local's slot.
    fn localBytes(self: *LirInterpreter, frame: *const Frame, local: LocalId) Error![*]u8 {
        const value = try self.getLocalChecked(frame, local);
        return if (self.store.getLocal(local).dyn != null) readAddress(value) else value.ptr;
    }

    fn localWord(self: *LirInterpreter, frame: *const Frame, local: LocalId) Error!usize {
        return (try self.getLocalChecked(frame, local)).read(usize);
    }

    /// The descriptor an `opaque_ptr` descriptor local holds.
    fn descAt(self: *LirInterpreter, frame: *const Frame, desc_local: LocalId) Error!*const TypeDesc {
        const word = try self.localWord(frame, desc_local);
        if (word == 0) return self.invariantFailedError("LIR/interpreter invariant violated: descriptor local {d} is null", .{@backingInt(desc_local)});
        return @ptrFromInt(word);
    }

    /// The static data an `opaque_ptr` plan local addresses.
    fn planAt(self: *LirInterpreter, frame: *const Frame, comptime T: type, plan_local: LocalId) Error!*const T {
        const word = try self.localWord(frame, plan_local);
        if (word == 0) return self.invariantFailedError("LIR/interpreter invariant violated: plan local {d} is null", .{@backingInt(plan_local)});
        return @ptrFromInt(word);
    }

    /// The value of an index operand: the immediate, or the `u32` local
    /// holding it.
    fn indexAt(self: *LirInterpreter, frame: *const Frame, index: LIR.DynIndex) Error!u32 {
        return switch (index) {
            .immediate => |value| value,
            .local => |local| (try self.getLocalChecked(frame, local)).read(u32),
        };
    }

    /// The descriptor of dynamic local `local`.
    fn localDesc(self: *LirInterpreter, frame: *const Frame, local: LocalId) Error!*const TypeDesc {
        const dyn = self.store.getLocal(local).dyn orelse return self.invariantFailedError(
            "LIR/interpreter invariant violated: local {d} is not dynamic",
            .{@backingInt(local)},
        );
        return self.descAt(frame, dyn.desc);
    }

    /// A nominal shares its backing's layout; field and tag lookups read the
    /// backing's entries.
    fn backingDesc(desc: *const TypeDesc) *const TypeDesc {
        var current = desc;
        while (current.kind == .nominal) current = current.child.?;
        return current;
    }

    /// Where a closed local's bytes live in its frame.
    fn closedStorage(frame: *const Frame, local: LocalId) [*]u8 {
        const index = frame.slotIndex(local);
        if (frame.storage_sizes[index] == 0) return boxy.walk.zeroSizedPtr();
        return frame.storage + frame.storage_offsets[index];
    }

    /// The value of a closed local whose bytes are at `bytes`.
    fn closedValueAt(frame: *const Frame, local: LocalId, bytes: [*]u8) Value {
        return if (frame.storage_sizes[frame.slotIndex(local)] == 0) Value.zst else .{ .ptr = bytes };
    }

    /// Where a statement writes `target`'s bytes in place.
    fn targetStorage(self: *LirInterpreter, frame: *const Frame, target: LocalId) Error![*]u8 {
        if (self.store.getLocal(target).dyn != null) return self.dynAddress(frame, target);
        return closedStorage(frame, target);
    }

    /// Complete a write a statement made into `target`'s storage.
    fn finishResultStorage(self: *LirInterpreter, frame: *Frame, stmt_id: CFStmtId, target: LocalId, storage: [*]u8) Error!void {
        if (self.store.getLocal(target).dyn != null) return;
        try self.setLocalChecked(frame, stmt_id, target, closedValueAt(frame, target, storage), false);
    }

    /// The result storage a call to a procedure with a dynamic result
    /// passes: the target's own bytes.
    fn callResultStorage(self: *LirInterpreter, frame: *const Frame, target: LocalId) Error![*]u8 {
        return self.targetStorage(frame, target);
    }

    /// Write `desc.size` bytes from `src` into dynamic local `local`.
    fn writeDynLocal(self: *LirInterpreter, frame: *const Frame, local: LocalId, src: [*]const u8) Error!void {
        boxy.walk.copy(try self.localDesc(frame, local), try self.dynAddress(frame, local), src);
    }

    /// Write a dynamic or closed target from the bytes at `src`.
    fn writeTargetBytes(self: *LirInterpreter, frame: *Frame, stmt_id: CFStmtId, target: LocalId, src: [*]u8) Error!void {
        if (self.store.getLocal(target).dyn != null) return self.writeDynLocal(frame, target, src);
        try self.setLocalChecked(frame, stmt_id, target, closedValueAt(frame, target, src), false);
    }

    /// `set_local` where either side is dynamic: the value's bytes are copied.
    fn copyLocalBytes(self: *LirInterpreter, frame: *Frame, stmt_id: CFStmtId, target: LocalId, value: LocalId) Error!void {
        if (self.store.getLocal(target).dyn) |dyn| {
            if (dyn.storage == .view) {
                return self.invariantFailedError("LIR/interpreter invariant violated: set_local wrote view local {d}", .{@backingInt(target)});
            }
        }
        try self.writeTargetBytes(frame, stmt_id, target, try self.localBytes(frame, value));
    }

    fn dynIncref(self: *LirInterpreter, frame: *const Frame, local: LocalId, count: u32) Error!void {
        boxy.walk.incref(try self.localDesc(frame, local), try self.dynAddress(frame, local), @intCast(count), &self.roc_ops);
    }

    fn dynDecref(self: *LirInterpreter, frame: *const Frame, local: LocalId) Error!void {
        boxy.walk.decref(try self.localDesc(frame, local), try self.dynAddress(frame, local), &self.roc_ops);
    }

    const CallArgs = struct {
        values: []Value,
        layouts: []layout_mod.Idx,
        relocations: []const TailCallRelocation = &.{},
    };

    /// The arguments of a direct call to `callee`. A dynamic parameter
    /// receives the address of its argument's bytes: a dynamic argument's
    /// address, or a closed argument's slot. A frame-replacing call also
    /// records the bytes those addresses name, which move with the call.
    fn prepareCallArgs(
        self: *LirInterpreter,
        frame: *const Frame,
        callee: *const LirProcSpec,
        arg_locals: LirStore.StoreSpanBorrow(LocalId, "local_ids"),
        plan: LIR.FrameCall,
    ) Error!CallArgs {
        const values = try self.collectLocalValues(frame, arg_locals);
        const layouts = try self.localLayouts(arg_locals);
        const params = self.store.getLocalSpan(callee.args);
        // A count mismatch is reported when the callee's activation begins.
        if (params.len != arg_locals.len) return .{ .values = values, .layouts = layouts };
        var relocations: std.ArrayList(TailCallRelocation) = .empty;
        for (0..arg_locals.len) |i| {
            const arg_local = GuardedList.at(arg_locals, i);
            const arg = self.store.getLocal(arg_local);
            const param = self.store.getLocal(GuardedList.at(params, i));
            if (param.dyn == null) {
                if (arg.dyn != null) {
                    return self.invariantFailedError(
                        "LIR/interpreter invariant violated: dynamic local {d} passed to a closed parameter of proc {d}",
                        .{ @backingInt(arg_local), callee.name.raw() },
                    );
                }
                continue;
            }
            var size: u32 = undefined;
            var alignment: u32 = undefined;
            if (arg.dyn != null) {
                if (plan != .relocate) continue;
                const desc = try self.localDesc(frame, arg_local);
                size = desc.size;
                alignment = desc.alignment;
            } else {
                const sa = self.helper.sizeAlignOf(arg.layout_idx);
                size = sa.size;
                alignment = @intCast(sa.alignment.toByteUnits());
                const cell = try self.alloc(.opaque_ptr);
                cell.write(usize, @intFromPtr(if (values[i].isZst()) boxy.walk.zeroSizedPtr() else values[i].ptr));
                values[i] = cell;
                layouts[i] = param.layout_idx;
            }
            if (plan == .relocate) {
                if (size != 0) {
                    try relocations.append(self.evalAllocator(), .{ .arg = @intCast(i), .size = size, .alignment = alignment });
                } else {
                    const cell = try self.alloc(.opaque_ptr);
                    cell.write(usize, @intFromPtr(boxy.walk.zeroSizedPtr()));
                    values[i] = cell;
                }
            }
        }
        return .{ .values = values, .layouts = layouts, .relocations = relocations.items };
    }

    /// Enter an `erased_record` procedure through the uniform erased ABI.
    fn callErasedRecordProc(
        self: *LirInterpreter,
        proc_id: LirProcSpecId,
        proc_spec: LirProcSpec,
        capture: [*]u8,
        ret: ?[*]u8,
        args: ?[*]const u8,
        reuse: ?[*]u8,
    ) Error!void {
        const params = self.store.getLocalSpan(proc_spec.args);
        const capture_param = proc_spec.erased_capture_arg.get() orelse return self.invariantFailedError(
            "LIR/interpreter invariant violated: erased_record proc {d} has no capture parameter",
            .{@backingInt(proc_id)},
        );
        const proc_args = try self.evalAllocator().alloc(Value, params.len);
        const proc_arg_layouts = try self.evalAllocator().alloc(layout_mod.Idx, params.len);
        var explicit_count: usize = 0;
        for (0..params.len) |i| {
            const param_id = GuardedList.at(params, i);
            const param = self.store.getLocal(param_id);
            proc_arg_layouts[i] = param.layout_idx;
            if (param_id == capture_param) {
                const cell = try self.alloc(.opaque_ptr);
                cell.write(usize, @intFromPtr(capture));
                proc_args[i] = cell;
                continue;
            }
            if (proc_spec.erased_reuse_arg != .none and param_id == proc_spec.erased_reuse_arg.get().?) {
                const cell = try self.alloc(param.layout_idx);
                cell.write(usize, @intFromPtr(reuse));
                proc_args[i] = cell;
                continue;
            }
            explicit_count += 1;
            if (param.dyn != null) {
                const cell = try self.alloc(.opaque_ptr);
                cell.write(usize, if (args) |bytes| @intFromPtr(bytes) else @intFromPtr(boxy.walk.zeroSizedPtr()));
                proc_args[i] = cell;
            } else if (self.helper.sizeOf(param.layout_idx) == 0) {
                proc_args[i] = Value.zst;
            } else {
                const bytes = args orelse return self.invariantFailedError(
                    "LIR/interpreter invariant violated: erased_record proc {d} expected an argument record",
                    .{@backingInt(proc_id)},
                );
                proc_args[i] = .{ .ptr = @constCast(bytes) };
            }
        }
        if (explicit_count > 1) {
            return self.invariantFailedError(
                "LIR/interpreter invariant violated: erased_record proc {d} has {d} explicit parameters",
                .{ @backingInt(proc_id), explicit_count },
            );
        }
        if (proc_spec.dyn_result != .none) {
            self.pending_dyn_result = ret orelse boxy.walk.zeroSizedPtr();
            _ = try self.evalProcById(proc_id, proc_args, proc_arg_layouts);
            return;
        }
        const result = try self.evalProcById(proc_id, proc_args, proc_arg_layouts);
        const ret_size = self.helper.sizeOf(proc_spec.ret_layout);
        // A procedure that left a call pending returns no value.
        if (ret_size > 0 and !self.hasPendingCall()) {
            const ret_ptr = ret orelse return self.invariantFailedError(
                "LIR/interpreter invariant violated: erased_record proc {d} returned a non-ZST result without result storage",
                .{@backingInt(proc_id)},
            );
            @memcpy(ret_ptr[0..ret_size], result.value.ptr[0..ret_size]);
        }
    }

    /// A list operation a `.boxy` generic body emits: its last argument is
    /// the element descriptor, and dynamic arguments and results are read and
    /// written through their addresses.
    fn execDynElemLowLevel(self: *LirInterpreter, frame: *Frame, stmt_id: CFStmtId, assign: anytype) Error!void {
        const all_args = self.store.getLocalSpan(assign.args);
        if (all_args.len == 0) {
            return self.invariantFailedError("LIR/interpreter invariant violated: {s} with an element descriptor has no arguments", .{@tagName(assign.op)});
        }
        const arg_count = all_args.len - 1;
        const elem_desc = try self.descAt(frame, GuardedList.at(all_args, arg_count));
        const values = try self.evalAllocator().alloc(Value, arg_count);
        const layouts = try self.evalAllocator().alloc(layout_mod.Idx, arg_count);
        for (0..arg_count) |i| {
            const local = GuardedList.at(all_args, i);
            const value = try self.getLocalChecked(frame, local);
            values[i] = if (self.store.getLocal(local).dyn != null) .{ .ptr = readAddress(value) } else value;
            layouts[i] = self.store.getLocal(local).layout_idx;
        }
        const target_dynamic = self.store.getLocal(assign.target).dyn != null;
        const extra = self.store.stmtRowOrDefault(assign.extra);
        const value = try self.evalLowLevel(.{
            .op = assign.op,
            .args = values,
            .arg_layouts = layouts,
            .ret_layout = self.store.getLocal(assign.target).layout_idx,
            .unique_args = extra.unique_args,
            .interchangeable = extra.interchangeable,
            .elem_desc = elem_desc,
            .ret_desc = if (target_dynamic) try self.localDesc(frame, assign.target) else null,
        });
        if (target_dynamic) return self.writeDynLocal(frame, assign.target, value.ptr);
        try self.setLocalChecked(frame, stmt_id, assign.target, value, false);
    }

    /// Place every `frame`-storage dynamic local of the running procedure in
    /// one region of the frame stack, released when the activation ends.
    fn dynFrameAlloc(self: *LirInterpreter, frame: *Frame) Error!void {
        var size: usize = 0;
        var alignment: u32 = 1;
        for (frame.dyn_frame_slots) |slot| {
            const local = GuardedList.at(frame.locals, slot);
            const desc = try self.localDesc(frame, local);
            if (self.store.localDyn(local).?.storage == .frame_callable) {
                size = std.mem.alignForward(usize, size, frame_callable_prefix) + frameClosureBytes(desc);
                alignment = @max(alignment, frame_callable_prefix);
                continue;
            }
            if (desc.size == 0) continue;
            size = std.mem.alignForward(usize, size, desc.alignment) + desc.size;
            alignment = @max(alignment, desc.alignment);
        }
        const region = try self.frame_stack.alloc(@max(size, 1), .fromByteUnits(alignment));
        var offset: usize = 0;
        for (frame.dyn_frame_slots) |slot| {
            const local = GuardedList.at(frame.locals, slot);
            const desc = try self.localDesc(frame, local);
            if (self.store.localDyn(local).?.storage == .frame_callable) {
                // A frame closure's storage; the local is its data pointer.
                offset = std.mem.alignForward(usize, offset, frame_callable_prefix);
                bindDynAddress(frame, local, region + offset + frame_callable_prefix);
                offset += frameClosureBytes(desc);
                continue;
            }
            if (desc.size == 0) {
                bindDynAddress(frame, local, boxy.walk.zeroSizedPtr());
                continue;
            }
            offset = std.mem.alignForward(usize, offset, desc.alignment);
            bindDynAddress(frame, local, region + offset);
            offset += desc.size;
        }
    }

    fn requireDynTarget(self: *LirInterpreter, target: ?LocalId, op: LIR.DynOp) Error!LocalId {
        return target orelse self.invariantFailedError("LIR/interpreter invariant violated: dyn {s} has no target", .{@tagName(op)});
    }

    /// Write a pointer-sized word (a descriptor, name, dictionary, or
    /// callable) to `target`.
    fn setWordTarget(self: *LirInterpreter, frame: *Frame, stmt_id: CFStmtId, target: LocalId, word: usize) Error!void {
        var cell: usize = word;
        try self.setLocalChecked(frame, stmt_id, target, .{ .ptr = @ptrCast(&cell) }, false);
    }

    /// Write a scalar result to a closed `target`.
    fn setScalarTarget(self: *LirInterpreter, frame: *Frame, stmt_id: CFStmtId, target: LocalId, comptime T: type, scalar: T) Error!void {
        const value = try self.alloc(self.store.getLocal(target).layout_idx);
        value.write(T, scalar);
        try self.setLocalChecked(frame, stmt_id, target, value, false);
    }

    /// A component address: a `view` target takes it, a closed target loads
    /// the component's bytes.
    fn setComponentTarget(self: *LirInterpreter, frame: *Frame, stmt_id: CFStmtId, target: LocalId, address: [*]u8) Error!void {
        if (self.store.getLocal(target).dyn) |dyn| {
            if (dyn.storage == .view) {
                bindDynAddress(frame, target, address);
            } else {
                try self.writeDynLocal(frame, target, address);
            }
            return;
        }
        try self.setLocalChecked(frame, stmt_id, target, closedValueAt(frame, target, address), false);
    }

    fn recordFields(self: *LirInterpreter, desc: *const TypeDesc) Error!*const TypeDesc {
        const backing = backingDesc(desc);
        if (backing.kind != .record and backing.kind != .tuple) {
            return self.invariantFailedError("LIR/interpreter invariant violated: field of a {s} descriptor", .{@tagName(backing.kind)});
        }
        return backing;
    }

    fn fieldBySemanticIndex(self: *LirInterpreter, desc: *const TypeDesc, semantic_index: u32) Error!*const boxy.Field {
        const record = try self.recordFields(desc);
        if (semantic_index >= record.count) {
            return self.invariantFailedError("LIR/interpreter invariant violated: field {d} of a {d}-field descriptor", .{ semantic_index, record.count });
        }
        return record.fieldBySemanticIndex(semantic_index);
    }

    fn variantAt(self: *LirInterpreter, desc: *const TypeDesc, discriminant: u32) Error!struct { union_desc: *const TypeDesc, variant: *const boxy.Variant } {
        const union_desc = backingDesc(desc);
        if (union_desc.kind != .tag_union) {
            return self.invariantFailedError("LIR/interpreter invariant violated: tag of a {s} descriptor", .{@tagName(union_desc.kind)});
        }
        if (discriminant >= union_desc.count) {
            return self.invariantFailedError("LIR/interpreter invariant violated: discriminant {d} of a {d}-variant union", .{ discriminant, union_desc.count });
        }
        return .{ .union_desc = union_desc, .variant = &union_desc.variants()[discriminant] };
    }

    /// The offset of argument `index` of `variant` within the union's bytes.
    fn variantPayloadOffset(self: *LirInterpreter, variant: *const boxy.Variant, index: u32) Error!u32 {
        if (index >= variant.payload_count) {
            return self.invariantFailedError("LIR/interpreter invariant violated: argument {d} of a {d}-argument tag", .{ index, variant.payload_count });
        }
        if (variant.payload_count == 1) return 0;
        return variant.payload.fieldBySemanticIndex(index).offset;
    }

    fn variantPayloadDesc(variant: *const boxy.Variant, index: u32) *const TypeDesc {
        if (variant.payload_count == 1) return variant.payload;
        return variant.payload.fieldBySemanticIndex(index).desc;
    }

    /// Move the value at `src` into the component slot `desc` describes,
    /// boxing it when the slot is a recursive type's box.
    fn writeComponent(self: *LirInterpreter, desc: *const TypeDesc, slot: [*]u8, src: [*]const u8) Error!void {
        if (desc.kind != .recursive_box) {
            @memcpy(slot[0..desc.size], src[0..desc.size]);
            return;
        }
        const payload = desc.child.?;
        const word: usize = if (payload.size == 0) 0 else blk: {
            const data = try self.allocRocDataWithRc(payload.size, payload.alignment, payload.containsRefcounted());
            @memcpy(data[0..payload.size], src[0..payload.size]);
            break :blk @intFromPtr(data);
        };
        @as(*align(1) usize, @ptrCast(slot)).* = word;
    }

    fn writeDiscriminant(desc: *const TypeDesc, bytes: [*]u8, discriminant: u32) void {
        const at = bytes + desc.discriminant_offset;
        switch (desc.discriminant_size) {
            0 => {},
            1 => at[0] = @intCast(discriminant),
            2 => std.mem.writeInt(u16, at[0..2], @intCast(discriminant), .little),
            4 => std.mem.writeInt(u32, at[0..4], discriminant, .little),
            8 => std.mem.writeInt(u64, at[0..8], discriminant, .little),
            else => unreachable, // the compiler only produces 0, 1, 2, 4, or 8
        }
    }

    fn execDyn(self: *LirInterpreter, frame: *Frame, stmt_id: CFStmtId, target_or_null: ?LocalId, op: LIR.DynOp) Error!void {
        if (op == .frame_alloc) return self.dynFrameAlloc(frame);
        const target = try self.requireDynTarget(target_or_null, op);
        switch (op) {
            .frame_alloc => unreachable, // handled above
            .table_entry => |entry| {
                const table: [*]const u8 = @ptrFromInt(try self.localWord(frame, entry.table));
                const word = std.mem.readInt(usize, table[LIR.tableEntryOffset(entry.index, @sizeOf(usize))..][0..@sizeOf(usize)], builtin.cpu.arch.endian());
                if (self.store.getLocal(target).layout_idx == .u32) {
                    // A field's or variant's position: the word's low 32 bits.
                    try self.setScalarTarget(frame, stmt_id, target, u32, @truncate(word));
                } else {
                    try self.setWordTarget(frame, stmt_id, target, word);
                }
            },
            .copy => |c| {
                const desc = try self.descAt(frame, c.desc);
                const src = try self.localBytes(frame, c.src);
                if (self.store.getLocal(target).dyn != null) {
                    boxy.walk.copy(desc, try self.dynAddress(frame, target), src);
                } else {
                    try self.setLocalChecked(frame, stmt_id, target, closedValueAt(frame, target, src), false);
                }
            },
            .field_addr => |f| {
                const field = try self.fieldBySemanticIndex(try self.descAt(frame, f.desc), try self.indexAt(frame, f.field_index));
                try self.setComponentTarget(frame, stmt_id, target, boxy.compiled.componentAddr(field.desc, (try self.localBytes(frame, f.base)) + field.offset));
            },
            .list_item_addr => |e| {
                const elem = try self.descAt(frame, e.elem_desc);
                const list = valueToRocList(.{ .ptr = try self.localBytes(frame, e.list) });
                const index = (try self.getLocalChecked(frame, e.index)).read(u64);
                const address = if (elem.size == 0) boxy.walk.zeroSizedPtr() else list.bytes.? + @as(usize, @intCast(index)) * elem.size;
                try self.setComponentTarget(frame, stmt_id, target, address);
            },
            .box_payload_addr => |b| {
                const payload = try self.descAt(frame, b.desc);
                const address = boxy.compiled.boxPayloadAddr(payload, @ptrCast(@alignCast(try self.localBytes(frame, b.box))));
                try self.setComponentTarget(frame, stmt_id, target, address);
            },
            .tag_discriminant => |t| {
                const desc = backingDesc(try self.descAt(frame, t.desc));
                if (desc.kind != .tag_union and desc.kind != .bool) {
                    return self.invariantFailedError("LIR/interpreter invariant violated: discriminant of a {s} descriptor", .{@tagName(desc.kind)});
                }
                try self.setScalarTarget(frame, stmt_id, target, u32, desc.readDiscriminant(try self.localBytes(frame, t.base)));
            },
            .tag_payload_addr => |t| {
                const address = boxy.compiled.tagPayloadAddr(try self.descAt(frame, t.desc), try self.localBytes(frame, t.base), t.payload_index, &self.roc_ops);
                try self.setComponentTarget(frame, stmt_id, target, address);
            },
            .record => |r| {
                const record = try self.recordFields(try self.descAt(frame, r.desc));
                const fields = self.store.getLocalSpan(r.fields);
                const dst = try self.targetStorage(frame, target);
                @memset(dst[0..record.size], 0);
                for (0..fields.len) |i| {
                    const field = try self.fieldBySemanticIndex(record, @intCast(i));
                    try self.writeComponent(field.desc, dst + field.offset, try self.localBytes(frame, GuardedList.at(fields, i)));
                }
                try self.finishResultStorage(frame, stmt_id, target, dst);
            },
            .record_update => |u| {
                const values_span = self.store.getLocalSpan(u.values);
                const values = try self.allocator.alloc([*]const u8, values_span.len);
                defer self.allocator.free(values);
                for (values, 0..) |*value, i| value.* = try self.localBytes(frame, GuardedList.at(values_span, i));
                const desc = try self.descAt(frame, u.desc);
                const plan: [*]const u32 = @ptrCast(try self.planAt(frame, u32, u.plan));
                const dst = try self.targetStorage(frame, target);
                boxy.compiled.updateRecord(try self.descAt(frame, u.base_desc), try self.localBytes(frame, u.base), desc, dst, plan, values, &self.roc_ops);
                try self.finishResultStorage(frame, stmt_id, target, dst);
            },
            .tag => |t| {
                const found = try self.variantAt(try self.descAt(frame, t.desc), try self.indexAt(frame, t.discriminant));
                const payloads = self.store.getLocalSpan(t.payloads);
                if (payloads.len != found.variant.payload_count) {
                    return self.invariantFailedError("LIR/interpreter invariant violated: tag with {d} payloads for {d} arguments", .{ payloads.len, found.variant.payload_count });
                }
                const dst = try self.targetStorage(frame, target);
                @memset(dst[0..found.union_desc.size], 0);
                for (0..payloads.len) |i| {
                    const offset = try self.variantPayloadOffset(found.variant, @intCast(i));
                    try self.writeComponent(variantPayloadDesc(found.variant, @intCast(i)), dst + offset, try self.localBytes(frame, GuardedList.at(payloads, i)));
                }
                writeDiscriminant(found.union_desc, dst, found.variant.discriminant);
                try self.finishResultStorage(frame, stmt_id, target, dst);
            },
            .list => |l| {
                const elem = try self.descAt(frame, l.elem_desc);
                const elems = self.store.getLocalSpan(l.elems);
                const list: RocList = if (elems.len == 0)
                    canonicalZstList(0)
                else if (elem.size == 0)
                    canonicalZstList(elems.len)
                else blk: {
                    const data = try self.allocRocDataWithRc(elem.size * elems.len, elem.alignment, elem.containsRefcounted());
                    for (0..elems.len) |i| {
                        @memcpy((data + i * elem.size)[0..elem.size], (try self.localBytes(frame, GuardedList.at(elems, i)))[0..elem.size]);
                    }
                    break :blk .{ .bytes = data, .length = elems.len, .capacity_or_alloc_ptr = RocList.encodeCapacity(elems.len) };
                };
                const dst = try self.targetStorage(frame, target);
                @memcpy(dst[0..@sizeOf(RocList)], std.mem.asBytes(&list));
                try self.finishResultStorage(frame, stmt_id, target, dst);
            },
            .slot_alloc => |s| {
                const payload = try self.descAt(frame, s.desc);
                const word: usize = if (payload.size == 0) 0 else blk: {
                    const data = try self.allocRocDataWithRc(payload.size, payload.alignment, payload.containsRefcounted());
                    @memset(data[0..payload.size], 0);
                    // Its payload holds no value until `slot_store` fills it.
                    if (builtin.mode == .debug) try self.inflight_zeroed_box_payloads.put(self.allocator, @intFromPtr(data), {});
                    break :blk @intFromPtr(data);
                };
                const dst = try self.targetStorage(frame, target);
                @as(*align(1) usize, @ptrCast(dst)).* = word;
                try self.finishResultStorage(frame, stmt_id, target, dst);
            },
            .slot_store => |s| {
                const payload = try self.descAt(frame, s.desc);
                const word = @as(*align(1) const usize, @ptrCast(try self.localBytes(frame, s.slot))).*;
                if (payload.size != 0) {
                    const data: [*]u8 = @ptrFromInt(word);
                    @memcpy(data[0..payload.size], (try self.localBytes(frame, s.value))[0..payload.size]);
                    if (builtin.mode == .debug) _ = self.inflight_zeroed_box_payloads.remove(word);
                }
                const dst = try self.targetStorage(frame, target);
                @as(*align(1) usize, @ptrCast(dst)).* = word;
                try self.finishResultStorage(frame, stmt_id, target, dst);
            },
            .box => |b| {
                const payload = try self.descAt(frame, b.desc);
                const dst = try self.targetStorage(frame, target);
                boxy.compiled.buildBox(payload, @ptrCast(@alignCast(dst)), try self.localBytes(frame, b.payload), &self.roc_ops);
                try self.finishResultStorage(frame, stmt_id, target, dst);
            },
            .eq => |e| {
                const desc = try self.descAt(frame, e.desc);
                const lhs = try self.localBytes(frame, e.lhs);
                const rhs = try self.localBytes(frame, e.rhs);
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const equal = boxy.walk.eq(desc, lhs, rhs, &self.roc_ops);
                try self.setScalarTarget(frame, stmt_id, target, u8, @intFromBool(equal));
            },
            .hash => |h| {
                const desc = try self.descAt(frame, h.desc);
                const seed = @as(*align(1) const u64, @ptrCast(try self.localBytes(frame, h.hasher))).*;
                const value = try self.localBytes(frame, h.value);
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const next = boxy.walk.hash(desc, seed, value, &self.roc_ops);
                try self.setScalarTarget(frame, stmt_id, target, u64, next);
            },
            .inspect => |i| {
                const desc = try self.descAt(frame, i.desc);
                const names: ?*const boxy.desc.Names = @ptrFromInt(try self.localWord(frame, i.names));
                const value = try self.localBytes(frame, i.value);
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                const rendered = boxy.walk.inspect(desc, names, value, &self.roc_ops);
                try self.setLocalChecked(frame, stmt_id, target, try self.rocStrToValue(rendered, self.store.getLocal(target).layout_idx), false);
            },
            .view => |v| try self.setComponentTarget(frame, stmt_id, target, @ptrFromInt(try self.localWord(frame, v.address))),
            .adapt => |a| {
                const plan = try self.planAt(frame, boxy.desc.AdaptPlan, a.plan);
                const src = try self.localBytes(frame, a.src);
                const dst = try self.targetStorage(frame, target);
                var crash_boundary = self.enterCrashBoundary();
                defer crash_boundary.deinit();
                if (crash_boundary.set() != 0) return self.crashError();
                boxy.compiled.adapt(plan, dst, src, &self.roc_ops);
                try self.finishResultStorage(frame, stmt_id, target, dst);
            },
            .closure => |c| if (c.frame) |storage| {
                const record = try self.localBytes(frame, c.capture);
                const record_desc: *const boxy.TypeDesc = @ptrFromInt(@as(*const usize, @ptrCast(@alignCast(record))).*);
                const data = try self.localBytes(frame, storage);
                @as(*isize, @ptrCast(@alignCast(data - @sizeOf(usize)))).* = builtins.utils.REFCOUNT_FRAME;
                self.writeInterpreterClosure(data, c.proc, record, record_desc, null);
                try self.setWordTarget(frame, stmt_id, target, @intFromPtr(data));
            } else {
                const record = try self.localBytes(frame, c.capture);
                const record_desc: *const boxy.TypeDesc = @ptrFromInt(@as(*const usize, @ptrCast(@alignCast(record))).*);
                const reuse: ?[*]u8 = if (c.reuse) |reuse_local| blk: {
                    const word = @as(*align(1) const usize, @ptrCast(try self.localBytes(frame, reuse_local))).*;
                    break :blk if (word == 0) null else @ptrFromInt(word);
                } else null;
                // A transferred allocation is repacked in place when it is
                // one of this interpreter's closures with a descriptor-
                // described capture, unique, and large enough; its old
                // capture is released first. Any other transfer is released.
                const data_ptr: [*]u8 = if (reuse) |old| repack: {
                    const payload = builtins.erased_callable.payloadPtr(old);
                    if (@intFromPtr(payload.callable_fn_ptr) == @intFromPtr(&interpreterErasedCallableTrampoline)) {
                        const context = erasedCallableInterpreterContextFromPayload(old);
                        const old_record = erasedCallableInterpreterCaptureValuePtr(old);
                        const capacity = @as(*align(1) const usize, @ptrCast(old_record + @sizeOf(usize))).*;
                        if (context.interpreter == self and context.drop_kind == @backingInt(ErasedCallableCaptureDrop.desc) and
                            record_desc.size <= capacity and (c.reuse_unique or builtins.utils.isUnique(old, &self.roc_ops)))
                        {
                            boxy.walk.captureDrop(old_record, &self.roc_ops);
                            context.proc_id = @backingInt(c.proc);
                            @memcpy(old_record[0..record_desc.size], record[0..record_desc.size]);
                            @as(*align(1) usize, @ptrCast(old_record + @sizeOf(usize))).* = capacity;
                            break :repack old;
                        }
                    }
                    const fresh = try self.allocInterpreterClosure(c.proc, record, record_desc);
                    builtins.erased_callable.decref(old, &self.roc_ops);
                    break :repack fresh;
                } else try self.allocInterpreterClosure(c.proc, record, record_desc);
                try self.setWordTarget(frame, stmt_id, target, @intFromPtr(data_ptr));
            },
            .call_erased => |c| {
                const closure_word = @as(*align(1) const usize, @ptrCast(try self.localBytes(frame, c.closure))).*;
                if (closure_word == 0) {
                    return self.invariantFailedError("LIR/interpreter invariant violated: call_erased of null closure local {d}", .{@backingInt(c.closure)});
                }
                const closure: [*]u8 = @ptrFromInt(closure_word);
                const args: ?[*]const u8 = if (c.args) |args_local| try self.localBytes(frame, args_local) else null;
                const ret = try self.targetStorage(frame, target);
                const ret_size = try self.targetSize(frame, target);
                if (c.deferred) {
                    if (self.hasPendingCall()) {
                        return self.invariantFailedError("LIR/interpreter invariant violated: deferred an erased call while another was pending", .{});
                    }
                    const owned_args: ?[]const u8 = if (c.args) |args_local| owned: {
                        const size = try self.targetSize(frame, args_local);
                        try self.pending_storage.resize(self.allocator, size);
                        @memcpy(self.pending_storage.items, args.?[0..size]);
                        break :owned self.pending_storage.items;
                    } else null;
                    self.pending_dyn = .{ .closure = closure, .args = owned_args, .transfer = c.reuse_closure };
                    // The target holds no value until whoever makes the
                    // pending call writes it.
                    if (!drivesHere(frame, c.drive)) {
                        if (self.store.getLocal(target).dyn == null) frame.setLocal(target, try self.poisonUninitializedValue(self.store.getLocal(target).layout_idx));
                        return;
                    }
                } else {
                    // An owned call transfers the closure allocation as the
                    // callee's reuse input.
                    try self.invokeErasedInto(closure, if (ret_size == 0) null else ret, args, if (c.reuse_closure) closure else null);
                }
                if (self.hasPendingCall()) try self.drivePendingInto(ret, ret_size);
                try self.finishResultStorage(frame, stmt_id, target, ret);
            },
        }
    }

    // ═══════════════════════════════════════════════════════════════════
};

test "interpreter float NaN mode preserves runtime payloads and normalizes compile-time results" {
    const RuntimeHostEnv = @import("runtime_host.zig");
    const allocator = std.testing.allocator;

    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();
    var runtime_env = RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();

    const f32_local = try store.addLocal(.{ .layout_idx = .f32 });
    const f32_ret = try store.addCFStmt(.{ .ret = .{ .value = f32_local } }, .test_fixture);
    const f32_body = try store.addCFStmt(.{ .assign_literal = .{
        .target = f32_local,
        .value = .{ .f32_literal = @bitCast(@as(u32, 0xffc1_2345)) },
        .next = f32_ret,
    } }, .test_fixture);
    const f32_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = LIR.LocalSpan.empty(),
        .body = .some(f32_body),
        .ret_layout = .f32,
        .frame_locals = try store.addLocalSpan(&.{f32_local}),
    }, .none);

    const f64_local = try store.addLocal(.{ .layout_idx = .f64 });
    const f64_ret = try store.addCFStmt(.{ .ret = .{ .value = f64_local } }, .test_fixture);
    const f64_body = try store.addCFStmt(.{ .assign_literal = .{
        .target = f64_local,
        .value = .{ .f64_literal = @bitCast(@as(u64, 0xfff9_2345_6789_abcd)) },
        .next = f64_ret,
    } }, .test_fixture);
    const f64_proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = LIR.LocalSpan.empty(),
        .body = .some(f64_body),
        .ret_layout = .f64,
        .frame_locals = try store.addLocalSpan(&.{f64_local}),
    }, .none);

    var static_strings = try Interpreter.buildStaticStrings(allocator, &store);
    defer static_strings.deinit();
    var interpreter = try Interpreter.init(allocator, &store, &layouts, static_strings.view(), runtime_env.get_ops());
    defer interpreter.deinit();

    const f32_result = try interpreter.eval(.{ .proc_id = f32_proc, .ret_layout = .f32 });
    try std.testing.expectEqual(@as(u32, 0xffc1_2345), f32_result.value.read(u32));
    const f64_result = try interpreter.eval(.{ .proc_id = f64_proc, .ret_layout = .f64 });
    try std.testing.expectEqual(@as(u64, 0xfff9_2345_6789_abcd), f64_result.value.read(u64));
}

test "interpreter evaluates explicit static data by compact id" {
    const RuntimeHostEnv = @import("runtime_host.zig");
    const allocator = std.testing.allocator;

    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();
    var runtime_env = RuntimeHostEnv.init(allocator);
    defer runtime_env.deinit();

    var static_value: u64 = 0xCAFE_BABE_D00D_F00D;
    var static_addresses = std.ArrayList(usize).empty;
    defer static_addresses.deinit(allocator);
    const static_data_id: LIR.StaticDataId = @fromBackingInt(@intCast(@as(u32, @intCast(static_addresses.items.len))));
    try static_addresses.append(allocator, @intFromPtr(&static_value));

    const result_local = try store.addLocal(.{ .layout_idx = .u64 });
    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = result_local } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_literal = .{
        .target = result_local,
        .value = .{ .static_data = .{ .id = static_data_id } },
        .next = ret_stmt,
    } }, .test_fixture);
    const frame_locals = try store.addLocalSpan(&.{result_local});
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = LIR.LocalSpan.empty(),
        .body = .some(body),
        .ret_layout = .u64,
        .frame_locals = frame_locals,
    }, .none);

    var static_strings = try Interpreter.buildStaticStrings(allocator, &store);
    defer static_strings.deinit();
    var interpreter = try Interpreter.init(allocator, &store, &layouts, static_strings.view(), runtime_env.get_ops());
    defer interpreter.deinit();
    interpreter.setStaticData(static_addresses.items);

    const result = try interpreter.eval(.{ .proc_id = proc, .ret_layout = .u64 });
    try std.testing.expectEqual(static_value, result.value.read(u64));
}

test "interpreter turns a compiler host allocation failure into a Roc crash" {
    const CompilerHost = @import("compiler_host.zig");
    const allocator = std.testing.allocator;

    var store = LirStore.init(allocator);
    defer store.deinit();
    var layouts = try layout_mod.Store.init(allocator, base.target.TargetUsize.native);
    defer layouts.deinit();
    const list_layout = try layouts.insertList(.u8);

    const capacity = try store.addLocal(.{ .layout_idx = .u64 });
    const list = try store.addLocal(.{ .layout_idx = list_layout });
    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = list } }, .test_fixture);
    const with_capacity = try store.addCFStmt(.{ .assign_low_level = .{
        .target = list,
        .op = .list_with_capacity,
        .rc_effect = try store.addRcEffect(base.LowLevel.list_with_capacity.rcEffect()),
        .args = try store.addLocalSpan(&.{capacity}),
        .next = ret_stmt,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_literal = .{
        .target = capacity,
        .value = .{ .i64_literal = .{ .value = 64, .layout_idx = .u64 } },
        .next = with_capacity,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = LIR.LocalSpan.empty(),
        .body = .some(body),
        .ret_layout = list_layout,
        .frame_locals = try store.addLocalSpan(&.{ capacity, list }),
    }, .none);

    // Every allocation the host attempts fails, so it must unwind the
    // evaluation instead of returning to the builtin that asked.
    var failing = std.testing.FailingAllocator.init(allocator, .{ .fail_index = 0 });
    var host = CompilerHost.init(failing.allocator());
    defer host.deinit();

    var static_strings = try Interpreter.buildStaticStrings(allocator, &store);
    defer static_strings.deinit();
    var interpreter = try Interpreter.init(allocator, &store, &layouts, static_strings.view(), host.ops());
    defer interpreter.deinit();
    host.bindInterpreter(&interpreter);

    try std.testing.expectError(error.Crash, interpreter.eval(.{ .proc_id = proc, .ret_layout = list_layout }));
    try std.testing.expectEqualStrings("ran out of memory", interpreter.getCrashMessage());
}
