//! Frame builder for prologue/epilogue generation.
//!
//! **DeferredFrameBuilder** serves the deferred prologue pattern where the function
//! body is generated first to determine which callee-saved registers are used,
//! then the prologue is prepended. It takes a bitmask of registers and uses
//! MOV-based saves at fixed RBP offsets.
//! Used by: `compileProcSpec`

const std = @import("std");
const invariant = @import("base").invariant;
const arm_exidx = @import("object/arm_exidx.zig");
const Allocator = std.mem.Allocator;

const stack_probe_page_size: u32 = 0x1000;

const eh_frame = @import("object/eh_frame.zig");
const FrameState = eh_frame.FrameState;

/// The frame states a function's prologue, epilogue and frame-replacing
/// exits leave at each instruction boundary where the state changes, at
/// offsets into the emit buffer (`eh_frame.FrameMark`). Unwind tables are
/// written from them.
pub const FrameMarks = struct {
    list: std.ArrayListUnmanaged(eh_frame.FrameMark) = .empty,

    pub fn deinit(self: *FrameMarks, gpa: Allocator) void {
        self.list.deinit(gpa);
    }

    /// From `offset` on, the frame is in `state`.
    pub fn note(self: *FrameMarks, gpa: Allocator, offset: usize, state: FrameState) Allocator.Error!void {
        try self.list.append(gpa, .{ .offset = @intCast(offset), .state = state });
    }
};

/// The frame state of a function's body once its prologue has run: the
/// caller's frame pointer and the return address sit at the frame's base,
/// and the callee-saved registers are in their slots. On x86_64 the CFA is
/// always 16 bytes above the frame pointer; on AArch64 the frame pointer is
/// the frame's bottom, so it is the frame's size below the CFA. On arm32 the
/// prologue realigns the stack pointer, so only the copy it stores 8 bytes
/// above the frame pointer gives the CFA, and the registers' places are
/// counted from the frame pointer.
pub fn framedState(isa: eh_frame.Isa, frame_size: u32) FrameState {
    return switch (isa) {
        .x86_64 => .{ .cfa_base = .fp, .cfa_offset = 16, .fp = .{ .at_cfa = -16 }, .ra = .{ .at_cfa = -8 }, .callee_saved = true },
        .aarch64 => .{
            .cfa_base = .fp,
            .cfa_offset = @intCast(frame_size),
            .fp = .{ .at_cfa = -@as(i32, @intCast(frame_size)) },
            .ra = .{ .at_cfa = 8 - @as(i32, @intCast(frame_size)) },
            .callee_saved = true,
        },
        .arm32 => .{
            .cfa_base = .{ .stored = .{ .reg = isa.fp(), .offset = 8 } },
            .cfa_offset = 0,
            .fp = .{ .at_reg = .{ .reg = isa.fp(), .offset = 0 } },
            .ra = .{ .at_reg = .{ .reg = isa.fp(), .offset = 4 } },
            .callee_saved = true,
        },
    };
}

/// The frame state once the frame is gone and the CFA is the stack pointer
/// plus `cfa_offset`: the frame pointer and the callee-saved registers hold
/// the caller's values again, and the return address is where the call
/// left it (above the stack pointer on x86_64, in the link register on
/// AArch64 and arm32) unless `ra` says otherwise.
pub fn unframedState(isa: eh_frame.Isa, cfa_offset: i32) FrameState {
    var state = FrameState.entry(isa);
    state.cfa_offset = cfa_offset;
    return state;
}

/// Policy for whether a function frame should establish a dedicated frame pointer.
pub const FramePointerPolicy = enum {
    /// Always establish a frame pointer in prologue/epilogue.
    always,
    /// Omit frame pointer when no locals or callee-saved slots require frame-relative access.
    omit_if_possible,

    /// Target-default frame pointer policy.
    pub fn forTarget(comptime _: anytype) FramePointerPolicy {
        // Current backend policy is explicit and centralized:
        // all supported targets always use a frame pointer today.
        return .always;
    }

    /// Resolve whether this function must establish a frame pointer.
    pub fn usesFramePointer(self: FramePointerPolicy, stack_size: u32, callee_saved_mask: u32) bool {
        return switch (self) {
            .always => true,
            .omit_if_possible => stack_size > 0 or callee_saved_mask != 0,
        };
    }
};

/// DeferredFrameBuilder - For the mask-based pattern where body is generated first.
///
/// Used when you don't know which callee-saved registers will be used until
/// after generating the function body. The prologue is generated after the body
/// and prepended to the code. Uses MOV-based saves at fixed RBP-relative offsets.
///
/// Usage:
/// ```zig
/// // 1. Generate function body (tracks callee_saved_used)
/// // 2. Create builder and emit prologue
/// var builder = DeferredFrameBuilder(Emit).init();
/// builder.setCalleeSavedMask(codegen.callee_saved_used);
/// builder.setStackSize(@intCast(-codegen.stack_offset));
/// _ = try builder.emitPrologue(&emit);
/// // 3. Prepend prologue to body
/// ```
///
/// Callers: compileProcSpec, x86_64/CodeGen, aarch64/CodeGen, arm32/CodeGen
pub fn DeferredFrameBuilder(comptime EmitType: type) type {
    const machine_abi = EmitType.code_abi;
    const isa = machine_abi.isa();
    const is_windows = machine_abi.isWindows();

    const GeneralReg = EmitType.GeneralReg;
    const CC = EmitType.CC;

    // Architecture-specific callee-saved register definitions
    const CalleeSavedInfo = switch (isa) {
        .arm32 => Arm32CalleeSavedInfo(GeneralReg),
        .x86_64 => X86_64CalleeSavedInfo(is_windows, GeneralReg),
        .aarch64 => Aarch64CalleeSavedInfo(GeneralReg),
    };

    return struct {
        const Self = @This();

        /// Bitmask of callee-saved registers that need to be saved/restored.
        /// On x86_64: bits correspond to GeneralReg enum values
        /// On aarch64: bits correspond to GeneralReg enum values
        /// On arm32: bits correspond to GeneralReg encodings (`listBit`)
        callee_saved_mask: u32 = 0,

        /// Stack space needed for local variables (in bytes).
        /// This does NOT include space for callee-saved registers.
        stack_size: u32 = 0,

        /// AArch64-only register that should hold the caller's stack-argument
        /// base, which is the value of SP on callee entry. Deferred AArch64
        /// prologues set FP to the bottom of the allocated frame, so incoming
        /// stack arguments are at FP + actual_stack_alloc rather than a fixed
        /// FP offset.
        caller_stack_arg_base_reg: ?GeneralReg = null,

        /// LIR requires this proc's native stack frame to be probed if it is at
        /// least one page. Large actual frames are probed regardless; this bit
        /// records the explicit aggregate-safety contract from LIR.
        stack_probe_required: bool = false,

        /// Frame-pointer strategy for this function.
        frame_pointer_policy: FramePointerPolicy = FramePointerPolicy.forTarget(machine_abi),

        /// Bytes of caller-allocated argument block this function removes
        /// from the stack when it returns. An internal Roc procedure owns the
        /// block holding its stack-passed arguments, so a tail call can
        /// replace that block with the next callee's.
        callee_pop: u32 = 0,

        /// Whether code outside this function can enter it by an indirect
        /// branch (design.md "Branch Target Identification"). On a target
        /// that uses BTI the prologue then starts with a landing pad.
        indirect_entry: bool = false,

        /// Computed values (set by emitPrologue, used by emitEpilogue)
        actual_stack_alloc: u32 = 0,

        /// Where to record the frame states this builder's sequences leave;
        /// none for code no unwind table describes.
        marks: ?struct { list: *FrameMarks, gpa: Allocator } = null,

        const eh_isa: eh_frame.Isa = switch (isa) {
            .x86_64 => .x86_64,
            .aarch64 => .aarch64,
            .arm32 => .arm32,
        };

        /// Record each frame state this builder's sequences leave in `list`.
        pub fn setMarks(self: *Self, list: *FrameMarks, gpa: Allocator) void {
            self.marks = .{ .list = list, .gpa = gpa };
        }

        /// From the current end of `emit`'s code on, the frame is in `state`.
        fn mark(self: *const Self, emit: *const EmitType, state: FrameState) Allocator.Error!void {
            const sink = self.marks orelse return;
            try sink.list.note(sink.gpa, emit.buf.items.len, state);
        }

        /// Initialize a new frame builder with default settings.
        pub fn init() Self {
            return Self{};
        }

        /// Set how many bytes of incoming argument block the epilogue pops.
        pub fn setCalleePop(self: *Self, bytes: u32) void {
            self.callee_pop = bytes;
        }

        /// Set the callee-saved registers that need to be saved/restored.
        /// The mask is a bitmask where bit N indicates register N should be saved.
        pub fn setCalleeSavedMask(self: *Self, mask: u32) void {
            self.callee_saved_mask = mask;
        }

        /// Declare that code outside this function can enter it by an
        /// indirect branch.
        pub fn setIndirectEntry(self: *Self, indirect_entry: bool) void {
            self.indirect_entry = indirect_entry;
        }

        /// Set the stack space needed for local variables.
        pub fn setStackSize(self: *Self, size: u32) void {
            self.stack_size = size;
        }

        /// Ask the AArch64 prologue to materialize the caller's stack-argument
        /// base into a callee-saved register. The caller is responsible for
        /// marking that register as used so the normal callee-saved save/restore
        /// path preserves the incoming value before this prologue overwrites it.
        pub fn setCallerStackArgBaseReg(self: *Self, reg: GeneralReg) void {
            switch (isa) {
                .x86_64, .arm32 => {
                    invariant("{s}", .{"caller stack-argument base register is only meaningful on aarch64"});
                },
                .aarch64 => {},
            }
            self.caller_stack_arg_base_reg = reg;
        }

        pub fn setStackProbeRequired(self: *Self, required: bool) void {
            self.stack_probe_required = required;
        }

        /// Override the frame-pointer strategy for this function.
        pub fn setFramePointerPolicy(self: *Self, policy: FramePointerPolicy) void {
            self.frame_pointer_policy = policy;
        }

        /// Whether this frame must establish a frame pointer.
        pub fn usesFramePointer(self: *const Self) bool {
            return self.frame_pointer_policy.usesFramePointer(self.stack_size, self.callee_saved_mask);
        }

        /// Emit function prologue.
        /// Returns the initial stack_offset for use with stack slot allocation.
        pub fn emitPrologue(self: *Self, emit: *EmitType) Allocator.Error!i32 {
            if (self.indirect_entry and machine_abi.usesBranchTargetIdentification()) {
                switch (isa) {
                    .aarch64 => try emit.btiC(),
                    .arm32, .x86_64 => unreachable, // no arm32 or x86_64 ABI uses BTI
                }
            }
            if (!self.usesFramePointer()) {
                self.actual_stack_alloc = 0;
                return 0;
            }

            switch (isa) {
                .arm32 => {
                    return self.emitPrologueArm32(emit);
                },
                .x86_64 => {
                    return self.emitPrologueX86_64(emit);
                },
                .aarch64 => {
                    return self.emitPrologueAarch64(emit);
                },
            }
        }

        /// Emit function epilogue.
        pub fn emitEpilogue(self: *Self, emit: *EmitType) Allocator.Error!void {
            if (!self.usesFramePointer()) {
                try self.emitReturn(emit);
                return;
            }

            switch (isa) {
                .arm32 => {
                    return self.emitEpilogueArm32(emit);
                },
                .x86_64 => {
                    return self.emitEpilogueX86_64(emit);
                },
                .aarch64 => {
                    return self.emitEpilogueAarch64(emit);
                },
            }
        }

        /// Return to the caller, removing this function's argument block.
        /// The frame is already gone: the return address is where the call
        /// left it.
        fn emitReturn(self: *const Self, emit: *EmitType) Allocator.Error!void {
            if (self.callee_pop == 0) return emit.ret();
            const pop: i32 = @intCast(self.callee_pop);
            switch (isa) {
                .arm32 => {
                    try emitSpIncrementArm32(emit, self.callee_pop);
                    try self.mark(emit, unframedState(eh_isa, -pop));
                    try emit.ret();
                },
                .x86_64 => {
                    if (std.math.cast(u16, self.callee_pop)) |pop_bytes| {
                        try emit.retImm16(pop_bytes);
                    } else {
                        // r11 (DWARF 11) holds the return address from here.
                        try emit.pop(.R11);
                        var popped = unframedState(eh_isa, 0);
                        popped.ra = .{ .reg = 11 };
                        try self.mark(emit, popped);
                        try emit.addRegImm32(.w64, .RSP, pop);
                        popped.cfa_offset = -pop;
                        try self.mark(emit, popped);
                        try emit.jmpReg(.R11);
                    }
                },
                .aarch64 => {
                    if (self.callee_pop <= 4095) {
                        try emit.addRegRegImm12(.w64, .ZRSP, .ZRSP, @intCast(self.callee_pop));
                    } else {
                        try emit.movRegImm64(.IP0, self.callee_pop);
                        try emit.addRegRegReg(.w64, .ZRSP, .ZRSP, .IP0);
                    }
                    try self.mark(emit, unframedState(eh_isa, -pop));
                    try emit.ret();
                },
            }
        }

        /// AArch64 tail-call exit shared by every frame-replacing call in one
        /// function. On entry `delta_reg` holds the signed distance from this
        /// function's entry stack pointer to the callee's, and `target_reg`
        /// the callee's address. The stack pointer moves from this frame's
        /// base to the callee's entry value in one step, so the argument
        /// block already written for the callee is never below it.
        /// Emit only the callee-saved register restores, for the shared exit
        /// that frame-replacing calls reach before the body's own epilogue.
        pub fn emitRestoreCalleeSaved(self: *const Self, emit: *EmitType) Allocator.Error!void {
            switch (isa) {
                .arm32 => {
                    return self.emitRestoreCalleeSavedArm32(emit);
                },
                .x86_64 => {
                    return self.emitRestoreCalleeSavedX86_64(emit);
                },
                .aarch64 => {
                    return self.emitRestoreCalleeSavedAarch64(emit);
                },
            }
        }

        /// Tear down this frame for a frame-replacing call whose callee's
        /// stack-argument block is `delta` bytes smaller than this
        /// procedure's: restore the callee-saved registers, the frame pointer
        /// and the link register, and move the stack pointer to the callee's
        /// entry value. The caller then emits the direct branch to the callee
        /// and `markTailCallExitAarch64Done`.
        pub fn emitTailCallExitAarch64(self: *Self, emit: *EmitType, delta: i32) Allocator.Error!void {
            switch (isa) {
                .x86_64, .arm32 => @compileError("emitTailCallExitAarch64 is only meaningful on aarch64"),
                .aarch64 => {},
            }
            if (self.actual_stack_alloc == 0) {
                const callee_saved_space: u32 = @intCast(CalleeSavedInfo.AREA_SIZE);
                const total_frame: u32 = 16 + callee_saved_space + self.stack_size;
                self.actual_stack_alloc = CC.alignStackSize(total_frame);
            }
            try self.emitRestoreCalleeSavedAarch64(emit);
            const adjust: i64 = @as(i64, self.actual_stack_alloc) + delta;
            try emit.movRegImm64(.IP0, @bitCast(adjust));
            try emit.ldpSignedOffset(.w64, .FP, .LR, .ZRSP, 0);
            try self.mark(emit, unframedState(eh_isa, @intCast(self.actual_stack_alloc)));
            // The stack pointer is now the callee's entry value: the frame
            // the branch enters is the callee's.
            try emit.addRegRegReg(.w64, .ZRSP, .ZRSP, .IP0);
            try self.mark(emit, unframedState(eh_isa, 0));
        }

        /// Close a teardown `emitTailCallExitAarch64` began, once the caller
        /// has emitted the branch to the callee: code after it belongs to the
        /// frame again.
        pub fn markTailCallExitAarch64Done(self: *Self, emit: *EmitType) Allocator.Error!void {
            try self.mark(emit, framedState(eh_isa, self.actual_stack_alloc));
        }

        // ==================== x86_64 Implementation ====================

        /// Exact byte count of the inline stack-probe loop emitted by
        /// `emitStackProbeX86_64`. Must stay in sync with that emitter—
        /// `calculatePrologueSize` reports it to deferred-prologue patching.
        const stack_probe_loop_size_x86_64: u32 =
            // mov rax, imm32 (always REX.W + C7 + ModRM + imm32 = 7 bytes)
            7 +
            // sub rsp, 0x1000 (REX.W + 81 + ModRM + imm32 = 7 bytes)
            7 +
            // mov [rsp], eax (89 + ModRM + SIB + disp8 = 4 bytes)
            4 +
            // sub eax, 0x1000 (RAX short form: 2D + imm32 = 5 bytes)
            5 +
            // cmp eax, 0x1000 (RAX short form: 3D + imm32 = 5 bytes)
            5 +
            // ja rel32 (0F 87 + rel32 = 6 bytes)
            6 +
            // sub rsp, rax (REX.W + 29 + ModRM = 3 bytes)
            3 +
            // mov [rsp], eax (final probe, 4 bytes)
            4;

        /// True when this frame must probe the stack page-by-page. Direct
        /// stack-pointer movement by at least one page can skip guard pages;
        /// probing is required by LIR for large aggregate frames and is also
        /// emitted for any other large actual frame the backend constructs.
        fn needsStackProbe(self: *const Self, aligned_size: u32) bool {
            const backend_requires_probe = aligned_size >= stack_probe_page_size;
            const lir_requires_probe = self.stack_probe_required and backend_requires_probe;
            return lir_requires_probe or backend_requires_probe;
        }

        fn emitPrologueX86_64(self: *Self, emit: *EmitType) Allocator.Error!i32 {
            // 1. push rbp
            try emit.pushReg(.RBP);
            var state = unframedState(eh_isa, 16);
            state.fp = .{ .at_cfa = -16 };
            try self.mark(emit, state);

            // 2. mov rbp, rsp
            try emit.movRegReg(.w64, .RBP, .RSP);
            state.cfa_base = .fp;
            try self.mark(emit, state);

            // 3. Calculate and allocate stack space
            // CRITICAL: On Windows x64, there's no red zone. We must allocate
            // stack space BEFORE saving callee-saved registers to [RBP-offset].
            // Use full AREA_SIZE because stack_offset is initialized to
            // -CALLEE_SAVED_AREA_SIZE, so locals start after the full reserved area.
            const callee_saved_space: u32 = @intCast(CalleeSavedInfo.AREA_SIZE);
            const total_needed = self.stack_size + callee_saved_space;
            self.actual_stack_alloc = CC.alignStackSize(total_needed);

            if (self.actual_stack_alloc > 0) {
                if (self.needsStackProbe(self.actual_stack_alloc)) {
                    try emitStackProbeX86_64(emit, self.actual_stack_alloc);
                } else {
                    try emit.subRegImm32(.w64, .RSP, @intCast(self.actual_stack_alloc));
                }
            }

            // 4. Save callee-saved registers at fixed RBP offsets
            try self.emitSaveCalleeSavedX86_64(emit);
            try self.mark(emit, framedState(eh_isa, 0));

            // Return initial stack offset (0 for x86_64 since we use negative RBP offsets)
            // Callers use negative offsets from RBP for locals
            return 0;
        }

        /// Emit an inline stack-probe loop. Required for any native frame at
        /// least one page so each guard page is touched in order. A direct
        /// `sub rsp, N` can skip guard pages and yield a delayed fault when a
        /// later access reaches an uncommitted page.
        ///
        /// Layout (must remain byte-exact with `stack_probe_loop_size_x86_64`):
        ///   mov   rax, alloc_size       ; counter—caller-saved on Windows ABI
        /// .loop:
        ///   sub   rsp, 0x1000           ; lower one page
        ///   mov   [rsp], eax            ; touch the new top to commit it
        ///   sub   eax, 0x1000
        ///   cmp   eax, 0x1000
        ///   ja    .loop                 ; rel32—sized in calculatePrologueSize
        ///   sub   rsp, rax              ; allocate remaining bytes
        ///   mov   [rsp], eax            ; probe the final page—MSVC's
        ///                                ; __chkstk probes every page including
        ///                                ; the partial one; without this probe
        ///                                ; the remainder slips past the guard.
        fn emitStackProbeX86_64(emit: *EmitType, alloc_size: u32) Allocator.Error!void {
            const buf_before_emit = emit.buf.items.len;
            try emit.movRegImm32(.RAX, @intCast(alloc_size));
            const loop_start = emit.buf.items.len;
            try emit.subRegImm32(.w64, .RSP, @intCast(stack_probe_page_size));
            try emit.movMemReg(.w32, .RSP, 0, .RAX);
            try emit.subRegImm32(.w32, .RAX, @intCast(stack_probe_page_size));
            try emit.cmpRegImm32(.w32, .RAX, @intCast(stack_probe_page_size));
            // ja loop_start: offset is from end-of-jcc to target.
            const after_ja = emit.buf.items.len + 6; // jccRel32 emits 6 bytes
            const rel: i32 = @intCast(@as(i64, @intCast(loop_start)) - @as(i64, @intCast(after_ja)));
            try emit.jccRel32(.above, rel);
            try emit.subRegReg(.w64, .RSP, .RAX);
            try emit.movMemReg(.w32, .RSP, 0, .RAX);
            std.debug.assert(emit.buf.items.len - buf_before_emit == stack_probe_loop_size_x86_64);
        }

        fn emitEpilogueX86_64(self: *Self, emit: *EmitType) Allocator.Error!void {
            // Recompute if needed (for separate epilogue instances)
            if (self.actual_stack_alloc == 0 and self.stack_size > 0) {
                const callee_saved_space: u32 = @intCast(CalleeSavedInfo.AREA_SIZE);
                const total_needed = self.stack_size + callee_saved_space;
                self.actual_stack_alloc = CC.alignStackSize(total_needed);
            }

            // 1. Restore callee-saved registers
            try self.emitRestoreCalleeSavedX86_64(emit);

            // 2. mov rsp, rbp (restore stack pointer)
            try emit.movRegReg(.w64, .RSP, .RBP);

            // 3. pop rbp
            try emit.popReg(.RBP);
            try self.mark(emit, unframedState(eh_isa, 8));

            // 4. ret
            try self.emitReturn(emit);
            try self.mark(emit, framedState(eh_isa, 0));
        }

        fn emitSaveCalleeSavedX86_64(self: *const Self, emit: *EmitType) Allocator.Error!void {
            for (CalleeSavedInfo.SLOTS) |slot| {
                if ((self.callee_saved_mask & (@as(u32, 1) << @backingInt(slot.reg))) != 0) {
                    try emit.movMemReg(.w64, .RBP, slot.offset, slot.reg);
                }
            }
        }

        fn emitRestoreCalleeSavedX86_64(self: *const Self, emit: *EmitType) Allocator.Error!void {
            for (CalleeSavedInfo.SLOTS) |slot| {
                if ((self.callee_saved_mask & (@as(u32, 1) << @backingInt(slot.reg))) != 0) {
                    try emit.movRegMem(.w64, slot.reg, .RBP, slot.offset);
                }
            }
        }

        // ==================== aarch64 Implementation ====================

        fn emitStackSubAarch64(emit: *EmitType, size: u32) Allocator.Error!void {
            std.debug.assert(size > 0);
            std.debug.assert(size <= stack_probe_page_size);
            if (size == stack_probe_page_size) {
                try emit.subRegRegImm12Shifted(.w64, .ZRSP, .ZRSP, 1, true);
            } else {
                try emit.subRegRegImm12(.w64, .ZRSP, .ZRSP, @intCast(size));
            }
        }

        fn emitStackProbeAarch64(self: *const Self, emit: *EmitType, alloc_size: u32) Allocator.Error!void {
            std.debug.assert(alloc_size >= stack_probe_page_size);
            var remaining = alloc_size;
            while (remaining > 0) {
                const chunk = @min(remaining, stack_probe_page_size);
                try emitStackSubAarch64(emit, chunk);
                remaining -= chunk;
                try self.mark(emit, unframedState(eh_isa, @intCast(alloc_size - remaining)));
                try emit.strRegMemUoff(.w64, .ZRSP, .ZRSP, 0);
            }
        }

        fn emitCallerStackArgBaseAarch64(self: *Self, emit: *EmitType, aligned_frame: u32) Allocator.Error!void {
            const reg = self.caller_stack_arg_base_reg orelse return;
            if (aligned_frame <= 4095) {
                try emit.addRegRegImm12(.w64, reg, .FP, @intCast(aligned_frame));
            } else {
                try emit.movRegImm64(.IP0, aligned_frame);
                try emit.addRegRegReg(.w64, reg, .FP, .IP0);
            }
        }

        fn emitPrologueAarch64(self: *Self, emit: *EmitType) Allocator.Error!i32 {
            // Calculate total frame size.
            // Use the FULL callee-saved area size (not just used pairs) because
            // saves are at fixed offsets: pair 0 at [FP+16], pair 4 at [FP+80], etc.
            const callee_saved_space: u32 = @intCast(CalleeSavedInfo.AREA_SIZE);
            const total_frame: u32 = 16 + callee_saved_space + self.stack_size;
            const aligned_frame = CC.alignStackSize(total_frame);

            // 1. Allocate frame and save FP/LR
            const frame_offset: i32 = @intCast(aligned_frame);
            if (aligned_frame <= 504) {
                // Small frame: stp pre-index (scaled offset fits in i7).
                // No probe needed—frame is smaller than one page.
                const scaled_offset: i7 = @intCast(@divExact(-@as(i32, @intCast(aligned_frame)), 8));
                try emit.stpPreIndex(.w64, .FP, .LR, .ZRSP, scaled_offset);
            } else if (self.needsStackProbe(aligned_frame)) {
                // Probe each guard page before committing the large frame.
                try self.emitStackProbeAarch64(emit, aligned_frame);
                try emit.stpSignedOffset(.w64, .FP, .LR, .ZRSP, 0);
            } else if (aligned_frame <= 4095) {
                // Medium frame (non-Windows, or Windows < one page is impossible here).
                try emit.subRegRegImm12(.w64, .ZRSP, .ZRSP, @intCast(aligned_frame));
                try self.mark(emit, unframedState(eh_isa, frame_offset));
                try emit.stpSignedOffset(.w64, .FP, .LR, .ZRSP, 0);
            } else {
                // Large frame (non-Windows): load size into scratch register, sub from sp.
                try emit.movRegImm64(.IP0, aligned_frame);
                try emit.subRegRegReg(.w64, .ZRSP, .ZRSP, .IP0);
                try self.mark(emit, unframedState(eh_isa, frame_offset));
                try emit.stpSignedOffset(.w64, .FP, .LR, .ZRSP, 0);
            }
            var state = framedState(eh_isa, aligned_frame);
            state.cfa_base = .sp;
            state.callee_saved = false;
            try self.mark(emit, state);

            // 2. mov x29, sp (set frame pointer)
            try emit.movRegReg(.w64, .FP, .ZRSP);
            state.cfa_base = .fp;
            try self.mark(emit, state);

            // 3. Save callee-saved register pairs at fixed FP offsets
            try self.emitSaveCalleeSavedAarch64(emit);
            try self.mark(emit, framedState(eh_isa, aligned_frame));

            // 4. The caller's outgoing stack arguments are above this frame.
            // Materialize their base after saving callee-saved registers so the
            // original value of this register is preserved in the save area.
            try self.emitCallerStackArgBaseAarch64(emit, aligned_frame);

            self.actual_stack_alloc = aligned_frame;

            // Return initial stack offset (positive from FP for aarch64)
            // Locals start after FP/LR (16) + callee-saved area
            return 16 + @as(i32, @intCast(callee_saved_space));
        }

        fn emitEpilogueAarch64(self: *Self, emit: *EmitType) Allocator.Error!void {
            // Recompute if needed (use full callee-saved area size for fixed offsets)
            if (self.actual_stack_alloc == 0) {
                const callee_saved_space: u32 = @intCast(CalleeSavedInfo.AREA_SIZE);
                const total_frame: u32 = 16 + callee_saved_space + self.stack_size;
                self.actual_stack_alloc = CC.alignStackSize(total_frame);
            }

            // 1. Restore callee-saved register pairs
            try self.emitRestoreCalleeSavedAarch64(emit);

            // 2. Restore FP/LR and deallocate frame
            if (self.actual_stack_alloc <= 504) {
                // Small frame: ldp post-index (scaled offset fits in i7)
                const scaled_offset: i7 = @intCast(@divExact(@as(i32, @intCast(self.actual_stack_alloc)), 8));
                try emit.ldpPostIndex(.w64, .FP, .LR, .ZRSP, scaled_offset);
            } else if (self.actual_stack_alloc <= 4095) {
                // Medium frame: ldp without writeback, then add sp with imm12
                try emit.ldpSignedOffset(.w64, .FP, .LR, .ZRSP, 0);
                try self.mark(emit, unframedState(eh_isa, @intCast(self.actual_stack_alloc)));
                try emit.addRegRegImm12(.w64, .ZRSP, .ZRSP, @intCast(self.actual_stack_alloc));
            } else {
                // Large frame: ldp without writeback, then add sp via scratch register
                try emit.ldpSignedOffset(.w64, .FP, .LR, .ZRSP, 0);
                try self.mark(emit, unframedState(eh_isa, @intCast(self.actual_stack_alloc)));
                try emit.movRegImm64(.IP0, self.actual_stack_alloc);
                try emit.addRegRegReg(.w64, .ZRSP, .ZRSP, .IP0);
            }
            try self.mark(emit, unframedState(eh_isa, 0));

            // 3. ret
            try self.emitReturn(emit);
            try self.mark(emit, framedState(eh_isa, self.actual_stack_alloc));
        }

        fn emitSaveCalleeSavedAarch64(self: *const Self, emit: *EmitType) Allocator.Error!void {
            // Save at fixed FP offsets: [FP+16], [FP+32], etc.
            var scaled_offset: i7 = 2; // Start at 16 bytes (2 * 8)
            for (CalleeSavedInfo.PAIRS) |pair| {
                if (self.isPairUsed(pair)) {
                    try emit.stpSignedOffset(.w64, pair[0], pair[1], .FP, scaled_offset);
                }
                scaled_offset += 2; // Each pair is 16 bytes
            }
        }

        fn emitRestoreCalleeSavedAarch64(self: *const Self, emit: *EmitType) Allocator.Error!void {
            // Restore from fixed FP offsets: [FP+16], [FP+32], etc.
            var scaled_offset: i7 = 2; // Start at 16 bytes (2 * 8)
            for (CalleeSavedInfo.PAIRS) |pair| {
                if (self.isPairUsed(pair)) {
                    try emit.ldpSignedOffset(.w64, pair[0], pair[1], .FP, scaled_offset);
                }
                scaled_offset += 2;
            }
        }

        // ==================== arm32 Implementation ====================
        //
        //   mov ip, sp; bic sp, ip, #15      ; AAPCS32 leaves sp 8-aligned
        //   sub sp, sp, #8; str ip, [sp]     ; the entry sp, at [fp, #8]
        //   push {fp, lr}; mov fp, sp        ; fp is 16-aligned
        //   sub sp, sp, #alloc               ; callee-saved area, then locals
        //   str r4-r10 (used) at [fp, #-4k]  ; fixed slots, as on x86_64
        // and the epilogue restores them, then
        // `mov sp, fp; pop {fp, lr}; ldr sp, [sp]; bx lr`.
        // Roc lays out Dec, I128, U128 and vectors 16-aligned, and code
        // outside Roc may rely on that for a slot Roc passes it, so every
        // frame is 16-aligned and locals are fp-relative. The incoming stack
        // arguments start at the entry sp, which the realignment puts at a
        // distance from fp known only at run time, so they are read through
        // the saved copy (`CC.ENTRY_SP_SLOT`).

        fn emitPrologueArm32(self: *Self, emit: *EmitType) Allocator.Error!i32 {
            try self.emitRealignArm32(emit);
            // fp and lr keep the caller's values through the push.
            try emit.push(GeneralReg.fp.listBit() | GeneralReg.lr.listBit());
            try emit.movRegReg(.fp, .sp);
            var state = framedState(eh_isa, 0);
            state.callee_saved = false;
            try self.mark(emit, state);
            self.actual_stack_alloc = CC.alignStackSize(self.stack_size + @as(u32, @intCast(CalleeSavedInfo.AREA_SIZE)));
            try emitSpDecrementArm32(emit, self.actual_stack_alloc, self.needsStackProbe(self.actual_stack_alloc));
            try self.emitSaveCalleeSavedArm32(emit);
            try self.mark(emit, framedState(eh_isa, 0));
            // Locals sit at negative offsets from fp, below the callee-saved
            // area, as on x86_64.
            return 0;
        }

        fn emitEpilogueArm32(self: *Self, emit: *EmitType) Allocator.Error!void {
            try self.emitRestoreCalleeSavedArm32(emit);
            try self.emitLeaveFrameArm32(emit);
            try self.emitReturn(emit);
            try self.mark(emit, framedState(eh_isa, 0));
        }

        /// Move sp down to a 16-byte boundary and save the entry sp just
        /// below it, so the `{fp, lr}` pushed next leaves sp, and fp, 16-aligned.
        /// From the realignment until fp is set, ip holds the entry sp.
        fn emitRealignArm32(self: *const Self, emit: *EmitType) Allocator.Error!void {
            try emit.movRegReg(.ip, .sp);
            try emit.bicRegRegModImm(.sp, .ip, arm32.ModImm.of(15));
            var realigned = unframedState(eh_isa, 0);
            realigned.cfa_base = .{ .reg = @backingInt(GeneralReg.ip) };
            try self.mark(emit, realigned);
            try emit.subRegRegModImm(.sp, .sp, arm32.ModImm.of(8));
            try emit.strRegMem(.ip, .sp, 0);
        }

        /// Restore fp and lr and set sp back to its value at entry.
        pub fn emitLeaveFrameArm32(self: *const Self, emit: *EmitType) Allocator.Error!void {
            switch (isa) {
                .arm32 => {},
                .aarch64, .x86_64 => @compileError("emitLeaveFrameArm32 leaves an arm32 frame"),
            }
            try emit.movRegReg(.sp, .fp);
            try emit.pop(GeneralReg.fp.listBit() | GeneralReg.lr.listBit());
            // The entry sp is the word sp points at.
            var popped = unframedState(eh_isa, 0);
            popped.cfa_base = .{ .stored = .{ .reg = eh_isa.sp(), .offset = 0 } };
            try self.mark(emit, popped);
            try emit.ldrRegMem(.sp, .sp, 0);
            try self.mark(emit, unframedState(eh_isa, 0));
        }

        fn emitSaveCalleeSavedArm32(self: *const Self, emit: *EmitType) Allocator.Error!void {
            for (CalleeSavedInfo.SLOTS) |slot| {
                if ((self.callee_saved_mask & slot.reg.listBit()) != 0) {
                    try emit.strRegMem(slot.reg, .fp, slot.offset);
                }
            }
        }

        fn emitRestoreCalleeSavedArm32(self: *const Self, emit: *EmitType) Allocator.Error!void {
            for (CalleeSavedInfo.SLOTS) |slot| {
                if ((self.callee_saved_mask & slot.reg.listBit()) != 0) {
                    try emit.ldrRegMem(slot.reg, .fp, slot.offset);
                }
            }
        }

        fn isPairUsed(self: *const Self, pair: [2]GeneralReg) bool {
            const mask1 = @as(u32, 1) << @backingInt(pair[0]);
            const mask2 = @as(u32, 1) << @backingInt(pair[1]);
            return (self.callee_saved_mask & (mask1 | mask2)) != 0;
        }

        /// Callee-saved register slots (for direct access if needed)
        pub const CALLEE_SAVED_SLOTS = switch (isa) {
            .x86_64, .arm32 => CalleeSavedInfo.SLOTS,
            .aarch64 => @compileError("CALLEE_SAVED_SLOTS only available on x86_64 and arm32"),
        };

        /// Callee-saved register pairs (for direct access if needed)
        pub const CALLEE_SAVED_PAIRS = switch (isa) {
            .aarch64 => CalleeSavedInfo.PAIRS,
            .x86_64, .arm32 => @compileError("CALLEE_SAVED_PAIRS only available on aarch64"),
        };

        /// Size of the callee-saved area when all registers are saved
        pub const CALLEE_SAVED_AREA_SIZE: i32 = CalleeSavedInfo.AREA_SIZE;
    };
}

/// x86_64 callee-saved register information
fn X86_64CalleeSavedInfo(comptime is_windows: bool, comptime GeneralReg: type) type {
    return struct {
        /// Callee-saved register stack slots (relative to RBP)
        pub const SLOTS = if (is_windows)
            [_]struct { reg: GeneralReg, offset: i32 }{
                .{ .reg = .RBX, .offset = -8 },
                .{ .reg = .RSI, .offset = -16 },
                .{ .reg = .RDI, .offset = -24 },
                .{ .reg = .R12, .offset = -32 },
                .{ .reg = .R13, .offset = -40 },
                .{ .reg = .R14, .offset = -48 },
                .{ .reg = .R15, .offset = -56 },
            }
        else
            [_]struct { reg: GeneralReg, offset: i32 }{
                .{ .reg = .RBX, .offset = -8 },
                .{ .reg = .R12, .offset = -16 },
                .{ .reg = .R13, .offset = -24 },
                .{ .reg = .R14, .offset = -32 },
                .{ .reg = .R15, .offset = -40 },
            };

        /// Size of callee-saved area (all registers)
        pub const AREA_SIZE: i32 = if (is_windows) 56 else 40;
    };
}

/// arm32 callee-saved register information: r4-r10 at fixed slots below fp;
/// fp (r11) and lr are saved by the prologue's push.
fn Arm32CalleeSavedInfo(comptime GeneralReg: type) type {
    return struct {
        pub const SLOTS = [_]struct { reg: GeneralReg, offset: i32 }{
            .{ .reg = .r4, .offset = -4 },
            .{ .reg = .r5, .offset = -8 },
            .{ .reg = .r6, .offset = -12 },
            .{ .reg = .r7, .offset = -16 },
            .{ .reg = .r8, .offset = -20 },
            .{ .reg = .r9, .offset = -24 },
            .{ .reg = .r10, .offset = -28 },
        };

        /// Size of callee-saved area (all registers)
        pub const AREA_SIZE: i32 = 28;
    };
}

/// sp += bytes on arm32, through r12 when `bytes` is not an A32 modified
/// immediate. r12 is the intra-procedure-call scratch, free in a prologue and
/// an epilogue.
fn emitSpIncrementArm32(emit: anytype, bytes: u32) Allocator.Error!void {
    if (arm32.ModImm.encode(bytes)) |imm| {
        try emit.addRegRegModImm(.sp, .sp, imm);
    } else {
        try emit.movRegImm32(.ip, bytes);
        try emit.addRegRegReg(.sp, .sp, .ip);
    }
}

/// sp -= alloc on arm32, touching every page on the way when `probe`:
///   r12 = alloc
/// loop:
///   sub sp, sp, #4096; str r12, [sp]
///   sub r12, r12, #4096; cmp r12, #4096; bhi loop
///   sub sp, sp, r12; str r12, [sp]
fn emitSpDecrementArm32(emit: anytype, alloc: u32, probe: bool) Allocator.Error!void {
    if (alloc == 0) return;
    if (probe) {
        std.debug.assert(alloc >= stack_probe_page_size);
        const page = arm32.ModImm.of(stack_probe_page_size);
        try emit.movRegImm32(.ip, alloc);
        const loop_start = emit.buf.items.len;
        try emit.subRegRegModImm(.sp, .sp, page);
        try emit.strRegMem(.ip, .sp, 0);
        try emit.subRegRegModImm(.ip, .ip, page);
        try emit.cmpRegModImm(.ip, page);
        try emit.bcond(.hi, @intCast(@as(i64, @intCast(loop_start)) - @as(i64, @intCast(emit.buf.items.len))));
        try emit.subRegRegReg(.sp, .sp, .ip);
        try emit.strRegMem(.ip, .sp, 0);
    } else if (arm32.ModImm.encode(alloc)) |imm| {
        try emit.subRegRegModImm(.sp, .sp, imm);
    } else {
        try emit.movRegImm32(.ip, alloc);
        try emit.subRegRegReg(.sp, .sp, .ip);
    }
}

/// aarch64 callee-saved register information
fn Aarch64CalleeSavedInfo(comptime GeneralReg: type) type {
    return struct {
        /// Callee-saved register pairs for STP/LDP
        pub const PAIRS = [_][2]GeneralReg{
            .{ .X19, .X20 },
            .{ .X21, .X22 },
            .{ .X23, .X24 },
            .{ .X25, .X26 },
            .{ .X27, .X28 },
        };

        /// Size of callee-saved area (5 pairs * 16 bytes)
        pub const AREA_SIZE: i32 = 80;
    };
}

const x86_64 = @import("x86_64/mod.zig");
const aarch64 = @import("aarch64/mod.zig");
const arm32 = @import("arm32/mod.zig");

// DeferredFrameBuilder tests (mask-based pattern)

test "DeferredFrameBuilder basic prologue/epilogue x86_64" {
    const Emit = x86_64.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var frame = Builder.init();
    frame.setStackSize(64);
    // No callee-saved registers used

    _ = try frame.emitPrologue(&emit);
    try frame.emitEpilogue(&emit);

    // Should have generated: push rbp, mov rbp rsp, sub rsp N, mov rsp rbp, pop rbp, ret
    try std.testing.expect(emit.buf.items.len > 10);

    // Check for push rbp (0x55)
    try std.testing.expectEqual(@as(u8, 0x55), emit.buf.items[0]);
}

test "DeferredFrameBuilder omit_if_possible skips empty frame x86_64" {
    const Emit = x86_64.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var frame = Builder.init();
    frame.setFramePointerPolicy(.omit_if_possible);
    frame.setStackSize(0);
    frame.setCalleeSavedMask(0);

    try std.testing.expect(!frame.usesFramePointer());

    _ = try frame.emitPrologue(&emit);
    try frame.emitEpilogue(&emit);

    // No prologue emitted; epilogue is just `ret`.
    try std.testing.expectEqual(@as(usize, 1), emit.buf.items.len);
    try std.testing.expectEqual(@as(u8, 0xC3), emit.buf.items[0]);
}

test "DeferredFrameBuilder omit_if_possible keeps frame when needed x86_64" {
    const Emit = x86_64.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var frame = Builder.init();
    frame.setFramePointerPolicy(.omit_if_possible);
    frame.setStackSize(16);

    try std.testing.expect(frame.usesFramePointer());
    _ = try frame.emitPrologue(&emit);

    // Prologue starts with push rbp when frame pointer is used.
    try std.testing.expectEqual(@as(u8, 0x55), emit.buf.items[0]);
}

test "DeferredFrameBuilder with callee-saved mask x86_64" {
    const Emit = x86_64.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var frame = Builder.init();
    // Set mask for RBX (bit 3) and R12 (bit 12)
    const rbx_bit = @as(u32, 1) << @backingInt(x86_64.GeneralReg.RBX);
    const r12_bit = @as(u32, 1) << @backingInt(x86_64.GeneralReg.R12);
    frame.setCalleeSavedMask(rbx_bit | r12_bit);
    frame.setStackSize(128);

    _ = try frame.emitPrologue(&emit);
    try frame.emitEpilogue(&emit);

    // Should include MOV saves/restores for RBX and R12
    try std.testing.expect(emit.buf.items.len > 30);
}

test "DeferredFrameBuilder stack alignment x86_64" {
    const Emit = x86_64.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var frame = Builder.init();
    frame.setStackSize(50); // Not 16-byte aligned

    _ = try frame.emitPrologue(&emit);

    // The actual_stack_alloc should be rounded up to 16-byte alignment
    try std.testing.expect(frame.actual_stack_alloc >= 50);
    try std.testing.expectEqual(@as(u32, 0), frame.actual_stack_alloc % 16);
}

test "DeferredFrameBuilder x86_64 large frame prologue probes" {
    const Emit = x86_64.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var frame = Builder.init();
    frame.setStackSize(4096);

    _ = try frame.emitPrologue(&emit);

    try std.testing.expect(frame.actual_stack_alloc >= 4096);
}

test "DeferredFrameBuilder aarch64 large frame prologue probes" {
    const Emit = aarch64.WinEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var frame = Builder.init();
    const x19_bit = @as(u32, 1) << @backingInt(aarch64.GeneralReg.X19);
    frame.setCalleeSavedMask(x19_bit);
    frame.setStackSize(4096);

    _ = try frame.emitPrologue(&emit);

    try std.testing.expect(frame.actual_stack_alloc >= 4096);
}

test "DeferredFrameBuilder aarch64 caller stack arg base prologue" {
    const Emit = aarch64.MacEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var frame = Builder.init();
    const x28_bit = @as(u32, 1) << @backingInt(aarch64.GeneralReg.X28);
    frame.setCalleeSavedMask(x28_bit);
    frame.setStackSize(64);
    frame.setCallerStackArgBaseReg(.X28);

    _ = try frame.emitPrologue(&emit);

    try std.testing.expect(frame.actual_stack_alloc >= 64);
}

// Windows-specific tests

test "DeferredFrameBuilder Windows x86_64 no red zone" {
    const Emit = x86_64.WinEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var frame = Builder.init();
    // Set mask for R12 (Windows callee-saved)
    const r12_bit = @as(u32, 1) << @backingInt(x86_64.GeneralReg.R12);
    frame.setCalleeSavedMask(r12_bit);
    frame.setStackSize(64);

    _ = try frame.emitPrologue(&emit);
    try frame.emitEpilogue(&emit);

    // Windows requires stack allocation BEFORE mov saves
    // Verify we generated code
    try std.testing.expect(emit.buf.items.len > 15);
}

test "DeferredFrameBuilder arm32 saves used callee-saved registers at fixed fp slots" {
    const Emit = arm32.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();
    var frame = Builder.init();
    frame.setStackSize(16);
    frame.setCalleeSavedMask(Emit.GeneralReg.r4.listBit() | Emit.GeneralReg.r9.listBit());
    try std.testing.expectEqual(@as(i32, 0), try frame.emitPrologue(&emit));
    try frame.emitEpilogue(&emit);

    var want = Emit.init(std.testing.allocator);
    defer want.deinit();
    try want.movRegReg(.ip, .sp);
    try want.bicRegRegModImm(.sp, .ip, arm32.ModImm.of(15));
    try want.subRegRegModImm(.sp, .sp, arm32.ModImm.of(8));
    try want.strRegMem(.ip, .sp, 0);
    try want.push(Emit.GeneralReg.fp.listBit() | Emit.GeneralReg.lr.listBit());
    try want.movRegReg(.fp, .sp);
    // 16 bytes of locals and the 28-byte callee-saved area, 8-aligned.
    try want.subRegRegModImm(.sp, .sp, arm32.ModImm.of(48));
    try want.strRegMem(.r4, .fp, -4);
    try want.strRegMem(.r9, .fp, -24);
    try want.ldrRegMem(.r4, .fp, -4);
    try want.ldrRegMem(.r9, .fp, -24);
    try want.movRegReg(.sp, .fp);
    try want.pop(Emit.GeneralReg.fp.listBit() | Emit.GeneralReg.lr.listBit());
    try want.ldrRegMem(.sp, .sp, 0);
    try want.ret();
    try std.testing.expectEqualSlices(u8, want.buf.items, emit.buf.items);
}

test "arm32 unwind tables read each callee-saved register from the slot the prologue stores it in" {
    const Builder = DeferredFrameBuilder(arm32.LinuxEmit);
    var saved: u32 = 0;
    for (Builder.CALLEE_SAVED_SLOTS) |slot| {
        saved |= slot.reg.listBit();
        try std.testing.expectEqual(-slot.offset, @as(i32, @intCast(arm_exidx.savedSlotBelowFp(@intCast(@backingInt(slot.reg))))));
    }
    try std.testing.expectEqual(arm_exidx.saved_register_mask, saved);
}

test "DeferredFrameBuilder arm32 forms a frame size that is not a modified immediate in r12" {
    const Emit = arm32.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();
    var frame = Builder.init();
    // 1000 + 28, 8-aligned, is 0x408, bits 3 and 10: the 8-bit field holding
    // both starts at bit 3, an odd rotation.
    frame.setStackSize(1000);
    _ = try frame.emitPrologue(&emit);

    var want = Emit.init(std.testing.allocator);
    defer want.deinit();
    try want.movRegReg(.ip, .sp);
    try want.bicRegRegModImm(.sp, .ip, arm32.ModImm.of(15));
    try want.subRegRegModImm(.sp, .sp, arm32.ModImm.of(8));
    try want.strRegMem(.ip, .sp, 0);
    try want.push(Emit.GeneralReg.fp.listBit() | Emit.GeneralReg.lr.listBit());
    try want.movRegReg(.fp, .sp);
    try std.testing.expectEqual(@as(?arm32.ModImm, null), arm32.ModImm.encode(0x408));
    try want.movRegImm32(.ip, 0x408);
    try want.subRegRegReg(.sp, .sp, .ip);
    try std.testing.expectEqualSlices(u8, want.buf.items, emit.buf.items);
}

test "DeferredFrameBuilder arm32 probes every page of a frame of a page or more" {
    const Emit = arm32.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();
    var frame = Builder.init();
    frame.setStackSize(0x2000);
    _ = try frame.emitPrologue(&emit);

    const alloc: u32 = 0x2000 + 32; // the callee-saved area, 8-aligned
    const page = arm32.ModImm.of(0x1000);
    var want = Emit.init(std.testing.allocator);
    defer want.deinit();
    try want.movRegReg(.ip, .sp);
    try want.bicRegRegModImm(.sp, .ip, arm32.ModImm.of(15));
    try want.subRegRegModImm(.sp, .sp, arm32.ModImm.of(8));
    try want.strRegMem(.ip, .sp, 0);
    try want.push(Emit.GeneralReg.fp.listBit() | Emit.GeneralReg.lr.listBit());
    try want.movRegReg(.fp, .sp);
    try want.movRegImm32(.ip, alloc);
    try want.subRegRegModImm(.sp, .sp, page);
    try want.strRegMem(.ip, .sp, 0);
    try want.subRegRegModImm(.ip, .ip, page);
    try want.cmpRegModImm(.ip, page);
    // Back to the first `sub sp`, four instructions earlier.
    try want.bcond(.hi, -16);
    try want.subRegRegReg(.sp, .sp, .ip);
    try want.strRegMem(.ip, .sp, 0);
    try std.testing.expectEqualSlices(u8, want.buf.items, emit.buf.items);
}

test "DeferredFrameBuilder arm32 removes its argument block before returning" {
    const Emit = arm32.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();
    var frame = Builder.init();
    frame.setCalleePop(24);
    try frame.emitEpilogue(&emit);

    var want = Emit.init(std.testing.allocator);
    defer want.deinit();
    try want.movRegReg(.sp, .fp);
    try want.pop(Emit.GeneralReg.fp.listBit() | Emit.GeneralReg.lr.listBit());
    try want.ldrRegMem(.sp, .sp, 0);
    try want.addRegRegModImm(.sp, .sp, arm32.ModImm.of(24));
    try want.ret();
    try std.testing.expectEqualSlices(u8, want.buf.items, emit.buf.items);
}

test "DeferredFrameBuilder arm32 removes an argument block that is not a modified immediate through r12" {
    const Emit = arm32.LinuxEmit;
    const Builder = DeferredFrameBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();
    var frame = Builder.init();
    // 0x404, bits 2 and 10, is too wide for one 8-bit field.
    frame.setCalleePop(0x404);
    try frame.emitEpilogue(&emit);

    var want = Emit.init(std.testing.allocator);
    defer want.deinit();
    try want.movRegReg(.sp, .fp);
    try want.pop(Emit.GeneralReg.fp.listBit() | Emit.GeneralReg.lr.listBit());
    try want.ldrRegMem(.sp, .sp, 0);
    try std.testing.expectEqual(@as(?arm32.ModImm, null), arm32.ModImm.encode(0x404));
    try want.movRegImm32(.ip, 0x404);
    try want.addRegRegReg(.sp, .sp, .ip);
    try want.ret();
    try std.testing.expectEqualSlices(u8, want.buf.items, emit.buf.items);
}

test "DeferredFrameBuilder arm32 marks give the caller's registers at every instruction" {
    const gpa = std.testing.allocator;
    const Emit = arm32.LinuxEmit;
    var arena_state = std.heap.ArenaAllocator.init(gpa);
    defer arena_state.deinit();

    var emit = Emit.init(gpa);
    defer emit.deinit();
    var marks: FrameMarks = .{};
    defer marks.deinit(gpa);
    var frame = DeferredFrameBuilder(Emit).init();
    frame.setStackSize(16);
    frame.setCalleeSavedMask(Emit.GeneralReg.r4.listBit() | Emit.GeneralReg.r9.listBit());
    frame.setCalleePop(24);
    frame.setMarks(&marks, gpa);
    _ = try frame.emitPrologue(&emit);
    try frame.emitEpilogue(&emit);
    // Code after the epilogue, such as a later block's, still has the frame.
    try emit.ret();

    var encoder: eh_frame.Encoder = .{ .isa = .arm32 };
    defer encoder.deinit(gpa);
    const functions = [_]eh_frame.Function{.{
        .start = 0,
        .end = @intCast(emit.buf.items.len),
        .marks = marks.list.items,
        .saved = .of(.arm32, frame.callee_saved_mask, frame.actual_stack_alloc),
    }};
    try eh_frame.encodeFunctions(gpa, arena_state.allocator(), &encoder, &functions, {}, struct {
        fn site(_: void, _: u32, _: u32) Allocator.Error!void {}
    }.site);
    var records: eh_frame.Iterator = .{ .bytes = encoder.out.items };
    _ = (try records.next()).?; // the CIE
    const fde = (try records.next()).?.kind.fde;

    const sp = 13;
    const ip = 12;
    const fp = 11;
    const lr = 14;
    const Rule = eh_frame.Rule;
    const Want = struct { cfa_reg: u64, cfa_offset: i64, cfa_stored: bool, fp: Rule, lr: Rule, r4: Rule, r9: Rule };
    const entry: Want = .{ .cfa_reg = sp, .cfa_offset = 0, .cfa_stored = false, .fp = .same, .lr = .same, .r4 = .same, .r9 = .same };
    const realigned: Want = .{ .cfa_reg = ip, .cfa_offset = 0, .cfa_stored = false, .fp = .same, .lr = .same, .r4 = .same, .r9 = .same };
    const saved_fp: Rule = .{ .at_reg = .{ .reg = fp, .offset = 0 } };
    const saved_lr: Rule = .{ .at_reg = .{ .reg = fp, .offset = 4 } };
    const based: Want = .{ .cfa_reg = fp, .cfa_offset = 8, .cfa_stored = true, .fp = saved_fp, .lr = saved_lr, .r4 = .same, .r9 = .same };
    const framed: Want = .{
        .cfa_reg = fp,
        .cfa_offset = 8,
        .cfa_stored = true,
        .fp = saved_fp,
        .lr = saved_lr,
        .r4 = .{ .at_reg = .{ .reg = fp, .offset = -4 } },
        .r9 = .{ .at_reg = .{ .reg = fp, .offset = -24 } },
    };
    const popped: Want = .{ .cfa_reg = sp, .cfa_offset = 0, .cfa_stored = true, .fp = .same, .lr = .same, .r4 = .same, .r9 = .same };
    const block_removed: Want = .{ .cfa_reg = sp, .cfa_offset = -24, .cfa_stored = false, .fp = .same, .lr = .same, .r4 = .same, .r9 = .same };
    const want = [_]Want{
        entry, // mov ip, sp
        entry, // bic sp, ip, #15
        realigned, // sub sp, sp, #8
        realigned, // str ip, [sp]
        realigned, // push {fp, lr}
        realigned, // mov fp, sp
        based, // sub sp, sp, #48
        based, // str r4, [fp, #-4]
        based, // str r9, [fp, #-24]
        framed, // ldr r4, [fp, #-4]
        framed, // ldr r9, [fp, #-24]
        framed, // mov sp, fp
        framed, // pop {fp, lr}
        popped, // ldr sp, [sp]
        entry, // add sp, sp, #24
        block_removed, // bx lr
        framed, // the block after the epilogue
    };
    try std.testing.expectEqual(want.len * 4, emit.buf.items.len);
    for (want, 0..) |expected, index| {
        const row = try eh_frame.rowAt(encoder.out.items, fde, index * 4);
        const actual: Want = .{ .cfa_reg = row.cfa_reg, .cfa_offset = row.cfa_offset, .cfa_stored = row.cfa_stored, .fp = row.regs[fp], .lr = row.regs[lr], .r4 = row.regs[4], .r9 = row.regs[9] };
        try std.testing.expectEqual(expected, actual);
    }
}
