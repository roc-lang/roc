//! Cross-platform calling convention abstraction
//!
//! Handles differences between:
//! - x86_64 System V (Linux, macOS, BSD)
//! - x86_64 Windows Fastcall
//! - aarch64 AAPCS64
//! - arm32 AAPCS32, VFP (hard-float) variant
//!
//! Key features:
//! - Target-aware calling conventions (supports cross-compilation)
//! - Automatic shadow space allocation (Windows)
//! - Return-by-pointer for large returns
//! - Pass-by-pointer for large structs (Windows)
//! - Correct argument register ordering per platform
//!
//! The CallBuilder and CalleeBuilder are parameterized by an Emit type which provides:
//! - GeneralReg, FloatReg: Register types
//! - CC: Calling convention constants

const std = @import("std");
const Allocator = std.mem.Allocator;

const layout = @import("layout");
const invariant = @import("base").invariant;
const builtins = @import("builtins");
const RocStr = builtins.str.RocStr;
const RocList = builtins.list.RocList;
const ParamWidths = builtins.builtin_registry.ParamWidths;

const x86_64 = @import("x86_64/mod.zig");
const aarch64 = @import("aarch64/mod.zig");
const arm32 = @import("arm32/mod.zig");
const Widths = @import("widths.zig").Widths;

const Relocation = @import("Relocation.zig").IndexedRelocation;
const SymbolTable = @import("SymbolTable.zig");

/// The C promotion a narrow integer scalar owes the argument slot that carries
/// it. A host compiled from the generated C signature reads the promoted width,
/// so the caller must place the promotion's bits there rather than whatever the
/// staged copy of the Roc-sized value left behind.
pub const Promotion = enum {
    none,
    zero_byte,
    sign_byte,
    zero_halfword,
    sign_halfword,

    /// The promotion `piece` owes, as decided by the shared ABI lowering.
    pub fn fromRegPiece(piece: layout.abi.RegPiece) Promotion {
        return switch (piece.extend) {
            .none => .none,
            .zero => switch (piece.size) {
                1 => .zero_byte,
                2 => .zero_halfword,
                else => invariant("dev backend invariant violated: zero-extended register piece has size {d}, expected 1 or 2", .{piece.size}),
            },
            .sign => switch (piece.size) {
                1 => .sign_byte,
                2 => .sign_halfword,
                else => invariant("dev backend invariant violated: sign-extended register piece has size {d}, expected 1 or 2", .{piece.size}),
            },
        };
    }

    /// The promotion `stack_value`'s overflow slot owes.
    pub fn fromStackValue(stack_value: layout.abi.StackValue) Promotion {
        return switch (stack_value.extend) {
            .none => .none,
            .zero => switch (stack_value.size) {
                1 => .zero_byte,
                2 => .zero_halfword,
                else => invariant("dev backend invariant violated: zero-extended stack value has size {d}, expected 1 or 2", .{stack_value.size}),
            },
            .sign => switch (stack_value.size) {
                1 => .sign_byte,
                2 => .sign_halfword,
                else => invariant("dev backend invariant violated: sign-extended stack value has size {d}, expected 1 or 2", .{stack_value.size}),
            },
        };
    }

    /// Bytes the promoted value occupies in an outgoing stack slot. C promotes
    /// to `int`, so a promoted argument's slot carries four meaningful bytes.
    pub const promoted_stack_size: u8 = 4;
};

/// Call builder for setting up cross-platform function calls
/// The Emit type must provide:
/// - CC: Calling convention struct with PARAM_REGS, FLOAT_PARAM_REGS, etc.
/// - GeneralReg and FloatReg types (re-exported from the Emit struct)
pub fn CallBuilder(comptime EmitType: type) type {
    // Get calling convention and register types from the Emit type
    const CC_EMIT = EmitType.CC;
    const GeneralReg = EmitType.GeneralReg;
    const FloatReg = EmitType.FloatReg;
    const machine_abi = EmitType.code_abi;
    const isa = machine_abi.isa();
    // The register widths, named by kind of value (`widths.zig`).
    const widths = Widths(machine_abi);
    const is_windows = machine_abi.isWindows();
    const uses_position_based_float_args = switch (isa) {
        .x86_64 => is_windows,
        // AAPCS32 tracks its float registers in `vfp_used` instead.
        .aarch64, .arm32 => false,
    };
    // Bytes in a general register: the size of an implicit stack slot, of an
    // argument pointer on the stack, and of the largest piece a by-value
    // stack copy moves.
    const word_bytes: u8 = widths.word_bits / 8;

    // RocStr/RocList field offsets for passing their words as separate arguments.
    const target_word_size: u32 = word_bytes;
    const str_bytes_offset: i32 = @intCast(RocStr.targetFieldOffset(.bytes, target_word_size));
    const str_capacity_offset: i32 = @intCast(RocStr.targetFieldOffset(.capacity_or_alloc_ptr, target_word_size));
    const str_len_offset: i32 = @intCast(RocStr.targetFieldOffset(.length, target_word_size));
    const list_bytes_offset: i32 = @intCast(RocList.targetFieldOffset(.bytes, target_word_size));
    const list_len_offset: i32 = @intCast(RocList.targetFieldOffset(.length, target_word_size));
    const list_capacity_offset: i32 = @intCast(RocList.targetFieldOffset(.capacity_or_alloc_ptr, target_word_size));

    // Represents a deferred argument source (used for both stack and register args)
    const ArgSource = union(enum) {
        // Store from a register: mov [RSP+offset], reg
        from_reg: GeneralReg,
        // Store an immediate value: mov [RSP+offset], imm
        from_imm: i64,
        // Store LEA result: lea scratch, [base+offset]; mov [RSP+stack_offset], scratch
        from_lea: struct { base: GeneralReg, offset: i32 },
        // Store memory value: mov scratch, [base+offset]; mov [RSP+stack_offset], scratch
        from_mem: struct { base: GeneralReg, offset: i32, promote: Promotion = .none },
    };

    // A deferred register argument, resolved later via parallel move algorithm
    const DeferredRegArg = struct {
        dst_index: u8, // index into CC_EMIT.PARAM_REGS
        src: ArgSource,
    };

    // A byte-exact outgoing stack assignment. AAPCS64 on Apple packs some
    // sub-word arguments at 1/2/4-byte offsets, so an abstract eightbyte slot
    // cannot represent the platform ABI.
    const StackArg = struct {
        byte_offset: u32,
        size: u8,
        src: ArgSource,
    };

    const MoveStatus = enum { to_move, being_moved, moved };

    // What `assertArgWidths` checks: how many arguments were added, and which
    // of them came through a `…Wide64` method (bit i is argument i). Release
    // builds do not check, so there it is an empty struct.
    const ArgWidths = if (std.debug.runtime_safety) struct { count: u8 = 0, wide64: u64 = 0 } else struct {};

    // The type of `vfp_used`, which only arm32 has, and its starting value.
    const VfpUsed = switch (isa) {
        .arm32 => u16,
        .x86_64, .aarch64 => void,
    };
    const no_vfp_used: VfpUsed = switch (isa) {
        .arm32 => 0,
        .x86_64, .aarch64 => {},
    };

    return struct {
        const Self = @This();

        emit: *EmitType,
        stack_offset: *i32,
        int_arg_index: usize = 0,
        /// Float argument index (separate from int_arg_index on System V, same on Windows)
        float_arg_index: usize = 0,
        stack_arg_size: u32 = 0,
        /// Independently copied outgoing stack pieces (see `stackArgs`).
        /// Aggregates are decomposed into naturally sized 1/2/4/8-byte
        /// copies. Most calls need only a few, which stay inline; a call
        /// needing more moves them all to `stack_args_spilled`.
        stack_args_inline: [inline_stack_arg_count]StackArg = undefined,
        stack_args_inline_len: u8 = 0,
        stack_args_spilled: std.ArrayListUnmanaged(StackArg) = .empty,
        return_by_ptr: bool = false,
        /// RBP-relative offset where R12 is saved (only used on Windows x64)
        /// Set via saveR12 before adding arguments that might clobber R12
        r12_save_offset: ?i32 = null,
        /// Code offset just past the last emitted call instruction: the
        /// return address that call leaves, before any argument cleanup.
        return_offset: ?usize = null,
        /// Deferred register arguments, resolved via parallel move before call
        reg_args: [CC_EMIT.PARAM_REGS.len]DeferredRegArg = undefined,
        reg_arg_count: u8 = 0,
        /// arm32 only (`void` elsewhere): the S registers s0-s15 that hold
        /// float arguments, bit i for s(i). AAPCS32 VFP allocates with
        /// back-filling: an f32 takes the lowest free S register, even one
        /// below an f64 added before it.
        vfp_used: VfpUsed = no_vfp_used,
        /// The arguments added so far, for `assertArgWidths`. The `…At`
        /// methods, which put an argument in a given register or stack slot,
        /// are not counted.
        arg_widths: ArgWidths = .{},

        /// Initialize CallBuilder with automatic R12 handling for C function calls.
        ///
        /// On Windows x64, R12 (which holds roc_ops) may be corrupted by C calls,
        /// so this method automatically allocates a stack slot and saves R12.
        /// On other platforms, R12 handling is not needed.
        ///
        /// The stack_offset pointer should point to the CodeGen's stack_offset field.
        /// This method will allocate space by decrementing the stack offset on Windows.
        pub fn init(emit: *EmitType, stack_offset: *i32) Allocator.Error!Self {
            var self = Self{ .emit = emit, .stack_offset = stack_offset };
            if (comptime switch (isa) {
                .x86_64 => is_windows,
                .aarch64, .arm32 => false,
            }) {
                // Allocate 16-byte slot for R12 save to maintain 16-byte alignment
                // for subsequent allocations (important for i128/RocDec which need
                // 16-byte aligned addresses when passed by pointer)
                stack_offset.* -= 16;
                self.r12_save_offset = stack_offset.*;
                // Save R12 immediately to the RBP-relative slot
                try self.emit.movMemReg(.w64, CC_EMIT.BASE_PTR, self.r12_save_offset.?, .R12);
            }
            return self;
        }

        pub fn deinit(self: *Self) void {
            self.stack_args_spilled.deinit(self.emit.allocator);
        }

        const inline_stack_arg_count = 8;

        /// The outgoing stack pieces added so far, in order.
        pub fn stackArgs(self: *Self) []StackArg {
            return if (self.stack_args_spilled.capacity == 0)
                self.stack_args_inline[0..self.stack_args_inline_len]
            else
                self.stack_args_spilled.items;
        }

        /// Set up return by pointer (for large return types)
        /// Call this FIRST before adding any arguments
        pub fn setReturnByPointer(self: *Self, offset: i32) Allocator.Error!void {
            std.debug.assert(self.int_arg_index == 0);
            self.return_by_ptr = true;
            try self.addLeaArg(CC_EMIT.BASE_PTR, offset);
        }

        /// Add argument from a general register
        pub fn addRegArg(self: *Self, src_reg: GeneralReg) Allocator.Error!void {
            self.countArg();
            if (self.int_arg_index < CC_EMIT.PARAM_REGS.len) {
                self.addDeferredRegArg(self.int_arg_index, .{ .from_reg = src_reg });
            } else {
                try self.addImplicitStackArg(.{ .from_reg = src_reg });
            }
        }

        /// Add a 64-bit argument (a U64 or I64, an i128 half) from a general
        /// register. At an 8-byte word it fills one register or stack slot,
        /// as `addRegArg` does. At a 4-byte word the value needs a register
        /// pair, so `wide64_width` makes this a compile error. It marks the
        /// argument as 64-bit, and `assertArgWidths` checks that the callee
        /// has a `u64` or `i64` parameter there.
        pub fn addRegArgWide64(self: *Self, src_reg: GeneralReg) Allocator.Error!void {
            comptime std.debug.assert(widths.wide64_width == widths.word_width);
            try self.addRegArg(src_reg);
            self.markLastArgWide64();
        }

        /// Add argument by loading a pointer (LEA) to a stack location
        pub fn addLeaArg(self: *Self, base_reg: GeneralReg, offset: i32) Allocator.Error!void {
            self.countArg();
            if (self.int_arg_index < CC_EMIT.PARAM_REGS.len) {
                self.addDeferredRegArg(self.int_arg_index, .{ .from_lea = .{ .base = base_reg, .offset = offset } });
            } else {
                try self.addImplicitStackArg(.{ .from_lea = .{ .base = base_reg, .offset = offset } });
            }
        }

        /// Add a pointer-valued argument at its ABI-assigned integer register.
        pub fn addLeaArgAt(self: *Self, register_index: u16, base_reg: GeneralReg, offset: i32) void {
            self.addDeferredRegArg(register_index, .{ .from_lea = .{ .base = base_reg, .offset = offset } });
        }

        /// Add argument by loading from stack memory
        pub fn addMemArg(self: *Self, base_reg: GeneralReg, offset: i32) Allocator.Error!void {
            self.countArg();
            if (self.int_arg_index < CC_EMIT.PARAM_REGS.len) {
                self.addDeferredRegArg(self.int_arg_index, .{ .from_mem = .{ .base = base_reg, .offset = offset } });
            } else {
                try self.addImplicitStackArg(.{ .from_mem = .{ .base = base_reg, .offset = offset } });
            }
        }

        /// Add a 64-bit argument by loading it from stack memory. At an
        /// 8-byte word this is `addMemArg`. At a 4-byte word its two words
        /// take a register pair or a stack slot (see `addPairArg`). Like
        /// `addRegArgWide64`, it marks the argument as 64-bit.
        pub fn addMemArgWide64(self: *Self, base_reg: GeneralReg, offset: i32) Allocator.Error!void {
            if (widths.word_bits == 64) {
                try self.addMemArg(base_reg, offset);
            } else {
                self.countArg();
                try self.addPairArg(
                    .{ .from_mem = .{ .base = base_reg, .offset = offset } },
                    .{ .from_mem = .{ .base = base_reg, .offset = offset + 4 } },
                );
            }
            self.markLastArgWide64();
        }

        /// Place a 64-bit argument's low and high words at a 4-byte word, by
        /// AAPCS32's rules: the next even core-register pair, skipping an odd
        /// register (C.3); or, with no pair left, an 8-aligned stack slot,
        /// after which no argument goes in a core register (C.6; C.5 never
        /// splits it, since C.3 leaves no single register).
        fn addPairArg(self: *Self, low: ArgSource, high: ArgSource) Allocator.Error!void {
            comptime std.debug.assert(widths.word_bits == 32);
            const first = std.mem.alignForward(usize, self.int_arg_index, 2);
            if (first + 2 <= CC_EMIT.PARAM_REGS.len) {
                self.addDeferredRegArg(first, low);
                self.addDeferredRegArg(first + 1, high);
                return;
            }
            self.int_arg_index = CC_EMIT.PARAM_REGS.len;
            const byte_offset = std.mem.alignForward(u32, self.stack_arg_size, 8);
            try self.addStackArg(byte_offset, 4, low);
            try self.addStackArg(byte_offset + 4, 4, high);
        }

        /// Add the RocList stored at `offset` as three consecutive integer-class
        /// memory arguments in bytes, length, capacity order.
        pub inline fn addListBytesLenCapMemArgs(self: *Self, base_reg: GeneralReg, offset: i32) Allocator.Error!void {
            try self.addMemArg(base_reg, offset + list_bytes_offset);
            try self.addMemArg(base_reg, offset + list_len_offset);
            try self.addMemArg(base_reg, offset + list_capacity_offset);
        }

        /// Add the RocStr stored at `offset` as three consecutive integer-class
        /// memory arguments in bytes, length, capacity order.
        pub inline fn addStrBytesLenCapMemArgs(self: *Self, base_reg: GeneralReg, offset: i32) Allocator.Error!void {
            try self.addMemArg(base_reg, offset + str_bytes_offset);
            try self.addMemArg(base_reg, offset + str_len_offset);
            try self.addMemArg(base_reg, offset + str_capacity_offset);
        }

        /// Add an integer-class memory argument at its ABI-assigned register.
        pub fn addMemArgAt(
            self: *Self,
            register_index: u16,
            base_reg: GeneralReg,
            offset: i32,
            promote: Promotion,
        ) void {
            self.addDeferredRegArg(register_index, .{ .from_mem = .{
                .base = base_reg,
                .offset = offset,
                .promote = promote,
            } });
        }

        /// Add a by-value argument at an ABI-assigned byte offset in the
        /// outgoing stack argument area. Unassigned alignment gaps are left
        /// untouched because the ABI gives them no value semantics.
        pub fn addStackMemArgAt(
            self: *Self,
            stack_byte_offset: u32,
            base_reg: GeneralReg,
            source_offset: i32,
            size: usize,
            promote: Promotion,
        ) Allocator.Error!void {
            if (promote != .none) {
                // A promoted argument's slot carries the promoted width, not
                // the Roc value's own bytes.
                try self.addStackArg(stack_byte_offset, Promotion.promoted_stack_size, .{ .from_mem = .{
                    .base = base_reg,
                    .offset = source_offset,
                    .promote = promote,
                } });
                return;
            }
            try self.addStackMemPieces(stack_byte_offset, base_reg, source_offset, size);
        }

        /// Add an indirectly-passed argument pointer at an ABI-assigned stack
        /// offset. The argument's pointee remains in the caller frame.
        pub fn addStackLeaArgAt(
            self: *Self,
            stack_byte_offset: u32,
            base_reg: GeneralReg,
            source_offset: i32,
        ) Allocator.Error!void {
            try self.addStackArg(stack_byte_offset, word_bytes, .{ .from_lea = .{ .base = base_reg, .offset = source_offset } });
        }

        fn addStackMemPieces(self: *Self, stack_byte_offset: u32, base_reg: GeneralReg, source_offset: i32, size: usize) Allocator.Error!void {
            var copied: usize = 0;
            while (copied < size) {
                const remaining = size - copied;
                const piece_size: u8 = if (remaining >= word_bytes) word_bytes else if (remaining >= 4) 4 else if (remaining >= 2) 2 else 1;
                try self.addStackArg(
                    stack_byte_offset + @as(u32, @intCast(copied)),
                    piece_size,
                    .{ .from_mem = .{ .base = base_reg, .offset = source_offset + @as(i32, @intCast(copied)) } },
                );
                copied += piece_size;
            }
        }

        fn addStackArg(self: *Self, byte_offset: u32, size: u8, src: ArgSource) Allocator.Error!void {
            std.debug.assert(size == 1 or size == 2 or size == 4 or size == 8);
            const arg: StackArg = .{ .byte_offset = byte_offset, .size = size, .src = src };
            if (self.stack_args_spilled.capacity == 0) {
                if (self.stack_args_inline_len < inline_stack_arg_count) {
                    self.stack_args_inline[self.stack_args_inline_len] = arg;
                    self.stack_args_inline_len += 1;
                } else {
                    try self.stack_args_spilled.ensureTotalCapacity(self.emit.allocator, 2 * inline_stack_arg_count);
                    self.stack_args_spilled.appendSliceAssumeCapacity(&self.stack_args_inline);
                    self.stack_args_spilled.appendAssumeCapacity(arg);
                }
            } else {
                try self.stack_args_spilled.append(self.emit.allocator, arg);
            }
            self.stack_arg_size = @max(self.stack_arg_size, byte_offset + size);
        }

        fn addImplicitStackArg(self: *Self, src: ArgSource) Allocator.Error!void {
            const byte_offset = std.mem.alignForward(u32, self.stack_arg_size, word_bytes);
            try self.addStackArg(byte_offset, word_bytes, src);
        }

        /// Add 1 to the argument count. Each method that adds an argument
        /// calls this first. The count lets a debug build catch a call that
        /// passes too many or too few arguments. Release builds skip it.
        fn countArg(self: *Self) void {
            if (std.debug.runtime_safety) self.arg_widths.count += 1;
        }

        /// Mark the argument just added as 64-bit. The `…Wide64` methods call
        /// this after adding their argument. This lets a debug build catch a
        /// 64-bit value passed where the function takes a word, or the
        /// reverse, which would break on 32-bit targets. Release builds skip
        /// it.
        fn markLastArgWide64(self: *Self) void {
            if (std.debug.runtime_safety) self.arg_widths.wide64 |= @as(u64, 1) << @intCast(self.arg_widths.count - 1);
        }

        /// In debug builds, check the arguments against the parameters of
        /// `callee`, given as `params`: there must be one argument per
        /// parameter, and the `…Wide64` arguments must be exactly the `u64`
        /// and `i64` parameters.
        pub fn assertArgWidths(self: *const Self, callee: []const u8, params: ParamWidths) void {
            if (!std.debug.runtime_safety) return;
            const args = self.arg_widths;
            if (args.count != params.count) {
                invariant("dev backend invariant violated: a call to {s} passes {d} arguments to its {d} parameters", .{ callee, args.count, params.count });
            }
            if (args.wide64 != params.wide64) {
                invariant("dev backend invariant violated: a call to {s} passes arguments 0b{b} through a Wide64 builder method, but its u64 and i64 parameters are 0b{b} (bit i is argument i)", .{ callee, args.wide64, params.wide64 });
            }
        }

        fn addDeferredRegArg(self: *Self, register_index: usize, src: ArgSource) void {
            std.debug.assert(register_index < CC_EMIT.PARAM_REGS.len);
            std.debug.assert(self.reg_arg_count < self.reg_args.len);
            for (self.reg_args[0..self.reg_arg_count]) |arg| {
                std.debug.assert(arg.dst_index != register_index);
            }
            self.reg_args[self.reg_arg_count] = .{ .dst_index = @intCast(register_index), .src = src };
            self.reg_arg_count += 1;
            self.int_arg_index = @max(self.int_arg_index, register_index + 1);
        }

        /// Add immediate value argument
        pub fn addImmArg(self: *Self, value: i64) Allocator.Error!void {
            self.countArg();
            if (self.int_arg_index < CC_EMIT.PARAM_REGS.len) {
                self.addDeferredRegArg(self.int_arg_index, .{ .from_imm = value });
            } else {
                try self.addImplicitStackArg(.{ .from_imm = value });
            }
        }

        /// Add a 64-bit immediate argument. At an 8-byte word this is
        /// `addImmArg`. At a 4-byte word its low and high words take a
        /// register pair or a stack slot (see `addPairArg`). Like
        /// `addRegArgWide64`, it marks the argument as 64-bit.
        pub fn addImmArgWide64(self: *Self, value: i64) Allocator.Error!void {
            if (widths.word_bits == 64) {
                try self.addImmArg(value);
            } else {
                self.countArg();
                const bits: u64 = @bitCast(value);
                try self.addPairArg(
                    .{ .from_imm = @as(u32, @truncate(bits)) },
                    .{ .from_imm = @as(u32, @truncate(bits >> 32)) },
                );
            }
            self.markLastArgWide64();
        }

        /// Add a float argument from a float register.
        /// Windows x64: Uses position-based registers (XMM0-3 mirror arg positions 0-3).
        ///              A float arg at position 1 goes in XMM1, consuming both int and float slots.
        /// System V / AAPCS64: Uses a separate float register pool.
        /// AAPCS32: Uses the lowest free S registers (see `vfp_used`).
        pub fn addFloatRegArg(self: *Self, src_reg: FloatReg, is_f64: bool) Allocator.Error!void {
            self.countArg();
            switch (isa) {
                .arm32 => return self.addFloatRegArgArm32(src_reg, is_f64),
                .x86_64, .aarch64 => {},
            }
            if (comptime uses_position_based_float_args) {
                // Windows x64: float args use same position as int args
                // XMM0 for arg 0, XMM1 for arg 1, etc.
                if (self.int_arg_index < CC_EMIT.FLOAT_PARAM_REGS.len) {
                    const dst = CC_EMIT.FLOAT_PARAM_REGS[self.int_arg_index];
                    if (dst != src_reg) {
                        if (is_f64) {
                            try self.emit.movsdRegReg(dst, src_reg);
                        } else {
                            try self.emit.movssRegReg(dst, src_reg);
                        }
                    }
                    self.int_arg_index += 1;
                } else {
                    // Float args beyond position 3 go on stack
                    // TODO: Implement stack float args for Windows CallBuilder.
                    @panic("TODO: stack float args not yet implemented for Windows CallBuilder");
                }
            } else {
                // System V / AAPCS64: separate float register pool
                if (self.float_arg_index < CC_EMIT.FLOAT_PARAM_REGS.len) {
                    const dst = CC_EMIT.FLOAT_PARAM_REGS[self.float_arg_index];
                    if (dst != src_reg) {
                        if (comptime @hasDecl(EmitType, "fmovRegReg")) {
                            if (is_f64) {
                                try self.emit.fmovRegReg(.double, dst, src_reg);
                            } else {
                                try self.emit.fmovRegReg(.single, dst, src_reg);
                            }
                        } else if (is_f64) {
                            try self.emit.movsdRegReg(dst, src_reg);
                        } else {
                            try self.emit.movssRegReg(dst, src_reg);
                        }
                    }
                    self.float_arg_index += 1;
                } else {
                    // Float args beyond the register pool go on stack
                    // TODO: Implement stack float args for System V CallBuilder.
                    @panic("TODO: stack float args not yet implemented for System V CallBuilder");
                }
            }
        }

        /// Add a f64 float argument from a float register (convenience wrapper).
        pub fn addF64RegArg(self: *Self, src_reg: FloatReg) Allocator.Error!void {
            try self.addFloatRegArg(src_reg, true);
        }

        /// Add a f32 float argument from a float register (convenience wrapper).
        pub fn addF32RegArg(self: *Self, src_reg: FloatReg) Allocator.Error!void {
            try self.addFloatRegArg(src_reg, false);
        }

        /// Add a float argument by loading from memory.
        /// Windows x64: Uses position-based registers (XMM0-3 mirror arg positions 0-3).
        /// System V / AAPCS64: Uses a separate float register pool.
        /// AAPCS32: Uses the lowest free S registers (see `vfp_used`).
        pub fn addFloatMemArg(self: *Self, base_reg: GeneralReg, offset: i32, size: u8) Allocator.Error!void {
            self.countArg();
            switch (isa) {
                .arm32 => return self.emitVfpLoadArm32(self.allocVfpArm32(size), base_reg, offset, size),
                .x86_64, .aarch64 => {},
            }
            if (comptime uses_position_based_float_args) {
                // Windows x64: float args use same position as int args
                if (self.int_arg_index < CC_EMIT.FLOAT_PARAM_REGS.len) {
                    try self.emitFloatLoad(CC_EMIT.FLOAT_PARAM_REGS[self.int_arg_index], base_reg, offset, size);
                    self.int_arg_index += 1;
                } else {
                    // TODO: Implement stack float args for Windows CallBuilder.
                    @panic("TODO: stack float args not yet implemented for Windows CallBuilder");
                }
            } else {
                // System V / AAPCS64: separate float register pool
                if (self.float_arg_index < CC_EMIT.FLOAT_PARAM_REGS.len) {
                    try self.emitFloatLoad(CC_EMIT.FLOAT_PARAM_REGS[self.float_arg_index], base_reg, offset, size);
                    self.float_arg_index += 1;
                } else {
                    // TODO: Implement stack float args for System V CallBuilder.
                    @panic("TODO: stack float args not yet implemented for System V CallBuilder");
                }
            }
        }

        /// Load a float/vector argument into the exact register selected by
        /// the physical ABI assignment. On arm32 `register_index` is the
        /// value's first S register (s0-s15), as `layout.abi` assigns it.
        pub fn addFloatMemArgAt(self: *Self, register_index: u16, base_reg: GeneralReg, offset: i32, size: u8) Allocator.Error!void {
            switch (isa) {
                .arm32 => {
                    const slots: u32 = size / 4;
                    std.debug.assert(register_index + slots <= 16 and register_index % slots == 0);
                    self.vfp_used |= @intCast(((@as(u32, 1) << @intCast(slots)) - 1) << @intCast(register_index));
                    return self.emitVfpLoadArm32(@intCast(register_index), base_reg, offset, size);
                },
                .x86_64, .aarch64 => {},
            }
            std.debug.assert(register_index < CC_EMIT.FLOAT_PARAM_REGS.len);
            try self.emitFloatLoad(CC_EMIT.FLOAT_PARAM_REGS[register_index], base_reg, offset, size);
            if (comptime uses_position_based_float_args) {
                self.int_arg_index = @max(self.int_arg_index, @as(usize, register_index) + 1);
            } else {
                self.float_arg_index = @max(self.float_arg_index, @as(usize, register_index) + 1);
            }
        }

        /// Move an f32 or f64 argument into the lowest free S register or
        /// aligned S-register pair (AAPCS32 back-filling). An f32 lives in
        /// the low S half of its D register.
        fn addFloatRegArgArm32(self: *Self, src_reg: FloatReg, is_f64: bool) Allocator.Error!void {
            const s_index = self.allocVfpArm32(if (is_f64) 8 else 4);
            if (is_f64) {
                const dst: arm32.DReg = @fromBackingInt(s_index / 2);
                if (dst != src_reg) try self.emit.vmovF64(dst, src_reg);
            } else {
                const dst: arm32.SReg = @fromBackingInt(s_index);
                if (dst != src_reg.sLow()) try self.emit.vmovF32(dst, src_reg.sLow());
            }
        }

        /// Take the lowest free, naturally aligned run of `size / 4` S
        /// registers in s0-s15 (AAPCS32 back-filling) and return its first.
        fn allocVfpArm32(self: *Self, size: u8) u5 {
            const slots: u32 = size / 4;
            const run: u32 = (@as(u32, 1) << @intCast(slots)) - 1;
            var first: u32 = 0;
            while (first + slots <= 16) : (first += slots) {
                if (self.vfp_used & (run << @intCast(first)) == 0) {
                    self.vfp_used |= @intCast(run << @intCast(first));
                    return @intCast(first);
                }
            }
            // The methods without an explicit register are for calls with a
            // fixed signature, and none passes more floats than s0-s15 hold.
            invariant("dev backend invariant violated: an arm32 call passes more float arguments than s0-s15 hold", .{});
        }

        /// Load a float or vector argument into the S registers starting at
        /// `s_index`. A vector is two VLDRs, since VLD1 takes no offset.
        fn emitVfpLoadArm32(self: *Self, s_index: u5, base_reg: GeneralReg, offset: i32, size: u8) Allocator.Error!void {
            switch (size) {
                4 => {
                    const at = try arm32.reachable(self.emit, .vfp, base_reg, offset, 0);
                    try self.emit.vldrF32(@fromBackingInt(s_index), at.base, at.offset);
                },
                8 => {
                    const at = try arm32.reachable(self.emit, .vfp, base_reg, offset, 0);
                    try self.emit.vldrF64(@fromBackingInt(s_index / 2), at.base, at.offset);
                },
                16 => {
                    const at = try arm32.reachable(self.emit, .vfp, base_reg, offset, 8);
                    const low: arm32.DReg = @fromBackingInt(s_index / 2);
                    try self.emit.vldrF64(low, at.base, at.offset);
                    try self.emit.vldrF64(@fromBackingInt(@backingInt(low) + 1), at.base, at.offset + 8);
                },
                else => invariant("dev backend invariant violated: arm32 float argument load of size {d}, expected 4, 8, or 16", .{size}),
            }
        }

        /// Load a float from memory into a float register, dispatching to the target's emit.
        fn emitFloatLoad(self: *Self, dst: FloatReg, base_reg: GeneralReg, offset: i32, size: u8) Allocator.Error!void {
            if (comptime @hasDecl(EmitType, "fldrRegMemSoff")) {
                switch (size) {
                    4 => try self.emit.fldrRegMemSoff(.single, dst, base_reg, offset),
                    8 => try self.emit.fldrRegMemSoff(.double, dst, base_reg, offset),
                    16 => try self.emit.ldrQRegMemSoff(dst, base_reg, offset),
                    else => invariant("dev backend invariant violated: float argument load of size {d}, expected 4, 8, or 16", .{size}),
                }
            } else if (comptime @hasDecl(EmitType, "fldrRegMemUoff")) {
                switch (size) {
                    4 => try self.emit.fldrRegMemUoff(.single, dst, base_reg, @intCast(offset)),
                    8 => try self.emit.fldrRegMemUoff(.double, dst, base_reg, @intCast(offset)),
                    else => invariant("dev backend invariant violated: float argument load of size {d}, expected 4 or 8", .{size}),
                }
            } else {
                switch (size) {
                    4 => try self.emit.movssRegMem(dst, base_reg, offset),
                    8 => try self.emit.movsdRegMem(dst, base_reg, offset),
                    16 => try self.emit.movdquRegMem(dst, base_reg, offset),
                    else => invariant("dev backend invariant violated: float argument load of size {d}, expected 4, 8, or 16", .{size}),
                }
            }
        }

        /// Add a f64 float argument by loading from memory (convenience wrapper).
        pub fn addF64MemArg(self: *Self, base_reg: GeneralReg, offset: i32) Allocator.Error!void {
            try self.addFloatMemArg(base_reg, offset, 8);
        }

        /// Add a f32 float argument by loading from memory (convenience wrapper).
        pub fn addF32MemArg(self: *Self, base_reg: GeneralReg, offset: i32) Allocator.Error!void {
            try self.addFloatMemArg(base_reg, offset, 4);
        }

        /// Emit a single argument instruction: move source to destination register.
        fn emitArgInst(self: *Self, dst: GeneralReg, src: ArgSource) Allocator.Error!void {
            switch (src) {
                .from_reg => |reg| {
                    if (dst != reg) try self.emitMoveReg(dst, reg);
                },
                .from_lea => |lea| {
                    switch (isa) {
                        .arm32 => try arm32.emitAddImm(self.emit, dst, lea.base, lea.offset),
                        .aarch64 => {
                            if (lea.offset >= 0 and lea.offset <= 4095) {
                                try self.emit.addRegRegImm12(.w64, dst, lea.base, @intCast(lea.offset));
                            } else if (lea.offset < 0 and -lea.offset <= 4095) {
                                try self.emit.subRegRegImm12(.w64, dst, lea.base, @intCast(-lea.offset));
                            } else {
                                // Offset too large for imm12—use movRegImm64 + add
                                try self.emit.movRegImm64(dst, @bitCast(@as(i64, lea.offset)));
                                try self.emit.addRegRegReg(.w64, dst, lea.base, dst);
                            }
                        },
                        .x86_64 => {
                            try self.emit.leaRegMem(dst, lea.base, lea.offset);
                        },
                    }
                },
                .from_mem => |mem| try self.emitLoadPromoted(dst, mem.base, mem.offset, mem.promote),
                .from_imm => |value| {
                    switch (isa) {
                        .arm32 => try self.emit.movRegImm32(dst, arm32Word(value)),
                        .aarch64 => try self.emit.movRegImm64(dst, @bitCast(value)),
                        .x86_64 => try self.emit.movRegImm(dst, value),
                    }
                },
            }
        }

        /// dst = src, the whole general register.
        fn emitMoveReg(self: *Self, dst: GeneralReg, src: GeneralReg) Allocator.Error!void {
            switch (isa) {
                .arm32 => try self.emit.movRegReg(dst, src),
                .x86_64, .aarch64 => try self.emit.movRegReg(widths.word_width, dst, src),
            }
        }

        /// The 32-bit pattern of an immediate argument on arm32, which fits
        /// a register as a signed or an unsigned word.
        fn arm32Word(value: i64) u32 {
            if (value < std.math.minInt(i32) or value > std.math.maxInt(u32)) {
                invariant("dev backend invariant violated: arm32 immediate argument {d} does not fit a register", .{value});
            }
            return @truncate(@as(u64, @bitCast(value)));
        }

        /// Store a word to `base + offset` on arm32.
        fn emitStoreWordArm32(self: *Self, src: GeneralReg, base: GeneralReg, offset: i32) Allocator.Error!void {
            const at = try arm32.reachable(self.emit, .word, base, offset, 0);
            try self.emit.strRegMem(src, at.base, at.offset);
        }

        /// Load a value into `dst`, applying the C promotion it owes. An
        /// unpromoted value fills the whole register, which is what every
        /// register-sized value and every piece of an aggregate needs.
        fn emitLoadPromoted(
            self: *Self,
            dst: GeneralReg,
            base: GeneralReg,
            offset: i32,
            promote: Promotion,
        ) Allocator.Error!void {
            switch (isa) {
                .arm32 => {
                    const form: arm32.MemForm = switch (promote) {
                        .none => .word,
                        .zero_byte => .byte,
                        .sign_byte => .signed_byte,
                        .zero_halfword => .halfword,
                        .sign_halfword => .signed_halfword,
                    };
                    const at = try arm32.reachable(self.emit, form, base, offset, 0);
                    switch (promote) {
                        .none => try self.emit.ldrRegMem(dst, at.base, at.offset),
                        .zero_byte => try self.emit.ldrbRegMem(dst, at.base, at.offset),
                        .sign_byte => try self.emit.ldrsbRegMem(dst, at.base, at.offset),
                        .zero_halfword => try self.emit.ldrhRegMem(dst, at.base, at.offset),
                        .sign_halfword => try self.emit.ldrshRegMem(dst, at.base, at.offset),
                    }
                },
                .aarch64 => {
                    switch (promote) {
                        .none => try self.emit.ldrRegMemSoff(.w64, dst, base, offset),
                        .zero_byte => try self.emit.ldrbRegMemSoff(dst, base, offset),
                        .sign_byte => try self.emit.ldrsbRegMemSoff(dst, base, offset),
                        .zero_halfword => try self.emit.ldrhRegMemSoff(dst, base, offset),
                        .sign_halfword => try self.emit.ldrshRegMemSoff(dst, base, offset),
                    }
                },
                .x86_64 => {
                    switch (promote) {
                        .none => try self.emit.movRegMem(.w64, dst, base, offset),
                        .zero_byte => try self.emit.movzxBRegMem(dst, base, offset),
                        .sign_byte => try self.emit.movsxBRegMem(dst, base, offset),
                        .zero_halfword => try self.emit.movzxWRegMem(dst, base, offset),
                        .sign_halfword => try self.emit.movsxWRegMem(dst, base, offset),
                    }
                },
            }
        }

        /// Store the low `size` bytes of `reg` into the outgoing argument area.
        /// A packed-stack ABI gives a sub-word argument only its own bytes, so
        /// a wider store would overwrite the argument that follows it.
        fn storeNarrowedAarch64(self: *Self, reg: GeneralReg, size: u8, stack_offset: i32) Allocator.Error!void {
            switch (size) {
                1 => try self.emit.strbRegMemSoff(reg, CC_EMIT.STACK_PTR, stack_offset),
                2 => try self.emit.strhRegMemSoff(reg, CC_EMIT.STACK_PTR, stack_offset),
                4 => try self.emit.strRegMemSoff(.w32, reg, CC_EMIT.STACK_PTR, stack_offset),
                8 => try self.emit.strRegMemSoff(.w64, reg, CC_EMIT.STACK_PTR, stack_offset),
                else => unreachable, // every StackArg size is 1, 2, 4, or 8, asserted by addStackArg
            }
        }

        /// Emit one byte-exact stack argument piece for AArch64.
        /// Move the aarch64 stack pointer by `amount` bytes. `add` and `sub`
        /// take a 12-bit immediate, optionally shifted left by 12, so a larger
        /// amount is applied in chunks.
        fn adjustStackPointerAarch64(self: *Self, comptime direction: enum { down, up }, amount: u32) Allocator.Error!void {
            var remaining = amount;
            while (remaining != 0) {
                const high: u32 = @min(remaining >> 12, 4095);
                const shifted = high != 0;
                const imm: u12 = @intCast(if (shifted) high else remaining);
                switch (direction) {
                    .down => try self.emit.subRegRegImm12Shifted(.w64, CC_EMIT.STACK_PTR, CC_EMIT.STACK_PTR, imm, shifted),
                    .up => try self.emit.addRegRegImm12Shifted(.w64, CC_EMIT.STACK_PTR, CC_EMIT.STACK_PTR, imm, shifted),
                }
                remaining -= if (shifted) high << 12 else remaining;
            }
        }

        fn emitStackArgAarch64(self: *Self, arg: StackArg) Allocator.Error!void {
            const stack_offset: i32 = @intCast(CC_EMIT.SHADOW_SPACE + arg.byte_offset);
            switch (arg.src) {
                .from_reg => |reg| {
                    try storeNarrowedAarch64(self, reg, arg.size, stack_offset);
                },
                .from_imm => |value| {
                    try self.emit.movRegImm64(CC_EMIT.SCRATCH_REG, @bitCast(value));
                    try storeNarrowedAarch64(self, CC_EMIT.SCRATCH_REG, arg.size, stack_offset);
                },
                .from_lea => |lea| {
                    std.debug.assert(arg.size == 8);
                    // `add`/`sub` reach 4095 bytes; a frame larger than that
                    // needs the displacement materialized into a register.
                    if (lea.offset >= 0 and lea.offset <= 4095) {
                        try self.emit.addRegRegImm12(.w64, CC_EMIT.SCRATCH_REG, lea.base, @intCast(lea.offset));
                    } else if (lea.offset < 0 and -lea.offset <= 4095) {
                        try self.emit.subRegRegImm12(.w64, CC_EMIT.SCRATCH_REG, lea.base, @intCast(-lea.offset));
                    } else {
                        try self.emit.movRegImm64(CC_EMIT.SCRATCH_REG, @bitCast(@as(i64, lea.offset)));
                        try self.emit.addRegRegReg(.w64, CC_EMIT.SCRATCH_REG, lea.base, CC_EMIT.SCRATCH_REG);
                    }
                    try self.emit.strRegMemSoff(.w64, CC_EMIT.SCRATCH_REG, CC_EMIT.STACK_PTR, stack_offset);
                },
                .from_mem => |mem| {
                    if (mem.promote != .none) {
                        try self.emitLoadPromoted(CC_EMIT.SCRATCH_REG, mem.base, mem.offset, mem.promote);
                        try self.storeNarrowedAarch64(CC_EMIT.SCRATCH_REG, arg.size, stack_offset);
                        return;
                    }
                    switch (arg.size) {
                        1 => {
                            try self.emit.ldrbRegMemSoff(CC_EMIT.SCRATCH_REG, mem.base, mem.offset);
                            try self.emit.strbRegMemSoff(CC_EMIT.SCRATCH_REG, CC_EMIT.STACK_PTR, stack_offset);
                        },
                        2 => {
                            try self.emit.ldrhRegMemSoff(CC_EMIT.SCRATCH_REG, mem.base, mem.offset);
                            try self.emit.strhRegMemSoff(CC_EMIT.SCRATCH_REG, CC_EMIT.STACK_PTR, stack_offset);
                        },
                        4 => {
                            try self.emit.ldrRegMemSoff(.w32, CC_EMIT.SCRATCH_REG, mem.base, mem.offset);
                            try self.emit.strRegMemSoff(.w32, CC_EMIT.SCRATCH_REG, CC_EMIT.STACK_PTR, stack_offset);
                        },
                        8 => {
                            try self.emit.ldrRegMemSoff(.w64, CC_EMIT.SCRATCH_REG, mem.base, mem.offset);
                            try self.emit.strRegMemSoff(.w64, CC_EMIT.SCRATCH_REG, CC_EMIT.STACK_PTR, stack_offset);
                        },
                        else => unreachable, // every StackArg size is 1, 2, 4, or 8, asserted by addStackArg
                    }
                },
            }
        }

        fn emitStackArgX86(self: *Self, arg: StackArg) Allocator.Error!void {
            const stack_offset: i32 = @intCast(CC_EMIT.SHADOW_SPACE + arg.byte_offset);
            const width: x86_64.RegisterWidth = switch (arg.size) {
                1 => .w8,
                2 => .w16,
                4 => .w32,
                8 => .w64,
                else => unreachable, // every StackArg size is 1, 2, 4, or 8, asserted by addStackArg
            };
            switch (arg.src) {
                .from_reg => |reg| {
                    std.debug.assert(arg.size == 8);
                    try self.emit.movMemReg(width, CC_EMIT.STACK_PTR, stack_offset, reg);
                },
                .from_imm => |value| {
                    std.debug.assert(arg.size == 8);
                    try self.emit.movRegImm(CC_EMIT.SCRATCH_REG, value);
                    try self.emit.movMemReg(width, CC_EMIT.STACK_PTR, stack_offset, CC_EMIT.SCRATCH_REG);
                },
                .from_lea => |lea| {
                    std.debug.assert(arg.size == 8);
                    try self.emit.leaRegMem(CC_EMIT.SCRATCH_REG, lea.base, lea.offset);
                    try self.emit.movMemReg(width, CC_EMIT.STACK_PTR, stack_offset, CC_EMIT.SCRATCH_REG);
                },
                .from_mem => |mem| {
                    if (mem.promote != .none) {
                        try self.emitLoadPromoted(CC_EMIT.SCRATCH_REG, mem.base, mem.offset, mem.promote);
                    } else {
                        try self.emit.movRegMem(width, CC_EMIT.SCRATCH_REG, mem.base, mem.offset);
                    }
                    try self.emit.movMemReg(width, CC_EMIT.STACK_PTR, stack_offset, CC_EMIT.SCRATCH_REG);
                },
            }
        }

        /// Store one arm32 stack argument piece of 1, 2 or 4 bytes at
        /// `[sp + byte_offset]`. A value not already in a register goes
        /// through r12.
        fn emitStackArgArm32(self: *Self, arg: StackArg) Allocator.Error!void {
            const scratch = CC_EMIT.SCRATCH_REG;
            const value: GeneralReg = switch (arg.src) {
                .from_reg => |reg| reg,
                .from_imm => |imm| value: {
                    try self.emit.movRegImm32(scratch, arm32Word(imm));
                    break :value scratch;
                },
                .from_lea => |lea| value: {
                    try arm32.emitAddImm(self.emit, scratch, lea.base, lea.offset);
                    break :value scratch;
                },
                .from_mem => |mem| value: {
                    // A piece narrower than a word is loaded at its own
                    // width; a promoted value is loaded with its promotion.
                    const load: Promotion = if (mem.promote != .none) mem.promote else switch (arg.size) {
                        1 => .zero_byte,
                        2 => .zero_halfword,
                        4 => .none,
                        else => unreachable, // arm32 stack pieces are at most a word: every addStackArg caller passes at most word_bytes on arm32
                    };
                    try self.emitLoadPromoted(scratch, mem.base, mem.offset, load);
                    break :value scratch;
                },
            };
            const offset: i32 = @intCast(arg.byte_offset);
            switch (arg.size) {
                1 => {
                    const at = try arm32.reachable(self.emit, .byte, CC_EMIT.STACK_PTR, offset, 0);
                    try self.emit.strbRegMem(value, at.base, at.offset);
                },
                2 => {
                    const at = try arm32.reachable(self.emit, .halfword, CC_EMIT.STACK_PTR, offset, 0);
                    try self.emit.strhRegMem(value, at.base, at.offset);
                },
                4 => try self.emitStoreWordArm32(value, CC_EMIT.STACK_PTR, offset),
                else => unreachable, // arm32 stack pieces are at most a word: every addStackArg caller passes at most word_bytes on arm32
            }
        }

        /// Move the arm32 stack pointer by `amount` bytes, through r12 when
        /// the amount is not a modified immediate. r12 holds nothing then:
        /// no argument comes from it, and no result goes in it.
        fn adjustStackPointerArm32(self: *Self, comptime direction: enum { down, up }, amount: u32) Allocator.Error!void {
            const sp = CC_EMIT.STACK_PTR;
            if (arm32.ModImm.encode(amount)) |imm| {
                switch (direction) {
                    .down => try self.emit.subRegRegModImm(sp, sp, imm),
                    .up => try self.emit.addRegRegModImm(sp, sp, imm),
                }
                return;
            }
            try self.emit.movRegImm32(CC_EMIT.SCRATCH_REG, amount);
            switch (direction) {
                .down => try self.emit.subRegRegReg(sp, sp, CC_EMIT.SCRATCH_REG),
                .up => try self.emit.addRegRegReg(sp, sp, CC_EMIT.SCRATCH_REG),
            }
        }

        /// If stack args will use SCRATCH_REG as a temp, and a deferred register arg
        /// sources from SCRATCH_REG, save SCRATCH_REG to the caller's frame and
        /// redirect the deferred arg to load from memory instead.
        fn saveScratchIfConflict(self: *Self) Allocator.Error!void {
            switch (isa) {
                // No argument comes from r12 on arm32: the register pool
                // never hands it out.
                .aarch64, .arm32 => return,
                .x86_64 => {},
            }

            // Check if any stack arg needs SCRATCH_REG as a temp
            const needs_scratch = for (self.stackArgs()) |arg| {
                if (arg.src != .from_reg) break true;
            } else false;
            if (!needs_scratch) return;

            // Check if any deferred register arg sources from SCRATCH_REG
            for (self.reg_args[0..self.reg_arg_count]) |*ra| {
                if (ra.src == .from_reg and ra.src.from_reg == CC_EMIT.SCRATCH_REG) {
                    // Allocate a stack slot in the caller's frame and save SCRATCH_REG
                    self.stack_offset.* -= 8;
                    const save_offset = self.stack_offset.*;
                    try self.emit.movMemReg(.w64, CC_EMIT.BASE_PTR, save_offset, CC_EMIT.SCRATCH_REG);
                    ra.src = .{ .from_mem = .{ .base = CC_EMIT.BASE_PTR, .offset = save_offset } };
                    break;
                }
            }
        }

        /// Deferred arg sources that read through a base register cannot safely keep
        /// that register live if it is also one of the destination parameter regs.
        /// Materialize those sources into caller-frame slots first so later parallel
        /// moves read from stable memory instead of a clobbered base register.
        ///
        /// Every public call emission path must run this before resolving deferred
        /// register arguments. Direct, indirect, and relocatable calls are all one
        /// simultaneous ABI assignment from original argument sources to parameter
        /// registers.
        fn stabilizeDeferredMemorySources(self: *Self) Allocator.Error!void {
            if (self.reg_arg_count == 0) return;

            var has_dst_reg = @as([32]bool, @splat(false));
            for (self.reg_args[0..self.reg_arg_count]) |ra| {
                has_dst_reg[@backingInt(CC_EMIT.PARAM_REGS[ra.dst_index])] = true;
            }

            for (self.reg_args[0..self.reg_arg_count]) |*ra| {
                switch (ra.src) {
                    .from_mem => |mem| {
                        if (!has_dst_reg[@backingInt(mem.base)]) continue;

                        const save_offset = self.allocCallerTempSlot();
                        switch (isa) {
                            .arm32 => {
                                try self.emitLoadPromoted(CC_EMIT.SCRATCH_REG, mem.base, mem.offset, .none);
                                try self.emitStoreWordArm32(CC_EMIT.SCRATCH_REG, CC_EMIT.BASE_PTR, save_offset);
                            },
                            .aarch64 => {
                                try self.emit.ldrRegMemSoff(.w64, CC_EMIT.SCRATCH_REG, mem.base, mem.offset);
                                try self.emit.strRegMemSoff(.w64, CC_EMIT.SCRATCH_REG, CC_EMIT.BASE_PTR, save_offset);
                            },
                            .x86_64 => {
                                try self.emit.movRegMem(.w64, CC_EMIT.SCRATCH_REG, mem.base, mem.offset);
                                try self.emit.movMemReg(.w64, CC_EMIT.BASE_PTR, save_offset, CC_EMIT.SCRATCH_REG);
                            },
                        }
                        // The relocated copy is byte-identical, so the value
                        // still owes its promotion when it is finally loaded.
                        ra.src = .{ .from_mem = .{
                            .base = CC_EMIT.BASE_PTR,
                            .offset = save_offset,
                            .promote = mem.promote,
                        } };
                    },
                    .from_lea => |lea| {
                        if (!has_dst_reg[@backingInt(lea.base)]) continue;

                        const save_offset = self.allocCallerTempSlot();
                        switch (isa) {
                            .arm32 => try arm32.emitAddImm(self.emit, CC_EMIT.SCRATCH_REG, lea.base, lea.offset),
                            .aarch64 => {
                                if (lea.offset >= 0 and lea.offset <= 4095) {
                                    try self.emit.addRegRegImm12(.w64, CC_EMIT.SCRATCH_REG, lea.base, @intCast(lea.offset));
                                } else if (lea.offset < 0 and -lea.offset <= 4095) {
                                    try self.emit.subRegRegImm12(.w64, CC_EMIT.SCRATCH_REG, lea.base, @intCast(-lea.offset));
                                } else {
                                    try self.emit.movRegImm64(CC_EMIT.SCRATCH_REG, @bitCast(@as(i64, lea.offset)));
                                    try self.emit.addRegRegReg(.w64, CC_EMIT.SCRATCH_REG, lea.base, CC_EMIT.SCRATCH_REG);
                                }
                            },
                            .x86_64 => {
                                try self.emit.leaRegMem(CC_EMIT.SCRATCH_REG, lea.base, lea.offset);
                            },
                        }
                        switch (isa) {
                            .arm32 => try self.emitStoreWordArm32(CC_EMIT.SCRATCH_REG, CC_EMIT.BASE_PTR, save_offset),
                            .aarch64 => {
                                try self.emit.strRegMemSoff(.w64, CC_EMIT.SCRATCH_REG, CC_EMIT.BASE_PTR, save_offset);
                            },
                            .x86_64 => {
                                try self.emit.movMemReg(.w64, CC_EMIT.BASE_PTR, save_offset, CC_EMIT.SCRATCH_REG);
                            },
                        }
                        ra.src = .{ .from_mem = .{ .base = CC_EMIT.BASE_PTR, .offset = save_offset } };
                    },
                    .from_reg, .from_imm => {},
                }
            }
        }

        fn allocCallerTempSlot(self: *Self) i32 {
            switch (isa) {
                .arm32 => {
                    self.stack_offset.* -= 4;
                    return self.stack_offset.*;
                },
                .aarch64 => {
                    const offset = self.stack_offset.*;
                    self.stack_offset.* += 16;
                    return offset;
                },
                .x86_64 => {
                    self.stack_offset.* -= 8;
                    return self.stack_offset.*;
                },
            }
        }

        /// Resolve deferred register arguments using Rideau-Serpette-Leroy parallel move algorithm.
        /// This handles arbitrary permutations of param registers without clobbering,
        /// using SCRATCH_REG to break cycles. At most one scratch save per cycle.
        fn emitDeferredRegArgs(self: *Self) Allocator.Error!void {
            if (self.reg_arg_count == 0) return;

            var statuses = @as([CC_EMIT.PARAM_REGS.len]MoveStatus, @splat(.to_move));
            // Mutable copy of sources—cycle breaking redirects sources to SCRATCH_REG
            var sources: [CC_EMIT.PARAM_REGS.len]ArgSource = undefined;
            for (self.reg_args[0..self.reg_arg_count], 0..) |arg, i| {
                sources[i] = arg.src;
            }

            for (0..self.reg_arg_count) |i| {
                if (statuses[i] == .to_move) {
                    try self.moveTree(i, &statuses, &sources);
                }
            }
        }

        /// Process one deferred register arg and everything it depends on, emitting
        /// each move only after the moves that read its destination. Uses an explicit
        /// fixed-size DFS stack (bounded by the param-register count) rather than
        /// recursion, so it never grows the native call stack. Cycles are broken by
        /// saving the conflicting source to SCRATCH_REG, exactly as before.
        fn moveTree(self: *Self, start: usize, statuses: *[CC_EMIT.PARAM_REGS.len]MoveStatus, sources: *[CC_EMIT.PARAM_REGS.len]ArgSource) Allocator.Error!void {
            const Frame = struct { i: usize, scan: usize };
            var stack: [CC_EMIT.PARAM_REGS.len]Frame = undefined;
            var depth: usize = 0;

            statuses[start] = .being_moved;
            stack[0] = .{ .i = start, .scan = 0 };
            depth = 1;

            while (depth > 0) {
                const frame = &stack[depth - 1];
                const dst = CC_EMIT.PARAM_REGS[self.reg_args[frame.i].dst_index];

                // Resume scanning args that read from our destination register.
                var dependency: ?usize = null;
                while (frame.scan < self.reg_arg_count) {
                    const j = frame.scan;
                    frame.scan += 1;
                    if (j == frame.i) continue;
                    if (sources[j] != .from_reg) continue; // only reg sources can form conflicts
                    const src_reg = sources[j].from_reg;
                    if (src_reg != dst) continue;

                    // Arg j reads from dst—we'd clobber it.
                    switch (statuses[j]) {
                        .to_move => {
                            dependency = j;
                            break;
                        },
                        .being_moved => {
                            // CYCLE: save j's source to SCRATCH_REG.
                            try self.emitMoveReg(CC_EMIT.SCRATCH_REG, src_reg);
                            sources[j] = .{ .from_reg = CC_EMIT.SCRATCH_REG };
                        },
                        .moved => {}, // already handled
                    }
                }

                if (dependency) |j| {
                    // Resolve the dependency first, then resume this frame's scan.
                    statuses[j] = .being_moved;
                    stack[depth] = .{ .i = j, .scan = 0 };
                    depth += 1;
                } else {
                    // All conflicting args moved—now safe to emit our instruction.
                    try self.emitArgInst(dst, sources[frame.i]);
                    statuses[frame.i] = .moved;
                    depth -= 1;
                }
            }
        }

        /// Reserve the outgoing argument area, store the stack arguments, and
        /// move the register arguments into place. Returns the reserved size
        /// for `finishCall`.
        fn beginCall(self: *Self) Allocator.Error!u32 {
            // Calculate total stack space needed
            const stack_args_space: u32 = self.stack_arg_size;
            const total_unaligned: u32 = CC_EMIT.SHADOW_SPACE + stack_args_space;
            // Round up to 16-byte alignment (Windows x64 ABI requirement)
            const total_space: u32 = (total_unaligned + 15) & ~@as(u32, 15);

            // Assert stack is 16-byte aligned
            std.debug.assert(total_space % 16 == 0);
            // Assert shadow space is included when we have stack args
            std.debug.assert(self.stackArgs().len == 0 or total_space >= CC_EMIT.SHADOW_SPACE + self.stack_arg_size);

            switch (isa) {
                .arm32 => {
                    if (total_space > 0) {
                        try self.adjustStackPointerArm32(.down, total_space);
                    }
                    // Before the register moves, which may clobber their sources.
                    for (self.stackArgs()) |arg| {
                        try self.emitStackArgArm32(arg);
                    }
                },
                .x86_64 => {
                    // Save SCRATCH_REG if it conflicts with stack arg processing
                    try self.saveScratchIfConflict();

                    // Allocate all stack space at once
                    if (total_space > 0) {
                        try self.emit.subRegImm32(.w64, CC_EMIT.STACK_PTR, std.math.cast(i32, total_space) orelse return error.OutOfMemory);
                    }

                    // Store stack arguments BEFORE resolving deferred register args,
                    // because the parallel move may clobber registers that stack args
                    // source from (e.g., rhs operand in RCX/RDX when those are also
                    // param register destinations for the first 4 args).
                    for (self.stackArgs()) |arg| {
                        try self.emitStackArgX86(arg);
                    }
                },
                .aarch64 => {
                    // aarch64: allocate stack space and store stack args
                    if (total_space > 0) {
                        try self.adjustStackPointerAarch64(.down, total_space);
                    }

                    for (self.stackArgs()) |arg| {
                        try self.emitStackArgAarch64(arg);
                    }
                },
            }

            try self.stabilizeDeferredMemorySources();

            // Resolve deferred register args AFTER stack args are stored,
            // so the parallel move doesn't clobber stack arg source registers.
            try self.emitDeferredRegArgs();

            return total_space;
        }

        /// Release the argument area reserved by `beginCall` and restore R12
        /// if `init()` configured a save slot for it.
        fn finishCall(self: *Self, total_space: u32) Allocator.Error!void {
            switch (isa) {
                .arm32 => {
                    if (total_space > 0) {
                        try self.adjustStackPointerArm32(.up, total_space);
                    }
                },
                .x86_64 => {
                    // Restore stack pointer
                    if (total_space > 0) {
                        try self.emit.addRegImm32(.w64, CC_EMIT.STACK_PTR, std.math.cast(i32, total_space) orelse return error.OutOfMemory);
                    }

                    // Restore R12 if we saved it (Windows x64 only)
                    if (self.r12_save_offset) |offset| {
                        try self.emit.movRegMem(.w64, .R12, CC_EMIT.BASE_PTR, offset);
                    }
                },
                .aarch64 => {
                    if (total_space > 0) {
                        try self.adjustStackPointerAarch64(.up, total_space);
                    }
                },
            }
        }

        /// Emit call instruction and handle cleanup.
        /// If R12 save was configured via init(), R12 is automatically
        /// restored after the call returns.
        pub fn call(self: *Self, fn_addr: usize) Allocator.Error!void {
            const total_space = try self.beginCall();

            // Load function address into scratch register and call through it
            switch (isa) {
                .arm32 => {
                    // An absolute target is a function in the process that
                    // generated the code, so the code runs on an arm32 host,
                    // where every address is 32 bits. Code for another host
                    // calls through `callRelocatable`.
                    const addr = std.math.cast(u32, fn_addr) orelse invariant(
                        "dev backend invariant violated: arm32 call target 0x{x} is not a 32-bit address",
                        .{fn_addr},
                    );
                    try self.emit.movRegImm32(CC_EMIT.SCRATCH_REG, addr);
                    try self.emit.blxReg(CC_EMIT.SCRATCH_REG);
                },
                .aarch64 => {
                    try self.emit.movRegImm64(CC_EMIT.SCRATCH_REG, fn_addr);
                    try self.emit.blrReg(CC_EMIT.SCRATCH_REG);
                },
                .x86_64 => {
                    try self.emit.movRegImm64(CC_EMIT.SCRATCH_REG, @bitCast(@as(i64, @intCast(fn_addr))));
                    try self.emit.callReg(CC_EMIT.SCRATCH_REG);
                },
            }
            self.return_offset = self.emit.buf.items.len;

            try self.finishCall(total_space);
        }

        /// Call through a register (for indirect calls).
        /// If R12 save was configured via init(), R12 is automatically
        /// restored after the call returns.
        pub fn callReg(self: *Self, target: GeneralReg) Allocator.Error!void {
            const total_space = try self.beginCall();

            switch (isa) {
                .arm32 => {
                    try self.emit.blxReg(target);
                },
                .aarch64 => {
                    try self.emit.blrReg(target);
                },
                .x86_64 => {
                    try self.emit.callReg(target);
                },
            }
            self.return_offset = self.emit.buf.items.len;

            try self.finishCall(total_space);
        }

        /// Call a function by symbol name, emitting a relocatable call instruction.
        /// This is used for object file generation where we can't use direct function pointers.
        /// The linker will patch the call offset during linking.
        ///
        /// Arguments:
        /// - symbol: The target declared in the code generator symbol table
        /// - allocator: Allocator for the relocations list
        /// - relocations: The relocations list to append the relocation entry to
        ///
        /// Note: On x86_64, this emits `call rel32` (E8 xx xx xx xx).
        ///       On aarch64, this emits `bl offset` (26-bit signed offset).
        ///       On arm32, this emits `bl offset` (24-bit word offset).
        /// `codegen` is the target CodeGen owning `self.emit`: it records the
        /// call's relocation and, on aarch64, registers the site so a far
        /// image can redirect it to a stub.
        pub fn callRelocatable(self: *Self, symbol: SymbolTable.Id, codegen: anytype) Allocator.Error!void {
            const total_space = try self.beginCall();

            // Emit relocatable call instruction
            switch (isa) {
                .arm32, .aarch64 => {
                    std.debug.assert(&codegen.emit == self.emit);
                    try codegen.emitExternCall(symbol);
                },
                .x86_64 => {
                    const code_offset = self.emit.buf.items.len;
                    // call rel32 with 0 offset placeholder
                    try self.emit.callRel32(0);
                    // For x86_64, relocation points to the 4-byte offset after the E8 opcode
                    try codegen.relocations.append(codegen.allocator, .{
                        .linked_function = .{
                            .offset = @intCast(code_offset + 1),
                            .symbol = symbol,
                            .kind = .x86_call_rel32,
                        },
                    });
                },
            }
            self.return_offset = self.emit.buf.items.len;

            try self.finishCall(total_space);
        }
    };
}

// Tests
test "CC constants for Windows x64" {
    const WinEmit = x86_64.Emit(.x86_64_windows);
    try std.testing.expect(WinEmit.CC.PARAM_REGS.len >= 4);
    try std.testing.expect(WinEmit.CC.RETURN_REGS.len >= 1);
    try std.testing.expectEqual(@as(u8, 32), WinEmit.CC.SHADOW_SPACE);
}

test "CC constants for Linux x64" {
    const LinuxEmit = x86_64.Emit(.x86_64_sysv);
    try std.testing.expect(LinuxEmit.CC.PARAM_REGS.len >= 4);
    try std.testing.expect(LinuxEmit.CC.RETURN_REGS.len >= 1);
    try std.testing.expectEqual(@as(u8, 0), LinuxEmit.CC.SHADOW_SPACE);
}

test "CC constants for aarch64" {
    const Arm64Emit = aarch64.Emit(.aarch64_aapcs);
    try std.testing.expect(Arm64Emit.CC.PARAM_REGS.len >= 4);
    try std.testing.expect(Arm64Emit.CC.RETURN_REGS.len >= 1);
    try std.testing.expectEqual(@as(u8, 0), Arm64Emit.CC.SHADOW_SPACE);
}

test "CallBuilder with automatic R12 save/restore on Windows x64" {
    const WinEmit = x86_64.Emit(.x86_64_windows);
    const Builder = CallBuilder(WinEmit);

    var emit = WinEmit.init(std.testing.allocator);
    defer emit.deinit();

    // Simulate a stack offset like CodeGen would have
    var stack_offset: i32 = -16;

    // Initialize builder - on Windows, this will allocate R12 save slot
    const builder = try Builder.init(&emit, &stack_offset);

    // On Windows, should have emitted: mov [rbp-32], r12 and allocated 16 bytes
    // (16 bytes to maintain 16-byte alignment for i128/RocDec arguments)
    try std.testing.expect(emit.buf.items.len > 0);
    try std.testing.expectEqual(@as(i32, -32), stack_offset); // 16 bytes allocated
    try std.testing.expectEqual(@as(?i32, -32), builder.r12_save_offset);
}

test "CallBuilder with automatic R12 save/restore on Linux x64" {
    const LinuxEmit = x86_64.Emit(.x86_64_sysv);
    const Builder = CallBuilder(LinuxEmit);

    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    // Simulate a stack offset like CodeGen would have
    var stack_offset: i32 = -16;

    // Initialize builder - on Linux, no R12 save needed
    const builder = try Builder.init(&emit, &stack_offset);

    // On non-Windows, no save should have been emitted
    try std.testing.expectEqual(@as(usize, 0), emit.buf.items.len);
    try std.testing.expectEqual(@as(i32, -16), stack_offset); // unchanged
    try std.testing.expectEqual(@as(?i32, null), builder.r12_save_offset);
}

test "CallBuilder call restores R12 on Windows x64" {
    const WinEmit = x86_64.Emit(.x86_64_windows);
    const Builder = CallBuilder(WinEmit);

    var emit = WinEmit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = -16;

    // Initialize builder
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();
    const initial_len = emit.buf.items.len;

    // Add a simple argument
    try builder.addImmArg(42);

    // Make a call (using a dummy address)
    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > initial_len);

    // On Windows, the call sequence should include R12 restore at the end
    // Just verify r12_save_offset is set - the restore happens automatically
    try std.testing.expect(builder.r12_save_offset != null);
}

test "CallBuilder on Linux x64 doesn't allocate R12 slot" {
    const LinuxEmit = x86_64.Emit(.x86_64_sysv);
    const Builder = CallBuilder(LinuxEmit);

    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = -16;

    // Initialize builder - no R12 allocation on non-Windows
    const builder = try Builder.init(&emit, &stack_offset);

    // Stack offset should be unchanged
    try std.testing.expectEqual(@as(i32, -16), stack_offset);
    // No code should be emitted yet
    try std.testing.expectEqual(@as(usize, 0), emit.buf.items.len);
    try std.testing.expectEqual(@as(?i32, null), builder.r12_save_offset);
}

test "CallBuilder records which arguments are 64-bit, in parameter order" {
    const LinuxEmit = x86_64.Emit(.x86_64_sysv);
    const Builder = CallBuilder(LinuxEmit);

    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addLeaArg(.RBP, -24);
    try builder.addRegArgWide64(.RAX);
    try builder.addImmArg(4);
    try builder.addListBytesLenCapMemArgs(.RBP, -48);
    try builder.addImmArgWide64(-1);

    if (std.debug.runtime_safety) {
        try std.testing.expectEqual(7, builder.arg_widths.count);
        try std.testing.expectEqual(0b1000010, builder.arg_widths.wide64);
    }
    builder.assertArgWidths("test", .of(fn (*RocList, u64, u32, ?[*]u8, usize, usize, i64) callconv(.c) void));
}

test "CallBuilder on aarch64 counts float arguments in parameter order" {
    const Emit = aarch64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // On aarch64 floats go in their own registers: the float goes in V0 and
    // the integers in X0, X1 and so on. The count still follows parameter
    // order, so the float is argument 1.
    try builder.addLeaArg(.FP, -24);
    try builder.addF64RegArg(.V3);
    try builder.addRegArgWide64(.X9);
    try builder.addImmArg(4);
    try builder.addImmArgWide64(-1);

    if (std.debug.runtime_safety) {
        try std.testing.expectEqual(5, builder.arg_widths.count);
        try std.testing.expectEqual(0b10100, builder.arg_widths.wide64);
    }
    builder.assertArgWidths("test", .of(fn ([*]u8, f64, u64, u32, i64) callconv(.c) void));
}

test "CallBuilder 4-arg call with immediates on Linux x64" {
    const LinuxEmit = x86_64.Emit(.x86_64_sysv);
    const Builder = CallBuilder(LinuxEmit);

    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add 4 immediate arguments
    try builder.addImmArg(1);
    try builder.addImmArg(2);
    try builder.addImmArg(3);
    try builder.addImmArg(4);

    // Call a dummy address
    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Look for the call instruction (call r11 = 41 FF D3)
    var found_call = false;
    for (0..emit.buf.items.len - 2) |i| {
        if (emit.buf.items[i] == 0x41 and emit.buf.items[i + 1] == 0xFF and emit.buf.items[i + 2] == 0xD3) {
            found_call = true;
            break;
        }
    }
    try std.testing.expect(found_call);
}

test "CallBuilder 4-arg call with immediates on Windows x64" {
    const WinEmit = x86_64.Emit(.x86_64_windows);
    const Builder = CallBuilder(WinEmit);

    var emit = WinEmit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add 4 immediate arguments
    try builder.addImmArg(1);
    try builder.addImmArg(2);
    try builder.addImmArg(3);
    try builder.addImmArg(4);

    // Call a dummy address
    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Look for the call instruction (call r11 = 41 FF D3)
    var found_call = false;
    for (0..emit.buf.items.len - 2) |i| {
        if (emit.buf.items[i] == 0x41 and emit.buf.items[i + 1] == 0xFF and emit.buf.items[i + 2] == 0xD3) {
            found_call = true;
            break;
        }
    }
    try std.testing.expect(found_call);

    // Windows: should have sub rsp, 32 somewhere (shadow space)
    // sub rsp, 32 = 48 83 EC 20
    var found_sub = false;
    for (0..emit.buf.items.len - 3) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x83 and
            emit.buf.items[i + 2] == 0xEC and emit.buf.items[i + 3] == 0x20)
        {
            found_sub = true;
            break;
        }
    }
    try std.testing.expect(found_sub);
}

test "CallBuilder 6-arg call System V - all args in registers" {
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add 6 immediate arguments
    try builder.addImmArg(1);
    try builder.addImmArg(2);
    try builder.addImmArg(3);
    try builder.addImmArg(4);
    try builder.addImmArg(5);
    try builder.addImmArg(6);

    try builder.call(0x12345678);

    // System V: 6 register args (RDI, RSI, RDX, RCX, R8, R9) - no stack args,
    // each loaded with the zero-extending `mov r32, imm32`.
    try std.testing.expect(findPattern3(emit.buf.items, 0xBF, 0x01, 0x00) != null); // mov edi, 1
    try std.testing.expect(findPattern3(emit.buf.items, 0xBE, 0x02, 0x00) != null); // mov esi, 2
    try std.testing.expect(findPattern3(emit.buf.items, 0xBA, 0x03, 0x00) != null); // mov edx, 3
    try std.testing.expect(findPattern3(emit.buf.items, 0xB9, 0x04, 0x00) != null); // mov ecx, 4
    try std.testing.expect(findPattern3(emit.buf.items, 0x41, 0xB8, 0x05) != null); // mov r8d, 5
    try std.testing.expect(findPattern3(emit.buf.items, 0x41, 0xB9, 0x06) != null); // mov r9d, 6

    // Look for the call instruction (call r11 = 41 FF D3)
    var found_call = false;
    for (0..emit.buf.items.len - 2) |i| {
        if (emit.buf.items[i] == 0x41 and emit.buf.items[i + 1] == 0xFF and emit.buf.items[i + 2] == 0xD3) {
            found_call = true;
            break;
        }
    }
    try std.testing.expect(found_call);
}

test "CallBuilder 6-arg call Windows - 4 reg + 2 stack args" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add 6 immediate arguments
    try builder.addImmArg(1);
    try builder.addImmArg(2);
    try builder.addImmArg(3);
    try builder.addImmArg(4);
    try builder.addImmArg(5);
    try builder.addImmArg(6);

    try builder.call(0x12345678);

    // Windows x64: 4 register args (RCX, RDX, R8, R9) + 2 stack args
    // Stack args go at [RSP+32] and [RSP+40] (after shadow space)
    // Total stack space = 32 (shadow) + 16 (2 args) = 48
    try std.testing.expect(emit.buf.items.len > 50);

    // Look for the call instruction (call r11 = 41 FF D3)
    var found_call = false;
    for (0..emit.buf.items.len - 2) |i| {
        if (emit.buf.items[i] == 0x41 and emit.buf.items[i + 1] == 0xFF and emit.buf.items[i + 2] == 0xD3) {
            found_call = true;
            break;
        }
    }
    try std.testing.expect(found_call);

    // Look for sub rsp, 48 = 48 83 EC 30
    var found_sub = false;
    for (0..emit.buf.items.len - 3) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x83 and
            emit.buf.items[i + 2] == 0xEC and emit.buf.items[i + 3] == 0x30)
        {
            found_sub = true;
            break;
        }
    }
    try std.testing.expect(found_sub);
}

test "CallBuilder with register argument System V" {
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add a register argument (RAX -> first param reg RDI on System V)
    try builder.addRegArg(.RAX);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // System V: Should have mov rdi, rax (48 89 C7)
    var found_mov = false;
    for (0..emit.buf.items.len - 2) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x89 and emit.buf.items[i + 2] == 0xC7) {
            found_mov = true;
            break;
        }
    }
    try std.testing.expect(found_mov);
}

test "CallBuilder with register argument Windows" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add a register argument (RAX -> first param reg RCX on Windows)
    try builder.addRegArg(.RAX);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Windows: Should have mov rcx, rax (48 89 C1)
    var found_mov = false;
    for (0..emit.buf.items.len - 2) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x89 and emit.buf.items[i + 2] == 0xC1) {
            found_mov = true;
            break;
        }
    }
    try std.testing.expect(found_mov);
}

test "CallBuilder with LEA argument System V" {
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add a LEA argument (pointer to [RBP-32])
    try builder.addLeaArg(.RBP, -32);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // System V: lea rdi, [rbp-32] = 48 8D 7D E0
    var found_lea = false;
    for (0..emit.buf.items.len - 6) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x8D and emit.buf.items[i + 2] == 0x7D) {
            found_lea = true;
            break;
        }
    }
    try std.testing.expect(found_lea);
}

test "CallBuilder with LEA argument Windows" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add a LEA argument (pointer to [RBP-32])
    try builder.addLeaArg(.RBP, -32);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Windows: lea rcx, [rbp-32] = 48 8D 4D E0
    var found_lea = false;
    for (0..emit.buf.items.len - 6) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x8D and emit.buf.items[i + 2] == 0x4D) {
            found_lea = true;
            break;
        }
    }
    try std.testing.expect(found_lea);
}

test "CallBuilder with memory argument System V" {
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add a memory load argument (load from [RBP-16])
    try builder.addMemArg(.RBP, -16);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // System V: mov rdi, [rbp-16] = 48 8B 7D F0
    var found_mov = false;
    for (0..emit.buf.items.len - 6) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x8B and emit.buf.items[i + 2] == 0x7D) {
            found_mov = true;
            break;
        }
    }
    try std.testing.expect(found_mov);
}

test "CallBuilder with memory argument Windows" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add a memory load argument (load from [RBP-16])
    try builder.addMemArg(.RBP, -16);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Windows: mov rcx, [rbp-16] = 48 8B 4D F0
    var found_mov = false;
    for (0..emit.buf.items.len - 6) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x8B and emit.buf.items[i + 2] == 0x4D) {
            found_mov = true;
            break;
        }
    }
    try std.testing.expect(found_mov);
}

test "CallBuilder stack alignment is 16-byte on Windows" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add 5 arguments on Windows (4 reg + 1 stack)
    // Stack space = 32 (shadow) + 8 (1 arg) = 40, rounded up to 48 for alignment
    try builder.addImmArg(1);
    try builder.addImmArg(2);
    try builder.addImmArg(3);
    try builder.addImmArg(4);
    try builder.addImmArg(5);

    try builder.call(0x12345678);

    // Should allocate 48 bytes (32 shadow + 8 arg + 8 padding for 16-byte alignment)
    // Look for sub rsp, 48 = 48 83 EC 30
    var found_sub = false;
    for (0..emit.buf.items.len - 3) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x83 and
            emit.buf.items[i + 2] == 0xEC and emit.buf.items[i + 3] == 0x30)
        {
            found_sub = true;
            break;
        }
    }
    try std.testing.expect(found_sub);
}

test "CallBuilder return by pointer sets up first arg System V" {
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Set return by pointer (output at [RBP-64])
    try builder.setReturnByPointer(-64);

    // Add one more argument
    try builder.addImmArg(42);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // System V: First arg (RDI) should be LEA to output buffer
    // Look for lea rdi, [rbp-64] = 48 8D 7D C0
    var found_lea = false;
    for (0..emit.buf.items.len - 6) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x8D and emit.buf.items[i + 2] == 0x7D) {
            found_lea = true;
            break;
        }
    }
    try std.testing.expect(found_lea);
}

test "CallBuilder return by pointer sets up first arg Windows" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Set return by pointer (output at [RBP-64])
    try builder.setReturnByPointer(-64);

    // Add one more argument
    try builder.addImmArg(42);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Windows: First arg (RCX) should be LEA to output buffer
    // Look for lea rcx, [rbp-64] = 48 8D 4D C0
    var found_lea = false;
    for (0..emit.buf.items.len - 6) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x8D and emit.buf.items[i + 2] == 0x4D) {
            found_lea = true;
            break;
        }
    }
    try std.testing.expect(found_lea);
}

test "CallBuilder addF64RegArg uses correct XMM register" {
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add a float argument from XMM5 -> should move to XMM0 (first float param reg)
    try builder.addF64RegArg(.XMM5);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Look for movsd xmm0, xmm5 = F2 0F 10 C5
    var found_movsd = false;
    for (0..emit.buf.items.len -| 3) |i| {
        if (emit.buf.items[i] == 0xF2 and emit.buf.items[i + 1] == 0x0F and
            emit.buf.items[i + 2] == 0x10 and emit.buf.items[i + 3] == 0xC5)
        {
            found_movsd = true;
            break;
        }
    }
    try std.testing.expect(found_movsd);
}

test "CallBuilder addF64MemArg loads from memory to XMM" {
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add a float argument loaded from [RBP-48]
    try builder.addF64MemArg(.RBP, -48);

    try builder.call(0x12345678);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Look for movsd xmm0, [rbp-48] = F2 0F 10 45 D0
    var found_movsd_mem = false;
    for (0..emit.buf.items.len -| 4) |i| {
        if (emit.buf.items[i] == 0xF2 and emit.buf.items[i + 1] == 0x0F and
            emit.buf.items[i + 2] == 0x10 and emit.buf.items[i + 3] == 0x45 and emit.buf.items[i + 4] == 0xD0)
        {
            found_movsd_mem = true;
            break;
        }
    }
    try std.testing.expect(found_movsd_mem);
}

test "CallBuilder Windows position-based float regs" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // On Windows, args use position-based registers:
    // Position 0: RCX/XMM0, Position 1: RDX/XMM1, etc.
    // Add int arg at position 0 (uses RCX)
    try builder.addImmArg(100);
    // Add float arg at position 1 (should use XMM1, NOT XMM0!)
    try builder.addF64RegArg(.XMM5);

    try builder.call(0x12345678);

    // Look for movsd xmm1, xmm5 = F2 0F 10 CD
    var found_movsd_xmm1 = false;
    for (0..emit.buf.items.len -| 3) |i| {
        if (emit.buf.items[i] == 0xF2 and emit.buf.items[i + 1] == 0x0F and
            emit.buf.items[i + 2] == 0x10 and emit.buf.items[i + 3] == 0xCD)
        {
            found_movsd_xmm1 = true;
            break;
        }
    }
    try std.testing.expect(found_movsd_xmm1);
}

test "CallBuilder mixed int and float args" {
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Mix of int and float args (System V uses separate counters)
    try builder.addImmArg(1); // int arg 0 -> RDI
    try builder.addF64RegArg(.XMM5); // float arg -> XMM0
    try builder.addImmArg(2); // int arg 1 -> RSI

    try builder.call(0x12345678);

    // The integers take RDI and RSI and the float takes XMM0.
    try std.testing.expect(findPattern3(emit.buf.items, 0xBF, 0x01, 0x00) != null); // mov edi, 1
    try std.testing.expect(findPattern3(emit.buf.items, 0xBE, 0x02, 0x00) != null); // mov esi, 2
    try std.testing.expect(findPattern4(emit.buf.items, 0xF2, 0x0F, 0x10, 0xC5) != null); // movsd xmm0, xmm5
}

test "CallBuilder callReg allocates shadow space on Windows" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add some arguments
    try builder.addImmArg(1);
    try builder.addImmArg(2);

    // Use callReg instead of call
    try builder.callReg(.RAX);

    // Verify code was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Should have shadow space allocation: sub rsp, 32 = 48 83 EC 20
    var found_sub = false;
    for (0..emit.buf.items.len -| 3) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x83 and
            emit.buf.items[i + 2] == 0xEC and emit.buf.items[i + 3] == 0x20)
        {
            found_sub = true;
            break;
        }
    }
    try std.testing.expect(found_sub);

    // Should have call rax = FF D0
    var found_call_rax = false;
    for (0..emit.buf.items.len -| 1) |i| {
        if (emit.buf.items[i] == 0xFF and emit.buf.items[i + 1] == 0xD0) {
            found_call_rax = true;
            break;
        }
    }
    try std.testing.expect(found_call_rax);
}

test "CallBuilder R12 save emits correct MOV instruction on Windows" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = -16;
    _ = try Builder.init(&emit, &stack_offset);

    // On Windows, init should emit: mov [rbp-32], r12
    // mov [rbp+disp8], r12 = 4C 89 65 E0
    // REX.WR=4C, opcode=89, ModRM=65 (mod=01, reg=R12(4), rm=RBP(5)), disp8

    // Check that R12 save was emitted
    try std.testing.expect(emit.buf.items.len > 0);

    // Look for the MOV [rbp+disp8], r12 pattern
    var found_r12_save = false;
    for (0..emit.buf.items.len -| 2) |i| {
        if (emit.buf.items[i] == 0x4C and emit.buf.items[i + 1] == 0x89 and emit.buf.items[i + 2] == 0x65) {
            found_r12_save = true;
            break;
        }
    }
    try std.testing.expect(found_r12_save);
}

test "CallBuilder R12 restore emits correct MOV instruction on Windows" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = -16;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Make a call which should restore R12 at the end
    try builder.addImmArg(42);
    try builder.call(0x12345678);

    // Look for the MOV r12, [rbp+disp8] pattern (restore)
    // 4C 8B 65 = REX.WR + MOV r64,r/m64 + ModRM for r12, [rbp+disp8]
    var found_r12_restore = false;
    for (0..emit.buf.items.len -| 2) |i| {
        if (emit.buf.items[i] == 0x4C and emit.buf.items[i + 1] == 0x8B and emit.buf.items[i + 2] == 0x65) {
            found_r12_restore = true;
            break;
        }
    }
    try std.testing.expect(found_r12_restore);
}

test "CallBuilder stack args at correct offsets on Windows" {
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Add 5 args on Windows: 4 in registers, 1 on stack
    // Stack arg should go at [RSP+32] (after shadow space)
    try builder.addImmArg(1); // RCX
    try builder.addImmArg(2); // RDX
    try builder.addImmArg(3); // R8
    try builder.addImmArg(4); // R9
    try builder.addImmArg(5); // [RSP+32]

    try builder.call(0x12345678);

    // Look for mov [rsp+32], r11 pattern after loading 5 into r11
    // The 5th arg (value 5) gets loaded into R11 then stored at [RSP+32]
    // mov [rsp+disp8], r11 = 4C 89 5C 24 20 (if disp fits in 8 bits)
    // or mov [rsp+disp32], r11 = 4C 89 9C 24 20 00 00 00

    // Just verify reasonable code length indicating stack arg handling
    // (4 reg args + 1 stack arg + shadow space handling)
    try std.testing.expect(emit.buf.items.len > 50);
}

// Helper: search for a 3-byte pattern in a buffer, returning its position or null
fn findPattern3(buf: []const u8, b0: u8, b1: u8, b2: u8) ?usize {
    if (buf.len < 3) return null;
    for (0..buf.len - 2) |i| {
        if (buf[i] == b0 and buf[i + 1] == b1 and buf[i + 2] == b2) return i;
    }
    return null;
}

fn findPattern4(buf: []const u8, b0: u8, b1: u8, b2: u8, b3: u8) ?usize {
    if (buf.len < 4) return null;
    for (0..buf.len - 3) |i| {
        if (buf[i] == b0 and buf[i + 1] == b1 and buf[i + 2] == b2 and buf[i + 3] == b3) return i;
    }
    return null;
}

// x86_64 MOV reg,reg encoding reference (opcode 0x89, MOV r/m64, r64):
// REX = 0x40 | (W<<3) | (R<<2) | B, where R=src.rexR, B=dst.rexB
// ModRM = 0xC0 | (src.enc()<<3) | dst.enc()
//
// Common encodings:
//   mov rdi, rax  = 48 89 C7     mov rsi, rax  = 48 89 C6
//   mov rdi, rsi  = 48 89 F7     mov rsi, rdi  = 48 89 FE
//   mov rdi, rdx  = 48 89 D7     mov rsi, rdx  = 48 89 D6
//   mov rdi, rbx  = 48 89 DE     mov rdx, rdi  = 48 89 FA
//   mov rdi, r11  = 4C 89 DF     mov r11, rsi  = 49 89 F3
//   mov rsi, rbx  = 48 89 DE     mov rdx, r11  = 4C 89 DA

test "parallel move: non-conflicting reg args" {
    // Sources are non-param regs—no conflicts, no scratch needed
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addRegArg(.RAX); // RDI ← RAX
    try builder.addRegArg(.RBX); // RSI ← RBX

    try builder.call(0x12345678);

    // mov rdi, rax = 48 89 C7
    try std.testing.expect(findPattern3(emit.buf.items, 0x48, 0x89, 0xC7) != null);
    // mov rsi, rbx = 48 89 DE
    try std.testing.expect(findPattern3(emit.buf.items, 0x48, 0x89, 0xDE) != null);
    // No scratch register involvement (no mov r11, ... = 49 89 F3 pattern)
    try std.testing.expect(findPattern3(emit.buf.items, 0x49, 0x89, 0xF3) == null);
}

test "parallel move: 2-element swap cycle uses scratch" {
    // RDI ← RSI, RSI ← RDI—a 2-cycle requiring SCRATCH_REG (R11)
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addRegArg(.RSI); // dst=RDI, src=RSI
    try builder.addRegArg(.RDI); // dst=RSI, src=RDI

    try builder.call(0x12345678);

    // Algorithm breaks cycle: save RSI to R11, move RDI→RSI, move R11→RDI
    // mov r11, rsi = 49 89 F3
    const scratch_pos = findPattern3(emit.buf.items, 0x49, 0x89, 0xF3);
    try std.testing.expect(scratch_pos != null);
    // mov rsi, rdi = 48 89 FE
    const mov_rsi_pos = findPattern3(emit.buf.items, 0x48, 0x89, 0xFE);
    try std.testing.expect(mov_rsi_pos != null);
    // mov rdi, r11 = 4C 89 DF
    const mov_rdi_pos = findPattern3(emit.buf.items, 0x4C, 0x89, 0xDF);
    try std.testing.expect(mov_rdi_pos != null);

    // Verify ordering: scratch save < mov rsi < mov rdi (from scratch)
    try std.testing.expect(scratch_pos.? < mov_rsi_pos.?);
    try std.testing.expect(mov_rsi_pos.? < mov_rdi_pos.?);
}

test "parallel move: 3-element rotation cycle" {
    // RDI ← RSI, RSI ← RDX, RDX ← RDI—3-way rotation, one scratch save
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addRegArg(.RSI); // dst=RDI, src=RSI
    try builder.addRegArg(.RDX); // dst=RSI, src=RDX
    try builder.addRegArg(.RDI); // dst=RDX, src=RDI

    try builder.call(0x12345678);

    // Algorithm: save RSI→R11, RSI←RDX, RDX←RDI, RDI←R11
    // mov r11, rsi = 49 89 F3
    const p0 = findPattern3(emit.buf.items, 0x49, 0x89, 0xF3);
    try std.testing.expect(p0 != null);
    // mov rsi, rdx = 48 89 D6
    const p1 = findPattern3(emit.buf.items, 0x48, 0x89, 0xD6);
    try std.testing.expect(p1 != null);
    // mov rdx, rdi = 48 89 FA
    const p2 = findPattern3(emit.buf.items, 0x48, 0x89, 0xFA);
    try std.testing.expect(p2 != null);
    // mov rdi, r11 = 4C 89 DF
    const p3 = findPattern3(emit.buf.items, 0x4C, 0x89, 0xDF);
    try std.testing.expect(p3 != null);

    // N+1 instructions for N-element cycle: 4 movs for 3 args
    try std.testing.expect(p0.? < p1.?);
    try std.testing.expect(p1.? < p2.?);
    try std.testing.expect(p2.? < p3.?);
}

test "parallel move: LEA then REG reading same dest—reordered" {
    // addLeaArg writes RDI, addRegArg reads RDI—old code would clobber
    // The algorithm must emit mov RSI,RDI BEFORE lea RDI,[rbp-32]
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addLeaArg(.RBP, -32); // dst=RDI, lea [RBP-32]
    try builder.addRegArg(.RDI); // dst=RSI, src=RDI

    try builder.call(0x12345678);

    // mov rsi, rdi = 48 89 FE (must come first—preserves original RDI)
    const mov_pos = findPattern3(emit.buf.items, 0x48, 0x89, 0xFE);
    try std.testing.expect(mov_pos != null);
    // lea rdi, [rbp-32] = 48 8D 7D E0
    const lea_pos = findPattern4(emit.buf.items, 0x48, 0x8D, 0x7D, 0xE0);
    try std.testing.expect(lea_pos != null);

    // Critical: mov must precede lea (otherwise RDI is clobbered before read)
    try std.testing.expect(mov_pos.? < lea_pos.?);

    // No scratch needed (LEA source isn't a register, can't form cycle)
    try std.testing.expect(findPattern3(emit.buf.items, 0x49, 0x89, 0xF3) == null);
}

test "aarch64 parallel move: LEA then REG reading same dest—reordered" {
    const Emit = aarch64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addLeaArg(.FP, -32); // dst=X0, sub x0, x29, #32
    try builder.addRegArg(.X0); // dst=X1, src=X0

    try builder.call(0x12345678);

    // mov x1, x0  == aa0003e1
    const mov_pos = findPattern4(emit.buf.items, 0xE1, 0x03, 0x00, 0xAA);
    try std.testing.expect(mov_pos != null);
    // sub x0, x29, #32 == d10083a0
    const lea_pos = findPattern4(emit.buf.items, 0xA0, 0x83, 0x00, 0xD1);
    try std.testing.expect(lea_pos != null);

    try std.testing.expect(mov_pos.? < lea_pos.?);
}

test "aarch64 explicit register assignments preserve ABI alignment holes" {
    const Emit = aarch64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();
    builder.addMemArgAt(0, .FP, -8, .none);
    builder.addMemArgAt(2, .FP, -24, .none);

    try std.testing.expectEqual(@as(u8, 2), builder.reg_arg_count);
    try std.testing.expectEqual(@as(u8, 0), builder.reg_args[0].dst_index);
    try std.testing.expectEqual(@as(u8, 2), builder.reg_args[1].dst_index);
    try std.testing.expectEqual(@as(usize, 3), builder.int_arg_index);

    try builder.call(0x12345678);
}

test "aarch64 outgoing stack assignments preserve compact byte offsets" {
    const Emit = aarch64.Emit(.aarch64_apple);
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addStackMemArgAt(0, .FP, -8, 1, .none);
    try builder.addStackMemArgAt(2, .FP, -16, 2, .none);
    try builder.addStackMemArgAt(4, .FP, -24, 4, .none);

    try std.testing.expectEqual(@as(usize, 3), builder.stackArgs().len);
    try std.testing.expectEqual(@as(u32, 8), builder.stack_arg_size);
    try std.testing.expectEqual(@as(u32, 0), builder.stackArgs()[0].byte_offset);
    try std.testing.expectEqual(@as(u8, 1), builder.stackArgs()[0].size);
    try std.testing.expectEqual(@as(u32, 2), builder.stackArgs()[1].byte_offset);
    try std.testing.expectEqual(@as(u8, 2), builder.stackArgs()[1].size);
    try std.testing.expectEqual(@as(u32, 4), builder.stackArgs()[2].byte_offset);
    try std.testing.expectEqual(@as(u8, 4), builder.stackArgs()[2].size);

    try builder.call(0x12345678);
}

test "parallel move: self-move eliminated" {
    // addRegArg(RDI) on System V: dst=RDI, src=RDI → no mov emitted
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addRegArg(.RDI); // dst=RDI, src=RDI → self-move, elided

    try builder.call(0x12345678);

    // mov rdi, rdi would be 48 89 FF—should NOT appear
    try std.testing.expect(findPattern3(emit.buf.items, 0x48, 0x89, 0xFF) == null);

    // Verify the code is shorter than a call with an actual move
    const self_move_len = emit.buf.items.len;

    var emit2 = Emit.init(std.testing.allocator);
    defer emit2.deinit();
    var stack2: i32 = 0;
    var builder2 = try Builder.init(&emit2, &stack2);
    try builder2.addRegArg(.RAX); // dst=RDI, src=RAX → real move needed
    try builder2.call(0x12345678);

    try std.testing.expect(self_move_len < emit2.buf.items.len);
}

test "parallel move: chain dependency without cycle" {
    // RDI ← RSI, RSI ← RDX: chain, not cycle (no arg reads from RDI or RSI as written)
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addRegArg(.RSI); // dst=RDI, src=RSI
    try builder.addRegArg(.RDX); // dst=RSI, src=RDX

    try builder.call(0x12345678);

    // mov rdi, rsi = 48 89 F7
    try std.testing.expect(findPattern3(emit.buf.items, 0x48, 0x89, 0xF7) != null);
    // mov rsi, rdx = 48 89 D6
    try std.testing.expect(findPattern3(emit.buf.items, 0x48, 0x89, 0xD6) != null);
    // No scratch needed—no cycle
    try std.testing.expect(findPattern3(emit.buf.items, 0x49, 0x89, 0xF3) == null);
}

test "parallel move: same source register for multiple args" {
    // Both args read from RAX—no conflict (RAX isn't a param reg destination)
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addRegArg(.RAX); // dst=RDI, src=RAX
    try builder.addRegArg(.RAX); // dst=RSI, src=RAX

    try builder.call(0x12345678);

    // mov rdi, rax = 48 89 C7
    try std.testing.expect(findPattern3(emit.buf.items, 0x48, 0x89, 0xC7) != null);
    // mov rsi, rax = 48 89 C6
    try std.testing.expect(findPattern3(emit.buf.items, 0x48, 0x89, 0xC6) != null);
    // No scratch
    try std.testing.expect(findPattern3(emit.buf.items, 0x49, 0x89, 0xF3) == null);
}

test "parallel move: SCRATCH_REG (R11) as source without cycle" {
    // R11 as source is valid when no cycle involves it (R11 is never a param reg)
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addRegArg(.R11); // dst=RDI, src=R11

    try builder.call(0x12345678);

    // mov rdi, r11 = 4C 89 DF
    try std.testing.expect(findPattern3(emit.buf.items, 0x4C, 0x89, 0xDF) != null);
}

test "parallel move: all six System V param regs filled" {
    // Fill all 6 System V register slots with non-conflicting sources
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addRegArg(.RAX); // RDI ← RAX
    try builder.addRegArg(.RBX); // RSI ← RBX
    try builder.addRegArg(.RAX); // RDX ← RAX
    try builder.addRegArg(.RBX); // RCX ← RBX
    try builder.addRegArg(.RAX); // R8  ← RAX
    try builder.addRegArg(.RBX); // R9  ← RBX

    try builder.call(0x12345678);

    // Should have 6 mov instructions (3 bytes each = 18) + call sequence (~13)
    try std.testing.expect(emit.buf.items.len > 25);

    // Verify call instruction present (call r11 = 41 FF D3)
    try std.testing.expect(findPattern3(emit.buf.items, 0x41, 0xFF, 0xD3) != null);
    // No scratch needed (sources are non-param regs)
    try std.testing.expect(findPattern3(emit.buf.items, 0x49, 0x89, 0xF3) == null);
}

test "parallel move: reg args + stack overflow args" {
    // 8 args on System V: 6 in registers + 2 on stack
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // 6 register args
    try builder.addRegArg(.RAX);
    try builder.addRegArg(.RBX);
    try builder.addImmArg(3);
    try builder.addImmArg(4);
    try builder.addImmArg(5);
    try builder.addImmArg(6);
    // 2 stack overflow args
    try builder.addImmArg(7);
    try builder.addImmArg(8);

    try builder.call(0x12345678);

    // Verify call instruction
    try std.testing.expect(findPattern3(emit.buf.items, 0x41, 0xFF, 0xD3) != null);
    // Verify stack allocation for 2 args: sub rsp, 16 = 48 83 EC 10
    // (2 * 8 = 16 bytes, already 16-byte aligned)
    var found_sub = false;
    for (0..emit.buf.items.len -| 3) |i| {
        if (emit.buf.items[i] == 0x48 and emit.buf.items[i + 1] == 0x83 and
            emit.buf.items[i + 2] == 0xEC and emit.buf.items[i + 3] == 0x10)
        {
            found_sub = true;
            break;
        }
    }
    try std.testing.expect(found_sub);
}

test "parallel move: zero reg args call" {
    // No register args, just a bare call—emitDeferredRegArgs should be a no-op
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // No args at all
    try builder.call(0x12345678);

    // Just the call sequence: mov r11, imm64 + call r11
    // Should be quite short (10 bytes for movabs + 3 bytes for call = 13)
    try std.testing.expect(emit.buf.items.len > 0);
    try std.testing.expect(emit.buf.items.len < 20);
    // Verify call instruction
    try std.testing.expect(findPattern3(emit.buf.items, 0x41, 0xFF, 0xD3) != null);
}

test "parallel move: mixed LEA, MEM, IMM, REG without conflicts" {
    // All four arg types in one call, no register conflicts
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addLeaArg(.RBP, -64); // RDI ← lea [RBP-64]
    try builder.addMemArg(.RBP, -32); // RSI ← [RBP-32]
    try builder.addImmArg(42); // RDX ← 42
    try builder.addRegArg(.RAX); // RCX ← RAX

    try builder.call(0x12345678);

    // Verify all instructions emitted
    // lea rdi, [rbp-64] = 48 8D 7D C0
    try std.testing.expect(findPattern4(emit.buf.items, 0x48, 0x8D, 0x7D, 0xC0) != null);
    // mov rsi, [rbp-32] = 48 8B 75 E0
    try std.testing.expect(findPattern4(emit.buf.items, 0x48, 0x8B, 0x75, 0xE0) != null);
    // call r11 = 41 FF D3
    try std.testing.expect(findPattern3(emit.buf.items, 0x41, 0xFF, 0xD3) != null);
    // No scratch needed
    try std.testing.expect(findPattern3(emit.buf.items, 0x49, 0x89, 0xF3) == null);
}

test "relocatable call stabilizes memory args before clobbering base param register" {
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var owner: struct { allocator: std.mem.Allocator, relocations: std.ArrayList(Relocation) } = .{ .allocator = std.testing.allocator, .relocations = .empty };
    defer owner.relocations.deinit(std.testing.allocator);

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    try builder.addMemArg(.RDI, 0); // RDI <- [old RDI]
    try builder.addMemArg(.RDI, 8); // RSI <- [old RDI + 8]

    var symbols: SymbolTable.Table = .{};
    defer symbols.deinit(std.testing.allocator);
    const symbol = try symbols.intern(std.testing.allocator, "roc_test_target", .shared);
    try builder.callRelocatable(symbol, &owner);

    // Without stabilization, the first argument would emit `mov rdi, [rdi]`
    // and the second would then read through the clobbered RDI.
    try std.testing.expect(findPattern4(emit.buf.items, 0x48, 0x8B, 0x7F, 0x00) == null);
    try std.testing.expect(findPattern4(emit.buf.items, 0x48, 0x8B, 0x77, 0x08) == null);

    // The original RDI is read into scratch (`mov r11, [rdi+0]`) before
    // parameter registers move.
    try std.testing.expect(findPattern4(emit.buf.items, 0x4C, 0x8B, 0x5F, 0x00) != null);
    try std.testing.expectEqual(@as(usize, 1), owner.relocations.items.len);
}

test "parallel move: swap cycle on Windows x64 (RCX/RDX)" {
    // Windows uses RCX, RDX, R8, R9—verify swap works with different param regs
    const Emit = x86_64.WinEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Swap: RCX ← RDX, RDX ← RCX
    try builder.addRegArg(.RDX); // dst=RCX, src=RDX
    try builder.addRegArg(.RCX); // dst=RDX, src=RCX

    try builder.call(0x12345678);

    // mov r11, rdx = 49 89 D3 (scratch save)
    // RDX: src in reg field, enc=2; R11: dst in r/m field, enc=3, rexB=1
    // REX=0x49, ModRM = 11 010 011 = 0xD3
    const scratch_pos = findPattern3(emit.buf.items, 0x49, 0x89, 0xD3);
    try std.testing.expect(scratch_pos != null);

    // mov rdx, rcx = 48 89 CA
    // RCX: reg enc=1; RDX: r/m enc=2; ModRM = 11 001 010 = 0xCA
    const mov_rdx_pos = findPattern3(emit.buf.items, 0x48, 0x89, 0xCA);
    try std.testing.expect(mov_rdx_pos != null);

    // mov rcx, r11 = 4C 89 D9
    // R11: reg enc=3, rexR=1; RCX: r/m enc=1; REX=0x4C, ModRM = 11 011 001 = 0xD9
    const mov_rcx_pos = findPattern3(emit.buf.items, 0x4C, 0x89, 0xD9);
    try std.testing.expect(mov_rcx_pos != null);

    // Correct ordering
    try std.testing.expect(scratch_pos.? < mov_rdx_pos.?);
    try std.testing.expect(mov_rdx_pos.? < mov_rcx_pos.?);
}

test "parallel move: callReg also resolves deferred args" {
    // Verify callReg (indirect call) also runs the parallel move resolution
    const Emit = x86_64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();

    // Simple swap to verify deferred resolution happens
    try builder.addRegArg(.RSI); // dst=RDI, src=RSI
    try builder.addRegArg(.RDI); // dst=RSI, src=RDI

    try builder.callReg(.RAX);

    // Scratch must be used for the swap
    try std.testing.expect(findPattern3(emit.buf.items, 0x49, 0x89, 0xF3) != null); // mov r11, rsi
    try std.testing.expect(findPattern3(emit.buf.items, 0x48, 0x89, 0xFE) != null); // mov rsi, rdi
    try std.testing.expect(findPattern3(emit.buf.items, 0x4C, 0x89, 0xDF) != null); // mov rdi, r11

    // call rax = FF D0
    var found_call_rax = false;
    for (0..emit.buf.items.len -| 1) |i| {
        if (emit.buf.items[i] == 0xFF and emit.buf.items[i + 1] == 0xD0) {
            found_call_rax = true;
            break;
        }
    }
    try std.testing.expect(found_call_rax);
}

test "x86_64 by-value stack arguments of any size copy every piece" {
    const LinuxEmit = x86_64.Emit(.x86_64_sysv);
    const Builder = CallBuilder(LinuxEmit);

    var emit = LinuxEmit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();
    // A 64 KiB aggregate passed in memory is 8,192 eightbyte copies.
    try builder.addStackMemArgAt(0, .RBP, -65536, 65536, .none);
    try std.testing.expectEqual(@as(usize, 8192), builder.stackArgs().len);
    try std.testing.expectEqual(@as(u32, 65536), builder.stack_arg_size);
    try builder.call(0x12345678);
}

test "aarch64 outgoing stack areas beyond 12-bit immediates adjust SP exactly" {
    const Emit = aarch64.LinuxEmit;
    const Builder = CallBuilder(Emit);

    var emit = Emit.init(std.testing.allocator);
    defer emit.deinit();

    var stack_offset: i32 = 0;
    var builder = try Builder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addStackMemArgAt(0, .FP, -65536, 65536, .none);
    try std.testing.expectEqual(@as(usize, 8192), builder.stackArgs().len);
    try builder.call(0x12345678);

    // `sub sp, sp, #16, lsl #12` reserves the 65,536-byte area in one step.
    try std.testing.expect(findPattern4(emit.buf.items, 0xFF, 0x43, 0x40, 0xD1) != null);
    // `add sp, sp, #16, lsl #12` releases it.
    try std.testing.expect(findPattern4(emit.buf.items, 0xFF, 0x43, 0x40, 0x91) != null);
}

// AAPCS32 (arm32) CallBuilder rules.

const Arm32Emit = arm32.Emit(.arm32_aapcs_vfp);
const Arm32CallBuilder = CallBuilder(Arm32Emit);

fn expectArm32RegArgDsts(builder: *const Arm32CallBuilder, expected: []const u8) error{TestExpectedEqual}!void {
    var dsts: [Arm32Emit.CC.PARAM_REGS.len]u8 = undefined;
    for (builder.reg_args[0..builder.reg_arg_count], dsts[0..builder.reg_arg_count]) |arg, *dst| dst.* = arg.dst_index;
    try std.testing.expectEqualSlices(u8, expected, dsts[0..builder.reg_arg_count]);
}

test "arm32 CallBuilder: a 64-bit argument takes the next even register pair (C.3)" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addImmArg(1); // r0
    try builder.addImmArgWide64(0x1_0000_0002); // r2:r3, r1 skipped
    try std.testing.expectEqual(@as(usize, 4), builder.int_arg_index);
    try std.testing.expectEqual(@as(usize, 0), builder.stackArgs().len);
    try expectArm32RegArgDsts(&builder, &.{ 0, 2, 3 });
    try std.testing.expectEqual(@as(i64, 2), builder.reg_args[1].src.from_imm);
    try std.testing.expectEqual(@as(i64, 1), builder.reg_args[2].src.from_imm);
}

test "arm32 CallBuilder: a 64-bit memory argument loads its low word first" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addMemArgWide64(.r11, -16); // r0:r1
    try expectArm32RegArgDsts(&builder, &.{ 0, 1 });
    try std.testing.expectEqual(@as(i32, -16), builder.reg_args[0].src.from_mem.offset);
    try std.testing.expectEqual(@as(i32, -12), builder.reg_args[1].src.from_mem.offset);
}

test "arm32 CallBuilder: a 64-bit argument with no pair left goes to an 8-aligned stack slot and closes the core registers" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addImmArg(1);
    try builder.addImmArg(2);
    try builder.addImmArg(3); // r2
    try builder.addImmArg(4); // r3
    try builder.addImmArg(5); // [sp, #0]
    try builder.addImmArgWide64(-1); // [sp, #8] and [sp, #12], 8-aligned
    try builder.addImmArg(6); // [sp, #16]
    try std.testing.expectEqual(@as(u8, 4), builder.reg_arg_count);
    const stack = builder.stackArgs();
    try std.testing.expectEqual(@as(usize, 4), stack.len);
    for (stack, [_]u32{ 0, 8, 12, 16 }) |arg, offset| {
        try std.testing.expectEqual(offset, arg.byte_offset);
        try std.testing.expectEqual(@as(u8, 4), arg.size);
    }

    var emit2 = Arm32Emit.init(std.testing.allocator);
    defer emit2.deinit();
    var stack_offset2: i32 = 0;
    var closed = try Arm32CallBuilder.init(&emit2, &stack_offset2);
    defer closed.deinit();
    try closed.addImmArg(1);
    try closed.addImmArg(2);
    try closed.addImmArg(3); // r0-r2; r3 is free, but a pair needs two
    try closed.addImmArgWide64(7); // [sp, #0] and [sp, #4]
    try closed.addImmArg(4); // [sp, #8]: r3 stays unused
    try std.testing.expectEqual(@as(u8, 3), closed.reg_arg_count);
    try std.testing.expectEqual(@as(u32, 8), closed.stackArgs()[2].byte_offset);
}

test "arm32 CallBuilder: float arguments back-fill S registers" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addF32MemArg(.r11, -4); // s0
    try builder.addF64MemArg(.r11, -16); // d1 = s2-s3
    try builder.addF32MemArg(.r11, -8); // s1, below d1
    try builder.addF64RegArg(.d9); // d2
    try builder.addF32RegArg(.d10); // s6, from d10's low half s20
    var expected = Arm32Emit.init(std.testing.allocator);
    defer expected.deinit();
    try expected.vldrF32(.s0, .r11, -4);
    try expected.vldrF64(.d1, .r11, -16);
    try expected.vldrF32(.s1, .r11, -8);
    try expected.vmovF64(.d2, .d9);
    try expected.vmovF32(.s6, .s20);
    try std.testing.expectEqualSlices(u8, expected.buf.items, emit.buf.items);
    try std.testing.expectEqual(@as(u16, 0b111_1111), builder.vfp_used);
}

test "arm32 CallBuilder: float arguments at assigned S registers, a vector as two loads" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addFloatMemArgAt(2, .r11, -16, 8); // d1
    try builder.addFloatMemArgAt(4, .r11, -48, 16); // q1 = d2-d3
    try builder.addFloatMemArgAt(1, .r11, -1030, 4); // s1, out of VLDR reach and not a modified immediate
    var expected = Arm32Emit.init(std.testing.allocator);
    defer expected.deinit();
    try expected.vldrF64(.d1, .r11, -16);
    try expected.vldrF64(.d2, .r11, -48);
    try expected.vldrF64(.d3, .r11, -40);
    try expected.movRegImm32(.lr, @bitCast(@as(i32, -1030)));
    try expected.addRegRegReg(.lr, .r11, .lr);
    try expected.vldrF32(.s1, .lr, 0);
    try std.testing.expectEqualSlices(u8, expected.buf.items, emit.buf.items);
    try std.testing.expectEqual(@as(u16, 0b1111_1110), builder.vfp_used);
}

test "arm32 CallBuilder: a relocatable call stores stack arguments, moves registers, BLs and restores sp" {
    const CodeGen = arm32.CodeGen(.arm32_aapcs_vfp);
    var cg = CodeGen.init(std.testing.allocator);
    defer cg.deinit();
    var builder = try Arm32CallBuilder.init(&cg.emit, &cg.stack_offset);
    defer builder.deinit();
    try builder.addRegArg(.r5);
    try builder.addLeaArg(.r11, -24);
    try builder.addMemArg(.r11, -8);
    try builder.addImmArg(7);
    try builder.addImmArg(0x12345678); // fifth argument: [sp, #0]
    try builder.addStackMemArgAt(300, .r11, -40, 2, .none); // a halfword out of STRH reach
    try builder.callRelocatable(@fromBackingInt(3), &cg);

    var e = Arm32Emit.init(std.testing.allocator);
    defer e.deinit();
    try e.subRegRegModImm(.sp, .sp, arm32.ModImm.of(304));
    try e.movRegImm32(.r12, 0x12345678);
    try e.strRegMem(.r12, .sp, 0);
    try e.ldrhRegMem(.r12, .r11, -40);
    try e.addRegRegModImm(.lr, .sp, arm32.ModImm.of(300));
    try e.strhRegMem(.r12, .lr, 0);
    try e.movRegReg(.r0, .r5);
    try e.subRegRegModImm(.r1, .r11, arm32.ModImm.of(24));
    try e.ldrRegMem(.r2, .r11, -8);
    try e.movRegImm32(.r3, 7);
    const call_offset = e.buf.items.len;
    try e.bl(0);
    try e.addRegRegModImm(.sp, .sp, arm32.ModImm.of(304));
    try std.testing.expectEqualSlices(u8, e.buf.items, cg.getCode());
    try std.testing.expectEqual(@as(usize, 1), cg.relocations.items.len);
    try std.testing.expectEqual(@as(u64, call_offset), cg.relocations.items[0].linked_function.offset);
}

test "arm32 CallBuilder: a promoted narrow argument is loaded with its extension" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    builder.addMemArgAt(0, .r11, -1, .sign_byte);
    builder.addMemArgAt(1, .r11, -300, .zero_halfword); // out of LDRH reach
    try builder.callReg(.r4);
    var expected = Arm32Emit.init(std.testing.allocator);
    defer expected.deinit();
    try expected.ldrsbRegMem(.r0, .r11, -1);
    try expected.subRegRegModImm(.lr, .r11, arm32.ModImm.of(300));
    try expected.ldrhRegMem(.r1, .lr, 0);
    try expected.blxReg(.r4);
    try std.testing.expectEqualSlices(u8, expected.buf.items, emit.buf.items);
}

test "arm32 CallBuilder: a fifth pointer argument is formed in r12 and stored to the stack" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    for (1..5) |value| try builder.addImmArg(@intCast(value)); // r0-r3
    try builder.addLeaArg(.r11, -24); // [sp, #0]
    try builder.callReg(.r4);
    var expected = Arm32Emit.init(std.testing.allocator);
    defer expected.deinit();
    try expected.subRegRegModImm(.sp, .sp, arm32.ModImm.of(16));
    try expected.subRegRegModImm(.r12, .r11, arm32.ModImm.of(24));
    try expected.strRegMem(.r12, .sp, 0);
    for ([_]arm32.GeneralReg{ .r0, .r1, .r2, .r3 }, 1..) |reg, value| try expected.movRegImm32(reg, @intCast(value));
    try expected.blxReg(.r4);
    try expected.addRegRegModImm(.sp, .sp, arm32.ModImm.of(16));
    try std.testing.expectEqualSlices(u8, expected.buf.items, emit.buf.items);
}

test "arm32 CallBuilder: a promoted stack argument is loaded with its extension and stored as a word" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addStackMemArgAt(0, .r11, -1, 1, .sign_byte);
    try builder.callReg(.r4);
    var expected = Arm32Emit.init(std.testing.allocator);
    defer expected.deinit();
    try expected.subRegRegModImm(.sp, .sp, arm32.ModImm.of(16));
    try expected.ldrsbRegMem(.r12, .r11, -1);
    try expected.strRegMem(.r12, .sp, 0);
    try expected.blxReg(.r4);
    try expected.addRegRegModImm(.sp, .sp, arm32.ModImm.of(16));
    try std.testing.expectEqualSlices(u8, expected.buf.items, emit.buf.items);
}

test "arm32 CallBuilder: an address formed from a destination register moves to the frame first" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = -8;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addRegArg(.r4); // r0
    try builder.addLeaArg(.r0, 8); // r1, formed from r0, which the first move overwrites
    try builder.callReg(.r5);
    var expected = Arm32Emit.init(std.testing.allocator);
    defer expected.deinit();
    try expected.addRegRegModImm(.r12, .r0, arm32.ModImm.of(8));
    try expected.strRegMem(.r12, .r11, -12);
    try expected.movRegReg(.r0, .r4);
    try expected.ldrRegMem(.r1, .r11, -12);
    try expected.blxReg(.r5);
    try std.testing.expectEqualSlices(u8, expected.buf.items, emit.buf.items);
    try std.testing.expectEqual(@as(i32, -12), stack_offset);
}

test "arm32 CallBuilder: two arguments that swap registers break the cycle through r12" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addRegArg(.r1); // r0
    try builder.addRegArg(.r0); // r1
    try builder.callReg(.r4);
    var expected = Arm32Emit.init(std.testing.allocator);
    defer expected.deinit();
    try expected.movRegReg(.r12, .r1);
    try expected.movRegReg(.r1, .r0);
    try expected.movRegReg(.r0, .r12);
    try expected.blxReg(.r4);
    try std.testing.expectEqualSlices(u8, expected.buf.items, emit.buf.items);
}

test "arm32 CallBuilder: a source read through a destination register moves to the frame first" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = -8;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    try builder.addRegArg(.r4); // r0
    try builder.addMemArg(.r0, 8); // r1, read through r0, which the first move overwrites
    try builder.callReg(.r5);
    var expected = Arm32Emit.init(std.testing.allocator);
    defer expected.deinit();
    try expected.ldrRegMem(.r12, .r0, 8);
    try expected.strRegMem(.r12, .r11, -12);
    try expected.movRegReg(.r0, .r4);
    try expected.ldrRegMem(.r1, .r11, -12);
    try expected.blxReg(.r5);
    try std.testing.expectEqualSlices(u8, expected.buf.items, emit.buf.items);
    try std.testing.expectEqual(@as(i32, -12), stack_offset);
}

test "arm32 CallBuilder: an absolute call with a stack area too large for an immediate" {
    var emit = Arm32Emit.init(std.testing.allocator);
    defer emit.deinit();
    var stack_offset: i32 = 0;
    var builder = try Arm32CallBuilder.init(&emit, &stack_offset);
    defer builder.deinit();
    // The area is 4112 bytes, which is not a modified immediate, and the
    // word at sp+4104 is out of STR reach.
    try builder.addStackMemArgAt(4104, .r11, -8, 4, .none);
    try builder.call(0x1234_5678);
    var expected = Arm32Emit.init(std.testing.allocator);
    defer expected.deinit();
    try expected.movRegImm32(.r12, 4112);
    try expected.subRegRegReg(.sp, .sp, .r12);
    try expected.ldrRegMem(.r12, .r11, -8);
    try expected.movRegImm32(.lr, 4104);
    try expected.addRegRegReg(.lr, .sp, .lr);
    try expected.strRegMem(.r12, .lr, 0);
    try expected.movRegImm32(.r12, 0x1234_5678);
    try expected.blxReg(.r12);
    try expected.movRegImm32(.r12, 4112);
    try expected.addRegRegReg(.sp, .sp, .r12);
    try std.testing.expectEqualSlices(u8, expected.buf.items, emit.buf.items);
}
