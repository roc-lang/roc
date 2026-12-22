//! Roc target definitions - shared between build.zig and CLI
//!
//! This module is importable by build.zig (build-time) and CLI code (runtime).
//! It contains no dependencies on compiler modules like `parse`.

const std = @import("std");
const builtin = @import("builtin");

/// CPU architecture categories used by Roc's target-selection logic.
pub const CpuArchClass = enum { x86_64, aarch64, aarch64_be, arm, wasm32, other };

/// Classifies a Zig CPU architecture into the categories Roc distinguishes.
pub fn classifyCpuArch(arch: std.Target.Cpu.Arch) CpuArchClass {
    return switch (arch) {
        .x86_64 => .x86_64,
        .aarch64 => .aarch64,
        .aarch64_be => .aarch64_be,
        .arm => .arm,
        .wasm32 => .wasm32,
        .alpha,
        .amdgcn,
        .arc,
        .arceb,
        .armeb,
        .avr,
        .bpfeb,
        .bpfel,
        .csky,
        .ez80,
        .hexagon,
        .hppa,
        .hppa64,
        .kalimba,
        .kvx,
        .lanai,
        .loongarch32,
        .loongarch64,
        .m68k,
        .m88k,
        .microblaze,
        .microblazeel,
        .mips,
        .mipsel,
        .mips64,
        .mips64el,
        .msp430,
        .nvptx,
        .nvptx64,
        .or1k,
        .powerpc,
        .powerpcle,
        .powerpc64,
        .powerpc64le,
        .propeller,
        .riscv32,
        .riscv32be,
        .riscv64,
        .riscv64be,
        .s390x,
        .sh,
        .sheb,
        .sparc,
        .sparc64,
        .spirv32,
        .spirv64,
        .spork8,
        .thumb,
        .thumbeb,
        .ve,
        .wasm64,
        .x86_16,
        .x86,
        .xcore,
        .xtensa,
        .xtensaeb,
        => .other,
    };
}

/// Operating-system categories used by Roc's target-selection logic.
pub const OsClass = enum { macos, windows, linux, freebsd, openbsd, netbsd, other };

/// Classifies a Zig OS tag into the categories Roc distinguishes.
pub fn classifyOs(os: std.Target.Os.Tag) OsClass {
    return switch (os) {
        .macos => .macos,
        .windows => .windows,
        .linux => .linux,
        .freebsd => .freebsd,
        .openbsd => .openbsd,
        .netbsd => .netbsd,
        .freestanding,
        .other,
        .contiki,
        .fuchsia,
        .hermit,
        .managarm,
        .haiku,
        .hurd,
        .illumos,
        .plan9,
        .rtems,
        .serenity,
        .dragonfly,
        .driverkit,
        .ios,
        .maccatalyst,
        .tvos,
        .visionos,
        .watchos,
        .uefi,
        .wiiu,
        .@"switch",
        .gba,
        .psx,
        .tios,
        .ashetos,
        .@"3ds",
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

const AbiClass = enum { musl, gnu, gnu_x32, other };

fn classifyAbi(abi: std.Target.Abi) AbiClass {
    return switch (abi) {
        .musl, .musleabi, .musleabihf => .musl,
        .gnu, .gnueabi, .gnueabihf => .gnu,
        .gnux32 => .gnu_x32,
        .none,
        .gnuabin32,
        .gnuabi64,
        .gnuf32,
        .gnusf,
        .eabi,
        .eabihf,
        .abin32,
        .x32,
        .ilp32,
        .android,
        .androideabi,
        .muslabin32,
        .muslabi64,
        .muslf32,
        .muslsf,
        .muslx32,
        .msvc,
        .itanium,
        .simulator,
        .ohos,
        .ohoseabi,
        .call0,
        => .other,
    };
}

/// What a machine needs in order to run the compiler itself, as opposed to the
/// programs it builds. `zig build` compiles `roc` for this floor, `roc` checks
/// the CPU part of it at startup (`host_cpu.canRunCompiler`), and
/// `ci/check_supported_systems.zig` holds docs/supported-systems.md to it.
pub const compiler_host = struct {
    /// The oldest macOS a released roc runs on. This is Zig's default minimum
    /// and the oldest macOS the nightly tests releases on. Roc-built programs
    /// have their own, lower minimum (`macos_deployment`).
    pub const macos_min: std.SemanticVersion = .{ .major = 15, .minor = 0, .patch = 0 };

    /// The CPU features the compiler is built to use beyond the architecture
    /// baseline.
    ///
    /// Type digests are cryptographic SHA-256 (see
    /// `src/base/TypeDigestHasher.zig` for why). aarch64 computes them in
    /// hardware with no software rounds, so an aarch64 CPU without the `sha2`
    /// crypto extension is not a supported host for the compiler. All Apple
    /// Silicon, Graviton, Ampere and Raspberry Pi 5 CPUs have it; the
    /// Cortex-A53/A72 in Raspberry Pi 4 and earlier do not.
    ///
    /// x86_64 needs nothing extra. Its SHA extension is missing from Intel's
    /// 2015-2020 Skylake through Comet Lake cores, which are every Intel Mac
    /// and still a common Linux and Windows machine, so the binary stays at the
    /// architecture baseline and the rounds are chosen for the CPU it runs on:
    /// at runtime by CPUID on every x86_64 target except macOS (see
    /// `dispatches_at_runtime` in src/base/sha256.zig), and always the portable
    /// rounds on x86_64 macOS (see `uses_software_rounds` there).
    pub fn requiredCpuFeatures(arch: std.Target.Cpu.Arch) std.Target.Cpu.Feature.Set {
        var required = std.Target.Cpu.Feature.Set.empty;
        switch (classifyCpuArch(arch)) {
            .aarch64 => required.addFeature(@backingInt(std.Target.aarch64.Feature.sha2)),
            .x86_64, .aarch64_be, .arm, .wasm32, .other => {},
        }
        return required;
    }
};

/// Roc's minimum supported macOS deployment target.
///
/// Keep this in one place because LLVM triples, Mach-O linker metadata, Mach-O
/// object metadata, and Zig-built platform host archives must all agree. If
/// these drift, `ld64.lld` warns when a host archive member advertises a newer
/// minimum OS than the final executable.
pub const macos_deployment = struct {
    pub const semantic_version: std.SemanticVersion = .{ .major = 11, .minor = 0, .patch = 0 };
    pub const linker_version = "11.0";
    pub const llvm_version = "11.0.0";
    pub const macho_encoded_version: u32 = 0x000b0000;
    pub const query_os_version: std.Target.Query.OsVersion = .{ .semver = semantic_version };

    pub fn query(arch: std.Target.Cpu.Arch) std.Target.Query {
        return .{
            .cpu_arch = arch,
            .os_tag = .macos,
            .os_version_min = query_os_version,
            .abi = .none,
        };
    }
};

/// Errors returned when a target cannot be expressed for a Mach-O link.
pub const MachoArchError = error{
    /// The CPU architecture is not one Mach-O links support in this compiler.
    UnsupportedMachoArch,
};

/// The Mach-O `-arch` name (`ld64.lld`'s spelling) for a CPU architecture.
///
/// Returns `error.UnsupportedMachoArch` for any architecture Roc does not link
/// as Mach-O, so an unexpected arch fails loudly instead of being silently
/// linked as the wrong architecture.
pub fn machoArchName(arch: std.Target.Cpu.Arch) MachoArchError![]const u8 {
    return switch (classifyCpuArch(arch)) {
        .aarch64 => "arm64",
        .x86_64 => "x86_64",
        .aarch64_be, .arm, .wasm32, .other => error.UnsupportedMachoArch,
    };
}

/// Dynamic-linker (`ld.so`) soname filenames, one authority for the bare
/// filenames that `glibcProgramInterpreter` prefixes with the ABI-defined
/// absolute directory.
pub const ld_so = struct {
    /// glibc ld.so soname for x86_64.
    pub const glibc_x86_64 = "ld-linux-x86-64.so.2";
    /// glibc ld.so soname for aarch64.
    pub const glibc_aarch64 = "ld-linux-aarch64.so.1";
    /// glibc ld.so soname for 32-bit hard-float ARM.
    pub const glibc_arm = "ld-linux-armhf.so.3";
};

/// The absolute path a Linux kernel uses as the program interpreter of a
/// glibc-target executable.
///
/// The glibc ABI defines one canonical path per architecture. Every glibc
/// distro provides it: most store the real file there, and Debian-family
/// distros provide it as a `libc6` compatibility symlink to their multiarch
/// copy. The path is a constant of the target ABI, not a property of the
/// build machine, so writing any other path (such as the multiarch one)
/// produces an executable that fails with `ENOENT` on other distros. Returns
/// null for an architecture without a known canonical path.
pub fn glibcProgramInterpreter(arch: std.Target.Cpu.Arch) ?[]const u8 {
    return switch (classifyCpuArch(arch)) {
        .x86_64 => "/lib64/" ++ ld_so.glibc_x86_64,
        .aarch64 => "/lib/" ++ ld_so.glibc_aarch64,
        .arm => "/lib/" ++ ld_so.glibc_arm,
        .aarch64_be, .wasm32, .other => null,
    };
}

/// The absolute path a BSD kernel uses as an executable's program interpreter.
///
/// Each BSD ships exactly one loader at a fixed absolute path, so unlike Linux
/// (where the path depends on which libc the target links against) this is
/// determined by the OS alone. Keyed on `std.Target.Os.Tag` because the linker
/// carries a resolved OS tag rather than a `RocTarget`; returns null for any OS
/// whose loader is not addressed this way.
pub fn bsdProgramInterpreter(os_tag: std.Target.Os.Tag) ?[]const u8 {
    return switch (classifyOs(os_tag)) {
        .freebsd => "/libexec/ld-elf.so.1",
        .openbsd => "/usr/libexec/ld.so",
        .netbsd => "/usr/libexec/ld.elf_so",
        .macos, .windows, .linux, .other => null,
    };
}

/// How old a CPU the code generated for a target must run on.
///
/// Every Roc builtin and every operation Roc can express works at both levels.
/// The level only changes which instructions implement them, so lowering an
/// operation at `.v1` is always a matter of emitting a different sequence,
/// never of rejecting the program.
pub const CpuLevel = enum {
    /// The oldest revision of the architecture, named `v1` in target names
    /// (`x64v1musl`, `arm64v1glibc`, `wasm32v1`).
    ///
    /// - x86-64: the `x86-64` psABI level, i.e. SSE2 and nothing above it.
    ///   Runs on every AMD64 CPU, including K8, Core 2, and every Atom.
    /// - aarch64: Armv8.0-A. NEON is mandatory at this level, so Roc's 128-bit
    ///   integer SIMD is native here; only carryless multiply needs software
    ///   emulation. Runs on Cortex-A53/A57/A72, so on Raspberry Pi 3 and 4.
    /// - wasm32: the WebAssembly 1.0 core instruction set, with no SIMD.
    v1,

    /// The level Roc targets when a target name carries no `v1`.
    ///
    /// This is deliberately no higher than "AVX2 and its equivalents", because
    /// its whole purpose is to give the SIMD builtins native instructions and
    /// LLVM room to autovectorize:
    ///
    /// - x86-64: `x86-64-v3` (AVX2, BMI2, POPCNT, LZCNT) plus AES and
    ///   PCLMULQDQ, which the psABI level omits and the SIMD builtins use.
    /// - aarch64: Armv8.0-A plus AES and DotProd, the two extensions the SIMD
    ///   builtins lower to, and SHA-256, which the `Crypto` builtins use and
    ///   which every CPU with AES implements alongside it (both are the
    ///   Armv8 Cryptographic Extension). Armv8.0 already provides the rest
    ///   via NEON.
    /// - wasm32: the `simd128` proposal.
    /// - arm32: ARMv7-A with VFPv3-D32 and NEON, and no integer divide, the
    ///   same floor as `v1` would be: arm32 has one level, so its targets
    ///   have no `v1` twin. Runs on Cortex-A7/A8/A9/A15 with NEON, so on
    ///   Raspberry Pi 2 and on every later Pi running a 32-bit system; not
    ///   on ARMv6 (Raspberry Pi 1 and Zero) or ARMv7 parts without NEON.
    default,
};

/// The single CPU contract shared by code generation and native platform
/// selection. `instruction_features` contains only requirements above the
/// architecture baseline; their transitive dependencies are derived here.
const CpuContract = struct {
    codegen_model: std.Target.Query.CpuModel = .determined_by_arch_os,
    architecture_baseline_features: ?std.Target.Cpu.Feature.Set = null,
    instruction_features: std.Target.Cpu.Feature.Set = .empty,

    fn requiredRuntimeFeatures(self: CpuContract, arch: std.Target.Cpu.Arch) std.Target.Cpu.Feature.Set {
        var required = self.instruction_features;
        required.populateDependencies(arch.allFeaturesList());
        return required;
    }

    /// The complete feature set code generation may use when this contract
    /// names both its scheduling model and architecture baseline.
    fn constrainedCodegenFeatures(self: CpuContract, arch: std.Target.Cpu.Arch) ?std.Target.Cpu.Feature.Set {
        var allowed = self.architecture_baseline_features orelse return null;
        allowed.addFeatureSet(self.instruction_features);
        allowed.populateDependencies(arch.allFeaturesList());
        return allowed;
    }

    fn applyToQuery(self: CpuContract, arch: std.Target.Cpu.Arch, query: *std.Target.Query) void {
        query.cpu_model = self.codegen_model;
        query.cpu_features_add.addFeatureSet(self.instruction_features);

        const allowed = self.constrainedCodegenFeatures(arch) orelse return;
        const codegen_model = switch (self.codegen_model) {
            .explicit => |model| model,
            .native, .baseline, .determined_by_arch_os => unreachable, // cpuContract sets architecture_baseline_features only alongside an explicit codegen_model
        };

        const model_features = codegen_model.toCpu(arch).features;

        // Preserve baseline features the scheduling model does not name.
        var missing_allowed_features = allowed;
        missing_allowed_features.removeFeatureSet(model_features);
        query.cpu_features_add.addFeatureSet(missing_allowed_features);

        // A named model also carries tuning and instruction features that are
        // not necessarily part of Roc's floor. Keep the name for scheduling,
        // but explicitly disable every model feature outside the contract.
        var undeclared_model_features = model_features;
        undeclared_model_features.removeFeatureSet(allowed);
        query.cpu_features_sub.addFeatureSet(undeclared_model_features);
    }
};

/// The groups of targets that link and run the same way, declared in the
/// order `RocTarget.roster` lists them.
const TargetFamily = enum {
    linux_static,
    linux_dynamic,
    macos,
    windows_msvc,
    windows_mingw,
    bsd,
    elf,
    wasm,

    /// What the family's targets build for, as shown to someone choosing one.
    fn description(self: TargetFamily) []const u8 {
        return switch (self) {
            .linux_static => "Linux (static, portable)",
            .linux_dynamic => "Linux (dynamic, faster)",
            .macos => "macOS",
            .windows_msvc => "Windows (MSVC)",
            .windows_mingw => "Windows (MinGW)",
            .bsd => "BSD",
            .elf => "Freestanding ELF",
            .wasm => "WebAssembly",
        };
    }
};

/// The C runtime ABI selected by a Windows Roc target.
pub const WindowsAbi = enum { msvc, mingw };

/// Translate Zig's ABI spelling into one of Roc's supported Windows ABIs.
pub fn windowsAbiFromStd(abi: std.Target.Abi) ?WindowsAbi {
    return switch (abi) {
        .msvc => .msvc,
        .gnu => .mingw,
        .none,
        .gnuabin32,
        .gnuabi64,
        .gnueabi,
        .gnueabihf,
        .gnuf32,
        .gnusf,
        .gnux32,
        .eabi,
        .eabihf,
        .abin32,
        .x32,
        .ilp32,
        .android,
        .androideabi,
        .musl,
        .muslabin32,
        .muslabi64,
        .musleabi,
        .musleabihf,
        .muslf32,
        .muslsf,
        .muslx32,
        .itanium,
        .simulator,
        .ohos,
        .ohoseabi,
        .call0,
        => null,
    };
}

/// Roc's simplified target representation.
/// Maps to specific OS/arch/ABI combinations for cross-compilation.
///
/// Targets whose generated code sits above their architecture's oldest
/// revision have a `v1` twin that sits exactly on it; see `CpuLevel`. Both
/// spellings of a target are separate names in a platform's `targets:` section
/// and separate directories under its inputs directory, because a host built
/// for one level cannot be linked into a binary promising the other.
pub const RocTarget = enum {
    // x64 (x86_64) targets
    x64mac,
    x64win,
    x64mingw,
    x64freebsd,
    x64openbsd,
    x64netbsd,
    x64musl,
    x64glibc,
    x64linux,
    x64elf,

    // x64 (x86_64) targets, baseline CPU
    x64v1mac,
    x64v1win,
    x64v1mingw,
    x64v1freebsd,
    x64v1openbsd,
    x64v1netbsd,
    x64v1musl,
    x64v1glibc,
    x64v1linux,
    x64v1elf,

    // arm64 (aarch64) targets
    arm64mac,
    arm64win,
    arm64mingw,
    arm64linux,
    arm64musl,
    arm64glibc,

    // arm64 (aarch64) targets, baseline CPU.
    //
    // There is no arm64v1mac: every Apple Silicon Mac is Armv8.4-A or newer,
    // so arm64mac already generates code its whole hardware range runs.
    arm64v1win,
    arm64v1mingw,
    arm64v1linux,
    arm64v1musl,
    arm64v1glibc,

    // arm32 targets
    arm32linux,
    arm32musl,

    // WebAssembly
    wasm32,
    wasm32v1,

    /// Every target a user can name, one line per family, for help text and
    /// diagnostics that list the valid targets. A line spells the family's
    /// targets at the default CPU level; each `v1` target is the twin of one
    /// of them.
    pub const roster: [std.enums.values(TargetFamily).len][]const u8 = roster: {
        @setEvalBranchQuota(10_000);
        const families = std.enums.values(TargetFamily);
        var names: [families.len][]const u8 = @splat("");
        var width: usize = 0;
        for (families, &names) |target_family, *family_names| {
            for (std.enums.values(RocTarget)) |target| {
                if (target.cpuLevel() != .default or target.family() != target_family) continue;
                family_names.* = family_names.* ++ (if (family_names.len > 0) ", " else "") ++ @tagName(target);
            }
            width = @max(width, family_names.len);
        }
        var lines: [families.len][]const u8 = undefined;
        for (families, names, &lines) |target_family, family_names, *line| {
            line.* = "  " ++ family_names ++ &@as([width - family_names.len]u8, @splat(' ')) ++ "  - " ++ target_family.description();
        }
        break :roster lines;
    };

    /// Parse target from string (e.g., "arm64mac", "x64musl")
    pub fn fromString(str: []const u8) ?RocTarget {
        const enum_info = @typeInfo(RocTarget);
        inline for (enum_info.@"enum".field_names, enum_info.@"enum".field_values) |field_name, field_value| {
            if (std.mem.eql(u8, str, field_name)) {
                return @fromBackingInt(@intCast(field_value));
            }
        }
        return null;
    }

    /// Convert a std.Target to a RocTarget.
    /// This is the runtime equivalent of detectNative() which uses builtin.target.
    pub fn fromStdTarget(target: std.Target) RocTarget {
        const os = target.os.tag;
        const arch = target.cpu.arch;
        const abi = target.abi;

        switch (classifyCpuArch(arch)) {
            .x86_64 => {
                switch (classifyOs(os)) {
                    .macos => return .x64mac,
                    .windows => return switch (windowsAbiFromStd(abi).?) {
                        .msvc => .x64win,
                        .mingw => .x64mingw,
                    },
                    .freebsd => return .x64freebsd,
                    .openbsd => return .x64openbsd,
                    .netbsd => return .x64netbsd,
                    .linux => {
                        return switch (classifyAbi(abi)) {
                            .musl => .x64musl,
                            .gnu, .gnu_x32 => .x64glibc,
                            .other => .x64musl, // Default to musl for static linking
                        };
                    },
                    .other => return .x64elf, // Generic fallback
                }
            },
            .aarch64, .aarch64_be => {
                switch (classifyOs(os)) {
                    .macos => return .arm64mac,
                    .windows => return switch (windowsAbiFromStd(abi).?) {
                        .msvc => .arm64win,
                        .mingw => .arm64mingw,
                    },
                    .linux => {
                        return switch (classifyAbi(abi)) {
                            .musl => .arm64musl,
                            .gnu => .arm64glibc,
                            .gnu_x32, .other => .arm64musl, // Default to musl for static linking
                        };
                    },
                    .freebsd, .openbsd, .netbsd, .other => return .arm64linux, // Generic ARM64 Linux
                }
            },
            .arm => {
                switch (classifyOs(os)) {
                    .linux => {
                        return switch (classifyAbi(abi)) {
                            .musl => .arm32musl,
                            .gnu => .arm32linux,
                            .gnu_x32, .other => .arm32musl, // Default to musl for static linking
                        };
                    },
                    .macos, .windows, .freebsd, .openbsd, .netbsd, .other => return .arm32linux, // Generic ARM32 Linux
                }
            },
            .wasm32 => return .wasm32,
            .other => {
                // Default fallback based on OS
                switch (classifyOs(os)) {
                    .macos => return .x64mac,
                    .windows => return switch (windowsAbiFromStd(abi).?) {
                        .msvc => .x64win,
                        .mingw => .x64mingw,
                    },
                    .linux => return .x64musl, // Default to musl
                    .freebsd, .openbsd, .netbsd, .other => return .x64elf,
                }
            },
        }
    }

    /// Detect the current system's Roc target (compile-time)
    pub fn detectNative() RocTarget {
        return fromStdTarget(builtin.target);
    }

    /// Get the string name of this target (e.g., "arm64mac", "x64musl")
    pub fn toName(self: RocTarget) []const u8 {
        return @tagName(self);
    }

    /// The target this one draws its OS, architecture, and ABI from.
    ///
    /// A `v1` target maps to the target it is the baseline twin of; every
    /// other target maps to itself.
    ///
    /// Accessors that end in a catch-all arm route through this, because there
    /// a missed `v1` target would silently take the catch-all and answer wrong:
    /// `isStatic` would call `x64v1musl` dynamically linked. Accessors whose
    /// switch is exhaustive list their `v1` targets directly instead, since
    /// there the compiler already refuses to let one go unanswered.
    ///
    /// Every target is listed rather than using `else`, so adding a target
    /// fails to compile until its CPU level is declared here.
    pub fn defaultCpuTarget(self: RocTarget) RocTarget {
        return switch (self) {
            .x64v1mac => .x64mac,
            .x64v1win => .x64win,
            .x64v1mingw => .x64mingw,
            .x64v1freebsd => .x64freebsd,
            .x64v1openbsd => .x64openbsd,
            .x64v1netbsd => .x64netbsd,
            .x64v1musl => .x64musl,
            .x64v1glibc => .x64glibc,
            .x64v1linux => .x64linux,
            .x64v1elf => .x64elf,

            .arm64v1win => .arm64win,
            .arm64v1mingw => .arm64mingw,
            .arm64v1linux => .arm64linux,
            .arm64v1musl => .arm64musl,
            .arm64v1glibc => .arm64glibc,

            .wasm32v1 => .wasm32,

            .x64mac,
            .x64win,
            .x64mingw,
            .x64freebsd,
            .x64openbsd,
            .x64netbsd,
            .x64musl,
            .x64glibc,
            .x64linux,
            .x64elf,
            .arm64mac,
            .arm64win,
            .arm64mingw,
            .arm64linux,
            .arm64musl,
            .arm64glibc,
            .arm32linux,
            .arm32musl,
            .wasm32,
            => self,
        };
    }

    /// The `v1` twin of this target, or null when it has none.
    ///
    /// A target has no twin when its code already runs on every CPU Roc
    /// supports for it: `arm32*` names a single level (see `CpuLevel`), and
    /// `arm64mac` generates code for every CPU that can run macOS, so there is
    /// nothing below them to drop to. A `v1` target is its own twin.
    ///
    /// Every target is listed rather than using `else`, so adding a target
    /// fails to compile until its baseline spelling is declared here.
    pub fn baselineCpuTarget(self: RocTarget) ?RocTarget {
        return switch (self) {
            .x64mac => .x64v1mac,
            .x64win => .x64v1win,
            .x64mingw => .x64v1mingw,
            .x64freebsd => .x64v1freebsd,
            .x64openbsd => .x64v1openbsd,
            .x64netbsd => .x64v1netbsd,
            .x64musl => .x64v1musl,
            .x64glibc => .x64v1glibc,
            .x64linux => .x64v1linux,
            .x64elf => .x64v1elf,

            .arm64win => .arm64v1win,
            .arm64mingw => .arm64v1mingw,
            .arm64linux => .arm64v1linux,
            .arm64musl => .arm64v1musl,
            .arm64glibc => .arm64v1glibc,

            .wasm32 => .wasm32v1,

            .x64v1mac,
            .x64v1win,
            .x64v1mingw,
            .x64v1freebsd,
            .x64v1openbsd,
            .x64v1netbsd,
            .x64v1musl,
            .x64v1glibc,
            .x64v1linux,
            .x64v1elf,
            .arm64v1win,
            .arm64v1mingw,
            .arm64v1linux,
            .arm64v1musl,
            .arm64v1glibc,
            .wasm32v1,
            => self,

            .arm64mac, .arm32linux, .arm32musl => null,
        };
    }

    /// The target whose LLVM private runtime (src/builtins/llvm_private_runtime.zig)
    /// a native LLVM object for this target links, or null for a target that
    /// has none. Every CPU level of a target shares one runtime, compiled for
    /// the lowest of them. Wasm objects compose their compiler support when
    /// they are sealed instead, and 32-bit native targets have no LLVM build.
    ///
    /// Every target is listed rather than using `else`, so adding a target
    /// fails to compile until its runtime is declared here.
    pub fn llvmPrivateRuntimeTarget(self: RocTarget) ?RocTarget {
        return switch (self) {
            .x64mac,
            .x64win,
            .x64mingw,
            .x64freebsd,
            .x64openbsd,
            .x64netbsd,
            .x64musl,
            .x64glibc,
            .x64linux,
            .x64elf,
            .x64v1mac,
            .x64v1win,
            .x64v1mingw,
            .x64v1freebsd,
            .x64v1openbsd,
            .x64v1netbsd,
            .x64v1musl,
            .x64v1glibc,
            .x64v1linux,
            .x64v1elf,
            .arm64mac,
            .arm64win,
            .arm64mingw,
            .arm64linux,
            .arm64musl,
            .arm64glibc,
            .arm64v1win,
            .arm64v1mingw,
            .arm64v1linux,
            .arm64v1musl,
            .arm64v1glibc,
            => self.defaultCpuTarget(),

            .arm32linux, .arm32musl, .wasm32, .wasm32v1 => null,
        };
    }

    /// How old a CPU this target's generated code must run on.
    pub fn cpuLevel(self: RocTarget) CpuLevel {
        return if (self.defaultCpuTarget() == self) .default else .v1;
    }

    fn family(self: RocTarget) TargetFamily {
        return switch (self) {
            .x64mac, .x64v1mac, .arm64mac => .macos,
            .x64win, .x64v1win, .arm64win, .arm64v1win => .windows_msvc,
            .x64mingw, .x64v1mingw, .arm64mingw, .arm64v1mingw => .windows_mingw,
            .x64freebsd,
            .x64openbsd,
            .x64netbsd,
            .x64v1freebsd,
            .x64v1openbsd,
            .x64v1netbsd,
            => .bsd,
            .x64glibc,
            .x64linux,
            .x64v1glibc,
            .x64v1linux,
            .arm64glibc,
            .arm64linux,
            .arm64v1glibc,
            .arm64v1linux,
            .arm32linux,
            => .linux_dynamic,
            .x64musl,
            .x64v1musl,
            .arm64musl,
            .arm64v1musl,
            .arm32musl,
            => .linux_static,
            .x64elf, .x64v1elf => .elf,
            .wasm32, .wasm32v1 => .wasm,
        };
    }

    /// Get the OS tag for this RocTarget
    pub fn toOsTag(self: RocTarget) std.Target.Os.Tag {
        return switch (self) {
            .x64mac, .x64v1mac, .arm64mac => .macos,
            .x64win, .x64v1win, .x64mingw, .x64v1mingw, .arm64win, .arm64v1win, .arm64mingw, .arm64v1mingw => .windows,
            .x64freebsd, .x64v1freebsd => .freebsd,
            .x64openbsd, .x64v1openbsd => .openbsd,
            .x64netbsd, .x64v1netbsd => .netbsd,
            .x64musl, .x64glibc, .x64linux, .x64elf, .arm64musl, .arm64glibc, .arm64linux, .arm32musl, .arm32linux => .linux,
            .x64v1musl, .x64v1glibc, .x64v1linux, .x64v1elf, .arm64v1musl, .arm64v1glibc, .arm64v1linux => .linux,
            .wasm32, .wasm32v1 => .freestanding,
        };
    }

    /// Get the CPU architecture for this RocTarget
    pub fn toCpuArch(self: RocTarget) std.Target.Cpu.Arch {
        return switch (self) {
            // x64 targets
            .x64mac, .x64win, .x64mingw, .x64freebsd, .x64openbsd, .x64netbsd, .x64musl, .x64glibc, .x64linux, .x64elf => .x86_64,
            .x64v1mac, .x64v1win, .x64v1mingw, .x64v1freebsd, .x64v1openbsd, .x64v1netbsd, .x64v1musl, .x64v1glibc, .x64v1linux, .x64v1elf => .x86_64,

            // arm64 targets
            .arm64mac, .arm64win, .arm64mingw, .arm64linux, .arm64musl, .arm64glibc => .aarch64,
            .arm64v1win, .arm64v1mingw, .arm64v1linux, .arm64v1musl, .arm64v1glibc => .aarch64,

            // arm32 targets
            .arm32linux, .arm32musl => .arm,

            // WebAssembly
            .wasm32, .wasm32v1 => .wasm32,
        };
    }

    /// The CPU model and instruction floor used by both code generation and
    /// runtime host compatibility. Adding an instruction here changes both.
    fn cpuContract(self: RocTarget) CpuContract {
        const arch = self.toCpuArch();
        const level = self.cpuLevel();

        var contract: CpuContract = switch (classifyCpuArch(arch)) {
            .x86_64 => switch (level) {
                .default => .{
                    .codegen_model = .{ .explicit = &std.Target.x86.cpu.x86_64_v3 },
                    .architecture_baseline_features = .empty,
                },
                .v1 => .{
                    .codegen_model = .{ .explicit = &std.Target.x86.cpu.x86_64 },
                    .architecture_baseline_features = .empty,
                },
            },
            .aarch64, .aarch64_be => if (self.toOsTag() == .macos)
                .{}
            else switch (level) {
                .default, .v1 => .{
                    .codegen_model = .{ .explicit = &std.Target.aarch64.cpu.generic },
                    .architecture_baseline_features = .empty,
                },
            },
            .wasm32 => if (level == .v1)
                .{
                    .codegen_model = .{ .explicit = &std.Target.wasm.cpu.mvp },
                    .architecture_baseline_features = .empty,
                }
            else
                .{},
            // One level: ARMv7-A, whose features follow below.
            .arm => .{
                .codegen_model = .{ .explicit = &std.Target.arm.cpu.generic },
                .architecture_baseline_features = .empty,
            },
            .other => .{},
        };

        if (contract.architecture_baseline_features) |initial| {
            var baseline = initial;
            switch (classifyCpuArch(arch)) {
                .x86_64 => {
                    // The x86-64 psABI v1 instruction set. Do not import the
                    // `x86_64` model's unrelated tuning flags.
                    inline for ([_]std.Target.x86.Feature{
                        .@"64bit",
                        .cmov,
                        .cx8,
                        .fxsr,
                        .mmx,
                        .nopl,
                        .sse2,
                        .x87,
                    }) |feature| {
                        baseline.addFeature(@backingInt(feature));
                    }
                },
                // Advanced SIMD and floating point are mandatory in the
                // application profile Roc targets at Armv8.0-A.
                .aarch64, .aarch64_be => baseline.addFeature(@backingInt(std.Target.aarch64.Feature.neon)),
                .wasm32 => {},
                // ARMv7-A with VFPv3-D32 and NEON. Integer divide
                // (`hwdiv_arm`) stays out: Cortex-A8 and A9 lack it, so the
                // backends divide through the `__aeabi_*` helpers.
                .arm => inline for ([_]std.Target.arm.Feature{ .v7a, .vfp3, .neon }) |feature| {
                    baseline.addFeature(@backingInt(feature));
                },
                .other => unreachable, // cpuContract gives other architectures no baseline features
            }
            baseline.populateDependencies(arch.allFeaturesList());
            contract.architecture_baseline_features = baseline;
        }

        if (level == .v1) return contract;

        switch (classifyCpuArch(arch)) {
            .x86_64 => {
                // The complete x86-64-v3 ISA contract plus the two extensions
                // Roc adds to the named psABI level.
                inline for ([_]std.Target.x86.Feature{
                    .cx16,
                    .sahf,
                    .sse4_2,
                    .popcnt,
                    .avx2,
                    .bmi,
                    .bmi2,
                    .f16c,
                    .fma,
                    .lzcnt,
                    .movbe,
                    .xsave,
                    .aes,
                    .pclmul,
                }) |feature| {
                    contract.instruction_features.addFeature(@backingInt(feature));
                }
            },
            .aarch64, .aarch64_be => {
                // Every Apple Silicon CPU implements the macOS target floor.
                // AES and SHA-256 are the Armv8 Cryptographic Extension,
                // which CPUs implement together.
                if (self.toOsTag() != .macos) {
                    contract.instruction_features.addFeature(@backingInt(std.Target.aarch64.Feature.aes));
                    contract.instruction_features.addFeature(@backingInt(std.Target.aarch64.Feature.sha2));
                    contract.instruction_features.addFeature(@backingInt(std.Target.aarch64.Feature.dotprod));
                }
            },
            .wasm32 => contract.instruction_features.addFeature(@backingInt(std.Target.wasm.Feature.simd128)),
            .arm, .other => {},
        }

        return contract;
    }

    /// Every instruction feature code generation for this target may use, or
    /// null when Roc's CPU contract names no architecture baseline for it; the
    /// CPU is then Zig's pick for the architecture and OS plus any
    /// `requiredRuntimeCpuFeatures`.
    pub fn codegenCpuFeatures(self: RocTarget) ?std.Target.Cpu.Feature.Set {
        return self.cpuContract().constrainedCodegenFeatures(self.toCpuArch());
    }

    /// Instruction features above the architecture baseline that codegen may
    /// emit and runtime host detection must confirm.
    pub fn requiredRuntimeCpuFeatures(self: RocTarget) std.Target.Cpu.Feature.Set {
        return self.cpuContract().requiredRuntimeFeatures(self.toCpuArch());
    }

    /// Build the single target query used for every LLVM compilation of Roc
    /// program code, including linked applications, host shims, eval, and
    /// optimized `roc test` roots.
    pub fn llvmTargetQuery(self: RocTarget) std.Target.Query {
        var query = std.Target.Query{
            .cpu_arch = self.toCpuArch(),
            .os_tag = self.toOsTag(),
            // 32-bit Arm names the EABI hard-float environment, as its
            // triple does. LLVM writes the unwind steps that C++ exceptions
            // and Rust panics read on that architecture only for an EABI
            // environment (`Triple::isTargetEHABICompatible`).
            .abi = switch (self.family()) {
                .linux_static => if (self.toCpuArch() == .arm) .musleabihf else .musl,
                .linux_dynamic => if (self.toCpuArch() == .arm) .gnueabihf else .gnu,
                .windows_msvc => .msvc,
                .windows_mingw => .gnu,
                .macos, .bsd, .elf, .wasm => .none,
            },
        };
        if (self.toOsTag() == .macos) {
            query.os_version_min = macos_deployment.query_os_version;
        }

        self.cpuContract().applyToQuery(self.toCpuArch(), &query);

        return query;
    }

    /// Convert Roc target to LLVM target triple
    /// A `v1` target shares its default twin's triple: the CPU level is carried
    /// by the target machine's CPU model, not by the triple.
    pub fn toTriple(self: RocTarget) []const u8 {
        return switch (self) {
            // x64 targets
            .x64mac, .x64v1mac => "x86_64-apple-darwin",
            .x64win, .x64v1win => "x86_64-pc-windows-msvc",
            .x64mingw, .x64v1mingw => "x86_64-w64-windows-gnu",
            .x64freebsd, .x64v1freebsd => "x86_64-unknown-freebsd",
            .x64openbsd, .x64v1openbsd => "x86_64-unknown-openbsd",
            .x64netbsd, .x64v1netbsd => "x86_64-unknown-netbsd",
            .x64musl, .x64v1musl => "x86_64-unknown-linux-musl",
            .x64glibc, .x64v1glibc => "x86_64-unknown-linux-gnu",
            .x64linux, .x64v1linux => "x86_64-unknown-linux-gnu",
            .x64elf, .x64v1elf => "x86_64-unknown-none-elf",

            // arm64 targets
            .arm64mac => "aarch64-apple-darwin",
            .arm64win, .arm64v1win => "aarch64-pc-windows-msvc",
            .arm64mingw, .arm64v1mingw => "aarch64-w64-windows-gnu",
            .arm64linux, .arm64v1linux => "aarch64-unknown-linux-gnu",
            .arm64musl, .arm64v1musl => "aarch64-unknown-linux-musl",
            .arm64glibc, .arm64v1glibc => "aarch64-unknown-linux-gnu",

            // arm32 targets
            .arm32linux => "arm-unknown-linux-gnueabihf",
            .arm32musl => "arm-unknown-linux-musleabihf",

            // WebAssembly
            .wasm32, .wasm32v1 => "wasm32-unknown-unknown",
        };
    }

    /// Check if target uses dynamic linking (glibc targets)
    pub fn isDynamic(self: RocTarget) bool {
        return self.family() == .linux_dynamic;
    }

    /// Check if target uses static linking (musl targets)
    pub fn isStatic(self: RocTarget) bool {
        return self.family() == .linux_static;
    }

    /// Check if target is macOS
    pub fn isMacOS(self: RocTarget) bool {
        return self.family() == .macos;
    }

    /// Check if target is Windows
    pub fn isWindows(self: RocTarget) bool {
        return switch (self.family()) {
            .windows_msvc, .windows_mingw => true,
            .macos, .bsd, .linux_dynamic, .linux_static, .elf, .wasm => false,
        };
    }

    /// Return the selected Windows C runtime ABI, or null for non-Windows targets.
    pub fn windowsAbi(self: RocTarget) ?WindowsAbi {
        return switch (self.family()) {
            .windows_msvc => .msvc,
            .windows_mingw => .mingw,
            .macos, .bsd, .linux_dynamic, .linux_static, .elf, .wasm => null,
        };
    }

    /// Get the pointer bit width for this target
    pub fn ptrBitWidth(self: RocTarget) u16 {
        return switch (classifyCpuArch(self.toCpuArch())) {
            .x86_64, .aarch64, .aarch64_be => 64,
            .arm, .wasm32 => 32,
            .other => 64, // Default to 64-bit
        };
    }

    /// Check if this target has the same OS and CPU architecture as the current host.
    pub fn matchesHostOsAndArch(self: RocTarget) bool {
        return self.toOsTag() == builtin.target.os.tag and
            self.toCpuArch() == builtin.target.cpu.arch;
    }

    /// The complete LLVM target feature set, including scheduling and tuning
    /// flags that do not represent instruction-set requirements.
    fn llvmTargetFeatures(self: RocTarget) std.Target.Cpu.Feature.Set {
        const query = self.llvmTargetQuery();
        const arch = self.toCpuArch();
        const os = self.toOsTag().defaultVersionRange(arch, query.abi.?);
        var cpu = switch (query.cpu_model) {
            .explicit => |model| model.toCpu(arch),
            .baseline, .determined_by_arch_os => std.Target.Cpu.baseline(arch, os),
            .native => unreachable, // Roc target queries are static contracts and never inherit the compiler process's CPU model
        };

        cpu.features.removeFeatureSet(query.cpu_features_sub);
        cpu.features.addFeatureSet(query.cpu_features_add);
        cpu.features.populateDependencies(arch.allFeaturesList());
        cpu.features.removeFeatureSet(query.cpu_features_sub);
        return cpu.features;
    }

    /// Check if this target produces a process executable that can run on this host.
    /// This is intentionally stricter than build compatibility: wasm32 can be
    /// built on any host, but the default `roc` command does not execute wasm artifacts directly.
    pub fn isExecutableOnHost(self: RocTarget) bool {
        if (self.toCpuArch() == .wasm32) return false;

        return self.matchesHostOsAndArch();
    }

    /// Whether every piece of code Roc emits or links for this target carries
    /// AArch64 Branch Target Identification: see `usesBranchTargetIdentification`.
    pub fn usesBranchTargetIdentification(self: RocTarget) bool {
        return self.toCpuArch() == .aarch64 and self.toOsTag() == .linux;
    }
};

/// Whether every piece of code Roc emits or links for `target` carries AArch64
/// Branch Target Identification (BTI): a `bti` landing pad at each place an
/// indirect branch can land, and the `GNU_PROPERTY_AARCH64_FEATURE_1_BTI`
/// property in each object's `.note.gnu.property`. A linker marks its output
/// as BTI-protected only when every input carries the property, so one Roc
/// object without it would switch the protection off for a whole program that
/// embeds Roc code. True exactly for 64-bit ARM ELF targets, the only ones
/// whose loaders honor the property (design.md "Branch Target Identification").
pub fn usesBranchTargetIdentification(target: std.Target) bool {
    return target.cpu.arch == .aarch64 and target.ofmt == .elf;
}

/// What the CPU running this compiler can execute, which `builtin.cpu` cannot
/// answer because the compiler itself is built for the architecture baseline.
pub const host_cpu = @import("host_cpu.zig");

/// The sizes a WebAssembly module's memory and stack can be configured to.
pub const wasm_memory = @import("wasm_memory.zig");

/// The startup check that an arm32 Linux process runs on the CPU floor.
pub const arm32_floor_check = @import("arm32_floor_check.zig");

/// LLVM spelling of a resolved Zig CPU model.
pub fn llvmCpuName(target: std.Target) []const u8 {
    return target.cpu.model.llvm_name orelse "";
}

/// LLVM feature delta relative to the resolved CPU model.
pub fn llvmFeatureString(allocator: std.mem.Allocator, target: std.Target) std.mem.Allocator.Error![:0]u8 {
    const all_features = target.cpu.arch.allFeaturesList();
    var model_features = target.cpu.model.features;
    model_features.populateDependencies(all_features);

    var features = std.ArrayList(u8).empty;
    errdefer features.deinit(allocator);

    for (all_features) |feature| {
        const llvm_name = feature.llvm_name orelse continue;
        const enabled = target.cpu.features.isEnabled(feature.index);
        const model_enabled = model_features.isEnabled(feature.index);
        if (enabled == model_enabled) continue;

        if (features.items.len > 0) try features.append(allocator, ',');
        try features.append(allocator, if (enabled) '+' else '-');
        try features.appendSlice(allocator, llvm_name);
    }

    return features.toOwnedSliceSentinel(allocator, 0);
}

test {
    // Nothing in this file references host CPU detection, so name it here to
    // put its tests and its comptime check of the CPU floor in this run.
    std.testing.refAllDecls(host_cpu);
    std.testing.refAllDecls(wasm_memory);
}

test "native target matches host OS and architecture" {
    try std.testing.expect(RocTarget.detectNative().matchesHostOsAndArch());
}

test "every v1 target shares its default target's platform" {
    for (std.enums.values(RocTarget)) |target| {
        if (target.cpuLevel() != .v1) continue;

        const default = target.defaultCpuTarget();
        try std.testing.expect(default != target);
        try std.testing.expectEqual(default.toOsTag(), target.toOsTag());
        try std.testing.expectEqual(default.toCpuArch(), target.toCpuArch());
        try std.testing.expectEqualStrings(default.toTriple(), target.toTriple());
        try std.testing.expectEqual(default.isStatic(), target.isStatic());
        try std.testing.expectEqual(default.isDynamic(), target.isDynamic());
        try std.testing.expectEqual(default.isMacOS(), target.isMacOS());
        try std.testing.expectEqual(default.isWindows(), target.isWindows());
        try std.testing.expectEqual(default.windowsAbi(), target.windowsAbi());
        try std.testing.expectEqual(default.ptrBitWidth(), target.ptrBitWidth());
        try std.testing.expectEqual(default.isExecutableOnHost(), target.isExecutableOnHost());

        // The ABI is chosen from the default twin, so it must agree too.
        try std.testing.expectEqual(
            default.llvmTargetQuery().abi,
            target.llvmTargetQuery().abi,
        );
    }
}

test "Windows targets preserve their C runtime ABI in their query and triple" {
    const cases = [_]struct {
        target: RocTarget,
        abi: WindowsAbi,
        zig_abi: std.Target.Abi,
        triple: []const u8,
    }{
        .{ .target = .x64win, .abi = .msvc, .zig_abi = .msvc, .triple = "x86_64-pc-windows-msvc" },
        .{ .target = .x64v1win, .abi = .msvc, .zig_abi = .msvc, .triple = "x86_64-pc-windows-msvc" },
        .{ .target = .arm64win, .abi = .msvc, .zig_abi = .msvc, .triple = "aarch64-pc-windows-msvc" },
        .{ .target = .arm64v1win, .abi = .msvc, .zig_abi = .msvc, .triple = "aarch64-pc-windows-msvc" },
        .{ .target = .x64mingw, .abi = .mingw, .zig_abi = .gnu, .triple = "x86_64-w64-windows-gnu" },
        .{ .target = .x64v1mingw, .abi = .mingw, .zig_abi = .gnu, .triple = "x86_64-w64-windows-gnu" },
        .{ .target = .arm64mingw, .abi = .mingw, .zig_abi = .gnu, .triple = "aarch64-w64-windows-gnu" },
        .{ .target = .arm64v1mingw, .abi = .mingw, .zig_abi = .gnu, .triple = "aarch64-w64-windows-gnu" },
    };

    for (cases) |case| {
        try std.testing.expect(case.target.isWindows());
        try std.testing.expectEqual(case.abi, case.target.windowsAbi().?);
        try std.testing.expectEqual(case.zig_abi, case.target.llvmTargetQuery().abi.?);
        try std.testing.expectEqualStrings(case.triple, case.target.toTriple());
    }
}

test "a Linux target's LLVM query names the environment its triple names" {
    for (std.enums.values(RocTarget)) |target| {
        if (!target.isStatic() and !target.isDynamic()) continue;
        const triple = target.toTriple();
        const environment = triple[std.mem.findScalarLast(u8, triple, '-').? + 1 ..];
        try std.testing.expectEqualStrings(environment, @tagName(target.llvmTargetQuery().abi.?));
    }
}

test "a Linux host gets the glibc or musl target its ABI names" {
    const cases = [_]struct { arch: std.Target.Cpu.Arch, abi: std.Target.Abi, expected: RocTarget }{
        .{ .arch = .x86_64, .abi = .gnu, .expected = .x64glibc },
        .{ .arch = .x86_64, .abi = .musl, .expected = .x64musl },
        .{ .arch = .aarch64, .abi = .gnu, .expected = .arm64glibc },
        .{ .arch = .aarch64, .abi = .musl, .expected = .arm64musl },
        .{ .arch = .arm, .abi = .gnueabihf, .expected = .arm32linux },
        .{ .arch = .arm, .abi = .musleabihf, .expected = .arm32musl },
    };
    for (cases) |case| {
        const os = std.Target.Os.Tag.linux.defaultVersionRange(case.arch, case.abi);
        const target: std.Target = .{
            .cpu = std.Target.Cpu.baseline(case.arch, os),
            .os = os,
            .abi = case.abi,
            .ofmt = .elf,
            .dynamic_linker = .none,
        };
        try std.testing.expectEqual(case.expected, RocTarget.fromStdTarget(target));
    }
}

test "a v1 target's name is its default target's name with v1 after the arch" {
    for (std.enums.values(RocTarget)) |target| {
        if (target.cpuLevel() != .v1) continue;

        const name = target.toName();
        const default_name = target.defaultCpuTarget().toName();
        const split = std.mem.find(u8, name, "v1").?;

        try std.testing.expectEqualStrings(default_name[0..split], name[0..split]);
        try std.testing.expectEqualStrings(default_name[split..], name[split + "v1".len ..]);
    }
}

test "default targets round-trip through defaultCpuTarget" {
    for (std.enums.values(RocTarget)) |target| {
        if (target.cpuLevel() != .default) continue;
        try std.testing.expectEqual(target, target.defaultCpuTarget());
    }
}

test "every target Roc raises the CPU floor for has a v1 twin" {
    // The rule the target list follows: wherever Roc's CPU contract allows
    // features above what Zig would otherwise give the target, it has chosen
    // a floor above that, and owes users a way to ask for the floor back.
    //
    // Targets whose contract allows nothing above Zig's choice are excluded
    // on purpose. `arm64mac` names no contract at all: it inherits Zig's
    // model for aarch64-macOS, which is above Armv8.0 but is also exactly
    // the hardware macOS runs on, so there is nothing below it to be locked
    // out of. `arm32*` names one floor, which is Zig's own arm baseline.
    for (std.enums.values(RocTarget)) |target| {
        if (target.cpuLevel() != .default) continue;

        const query = target.llvmTargetQuery();
        const raises_floor = if (target.codegenCpuFeatures()) |features| raises: {
            const arch = target.toCpuArch();
            const os = target.toOsTag().defaultVersionRange(arch, query.abi.?);
            var zig_choice = std.Target.Cpu.baseline(arch, os).features;
            zig_choice.populateDependencies(arch.allFeaturesList());
            break :raises !zig_choice.isSuperSetOf(features);
        } else !query.cpu_features_add.isEmpty();
        if (!raises_floor) continue;

        var has_twin = false;
        for (std.enums.values(RocTarget)) |candidate| {
            if (candidate.cpuLevel() == .v1 and candidate.defaultCpuTarget() == target) {
                has_twin = true;
                break;
            }
        }
        std.testing.expect(has_twin) catch |err| {
            std.debug.print("{s} raises the CPU floor but has no v1 twin\n", .{target.toName()});
            return err;
        };
    }
}

test "v1 targets ask LLVM for the architecture baseline" {
    try std.testing.expectEqual(
        &std.Target.x86.cpu.x86_64,
        RocTarget.x64v1musl.llvmTargetQuery().cpu_model.explicit,
    );
    try std.testing.expectEqual(
        &std.Target.aarch64.cpu.generic,
        RocTarget.arm64v1musl.llvmTargetQuery().cpu_model.explicit,
    );
    try std.testing.expectEqual(
        &std.Target.wasm.cpu.mvp,
        RocTarget.wasm32v1.llvmTargetQuery().cpu_model.explicit,
    );

    // A baseline query must not then add features back on top of the model.
    for (std.enums.values(RocTarget)) |target| {
        if (target.cpuLevel() != .v1) continue;
        try std.testing.expect(target.llvmTargetQuery().cpu_features_add.isEmpty());
    }
}

test "CPU contracts exactly constrain LLVM target features" {
    for (std.enums.values(RocTarget)) |target| {
        const expected = target.cpuContract().constrainedCodegenFeatures(target.toCpuArch()) orelse continue;
        std.testing.expect(target.llvmTargetFeatures().eql(expected)) catch |err| {
            std.debug.print("{s} LLVM features differ from its CPU contract\n", .{target.toName()});
            return err;
        };
    }
}

test "x86 scheduling model cannot silently raise the instruction floor" {
    const query = RocTarget.x64musl.llvmTargetQuery();
    try std.testing.expectEqual(&std.Target.x86.cpu.x86_64_v3, query.cpu_model.explicit);

    const tuning_feature = @backingInt(std.Target.x86.Feature.false_deps_lzcnt_tzcnt);
    try std.testing.expect(query.cpu_features_sub.isEnabled(tuning_feature));
    try std.testing.expect(!RocTarget.x64musl.llvmTargetFeatures().isEnabled(tuning_feature));
    try std.testing.expect(RocTarget.x64musl.llvmTargetFeatures().isEnabled(@backingInt(std.Target.x86.Feature.avx2)));
}

test "arm64 keeps its floor at Armv8.0 plus the builtins' extensions" {
    // Raspberry Pi 3 and 4 are Cortex-A53/A72, i.e. Armv8.0-A. A CPU model
    // above that floor makes arm64musl binaries fault on them.
    const query = RocTarget.arm64musl.llvmTargetQuery();
    try std.testing.expectEqual(&std.Target.aarch64.cpu.generic, query.cpu_model.explicit);

    const aes = @backingInt(std.Target.aarch64.Feature.aes);
    const sha2 = @backingInt(std.Target.aarch64.Feature.sha2);
    const dotprod = @backingInt(std.Target.aarch64.Feature.dotprod);
    try std.testing.expect(query.cpu_features_add.isEnabled(aes));
    try std.testing.expect(query.cpu_features_add.isEnabled(sha2));
    try std.testing.expect(query.cpu_features_add.isEnabled(dotprod));

    // Nothing else: every other extension a CPU model would drag in costs
    // hardware without giving the builtins an instruction.
    var expected = std.Target.Cpu.Feature.Set.empty;
    expected.addFeature(aes);
    expected.addFeature(sha2);
    expected.addFeature(dotprod);
    try std.testing.expect(query.cpu_features_add.eql(expected));

    // Zig's generic model currently names ETE, but it is not part of Armv8.0-A.
    const ete = @backingInt(std.Target.aarch64.Feature.ete);
    try std.testing.expect(query.cpu_features_sub.isEnabled(ete));
    try std.testing.expect(!RocTarget.arm64musl.llvmTargetFeatures().isEnabled(ete));
}

test "the roster names every default-level target once, under its family" {
    const expected = [_][]const u8{
        "  x64musl, arm64musl, arm32musl                           - Linux (static, portable)",
        "  x64glibc, x64linux, arm64linux, arm64glibc, arm32linux  - Linux (dynamic, faster)",
        "  x64mac, arm64mac                                        - macOS",
        "  x64win, arm64win                                        - Windows (MSVC)",
        "  x64mingw, arm64mingw                                    - Windows (MinGW)",
        "  x64freebsd, x64openbsd, x64netbsd                       - BSD",
        "  x64elf                                                  - Freestanding ELF",
        "  wasm32                                                  - WebAssembly",
    };
    for (expected, RocTarget.roster) |expected_line, line| {
        try std.testing.expectEqualStrings(expected_line, line);
    }

    for (std.enums.values(RocTarget)) |target| {
        var listed: usize = 0;
        for (RocTarget.roster) |line| {
            var names = std.mem.tokenizeAny(u8, line[0..std.mem.find(u8, line, "  - ").?], ", ");
            while (names.next()) |name| {
                listed += @intFromBool(std.mem.eql(u8, name, @tagName(target.defaultCpuTarget())));
            }
        }
        try std.testing.expectEqual(@as(usize, 1), listed);
    }
}

test "macOS arm64 has no v1 twin because Roc names no floor for it" {
    const query = RocTarget.arm64mac.llvmTargetQuery();
    try std.testing.expectEqual(
        std.Target.Query.CpuModel.determined_by_arch_os,
        query.cpu_model,
    );
    try std.testing.expect(query.cpu_features_add.isEmpty());
    try std.testing.expectEqual(@as(?RocTarget, null), RocTarget.arm64mac.baselineCpuTarget());
}

test "arm32 names one floor, ARMv7-A with VFPv3-D32 and NEON and no integer divide, so it has no v1 twin" {
    for ([_]RocTarget{ .arm32linux, .arm32musl }) |target| {
        try std.testing.expectEqual(@as(?RocTarget, null), target.baselineCpuTarget());
        try std.testing.expectEqual(CpuLevel.default, target.cpuLevel());
        try std.testing.expectEqual(&std.Target.arm.cpu.generic, target.llvmTargetQuery().cpu_model.explicit);
        // Nothing above the floor for a host to confirm at run time.
        try std.testing.expect(target.requiredRuntimeCpuFeatures().isEmpty());

        const features = target.codegenCpuFeatures().?;
        inline for (.{ .v7a, .vfp3, .d32, .neon }) |feature| {
            try std.testing.expect(std.Target.arm.featureSetHas(features, feature));
        }
        // Cortex-A8 and A9 have neither integer divide nor VFPv4, and qemu's
        // cortex-a9 raises SIGILL for both.
        inline for (.{ .hwdiv, .hwdiv_arm, .vfp4, .fp16, .v7ve, .v8a }) |feature| {
            try std.testing.expect(!std.Target.arm.featureSetHas(features, feature));
        }
    }
}

test "wasm32 is not host executable" {
    try std.testing.expect(!RocTarget.wasm32.isExecutableOnHost());
}

test "wasm32 does not match a native host" {
    if (RocTarget.detectNative() != .wasm32) {
        try std.testing.expect(!RocTarget.wasm32.matchesHostOsAndArch());
    }
}
