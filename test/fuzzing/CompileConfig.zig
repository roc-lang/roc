//! The compiler configuration a fuzz input selects: the specialization
//! strategy (`--specialize`) and, for the targets that lower a program, the
//! optimization level (`--opt`), set up the way the `roc` command it mirrors
//! sets them up. Every harness that builds a `BuildEnv` draws its
//! configuration here, so the fuzzers compile what users compile.
//!
//! The draws are weighted toward the CLI's defaults, since that is what users
//! run, but every combination the CLI can produce stays reachable (checked at
//! compile time below).

const std = @import("std");
const base = @import("base");
const compile = @import("compile");
const roc_target = @import("roc_target");
const lowering_policy = @import("lowering_policy");
const BuildWrapperGenerator = @import("BuildWrapperGenerator.zig");
const FuzzReader = @import("FuzzReader.zig");

const BuildEnv = compile.BuildEnv;
const RocTarget = roc_target.RocTarget;

pub const OptLevel = lowering_policy.OptLevel;
pub const SpecializationStrategy = base.SpecializationStrategy;

/// The configuration of a harness that only checks, as `roc check` does:
/// `.boxy` by default, `.lss` under `--specialize=yes`. Three in four
/// draws take the default.
pub fn checkStrategyFromByte(byte: u8) SpecializationStrategy {
    return if (byte % 4 == 3) .lss else .boxy;
}

/// Print the `roc` command a check-only harness mirrors.
pub fn printCheck(strategy: SpecializationStrategy) void {
    std.debug.print("Compiler configuration: strategy={s} (as `roc check --no-cache --specialize={s}`)\n", .{ @tagName(strategy), specializeFlag(strategy) });
}

/// The configuration of a harness that lowers a program for its platform:
/// the command it mirrors, and that command's `--opt`, `--specialize` and
/// target.
pub const Build = struct {
    strategy: SpecializationStrategy,
    opt: OptLevel,
    target: RocTarget,

    const Level = struct { strategy: SpecializationStrategy, opt: OptLevel };

    /// Each level's share of the draw is its count here. The CLI defaults
    /// lead: `roc run`, `roc test` and `roc build --opt=dev` lower `.boxy` at
    /// dev, `roc build` lowers `.lss` at speed, and the remaining opt levels
    /// default to `.boxy`. An exhausted input reads zero bytes, so it draws
    /// the first entry, the most common default.
    const weighted = [_]Level{
        .{ .strategy = .boxy, .opt = .dev },
        .{ .strategy = .boxy, .opt = .dev },
        .{ .strategy = .boxy, .opt = .dev },
        .{ .strategy = .boxy, .opt = .dev },
        .{ .strategy = .boxy, .opt = .dev },
        .{ .strategy = .lss, .opt = .speed },
        .{ .strategy = .lss, .opt = .speed },
        .{ .strategy = .lss, .opt = .speed },
        .{ .strategy = .lss, .opt = .speed },
        .{ .strategy = .boxy, .opt = .interpreter },
        .{ .strategy = .boxy, .opt = .interpreter },
        .{ .strategy = .boxy, .opt = .size },
        .{ .strategy = .boxy, .opt = .speed },
        .{ .strategy = .boxy, .opt = .native },
        .{ .strategy = .lss, .opt = .dev },
        .{ .strategy = .lss, .opt = .interpreter },
        .{ .strategy = .lss, .opt = .size },
        .{ .strategy = .lss, .opt = .native },
    };

    comptime {
        // `--specialize` is accepted with every `--opt`, so every strategy
        // at every opt level is something the CLI can run, and every one
        // must be drawable.
        for (std.meta.tags(SpecializationStrategy)) |strategy| {
            for (std.meta.tags(OptLevel)) |opt| {
                var found = false;
                for (weighted) |entry| {
                    if (entry.strategy == strategy and entry.opt == opt) found = true;
                }
                if (!found) @compileError("CompileConfig.Build.weighted cannot draw " ++ @tagName(strategy) ++ " at " ++ @tagName(opt));
            }
        }
    }

    /// Draw the level, then the target: the host for a run, since `roc run`
    /// runs the program here, and otherwise any target, as `--target` names
    /// one.
    pub fn draw(reader: *FuzzReader) Build {
        const level = weighted[reader.intRangeLessThan(usize, 0, weighted.len)];
        return .{
            .strategy = level.strategy,
            .opt = level.opt,
            .target = switch (commandOf(level)) {
                .run => RocTarget.detectNative(),
                .build => BuildWrapperGenerator.chooseTarget(reader),
            },
        };
    }

    /// The `roc` command whose lowering a configuration reproduces.
    ///
    /// Without a cache, every `roc build` lowers its whole program as one
    /// LIR program, except a `.boxy` dev build, which lowers one unit per
    /// module and compiles each with a backend before the root unit lowers
    /// against their export interfaces. A dev run without a cache lowers the
    /// whole program instead (`unitImageRunApplies`), so a `.boxy` dev
    /// configuration mirrors `roc run --no-cache`.
    pub const Command = enum { build, run };

    pub fn command(self: Build) Command {
        return commandOf(.{ .strategy = self.strategy, .opt = self.opt });
    }

    fn commandOf(level: Level) Command {
        return if (level.strategy == .boxy and level.opt == .dev) .run else .build;
    }

    /// The runtime lowering the mirrored command declares before checking
    /// (`BuildEnv.setRuntimeLowering`), from the CLI's single lowering
    /// policy.
    pub fn runtimeLowering(self: Build) compile.build.RuntimeLoweringConfig {
        return switch (self.command()) {
            // `lowerDiscoveredLir`: a dev run image for the host, whose
            // checked host identity covers each entrypoint's host boundary
            // digest.
            .run => blk: {
                var config = lowering_policy.checkedRuntimeLoweringConfig(
                    .{ .platform_entrypoints = .{ .dev_run_image = .{ .target = self.target, .hot_reload = false } } },
                    self.opt,
                    self.strategy,
                    RocTarget.detectNative(),
                );
                config.target.host_boundary_digests = true;
                break :blk config;
            },
            .build => lowering_policy.checkedRuntimeLoweringConfig(
                switch (self.opt) {
                    // `rocBuildEmbedded`: an interpreter image.
                    .interpreter => .{ .platform_entrypoints = .lir_image },
                    // `rocBuildNative` and `rocBuildLlvm`: a linked output.
                    .dev, .native, .size, .speed => .linked_output,
                },
                self.opt,
                self.strategy,
                self.target,
            ),
        };
    }

    /// Print the configuration as the `roc` command it mirrors.
    pub fn print(self: Build) void {
        switch (self.command()) {
            .run => std.debug.print("Compiler configuration: strategy={s} opt={s} target={s} (as `roc run --no-cache --opt={s} --specialize={s}`)\n", .{ @tagName(self.strategy), @tagName(self.opt), @tagName(self.target), @tagName(self.opt), specializeFlag(self.strategy) }),
            .build => std.debug.print("Compiler configuration: strategy={s} opt={s} target={s} (as `roc build --no-cache --opt={s} --specialize={s} --target={s}`)\n", .{ @tagName(self.strategy), @tagName(self.opt), @tagName(self.target), @tagName(self.opt), specializeFlag(self.strategy), @tagName(self.target) }),
        }
    }
};

fn specializeFlag(strategy: SpecializationStrategy) []const u8 {
    return switch (strategy) {
        .lss => "yes",
        .boxy => "no",
    };
}

/// A single-threaded `BuildEnv` for the host under `strategy`, configured as
/// `initCliBuildEnv` configures one for a `--no-cache` command. Its module
/// object lowering is the CLI's; with no cache manager, like `--no-cache`,
/// compile-time evaluation builds no module objects with it.
pub fn initBuildEnv(
    gpa: std.mem.Allocator,
    io: std.Io,
    cwd: []const u8,
    strategy: SpecializationStrategy,
) compile.build.InitError!BuildEnv {
    const host = roc_target.host_cpu.nativeTarget();
    var build_env = try BuildEnv.init(gpa, .single_threaded, 1, host, cwd, io, strategy);
    build_env.boxy_object_lowering = lowering_policy.compileTimeObjectLowering(host);
    return build_env;
}
