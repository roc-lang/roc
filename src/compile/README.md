# Compile

This directory holds the core logic for compiling Roc modules. It takes Roc source code and processes it through various stages to produce an executable or library.

Key responsibilities include:

- **Compilation Pipeline**: Managing the flow of a module through the compiler stages:
  - Tokenizing
  - Parsing
  - Canonicalizing
  - Type Checking
  - Code Generation (Not yet implemented)
- **Module Caching**: Managing the cache of compiled modules to speed up subsequent builds
- **Package Building**: Building complete packages
- **Build Environment**: Managing build contexts and environments

The compile module serves as the orchestrator that coordinates between the different compiler stages and manages the build process efficiently.

## Embedding

Roc can be embedded in another Zig program to compile and run `.roc` files in-process. The driver is [`Coordinator`](coordinator.zig); the in-process execution path uses [`lir.LirImage`](../lir/lir_image.zig) and [`eval.LirInterpreter`](../eval/interpreter.zig).

The embedding API is stable in shape; implementation details may change between releases.

### Using Roc as a Zig dependency

Pin a Roc commit in your package manifest with
`zig fetch --save=roc 'git+https://github.com/roc-lang/roc.git#<full-commit-sha>'`.
In your build, resolve `b.dependency("roc", .{ .target = target, .optimize = optimize })`
and import its named modules with `exe.root_module.addImport("compile", roc.module("compile"))`.
The same interface exports `lir`, `eval`, `check`, `base`, `ctx`, `builtins`,
`roc_target`, and `build_options`, including their transitive dependencies and
generated builtins. The consumer's executable must link libc.

[`test/downstream-compiler`](../../test/downstream-compiler/README.md) is a complete
standalone driver exercised against a fetched package by
`zig build run-test-downstream-package`. Updating a downstream dependency means
updating the pinned commit and package hash, without copying compiler sources.

### Canonical sequence

```zig
const compile = @import("compile");
const lir = @import("lir");
const eval = @import("eval");
const check = @import("check");
const base = @import("base");
const CoreCtx = @import("ctx").CoreCtx;

// 1. Builtins + Coordinator
var builtins = try eval.BuiltinModules.init(gpa, io);
defer builtins.deinit();

var coord = try compile.coordinator.Coordinator.init(
    gpa, .single_threaded, 1,
    target, &builtins, version, null,
    CoreCtx.default(gpa, arena, my_io),
    .lss,  // the strategy the runtime program in step 5 lowers under
);
defer coord.deinit();
coord.enable_hosted_transform = true;  // if you have host functions

// 2. Discover + compile
try coord.start();
try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
try coord.coordinatorLoop();

// 3. Finalize executable artifacts. User diagnostics are represented by
//    explicit checked-error/crash facts and never prevent publication.
try coord.finishCheckedProgram(.executable_artifacts);

// 4. Render or collect diagnostics. Embedders may use these to choose a
//    command status or presentation, but must not use them to gate lowering.
var it = coord.iterReports();
while (it.next()) |entry| {
    // entry.package_name, entry.module_name, entry.report
}

// 5. Lower to LIR. The allocator must own a single contiguous buffer—
//    see "Runtime arena" below.
const root = coord.executableRootCheckedArtifact();
const imports = try coord.collectImportedArtifactViews(arena, root);
const relations = try coord.collectRelationArtifactViews(arena, root);
const lir_roots = try lir.CheckedPipeline.selectPlatformEntrypointRoots(arena, root.root_requests.runtimeRequests());

const lowered = try lir.CheckedPipeline.lowerCheckedModulesToLir(
    runtime_alloc,
    .{
        .root = check.CheckedArtifact.loweringViewWithRelations(root, relations),
        .imports = imports,
    },
    .{ .requests = lir_roots },
    .{
        .target_usize = base.target.TargetUsize.native,
        .post_check_executor = coord.postCheckExecutor(),
    },
);

// 6. Build the LIR image in the same contiguous buffer.
const entrypoints = try lowered.platformEntrypoints(runtime_alloc);
const entrypoint_names = try lowered.platformEntrypointNames(arena, root);

const image_header = try runtime_alloc.create(lir.LirImage.Header);
try lir.LirImage.fillHeaderInBuffer(
    image_header,
    runtime_buffer.ptr,    // start of the contiguous backing buffer
    runtime_fba.end_index, // bytes used so far
    &lowered.lir_result,
    entrypoints,
);
var view = try lir.LirImage.viewMappedImage(
    image_header,
    runtime_buffer.ptr,
    runtime_fba.end_index,
    lowered.target_usize,
);
defer view.deinit();

// 7. Execute via the interpreter. The string-literal table must outlive any
//    value the interpreter returns, since big strings point into it.
var static_strings = try eval.LirInterpreter.buildStaticStrings(gpa, &view.store);
defer static_strings.deinit();
var interp = try eval.LirInterpreter.init(
    gpa,
    &view.store,
    &view.layouts,
    static_strings.view(),
    &my_roc_ops,
);
defer interp.deinit();
_ = try interp.runEntrypoint(&view, 0, &args, &result_buf);
```

`postCheckExecutor()` reuses the coordinator's persistent compilation workers
for graph-free post-check tasks. It is intentionally a synchronous borrowed
capability: obtain and use it only after `coordinatorLoop()` has drained the
frontend and before coordinator shutdown. Frontend and post-check work share
the same task/result channels, so overlapping those phases is an invariant
violation.

### Type-check-only flow

For LSP, fuzzing, or any consumer that only needs diagnostics, stop after step 3:

```zig
try coord.start();
try coord.discoverAppFromPath(arena, .{ .entry_path = app_path });
try coord.coordinatorLoop();

var it = coord.iterReports();
while (it.next()) |entry| {
    // render entry.report
}
const had_errors = coord.hasUserErrors();
```

Skip `finalizeExecutableArtifacts`, LIR lowering, and execution entirely.

### Runtime arena

`fillHeaderInBuffer` and `viewMappedImage` compute offsets via `ptr - base_ptr` arithmetic, so **the image allocator must own a single contiguous virtual region**. `std.heap.ArenaAllocator` grows by allocating new pages and **will not work**—the offsets it computes will be wrong, either silently producing a broken image or tripping `error.InvalidLirImage`.

Use a `std.heap.FixedBufferAllocator` over a heap-allocated contiguous buffer:

```zig
const RUNTIME_ARENA_SIZE = 128 * 1024 * 1024; // 128 MiB

const runtime_buffer = try gpa.alignedAlloc(u8, 16, RUNTIME_ARENA_SIZE);
defer gpa.free(runtime_buffer);

var runtime_fba = std.heap.FixedBufferAllocator.init(runtime_buffer);
const runtime_alloc = runtime_fba.allocator();
```

**Sizing:** budget at least 128 MiB for a typical app—even a "hello world" needs more than 16 MiB after lowering all reachable modules. Anonymous virtual memory overcommits on Linux/macOS, so a generously-sized buffer doesn't cost real RAM until actually touched. Pick a number that comfortably exceeds your largest expected program.

### Memory ownership

Refcounted values that Roc returns to the host (a `RocStr`, `RocList`, or `RocBox` written through `ret_ptr`; or any of those passed as arguments to your hosted functions) are **heap-owned by the host**. The interpreter does not auto-tear-down on `eval` return—that's intentional, since embedders frequently want to inspect the return value before freeing it.

The host must explicitly `decref` returned refcounted values when done. Without this, host allocator leak-checking will report leaks tracing back to `rocAllocFn` in the interpreter:

```zig
// After interp.runEntrypoint(...) returns, if the entrypoint's return type
// is a refcounted value (e.g. RocStr returned via ret_ptr), decref before
// tearing down. `RocStr.decref` takes the value by copy and a *RocOps; it's
// a no-op for small (stack) strings.
const result_str: RocStr = @as(*const RocStr, @ptrCast(@alignCast(&result_buf))).*;
defer result_str.decref(&my_roc_ops);
```

The same rule applies to hosted-fn arguments: the host owns each `*RocStr` (or other refcounted pointer) it receives for the call's duration. Read freely, but if you stow the value to use later, call the appropriate `incref` helper first.

### Custom filesystem

Implement the [`Io`](../io/Io.zig) vtable and pass it via `coord.setIo(...)`. The default `Io` reads from `std.fs.cwd()`.

For embedders that don't have a filesystem at all (e.g. wasm), `Coordinator` doesn't require one as long as every path passed in is served through the configured `Io`. The cache manager (`cache_manager` parameter to `Coordinator.init`) can be left null.

### Host functions

Set `coord.enable_hosted_transform = true` before `coord.start()`. Hosted lambda bodies in platform modules are auto-converted during canonicalization.

At execution time, `RocOps.hosted_fns.fns` is a **positional array**—the interpreter calls `fns[dispatch_index]`. The dispatch index is the hosted function's **position in the platform header's `hosted` section**, so the array follows the order the section is written in:

```text
hosted { "roc_stdout_line": Stdout.line!, "roc_stderr_line": Stderr.line! }
```

gives `Stdout.line!` index 0 and `Stderr.line!` index 1, whatever modules they are declared in. `roc glue` emits the same numbering, so generated glue and a hand-written array agree. A declaration in the platform module itself is named without a module, since a platform cannot import itself: `hosted { "roc_helper": helper! }`.

Wrong order is silent (wrong function called), not loud—be deliberate, especially when reordering the `hosted` section.

A platform without a `hosted` section has no bound declarations, and post-check lowering orders whatever remains by the procedure's deterministic order key.

### URL-resolved packages

`Coordinator.discoverAppFromPath` does not download URL-specified packages—it only supports relative paths. For URL support:

1. Call `compile.app_header.parseAppHeader(io, gpa, arena, path)` to get the raw header.
2. Resolve URLs to local paths using your own caching policy.
3. Register packages with `coord.ensurePackage` / `coord.registerInlinePackage` instead of `discoverAppFromPath`.

The Roc CLI follows exactly this pattern—see `buildLirImageWithCoordinator` in `src/cli/main.zig` for a worked example.
