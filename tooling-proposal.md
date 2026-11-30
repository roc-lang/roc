# Roc tooling API proposal

## Summary

`roc tooling` runs a tool written in Roc against a subject program. The compiler exposes structured facts at named points in compilation. The tool chooses which points to observe and turns their data into files, in whatever format it wants. [Original tooling design](https://gist.github.com/lukewilliamboswell/b477d6f6024fc43b9c3d5784a5da20af)

The first release is a batch observer. It replaces compiler-owned dump formats and lets a plugin render diagnostics.

- **Every build exposes two points:** reported diagnostics and a completion summary. Neither needs runtime lowering.
- **Dev-tooling builds add IR views,** starting with final LIR, the low-level intermediate representation that backends consume. A dev-tooling build is any Debug compiler, or any compiler built with `-Ddev-tooling`. That option is today's `-Ddev-diagnostics`, renamed, so these are the same builds that honor the dump variables. No internal IR becomes an API of release binaries.
- **Callbacks run serially, in a deterministic order, and are stateless.** A deterministic plugin writes the same bytes on every run and for every `--jobs` value.
- **Plugins are compiled to native code** for the host and run inside the compiler's process. They are trusted.

The first end-to-end prototype uses one final-LIR view for two in-tree tools: a readable procedure dump and an adapter for the existing automatic reference counting (ARC) model. Success means the model still checks the expected procedures through the plugin, ordinary compiler runs stay within a 2% ReleaseFast overhead margin, and output is byte-identical across job counts.

**Evidence so far.** A spike platform with the registration API, both example plugins and the full LIR statement view type-checks on the current compiler and lowers under both specialization strategies. Misuse is rejected with specific diagnostics, including a statement match that misses a variant. Nothing has been run in-process yet. That is the first implementation step. Appendix C lists what the spike did and did not verify. Its sources are not included with this document.

## Problem

Compiler developers use dumps to see what Roc did, and independent model checkers read those dumps to verify it. Today each dump is a text format owned by the compiler.

- **Formats live in the compiler.** Each exporter is format-writing code inside the compiler, selected by a developer-diagnostic environment variable. Four open PRs add or extend exporters: #13369, #13362, #13403 and #13550.
- **Readers break when formats move.** The Lifted IR exporters show the cost. #13550 moves the format to version 3 to carry data a new semantics model needs, and the existing rows-and-evidence reader in #13404 accepts only version 2.
- **One IR, several formats.** A person reading final LIR and the ARC model want the same facts rendered differently. Each rendering is another exporter.

The project already has a rule for this: where users need machine-readable output from `roc`, offer a Roc plugin, as `roc glue` does. `roc glue` shows the mechanism works. A compiler-owned platform passes typed data to a Roc program, and that program decides how to render it. This proposal applies the same mechanism to compiler observations.

[Lifted IR exporter](https://github.com/roc-lang/roc/pull/13550) · [Rows-and-evidence reader](https://github.com/roc-lang/roc/pull/13404) · [Project rules](https://github.com/roc-lang/roc/blob/f79ae91d2f/AGENTS.md) · [Glue platform contract](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/glue/platform/main.roc) · [Developer diagnostics](https://github.com/roc-lang/roc/blob/f79ae91d2f/design.md#developer-diagnostics)

## Goals and non-goals

**Goals**

- A tool owns its output format. Adding a fact to a view does not change what existing tools write.
- One view of an IR serves several tools.
- Output is reproducible across runs and job counts.
- Ordinary commands pay no measurable cost for the feature.
- Memory held for active observation is bounded by structure, not by a tuned number.

**Non-goals**

- **Interactive tooling.** A language server plugin needs a long-lived session, incremental updates and queries. The original design discussion separates that persistent engine from batch dumps and warns against treating a dump as its foundation. This proposal is the batch side only. The entry point leaves room for the other side, as described under [Command](#command).
- **Source-level views.** Tokens, the parse tree, canonical IR and checked types are listed as future points in Appendix A.
- **Running the subject.** The command inspects compilation. It does not run the app's entry point or generate its final machine code.
- **Cross-target inspection.** The subject target is the host.
- **Sandboxing.** An effect allowlist and in-process execution are not a sandbox. Tools are local paths the developer chose to run.

## Decisions

| Area | Decision | Reason |
| --- | --- | --- |
| Who gets IR views | Dev-tooling builds only | Every current IR consumer is a compiler developer. An internal IR does not become a release API. |
| Build flag | Rename `-Ddev-diagnostics` to `-Ddev-tooling`. One flag gates the dump variables and the IR collectors. | The views replace dumps gated by that flag, and the name now covers both. Every Debug compiler has it. A second flag would double a matrix no CI lane tests today. |
| Statement view | A closed tag union mirroring the 31 LIR statements. Builtin operations are one variant carrying an opaque, named operation. | A model can match exhaustively, and a stale in-tree tool fails to compile. There are 534 builtin operations, so a tag per operation would break tools on every builtin edit. |
| Compatibility | No API version. The platform ships inside the compiler. A cached plugin image is reused only on exact identity, as `roc glue` does. | Tools are compiled from source by the compiler that runs them. IR views mirror internal IR and carry no promise across compiler versions. |
| Delivery | Serial, in a deterministic order, with stateless callbacks | Reproducible output and a small native boundary. Every known consumer can be written statelessly. |
| Memory | No byte budget. Views are projected one at a time and released after dispatch. | Per-procedure captures are bounded by the executor's claim window, which is below what the compiler already retains. A byte limit would be an arbitrary number. |
| Output | Synchronous writes to staged files, renamed on success | Errors are returned to the call that caused them. Readers never see partial or stale files. |
| Checkpoints | `Lir.checkpoint(boundary)` with ten named boundaries | A tool pays only for the boundaries it asks for. The ten are the ones the #13369 exporter emits. |
| Pass pairs | One pair per admitted execution of a pass on a procedure. The tool decides whether it changed anything. | The compiler's change flag is cumulative across the phases fused into one rewrite, so it cannot attribute a change to one phase. |
| Command | `roc tooling [OPTIONS] <TOOL> [ROC_FILE] [-- <TOOL_ARGS>...]` on `platform tooling` | Mirrors `roc glue`. `configure` returns an opaque `Plan`, so an interactive mode can add another plan constructor later. |
| Existing dumps | A dump variable is deleted by the PR that completes its replacement, as defined under [Retiring the dumps](#retiring-the-dumps) | Gives the dual-maintenance period a defined end. |

## Proposal

### Command

```sh
roc tooling src/tooling/src/LirDump.roc app.roc
roc tooling ./my_tool.roc app.roc --output-dir ./reports -- parse_json
```

```
Usage: roc tooling [OPTIONS] <TOOL> [ROC_FILE] [-- <TOOL_ARGS>...]
```

- **`<TOOL>`** is a local path to a Roc app on `platform tooling`. `roc glue` also accepts URLs and installed shorthands. Tooling accepts only local paths, because tools run in-process and are trusted.
- **`[ROC_FILE]`** is the subject and defaults to `main.roc`, as in `roc glue`.
- **`--output-dir`** defaults to `./roc-tooling`. `roc glue` takes its output directory as a required positional because glue output is source the user places deliberately. Tool output is scratch, so a default is more useful.
- **`--opt`, `--specialize`, `--no-cache`** mean what they mean for `roc glue` and `roc build`. `--jobs` sets the worker count.
- **`-- <TOOL_ARGS>`** are passed to the tool through `tool.args()`. A dump tool uses this for a procedure-name filter, which `ROC_LIR_DUMP` takes as its value today.

An invocation has four steps.

1. **Build and load the tool.** Roc checks the tool and compiles it for the host with the native dev backend. This is a separate compile request with its own diagnostics and no observers.
2. **Configure.** Roc calls the tool's pure `configure` function once, validates the requested hooks and output paths, and installs the capture plan. A configuration error ends the invocation before subject discovery.
3. **Inspect the subject.** Roc discovers and checks the subject and lowers it only as far as the selected hooks require. Callbacks fire at the selected points. Normal compile-time evaluation can run during checking.
4. **Finish and publish.** After a normal reported subject outcome, Roc runs the completion callbacks and publishes the output files.

The subject's specialization strategy follows the existing defaults. `--opt=dev` and `--opt=size` use Boxy, and `--opt=speed` uses lambda-set specialization (LSS). An explicit `--specialize=yes` or `--specialize=no` overrides the default at every optimization level.

**Room for interactive tooling.** The platform requires one entry point, `configure : Tooling -> Try(Plan, ConfigError)`. `Plan` is opaque, and `tool.plan` is the constructor for batch observation. A later session mode adds another constructor that returns the same `Plan`, and the driver chooses the lifecycle from the plan it receives. Nothing in the entry point is specific to batch observation.

The command is registered like `glue`: a `tooling` variant in `CliArgs`, an entry in the `commands` table, and golden help tests. No existing command or reserved word uses the name.

[Runtime strategy defaults](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/cli/main.zig#L14097) · [Glue usage and command table](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/cli/cli_args.zig#L1030)

### Build capabilities

| Build | What a tool can observe |
| --- | --- |
| Any `roc`, including stock ReleaseFast | `Tooling.diagnostic` and `Tooling.finished`. No runtime lowering runs. |
| Every Debug compiler, and any compiler built with `-Ddev-tooling` | The same, plus IR views. `Lir.final` comes first, then Lifted IR, LIR checkpoints and pass pairs, range proof rounds, and lambda-set decisions. |

```sh
zig build roc -Doptimize=ReleaseFast -Ddev-tooling
```

**The flag is a rename, not an addition.** `-Ddev-diagnostics` becomes `-Ddev-tooling`, and the generated constant `build_options.dev_diagnostics` becomes `build_options.dev_tooling`. It keeps its meaning: true in every Debug compiler and in any build that passes the option. It now gates two things, the developer-diagnostic environment variables and the IR collectors.

- **What keeps its name.** The module `base.dev_diagnostics` and its `Var` enum stay as they are. They remain the registry of developer-diagnostic environment variables, and the rule that every such variable is read only through that module is unchanged.
- **What the rename touches.** The option is spelled in seven files: `build.zig`, `AGENTS.md`, `design.md`, `design/table-storage-measurements.md`, `src/base/dev_diagnostics.zig`, `src/collections/storage_work.zig` and `src/cli/test/parallel_cli_runner.zig`. The constant is read in the last three. All change in one commit, including the wording of the environment-variable rule in `AGENTS.md` and the Developer Diagnostics section of `design.md`.
- **What does not change.** A release compiler still reads none of the variables and carries none of the collector code.

Collector code is gated on `build_options.dev_tooling` directly, as `storage_work` is gated on the constant today. It does not use `dev_diagnostics.available`, which also requires libc because the dump variables read the environment. Collectors read no environment.

Every build publishes the same `platform tooling` declarations. A tool compiles against any build and gets a typed `RequiresDevTooling` error from `tool.plan` when it requests a point whose collector was compiled out.

No CI lane builds a ReleaseFast compiler with this option today. This proposal adds one that runs the tooling suite, so the optimized collector path is tested.

[Build options](https://github.com/roc-lang/roc/blob/f79ae91d2f/build.zig#L2249) · [Developer diagnostics gate](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/base/dev_diagnostics.zig#L16) · [Gating without libc](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/collections/storage_work.zig#L17)

### Plugin API

Registration has three operations. `tool.file(path)` declares an output file and returns a handle. `point.on(callback)` registers a typed callback at a point. `tool.plan({ files, hooks })` validates the whole request. Inside a callback, `file.write!(bytes)` appends bytes. The rest of the API surface is the views themselves.

```roc
app [configure] { pf: platform tooling }

import pf.Tooling
import pf.Lir

configure = |tool| {
    log = tool.file("build.txt")?
    index = tool.file("lir/procedures.tsv")?
    filter = tool.args().first().ok_or("")

    tool.plan({
        files: [log, index],
        hooks: [
            Tooling.diagnostic.on(|_ctx, report| {
                log.write!("${report.title()}\n".to_utf8())
            }),
            Lir.final.on(|_ctx, program| {
                unit = program.unit_id().to_str()
                log.write!("unit ${unit} has ${program.procedures().len().to_str()} procedures\n".to_utf8())?
                for proc in program.procedures() {
                    name = proc.debug_name().ok_or("")
                    if name.starts_with(filter) {
                        index.write!("${unit}\t${proc.id().to_str()}\t${name}\t${proc.parameters().len().to_str()}\n".to_utf8())?
                    }
                }
                Ok({})
            }),
            Tooling.finished.on(|_ctx, outcome| {
                log.write!("errors ${outcome.error_count().to_str()}\n".to_utf8())
            }),
        ],
    })
}
```

This example type-checks against the spike platform exactly as written, apart from the platform path in the header. The callbacks capture two file handles and a name filter taken from the tool arguments. On a dev-tooling compiler it writes a build log and a tab-separated procedure index under `./roc-tooling`. On a stock compiler, `tool.plan` returns `EventUnavailable` for the `Lir.final` hook.

**Signatures**

```roc
configure : Tooling -> Try(Plan, ConfigError)

Tooling.args : Tooling -> List(Str)
Tooling.file : Tooling, Str -> Try(File, ConfigError)
Tooling.plan : Tooling, { files : List(File), hooks : List(Hook) } -> Try(Plan, ConfigError)
Tooling.diagnostic : Point(Diagnostic)
Tooling.finished : Point(Outcome)

Lir.final : Point(Lir.Program)
Lir.checkpoint : LirBoundary -> Point(Lir.Checkpoint)
Lir.pass : LirPass -> Point(Lir.PassPair)

Point.on : Point(a), (Context, a => Try({}, CallbackError)) -> Hook
File.write! : File, List(U8) => Try({}, CallbackError)
```

**Points are typed.** A `Point(a)` fixes its payload type, so the host never casts a callback based on a string or exposes a public union of all events. `Lir.checkpoint` and `Lir.pass` take a selector the compiler reads before the subject runs. Every point produces the same opaque `Hook`, so one plan can list unrelated hooks and several callbacks for one point. An observation is captured once and passed to each matching callback.

**Files are handles.** A `File` is an opaque validated path. Because `configure` is pure, creating a handle cannot register it, so the plan lists its files explicitly. Callbacks capture the handles they write to. Writing through a handle the plan did not list returns `OutputNotDeclared`.

**The type system enforces the phases.** A `configure` that performs an effect is rejected, because the platform requires a pure function. A callback that uses its payload at the wrong type is rejected at the `.on` call. Both were confirmed in the spike.

**Type names for annotations.** The platform exposes four modules: `Tooling`, `Lir`, `LirPass` and `LirBoundary`. A tool names the registration types through `Tooling`, as `Tooling.File`, `Tooling.Plan`, `Tooling.Hook`, `Tooling.Context`, `Tooling.Diagnostic`, `Tooling.Outcome`, `Tooling.CallbackError` and `Tooling.ConfigError`, and names every view type through `Lir`. The signatures above use the short names. A helper is annotated like this:

```roc
write_line! : Tooling.File, Str => Try({}, Tooling.CallbackError)
write_line! = |file, line| file.write!("${line}\n".to_utf8())
```

One callback value can be registered at several points, and a hook list is an ordinary list built with `map`, `append` and `concat`.

**Errors**

| Type | Tags |
| --- | --- |
| `ConfigError` | `InvalidOutputPath(Str)` from `tool.file`. `DuplicateOutputPath(Str)`, `OutputPathConflict({ file : Str, child : Str })` and `EventUnavailable({ point : PointId, reason : AvailabilityReason })` from `tool.plan`. |
| `AvailabilityReason` | `RequiresDevTooling`, `UnsupportedPipeline`, `UnsupportedTarget`. Build availability is checked first when several apply. |
| `CallbackError` | `OutputNotDeclared(Str)` and `OutputWriteFailed({ path : Str, message : Str })`. |

`tool.plan` checks files in declaration order, then hooks in registration order, and returns the first failure. Point IDs in errors and completion records are opaque and displayable. Because `configure` is pure and `tool.plan` returns a `Try`, a tool can react to `EventUnavailable` by planning again with fewer hooks. A tool that meets something it cannot handle, such as a statement kind its format has no encoding for, stops the run with `crash`, which the driver reports as a tooling failure.

**Availability at run time.** Some points depend on the pipeline the subject uses. An LSS-only point requested under Boxy gets `UnsupportedPipeline` at configuration. A supported point whose stage the optimization policy turns off is reported as `StageDisabled` in the completion outcome. Range proving, for example, runs only under `--opt=speed` or `--opt=size`. A module with no runtime roots still supplies diagnostics and reports `NoRuntimeRoots` for requested runtime observations.

**`Context`** gives every callback the run identity, the subject, the stage, the actual pipeline, and the unit ordinal. The unit ordinal is the position of the observed lowering among the lowerings this run observes, starting at zero.

**`Diagnostic`** exposes the existing report's severity, title and structured content, so a tool can render diagnostics independently of the terminal renderer. File location and spans are optional. A report about a whole file can have a file and no span. Stage provenance is present only where the producer supplies it. [Compiler report representation](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/reporting/report.zig#L229)

**`Outcome`** carries the subject status, diagnostic counts, and the reasons requested stages skipped work. A stage that ran and produced zero observations is distinct from a skip. Skips are summarized as counts by point and recorded reason, with a bounded sample of scope identifiers. The driver reports a skip only where the handling path recorded its reason, using existing producer outcomes such as `SourceErrors`, `NoRuntimeRoots`, `StageDisabled` and named reuse. `Outcome` describes the subject before staging and publication finish, so it cannot report a publication failure.

**Compatibility.** There is no API version. The platform's sources are embedded in the compiler, and a tool is compiled from source by the compiler that runs it. `Diagnostic`, `Outcome` and `Context` are opaque types with accessors, so facts can be added without breaking tools. IR views mirror internal IR and carry no promise across compiler versions. The tools that use them live in the compiler repository and change in the same PR as the IR.

### Delivery contract

**Callbacks run serially on the driver thread.** Compiler workers only capture data and hand it to the driver. The driver invokes the plugin at safe points, outside compiler locks and outside any guarded evaluation stack. No plugin code runs on a worker.

**Delivery order is deterministic.** For one compiler build, subject and set of flags, the sequence of callbacks is the same on every run and for every `--jobs` value.

1. Diagnostics come first, after the frontend has drained. The driver orders reports by package name, module name, and then the order that module recorded them. It cannot use the coordinator's own iteration order, which walks a hash map of packages.
2. Lowering observations follow in pipeline order. Whole-program observations such as a checkpoint or `Lir.final` sit at fixed pipeline positions. Per-procedure observations within a pass segment are delivered in the segment's item order, which is procedure-ID order. The ordered executor already commits items in that order for every worker count and chunking, and the serial loop visits them in the same order.
3. `Tooling.finished` comes last.

Handlers registered for the same observation run in plan order. A new point is exposed only once its producer defines where its observations fall in this order.

**Callbacks are stateless.** A callback receives its observation, a `Context`, and the immutable values its closure captured in `configure`. Nothing one callback computes is visible to the next. This keeps the native boundary small: the plan is one immutable value the host retains once, and no evolving plugin value crosses between dispatch entries. The cost is that a tool cannot aggregate across observations. Totals come from the compiler through `Outcome`, or from the reader. Every consumer in Appendix E can be written this way.

**Each observation is self-contained.** Where two facts must be read together, such as the two sides of a pass pair or a complete proof round, the compiler delivers them as one observation.

[Report iteration](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/compile/coordinator.zig#L3480) · [Ordered executor contract](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/base/post_check_task_executor.zig#L321)

### Output files

**Paths.** A path is one or more components separated by `/`. Each component uses lowercase ASCII letters, digits, `_`, `-` and interior dots. Absolute paths, empty components, `.`, `..`, backslashes, and leading or trailing dots are invalid. Windows device names such as `con`, `nul` and `com1` are rejected on every host, compared against the part of each component before its first dot, so validation does not depend on the host. Lowercase-only paths cannot collide on a case-insensitive filesystem. `diagnostics.txt` and `lir/passes.txt` are valid. [Portable basename validation](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/unbundle/unbundle.zig#L364)

**Writes.** `file.write!(bytes)` appends exactly the bytes given. The tool supplies any encoding, newline or framing. The write goes through a fixed-size buffer to a staging file, synchronously on the driver thread. Bytes appear in call order. A write error is returned to the call that hit it.

**Publication.** Each declared file is staged in an exclusively created sibling of its destination. After the completion callbacks, the driver flushes and closes the staging files and renames each over its destination. A declared file that received no bytes is published empty, so a reader never sees a stale file from an earlier run. If a rename fails, the command reports exactly which files were already published. If tooling fails before publication, the staging files are deleted and the previous destination contents stay in place.

The output directory is created if missing. It is otherwise treated like any path given to the CLI, which is how `roc glue` treats its output directory. A separate writer thread, a lock against concurrent runs, and symlink rejection are not part of this proposal. Appendix G gives the condition that would justify each. [Glue output writing](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/glue/glue.zig#L364)

### Failures

| Situation | Behavior |
| --- | --- |
| `configure` returns an error | The command ends before subject discovery. Nothing is written. |
| The subject has source errors | Diagnostics and completion are still delivered, and files are published. The exit status reports the subject failure. |
| A callback returns an error, the plugin crashes, or a plugin `expect` fails | Delivery stops and staged output is discarded. The command reports a tooling failure, along with the subject outcome if known. |
| A write fails | The failing call returns `OutputWriteFailed`. The failure is terminal even if the callback handles the error: later writes return the same error and the command reports it. |
| An allocation for capture or projection fails | Reported as out of memory, as any compiler allocation failure is. |
| A rename fails during publication | A tooling failure that names the files already published. |

Tooling failures stay in the tooling driver. They are not added as error variants to compiler-stage return types.

### Scope

Every lowering in the compiler ends in the same finishing pipeline, so one collector serves all of them. What differs is which thread runs the lowering and whether its results reach the driver in a defined order. The first release observes the lowering the tooling driver starts itself. The rest are added in step 5 of the sequence.

| Lowering | Where it runs today | Delivery | Step |
| --- | --- | --- | --- |
| Runtime whole-program lowering of the subject's entry roots, under Boxy or LSS | Driver thread | Pipeline order | 2 |
| The shared test program that `roc test` lowers, selected with `--roots=test` | Driver thread | Pipeline order | 5 |
| LSS compile-time evaluation stages | Serially, in level order | Level order, then pipeline order within a stage | 5 |
| Boxy compile-time programs. Boxy library, test and function units. | Executor lanes, handed to their owner in completion order | Needs owned capture records and an owner-side reorder buffer keyed by a stable producer index | 5 |
| Restored or embedded units, and warm-cache compile-time results | Nothing is lowered | Reported as skips with the recorded reuse reason | 5 |

**Until step 5, a tool does not see every lowering a normal build performs.** A dev Boxy `roc build` lowers per-module units and files them in the cache, and a cached dev run on Linux x86_64 composes its image from those units. Compile-time evaluation lowers its own programs. The existing dumps see all of these, and the ARC model identifies test and compile-time roots in `ROC_LIR_DUMP` output today.

**Adapters are compiled by the compiler under test.** A model adapter is a Roc program that passes through checking, lowering, ARC insertion and the dev backend before it exports anything. A bug in those stages can crash the adapter. In the worst case it corrupts the fixture the adapter writes for the model that checks those same stages. The Zig exporters have no such dependency. The tool always compiles with the dev backend, independently of the subject's settings, which limits the exposure and does not remove it. The parity checks in Appendix E include one deliberately invalid fixture per adapter, to confirm each model still detects errors when fed through a tool.

**Native execution limits the hosts.** The tool runs on x86-64 and little-endian AArch64 hosts with a supported guarded evaluation stack. Other hosts get a named setup error.

[Finishing pipeline](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/checked_pipeline.zig#L2291) · [Unit-image runs](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/cli/main.zig#L6740) · [Boxy unit tasks](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/cli/main.zig#L11111) · [Compile-time program lowering](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/eval/compile_time_finalization.zig#L3456) · [LSS staged evaluation](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/eval/compile_time_finalization.zig#L3924)

### Where things live

| Thing | Location |
| --- | --- |
| Platform sources | `src/tooling/platform/*.roc`, embedded like the glue platform through a `tooling_files` list in `src/build/modules.zig` |
| Platform registration | A `tooling` member of `CompilerOwnedPlatform`, header identifier `platform tooling`, identity `roc:compiler/platform/tooling` |
| In-tree tools | `src/tooling/src/*.roc`. The first two are `LirDump.roc` and `ArcFixture.roc`. |
| Tests | A `run-check-tooling` build step that runs the built `roc` on fixtures and checks each tool's output, following `run-check-glue-abi`. A `tooling` suite in the parallel CLI runner. Both are added to `minici`. |

In-tree tools are invoked by path, as the built-in glue specs are. There is no built-in shorthand.

[Compiler-owned platforms](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/compile/compiler_platforms.zig) · [Glue ABI check step](https://github.com/roc-lang/roc/blob/f79ae91d2f/build.zig#L2145)

## Alternatives considered

**Versioned dumps, with CI running each exporter into its reader.** This is the cheapest response to the version 2 and version 3 mismatch, and it would have caught it. It does not change where formats live. Every new consumer need is still a format change inside the compiler, and two consumers of one IR still need two exporters. This proposal keeps the CI half of the idea: every in-tree tool is run against fixtures in `minici`.

**A pure function returning files, as `roc glue` does.** `make_glue : List(Types) -> Try(List(File), Str)` needs no effects, callbacks or staging. It would suit diagnostics and a final-LIR view of a small program. It requires the compiler to hold every observation, and the plugin to hold every output byte, until one call returns. Pass-pair and proof-round traces grow with the number of procedures and rounds. Streaming callbacks keep tooling's live memory to one projected observation plus the captures in the executor's window.

**A shared projection layer in Zig, with Zig exporters on top.** This removes duplicated traversal code and keeps exporters independent of the compiler's Roc pipeline. Formats stay in the compiler, which is what the plugin rule exists to avoid.

**Stateful callbacks.** A fold of the form `state, observation => state` is possible on the serial driver thread without locks, and would let a tool write totals. Rejected: it adds an evolving plugin-owned value to the native boundary, and no consumer in Appendix E needs it.

**Unordered delivery.** Leaving callback order unspecified gives the compiler more freedom for producers that run on worker lanes. Every consumer would then need to sort or join records, and output would differ between runs. Rejected: the ordered executor already provides a deterministic commit order, and lane producers get a reorder buffer in step 5.

**A second build flag beside `-Ddev-diagnostics`.** Rejected. It would double the build variants, and the views replace dumps that the existing flag already gates.

**Keeping the name `-Ddev-diagnostics`.** It would avoid touching seven files. Rejected: the flag would gate typed IR views as well as diagnostic variables, and `-Ddev-tooling` says what a developer gets from it.

**A capture byte budget.** A configurable limit would turn a large but legitimate request into a failure and needs a default nobody can justify. Rejected in favor of the structural bounds in Appendix D.

**Opaque statements with accessors.** They would let LIR grow without breaking tools. Rejected for IR views: a model must prove it handled every statement kind, and an exhaustive `match` over a closed union gives that proof at compile time.

**Running the plugin in the interpreter.** The interpreter already binds hosted calls. Native code is chosen for adapters that traverse large IR bodies, and `roc glue --opt=dev` already runs a compiler-owned-platform app natively. Appendix F measures the difference in a prototype harness.

## Success criteria and sequence

**Success criteria for the prototype**

- The ARC model checks the expected procedures when fed through `ArcFixture.roc`, on the driver-started runtime lowering.
- `LirDump.roc` and `ArcFixture.roc` use the same `Lir.final` view.
- Output is byte-identical across runs and across one and many jobs.
- Ordinary commands stay within the 2% inactive margin defined in Appendix F, measured on ReleaseFast.
- During a pass-pair trace, tooling-owned capture bytes stay below the bytes of rewritten procedures the compiler itself retains for the same segment.

**Sequence**

1. **Prove the native boundary.** Compile the tooling platform fixture for the host with dev codegen and run it in-process. Return two hooks with a captured string, a captured file handle and a committed-layout manifest. Dispatch both after configuration returns, then release the owned plan. Exercise native file effects, typed load and output errors, exact binary output including NUL and non-UTF-8 bytes, ordered chunks across writes, repeat dispatch to two captured handlers with shared and sliced byte lists, and crash teardown with leak accounting. The spike platform is the starting fixture.
2. **Ship the first observations.** Rename `-Ddev-diagnostics` to `-Ddev-tooling`. Add diagnostics and completion to every build, and `Lir.final` to dev-tooling builds. Land `LirDump.roc` and `ArcFixture.roc`, the `run-check-tooling` step, the CLI suite, and the ReleaseFast `-Ddev-tooling` CI lane. Check the ARC model against the adapter. Test path validation, reserved names with extensions, a declared empty output, preservation on abort, the exact published subset after an injected late rename failure, and byte-identical output across job counts.
3. **Add deep observation.** Add `Lir.checkpoint` and `Lir.pass` together, with an in-tree tool that reproduces the #13369 stream for the #13397 checker. Then add the Lifted boundaries, proof rounds and lambda-set decisions, each with its tool. Validate after-lift coverage when SpecConstr is skipped. Test prepared-layout rows, a fresh join in a procedure rewrite, and the second phase of a fused segment.
4. **Verify cost.** Run the ReleaseFast comparisons in Appendix F. Keep codegen, payload projection, callback execution and output metrics separate, so any optimization is tied to an observed bottleneck.
5. **Cover the remaining lowerings.** Add `--roots=test`, then LSS compile-time stages, then the lane producers with their reorder buffer. Each addition comes with a test that compares the tool's observed units against the units the existing dump prints for the same command.

### Retiring the dumps

A dump variable is deleted by the PR that lands the last of three things:

1. an in-tree tool that replaces it, under `src/tooling/src/`
2. that tool's parity checks passing in `minici`
3. coverage of every lowering its consumers read

| Dump | Replacement | Retires after |
| --- | --- | --- |
| `ROC_LIR_DUMP` | `LirDump.roc` for people and `ArcFixture.roc` for the model. Both use `Lir.final`. The pre-pass program the dump prints for every Boxy lowering is `Lir.checkpoint(LirBoundary.lowered)`. | Step 5, because the ARC model reads test and compile-time roots. |
| Exporters in #13369, #13362, #13403 and #13550 | The points and tools added in step 3 | These are not merged. Each can land as a point and a tool once step 3 provides its point. If one merges first as a variable, the same rule retires it. |

Certifiers and controls that change what the compiler exercises, such as `ROC_VERIFY_ARC`, are not dumps and stay compiler-owned.

---

## Appendix A: Observation points by compiler stage

These are proposed points. Each uses `.on(callback)`.

- **Stock** means available in every build in the first release.
- **Gated** means a planned point that requires a dev-tooling build and a pipeline that runs its producer.
- **Future** marks a candidate whose payload or availability still needs a consumer.

### Shared frontend and compile-time evaluation

| Compiler stage | Boxy | LSS | Point and payload |
| --- | --- | --- | --- |
| Discover modules and resolve inputs | Shared | Shared | **Future** `Compile.inputs` for resolved modules, package identities, and compiler-recorded input observations when produced. |
| Tokenize | Shared | Shared | **Future** `Syntax.tokens` for tokens, trivia where retained, and source ranges. |
| Parse AST | Shared | Shared | **Future** `Syntax.parsed` for a source-backed parse view, including recovery information. |
| Canonicalize to CIR | Shared | Shared | **Future** `CIR.canonicalized` for definitions, resolved names, and source occurrences at the canonicalization boundary. |
| Check types and dispatch evidence | Shared | Shared | **Future** `Check.completed` for checked types and decisions in module scope. **Stock** `Tooling.diagnostic` carries reported problems from this and other phases. |
| Publish checked modules | Shared | Shared | **Future** `Checked.module` for the immutable published module view and its provenance, including reuse where the artifact supplies it. |
| Select compile-time roots and finalize values | Boxy evaluation programs and value-form roots | Dependency-ordered Solved evaluation plus value-form roots and Boxy literal validation where applicable | **Future** `Comptime.root` for the requested root, materialization path, and outcome. Compile-time lowering uses the common LIR points from step 5, with the unit's `Context` naming the compile-time producer. |

`Context` records the actual producer and strategy for each observation, even when it differs from the subject's runtime strategy. [Single-module frontend](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/compile/compile_module.zig#L1) · [Compile-time observers and strategies](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/eval/compile_time_finalization.zig#L39)

### Strategy-specific lowering

| Compiler stage | Boxy | LSS | Point and payload |
| --- | --- | --- | --- |
| Monotype instantiation and lowering | Skips | Produces Monotype IR | **Future** `Monotype.lowered` for a prepared program, its root requests and instantiation identities. |
| Lift closures into Monotype Lifted IR | Skips | Produces Lifted IR | **Gated** `Lifted.lowered` for types, function and body tables, literals and roots, even if SpecConstr is skipped. |
| SpecConstr | Skips | Runs under `--opt=size` and `--opt=speed` | **Gated** `Lifted.spec_constr` for a paired input and output from one transform invocation. |
| Own closure captures and begin Lambda Solved | Skips | Normalizes the Lifted input before solving | **Gated** `LambdaSets.input` for the exact post-capture input used by subsequent observations. |
| Solve lambda sets | Skips | Produces Lambda Solved IR | **Future** `LambdaSets.solved` for solved alternatives and instance identities. The actual lowering choices appear at `LambdaSets.value_call`. |
| Build the solved inline plan | Skips | Records inlining decisions per function and instance | **Future** `Lir.inline_plan` for the selected plan and producer-recorded decision data. |
| Generate initial statement LIR | Lowers checked bodies by reachable worker, choosing layouts and constructing descriptors, type tables, and dictionaries as it goes | Lowers Solved directly, committing layout and callable decisions as it goes | **Gated** `Lir.checkpoint(LirBoundary.lowered)` on either path. **Gated** `LambdaSets.value_call` records each actual LSS call-variant selection. **Future** `Boxy.worker` exposes an individual worker's checked identity and committed descriptors or dictionary bindings. |

[Strategy split and stored IRs](https://github.com/roc-lang/roc/blob/f79ae91d2f/design.md#roc-post-check-compiler-design) · [Boxy lowering](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/postcheck/boxy/lower.zig#L4951) · [LSS preparation](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/checked_pipeline.zig#L1952) · [LSS direct lowering](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/checked_pipeline.zig#L2166) · [OwnCaptures](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/postcheck/lambda_solved/solve.zig#L343)

### Shared LIR pipeline

| Compiler stage | Boxy | LSS | Point and payload |
| --- | --- | --- | --- |
| Procedure-local passes | Policy-dependent | Policy-dependent | **Gated** `Lir.pass(pass)` delivers a pre/post pair for each admitted execution of one of the eight phases. **Gated** `Lir.checkpoint(boundary)` supplies each pair's base program. |
| Range proof rounds within the range pass | `--opt=size` and `--opt=speed` | `--opt=size` and `--opt=speed` | **Gated** `Range.round` carries the matching input graph, outcome and ordered rewrites. Each procedure pass pair still describes the whole pass. |
| Whole-program pre-ARC transforms | Policy-dependent | Policy-dependent | **Gated** `Lir.checkpoint(boundary)` after return slots, string append, and tag reachability. **Future** boundaries after pre-ARC reachability and erased-call reuse ownership. |
| Insert ARC | Shared | Shared | **Future** `Arc.inserted` for the exact ARC inputs and inserted operations at certification time, including the ARC root set and the born-unique parameter seeds. **Gated** `Lir.final` exposes the explicit operations that remain in final LIR and its recorded ownership metadata. |
| Finish LIR | Policy-dependent | Policy-dependent | Frame callables, tail drive, reachability, immortal-local elision and compile-time value guards run as applicable. **Future** boundaries expose each. **Gated** `Lir.final` observes the completed unit after all of them. |
| Complete the subject request | Shared | Shared | **Stock** `Tooling.finished` provides the outcome and scoped skips. |

[LIR finishing pipeline](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/checked_pipeline.zig#L2291) · [Procedure phase dispatch](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/proc_passes.zig#L240)

## Appendix B: The LIR views

### What `Lir.final` carries

One observation is one completed lowering unit, at the point where `ROC_LIR_DUMP` prints today: after ARC insertion, tail drive, immortal-local elision and compile-time value guards. It carries:

- the unit's target and pipeline context
- every procedure, with an explicit distinction between a body and a bodyless declaration
- the recorded roots, each with its order, kind, ABI and exposure
- layouts, with whether each contains refcounted data
- static data and literal bytes
- every statement of every body, as recorded

**It exposes only what final LIR records.** Two facts the ARC model would like exist only while ARC insertion runs: the ARC root set, which adds procedures named by frozen-data relocations to the recorded roots, and the born-unique parameter seeds of an ownership variant. Final LIR does not record them, and a view must not reconstruct them. They belong to the future `Arc.inserted` point, at the boundary that produces them.

**It supplies facts the dump omits.** The per-statement RC-effect row of a builtin call, whether a layout is refcounted, literal string, float and byte contents, and real graph sharing are all recorded in final LIR and are in the view. The ARC model currently approximates each of them.

**Representation.** The compiler materializes compact, Roc-owned tables once per observation and passes them across the native ABI. IDs are opaque. Pure accessors traverse the tables in native Roc, with no host call per node. Statement membership in a body is computed at capture by walking from the body's entry and its join bodies, because the compiler's own per-body chunk lists are released before final LIR. Bodies share tails, so they are graphs, not trees. A tool that prints a body keeps its own visited set, as the compiler's printer does.

[Dump site](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/checked_pipeline.zig#L2504) · [LIR printer](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/debug_print.zig#L22) · [ARC root set](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/checked_pipeline.zig#L2402)

### Statements

`Lir.Statement` is a closed tag union with one variant per LIR statement, in the same order as `CFStmt`. Every payload is a flat record of opaque IDs and small values. Every successor is a `StatementId`, so there are no recursive trees.

```roc
Statement := [
    InitUninitialized({ target : LocalId, next : StatementId }),
    Ref({ target : LocalId, read : Read, take : Bool, releases_recursion_box : Bool,
        payload_boxable : Bool, shell_absent_fields : List(U32), next : StatementId }),
    Literal({ target : LocalId, value : Literal, next : StatementId }),
    Call({ target : LocalId, callee : ProcedureId, args : List(LocalId), cold : Bool,
        replaces_frame : Bool, drive : PendingDrive,
        tail_site : [NotTailSite, LastTailSite, TailSite(StatementId)], next : StatementId }),
    CallErased({ target : LocalId, closure : LocalId, args : List(LocalId), reuse_closure : Bool,
        reuse_source : OptLocal, result_reuse : Bool, deferred : Bool, drive : PendingDrive, next : StatementId }),
    PackErasedFn({ target : LocalId, proc : ProcedureId, capture : OptLocal,
        capture_layout : [NoLayout, Layout(LayoutId)], on_drop : OnDrop, on_copy : OnDrop,
        reuse : OptLocal, reuse_unique : Bool, frame : Bool, next : StatementId }),
    LowLevel({ target : LocalId, op : LowLevelOp, args : List(LocalId), rc_effect : RcEffect,
        unique_args : U64, dyn_elem_desc : Bool, simd_concat_count : [NoCount, Count(U8)],
        next : StatementId }),
    List({ target : LocalId, elems : List(LocalId), next : StatementId }),
    Struct({ target : LocalId, fields : List(LocalId), next : StatementId }),
    Tag({ target : LocalId, variant : U32, discriminant : U32, payload : OptLocal, next : StatementId }),
    StoreStruct({ dest : LocalId, layout : LayoutId, fields : List(LocalId), next : StatementId }),
    StoreTag({ dest : LocalId, layout : LayoutId, variant : U32, discriminant : U32, payload : OptLocal, next : StatementId }),
    SetLocal({ target : LocalId, value : LocalId, mode : SetMode, next : StatementId }),
    Debug({ message : LocalId, next : StatementId }),
    Expect({ condition : LocalId, next : StatementId }),
    ExpectErr({ message : LocalId }),
    Dyn({ target : OptLocal, op : DynOp, next : StatementId }),
    RuntimeError,
    ComptimeExhaustivenessFailed,
    Incref({ value : LocalId, rc : RcHelper, count : U32, atomicity : Atomicity, next : StatementId }),
    Decref({ value : LocalId, rc : RcHelper, atomicity : Atomicity, next : StatementId }),
    DecrefIfInitialized({ cond : LocalId, mask : U64, value : LocalId, rc : RcHelper,
        atomicity : Atomicity, next : StatementId }),
    Free({ value : LocalId, rc : RcHelper, atomicity : Atomicity, next : StatementId }),
    Switch({ cond : LocalId, cases : List(SwitchCase), default : StatementId, default_cold : Bool,
        continuation : [NoContinuation, Continuation(StatementId)] }),
    SwitchInitializedPayload({ cond : LocalId, mask : U64, payload : LocalId, uninitialized_cold : Bool,
        initialized : StatementId, uninitialized : StatementId }),
    StrMatch({ source : LocalId, prefix : BytesId, steps : List(StrStep), end : StrEnd,
        on_match : StatementId, on_miss : StatementId }),
    StrMatchSet({ source : LocalId, arms : List(StrArm), on_miss : StatementId }),
    Join({ id : JoinId, params : List(LocalId), retained : List(LocalId),
        maybe_uninitialized : List({ param : LocalId, condition : LocalId, mask : U64 }),
        body : StatementId, remainder : StatementId }),
    Jump({ target : JoinId }),
    Return({ value : LocalId }),
    Crash({ message : [Static(BytesId), FromLocal(LocalId)], checked_error : Bool }),
]
```

The supporting types follow the same rule. `Read` mirrors the seven `RefOp` kinds. `Literal` mirrors `LiteralValue`, with string and byte contents behind a `BytesId`. `DynOp` is a closed union of the 22 dynamic-value operations. `RcHelper` is an operation and a layout. `RcEffect` is the builtin's recorded effect row.

```roc
ProcedureId :: [ProcedureId(U64, U32)]
LocalId :: [LocalId(U64, U32)]
StatementId :: [StatementId(U64, U32, U32)]
JoinId :: [JoinId(U64, U32)]
LayoutId :: [LayoutId(U64, U32)]
StaticDataId :: [StaticDataId(U64, U32)]
BytesId :: [BytesId(U64, U32)]
ProcedureIdentity :: [ProcedureIdentity(List(U8))]
LowLevelOp :: [LowLevelOp(U16)]

Atomicity := [Atomic, SingleThread]
RcHelperOp := [Incref, Decref, Free, HostDrop, DecrefQueued]
RcHelper := { op : RcHelperOp, layout : LayoutId }
PendingDrive := [NoDrive, HandedUp, Always, UnlessCallerDrives]
SetMode := [ReplaceExisting, InitializeJoinParam]
StrEnd := [Exact, Tail]
OptLocal := [NoLocal, Local(LocalId)]

RcEffect := {
    may_allocate : Bool, may_retain_or_release : Bool,
    runtime_uniqueness_check_args : U64, consume_args : U64,
    result_aliases_consumed_args : U64, retain_args : U64, retain_result : Bool,
    result_borrows_args : U64, result_shares_args : U64, result_unique : Bool,
}

Read := [
    Local(LocalId), Discriminant(LocalId),
    Field({ source : LocalId, index : U32 }),
    TagPayload({ source : LocalId, index : U32, variant : U32, discriminant : U32 }),
    TagPayloadStruct({ source : LocalId, variant : U32, discriminant : U32 }),
    ListReinterpret(LocalId), Nominal(LocalId),
]

Literal := [
    Int64({ value : I64, layout : LayoutId }),
    Int128({ value : I128, layout : LayoutId }),
    F64(F64), F32(F32),
    DecScaled(I128),
    Str(BytesId),
    StaticData({ id : StaticDataId, list_len : [UnknownLength, Length(U64)] }),
    Bytes({ bytes : BytesId, len : U32 }),
    ProcRef(ProcedureId),
]

SwitchCase := { value : U64, body : StatementId }
StrStep := { capture : [Discard, View(LocalId)], delimiter : BytesId }
StrArm := { prefix : BytesId, steps : List(StrStep), end : StrEnd, on_match : StatementId }
OnDrop := [NoDrop, Helper(RcHelper)]

DynIndex := [Immediate(U32), FromLocal(LocalId)]
DynOp := [
    FrameAlloc,
    TableEntry({ table : LocalId, index : U32 }),
    Copy({ src : LocalId, desc : LocalId }),
    FieldAddr({ base : LocalId, desc : LocalId, field : DynIndex }),
    ListItemAddr({ list : LocalId, elem_desc : LocalId, index : LocalId }),
    BoxPayloadAddr({ box : LocalId, desc : LocalId }),
    TagDiscriminant({ base : LocalId, desc : LocalId }),
    TagPayloadAddr({ base : LocalId, desc : LocalId, payload : U32 }),
    Record({ desc : LocalId, fields : List(LocalId) }),
    RecordUpdate({ base : LocalId, base_desc : LocalId, desc : LocalId, plan : LocalId, values : List(LocalId) }),
    Tag({ desc : LocalId, discriminant : DynIndex, payloads : List(LocalId) }),
    List({ elem_desc : LocalId, elems : List(LocalId) }),
    Box({ desc : LocalId, payload : LocalId }),
    SlotAlloc({ desc : LocalId }),
    SlotStore({ slot : LocalId, value : LocalId, desc : LocalId }),
    Eq({ lhs : LocalId, rhs : LocalId, desc : LocalId }),
    Hash({ hasher : LocalId, value : LocalId, desc : LocalId }),
    Inspect({ value : LocalId, desc : LocalId, names : LocalId }),
    CallErased({ closure : LocalId, args : OptLocal, reuse_closure : Bool, reuse_source : OptLocal,
        result_reuse : Bool, deferred : Bool, drive : PendingDrive }),
    Closure({ proc : ProcedureId, capture : LocalId, reuse : OptLocal, reuse_unique : Bool, frame : OptLocal }),
    View({ address : LocalId, owner : OptLocal }),
    Adapt({ src : LocalId, plan : LocalId }),
]

LayoutKind := [Scalar, Box, BoxOfZst, List, ListOfZst, Struct, Closure, ErasedCallable,
    Zst, TagUnion, Ptr, Hole, Dynamic]
Local := { layout : LayoutId, dynamic : [Closed, Dyn({ desc : LocalId, storage : [Frame, Param, View, Result, FrameCallable] })] }
ProcAbi := [Roc, ErasedCallable, ErasedRecord]
Linkage := [Defined, External, Linked, Hosted({ symbol : Str, dispatch_index : U32 })]
RetCondition := { part : [WholeValue, Field(U8)], params : U16 }
Ownership := {
    borrowed_params : U64, ret_borrowed : Bool, ret_lenders : U64, read_only_params : U64,
    ret_unique : Bool, ret_unique_fields : U64, ret_conditions : List(RetCondition),
    outcomes : List({ discriminant : U32, restituted_params : U16 }),
    nonescaping_fn_params : U64, capture_reuse_fn_params : U64,
}
RootKind := [RuntimeEntrypoint, ProvidedExport, PlatformRequiredBinding, HostedExport,
    TestExpect, ReplExpr, DevExpr, CompileTimeConstant, CompileTimeCallable]
Root := { procedure : ProcedureId, order : U32, kind : RootKind,
    abi : [Roc, Platform, Hosted, TestExpect, CompileTime], exposure : [Private, Exported, PlatformRequired] }
StaticData := { layout : LayoutId, initializer : [NoInitializer, Initializer(ProcedureId)] }
```

Every declaration above compiles unchanged on the current compiler. The IDs are opaque. The unions and records are nominal with visible structure, so a tool matches on them and reads their fields. A tool names them as `Lir.Statement`, `Lir.Literal` and so on.

**Builtin operations are one variant.** `LowLevel` carries an opaque `LowLevelOp`, read with `op.name()`. The statement carries its own recorded `rc_effect`, so a tool needs no table keyed by operation. `op.default_rc_effect()` gives the per-operation default for tools that want to compare.

**Fields left out of the first view.** These are recorded in LIR and no current consumer reads them: the expect site, the `expect_err` region, the owner and site of a compile-time exhaustiveness failure, crash extras, the `interchangeable` and `map_output_elem` builtin extras, the frozen capture layout of a packed function, the erased-call argument plan, statement origins and RC reasons, and the procedure's shapes, tail-call metadata, stack probe, emission unit and code key. Each can be added as an accessor without changing the union.

**How tools stay compatible with LIR changes.** A new statement kind is a new variant, and every in-tree tool that matches exhaustively fails to compile until it handles it. The spike's adapter matches all 31 variants with no wildcard. Deleting its `Free` arm produces:

```
This match expression doesn't cover all possible cases.
The value being matched on has type:
        Lir.Statement
Missing patterns:
        Free(_)
```

A tool that does not need exhaustiveness can use a wildcard arm. A new field on an existing statement is a new record field. Tools read fields by name and do not destructure whole records, so an added field does not break them.

[LIR statement set](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/LIR.zig#L1663) · [Builtin operations](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/base/LowLevel.zig#L11) · [Dynamic operations](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/LIR.zig#L1496)

### Accessors

```roc
Lir.Program.unit_id : Lir.Program -> U64
Lir.Program.procedures : Lir.Program -> List(Lir.Procedure)
Lir.Program.procedure : Lir.Program, Lir.ProcedureId -> Lir.Procedure
Lir.Program.roots : Lir.Program -> List(Lir.Root)
Lir.Program.exported : Lir.Program -> List(Lir.ProcedureId)
Lir.Program.pointer_width : Lir.Program -> [Pointer32, Pointer64]
Lir.Program.local : Lir.Program, Lir.LocalId -> Lir.Local
Lir.Program.layout_kind : Lir.Program, Lir.LayoutId -> Lir.LayoutKind
Lir.Program.layout_name : Lir.Program, Lir.LayoutId -> Str
Lir.Program.contains_refcounted : Lir.Program, Lir.LayoutId -> Bool
Lir.Program.static_data : Lir.Program, Lir.StaticDataId -> Lir.StaticData
Lir.Program.bytes : Lir.Program, Lir.BytesId -> List(U8)

Lir.Procedure.id : Lir.Procedure -> Lir.ProcedureId
Lir.Procedure.identity : Lir.Procedure -> Lir.ProcedureIdentity
Lir.Procedure.debug_name : Lir.Procedure -> Try(Str, [Unnamed])
Lir.Procedure.parameters : Lir.Procedure -> List(Lir.LocalId)
Lir.Procedure.hidden_parameters : Lir.Procedure -> { capture : Lir.OptLocal, reuse : Lir.OptLocal, dyn_result : Lir.OptLocal }
Lir.Procedure.result_layout : Lir.Procedure -> Lir.LayoutId
Lir.Procedure.abi : Lir.Procedure -> Lir.ProcAbi
Lir.Procedure.linkage : Lir.Procedure -> Lir.Linkage
Lir.Procedure.is_static_initializer : Lir.Procedure -> Bool
Lir.Procedure.ownership : Lir.Procedure -> Lir.Ownership
Lir.Procedure.body : Lir.Procedure -> Try(Lir.Body, [DeclarationOnly])

Lir.Body.entry : Lir.Body -> Lir.StatementId
Lir.Body.statement : Lir.Body, Lir.StatementId -> Try(Lir.Statement, [StatementOutsideBody])
Lir.Body.frame_locals : Lir.Body -> List(Lir.LocalId)
Lir.Body.join : Lir.Body, Lir.JoinId -> { params : List(Lir.LocalId), body : Lir.StatementId }

Lir.LowLevelOp.name : Lir.LowLevelOp -> Str
Lir.LowLevelOp.default_rc_effect : Lir.LowLevelOp -> Lir.RcEffect

Lir.Checkpoint.boundary : Lir.Checkpoint -> LirBoundary
Lir.Checkpoint.ordinal : Lir.Checkpoint -> U64
Lir.Checkpoint.program : Lir.Checkpoint -> Lir.Program

Lir.PassPair.base_boundary : Lir.PassPair -> LirBoundary
Lir.PassPair.base_ordinal : Lir.PassPair -> U64
Lir.PassPair.procedure : Lir.PassPair -> Lir.ProcedureId
Lir.PassPair.before : Lir.PassPair -> Lir.Body
Lir.PassPair.after : Lir.PassPair -> Lir.Body
Lir.PassPair.layouts : Lir.PassPair -> List(Lir.LayoutId)
Lir.PassPair.local : Lir.PassPair, Lir.LocalId -> Lir.Local
Lir.PassPair.layout_kind : Lir.PassPair, Lir.LayoutId -> Lir.LayoutKind
Lir.PassPair.layout_name : Lir.PassPair, Lir.LayoutId -> Str
Lir.PassPair.contains_refcounted : Lir.PassPair, Lir.LayoutId -> Bool

LirBoundary.all : List(LirBoundary)
LirBoundary.name : LirBoundary -> Str
LirPass.name : LirPass -> Str
```

Every ID type also has `to_str` for display.

`Ownership` carries the procedure's recorded borrow and uniqueness facts: borrowed parameters, a borrowed or unique result, result lenders, read-only parameters, unique result fields, result conditions and outcomes. `Linkage` distinguishes a defined body from an external, linked or hosted declaration. `Root` carries the nine recorded root kinds, including test expects and compile-time roots, so a tool never infers a root from a procedure's name or arity.

[Procedure metadata](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/LIR.zig#L1997) · [Program result](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/program.zig#L498) · [Glue's accessor pattern](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/glue/platform/TypeTable.roc#L11)

### Identity

1. **Run and unit identity** names the lowering an observation came from. `Context` supplies both.
2. **Row IDs** are local to one materialized view. Each ID that indexes a table carries an opaque view token, minted from the invocation and the view ordinal. Statement IDs also carry their body scope. `body.statement(id)` checks both tokens and row membership before indexing, and returns `StatementOutsideBody` on a mismatch. Two bodies or views can each have a row zero with distinct handles.
3. **Producer identities** relate views to each other, and only where the producer supplies the relation. `ProcedureIdentity` is the full 32-byte procedure identity, which is distinct from its symbol. Final LIR can contain different ownership variants of one symbol, and bodyless linked procedures.

Statement IDs never correspond implicitly across views.

[Procedure identity](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/LIR.zig#L56) · [Bodyless linked definitions](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/LIR.zig#L2043)

### Boundaries

`Lir.checkpoint(boundary)` delivers the whole program at one named point in the finishing pipeline. A boundary is the program after the named step and before the next enabled step. A boundary whose step the optimization policy disables is reported as `StageDisabled`.

| `LirBoundary` constant | Program state | `--opt=dev` | `--opt=size`, `--opt=speed` |
| --- | --- | --- | --- |
| `lowered` | Initial LIR, at entry to the finishing pipeline | yes | yes |
| `after_trmc_segment` | After the branch-expectation and TRMC segment | yes | yes |
| `after_tag_fusion` | After tag-case fusion and known-tag jump | yes | yes |
| `after_scalarize_prune` | After scalarization and join-parameter pruning | yes | yes |
| `after_loop_append` | After loop append promotion | yes | yes |
| `after_range` | After range proving | disabled | yes |
| `after_box_reuse` | After box reuse | disabled | yes |
| `after_return_slot` | After return slots | yes | yes |
| `after_str_append` | After string append | yes | yes |
| `after_tag_reachability` | After tag reachability | disabled | yes |

`LirBoundary.all` lists the constants, so a tool that wants every boundary maps over it. These ten are the boundaries the #13369 exporter emits. Eight later boundaries exist in the pipeline and can be added as constants when a consumer needs them: after pre-ARC reachability, after erased-owner resolution, after ARC insertion, after frame callables (Boxy only), after tail drive, after post-ARC reachability, after immortal-local elision, and the final state, which `Lir.final` already delivers.

A `Lir.Checkpoint` has a `boundary`, an `ordinal` that increases through the unit, and a `program` with the same accessors as `Lir.final`.

[Finishing pipeline order](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/checked_pipeline.zig#L2291) · [Lowering policy](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/cli/lowering_policy.zig#L180)

### Passes and pairs

`Lir.pass(pass)` delivers one pair for each admitted execution of a procedure-local phase on a procedure. There are eight phases, run in six segments. Phases in the same segment are fused: they rewrite one copy of the procedure on a worker before it is committed.

| Segment | `LirPass` constants | Runs under | Base boundary |
| --- | --- | --- | --- |
| 1 | `branch_expectation`, then `trmc` | `trmc` always. `branch_expectation` under size and speed. | `lowered` |
| 2 | `tag_fusion` | every level | `after_trmc_segment` |
| 3 | `scalarize`, then `prune_join_params` | every level | `after_tag_fusion` |
| 4 | `loop_append` | every level | `after_scalarize_prune` |
| 5 | `range` | size and speed | `after_loop_append` |
| 6 | `box_reuse` | size and speed | `after_range` |

A phase runs on a procedure only when the procedure's recorded shapes admit it. A Debug compiler also runs excluded phases to assert they change nothing. Those verification runs are not delivered, so a Debug and a release compiler deliver the same pairs.

**What a pair means.** A pair is an admitted execution. It does not mean the phase changed the procedure. The compiler's change flag is cumulative across the phases of a segment, so it cannot attribute a change to one phase. A tool that wants only changed procedures compares the two sides, which is what the #13369 exporter does with rendered text.

**What a pair carries.**

- `procedure`, the procedure's ID, and `before` and `after`, two bodies.
- `base_boundary` and `base_ordinal`, naming the checkpoint the pair must be read against. A pair names its base whether or not the plan subscribed to that checkpoint.
- Answers to the local and layout accessors for everything its two bodies reference. This includes pointer layouts that the TRMC and box-reuse segments append after their base boundary. Apart from those appended layouts, a segment's base is exactly the previous boundary.

**Two things a tool must not assume.**

- For the second phase of a fused segment, `before` is the procedure as the first phase left it. It is not the base checkpoint's version of that procedure.
- `after` uses IDs local to the procedure's rewrite. Fresh joins are relocated when the rewrite is committed, so the IDs in `after` differ from the IDs the next checkpoint uses for the same procedure.

[Phase set and admission](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/proc_passes.zig#L31) · [Fused phase loop](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/proc_passes.zig#L210) · [Layout preparation](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/proc_passes.zig#L355) · [Commit with join relocation](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/LirStore.zig#L450)

### A model plugin

This tool reproduces the shape of the #13369 trace: every boundary, plus the pairs of one pass. It type-checks as written. The encoders are tool-owned. Each returns a lazy `Iter(List(U8))` that yields one bounded frame at a time, so the callback writes each frame before asking for the next.

```roc
app [configure] { pf: platform tooling }

import pf.Lir
import pf.LirBoundary
import pf.LirPass
import TraceFormat

configure = |tool| {
    trace = tool.file("model/box-reuse.txt")?

    write_checkpoint! = |_ctx, checkpoint| {
        for bytes in TraceFormat.checkpoint_chunks(checkpoint) {
            trace.write!(bytes)?
        }
        Ok({})
    }

    checkpoint_hooks = LirBoundary.all.map(|boundary| Lir.checkpoint(boundary).on(write_checkpoint!))

    pass_hook = Lir.pass(LirPass.box_reuse).on(|_ctx, pair| {
        for bytes in TraceFormat.pass_pair_chunks(pair) {
            trace.write!(bytes)?
        }
        Ok({})
    })

    tool.plan({
        files: [trace],
        hooks: checkpoint_hooks.concat([pass_hook]),
    })
}
```

Delivery is ordered, so every hook writes to one stream and the reader sees each checkpoint before the pairs that name it. A tool that needs only the base of one pass subscribes to that boundary alone, for example `Lir.checkpoint(LirBoundary.after_range)` for box reuse.

### Extension rules

- A new producer boundary gets a new point or a new selector constant. A new fact on an existing view gets a new accessor. Both are added under descriptive names, without numeric suffixes.
- Statement kinds are a closed union, for the reasons above. Selectors that grow, such as `LirPass`, `LirBoundary` and `LowLevelOp`, are opaque types with named constants.
- Compiler and ABI compatibility are separate from a tool's output schema. A tool whose source imports a point the installed platform never declared does not compile.

## Appendix C: Platform and native execution

### What the spike verified

A local copy of the platform was built and checked with a Debug compiler at `f79ae91d2f`. Its sources are not included with this document.

- **Type-checking.** Five tools check: the Plugin API example, the model plugin, an adapter that matches all 31 statement variants, a tool with annotated helpers, and a probe that reads layout facts from a pass pair. The two examples in this document are those files' contents.
- **Lowering.** The platform's targets use `output: Archive`, so `roc build` produces a static archive with no host. All five tools build under `--opt=dev` with `--specialize=no` and `--specialize=yes`, with the ARC certifier active. An earlier version of the two examples also built under `--opt=speed`. Each archive exports the six platform roots and leaves `roc_tooling_file_write` undefined, as expected.
- **Rejections.** Each of these is rejected with a specific diagnostic: an effectful `configure`, a `write!` call directly in `configure`, a callback that uses its payload at the wrong type, a statement match with a missing arm, and an attempt to build a `Tooling.File` or `Tooling.Plan` outside the platform.

Not yet verified: running anything in-process, the host-side layout of `Tooling`, `Plan` and boxed closures, and ownership across repeated dispatch. The spike's accessors and validation are stubs: lookups index a list and `tool.plan` accepts everything. Step 1 of the sequence covers the first three, and step 2 replaces the stubs.

### Platform shape

```roc
platform ""
    requires {
        configure : Tooling -> Try(Tooling.Plan, ConfigError)
    }
    exposes [Tooling, Lir, LirPass, LirBoundary]
    packages {}
    provides {
        "roc_tooling_configure": configure_for_host,
        "roc_tooling_dispatch_diagnostic": dispatch_diagnostic_for_host!,
        "roc_tooling_dispatch_finished": dispatch_finished_for_host!,
        "roc_tooling_dispatch_final_lir": dispatch_final_lir_for_host!,
        "roc_tooling_dispatch_checkpoint": dispatch_checkpoint_for_host!,
        "roc_tooling_dispatch_lir_pass": dispatch_lir_pass_for_host!,
    }
    hosted {
        "roc_tooling_file_write": Tooling.File.write!,
    }
```

There is one dispatch root per hook variant. Each takes the plan, a handler index, a context and a typed payload, then unboxes the stored closure and calls it:

```roc
dispatch_final_lir_for_host! : Tooling.Plan, U64, Context, LirView.Program => Try({}, CallbackError)
dispatch_final_lir_for_host! = |plan, index, ctx, program| plan.dispatch_final_lir!(index, ctx, program)
```

The host passes capability facts and the tool arguments in the `Tooling` value, so `configure` stays pure and `tool.plan` can return `EventUnavailable` without a host call.

### How a point is typed

```roc
Callback(a) : Context, a => Try({}, CallbackError)

Point(a) :: [Point(Callback(a) -> Hook)].{
    from_installer : (Callback(a) -> Hook) -> Point(a)
    from_installer = |install| Point(install)

    on : Point(a), Callback(a) -> Hook
    on = |Point(install), callback!| install(callback!)
}

Hook :: [
    OnDiagnostic(Box((Context, Diagnostic => Try({}, CallbackError)))),
    OnFinished(Box((Context, Outcome => Try({}, CallbackError)))),
    OnFinalLir(Box((Context, LirView.Program => Try({}, CallbackError)))),
    OnCheckpoint(LirBoundary, Box((Context, LirView.Checkpoint => Try({}, CallbackError)))),
    OnLirPass(LirPass, Box((Context, LirView.PassPair => Try({}, CallbackError)))),
]
```

Each `Hook` variant fixes its callback type, so the host never infers argument layouts. A point is declared by handing `Point.from_installer` the constructor for its variant, for example `final = Point.from_installer(Hook.final_lir)`. A selector is captured by the installer: `pass = |selected| Point.from_installer(|cb!| Hook.lir_pass(selected, cb!))`.

Four details the spike established:

- **`on` needs its type annotation.** Without it the pattern is inferred as a structural tag union and the method does not resolve on `Point`.
- **`File` and `Plan` are opaque types nested inside `Tooling`.** An opaque type can be constructed only in its own module, so `Tooling.file` and `Tooling.plan` are the only code that builds them. A tool cannot forge a file handle or a plan. Declaring them in their own modules with a constructor function does not work: the constructor is reachable through the `Tooling.File` alias.
- **The other registration types are aliases on `Tooling`.** `Point` and `Hook` keep platform-internal constructor functions, because `Lir` is a separate module that builds points. Roc has no package-private visibility, so two things stay reachable from tool code. `Tooling.Hook.diagnostic(callback)` builds the same hook as `Tooling.diagnostic.on(callback)`. A tool can also call a plan's dispatch methods on a plan it built, which runs its own callbacks. Neither forges anything.
- **Names inside a type's block.** A parameter that shares a name with an associated item of the same type is reported as a duplicate definition. Platform code avoids such names.

Payload types live in a `LirView` module, with aliases such as `Lir.Program` nested in `Lir`. That avoids a dependency cycle from `Point` through `Hook` and back.

### Native image

The tool is compiled for the host with the native dev backend, independently of the subject's target, optimization and specialization settings. The first implementation keeps one in-memory native image per invocation.

`roc glue --opt=dev` is the precedent. It checks a compiler-owned-platform app, chooses checked platform entry roots, lowers them to LIR, materializes frozen static data, emits machine code and an entry wrapper with `HostLirCodeGen`, maps it executable, and resolves function relocations. Its image already outlives result consumption. Tooling adds multiple entry wrappers and a hosted effect. [Glue check and LIR lowering](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/glue/glue.zig#L443-L593) · [Native executable glue image](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/glue/glue.zig#L752-L870)

### Entry points and ownership

- **Entry wrappers.** The roots use the dev emitter's internal `(ret_ptr, args_ptr)` entry wrappers and the committed argument and result layouts. The configure root returns the opaque owning plan. The host reads a plain manifest of file paths and ordered hook descriptors from it, each descriptor holding a point selector and a handler index, and uses the manifest to set observer bits and choose a dispatch root. Zig never decodes closure headers, captures or Roc tag layouts by hand.
- **The manifest is input.** The platform's Roc code validates paths and availability. The host still checks the manifest's paths before creating any file, and reports a mismatch as a tooling failure.
- **Ownership per event.** The host keeps one owning reference to the plan, alongside the live image, static data and owner-thread `RuntimeHostEnv`. For each delivered event the host owns the marshalled context and payload. Each dispatch root gets a separately retained owning argument set and consumes it, while the host keeps its originals for later handlers. After the last handler, the host releases context and event through generated Roc drop roots. It releases the plan once at normal teardown. Retain and drop operations are generated from committed ownership metadata.
- **File effect.** The hosted write thunk consumes its owning `List(U8)` argument exactly once on every normal return, including error returns. It reads sliced lists through the committed boundary and copies the visible bytes into the file's buffer before releasing the input.

[Internal versus natural hosted entrypoints](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/backend/dev/LirCodeGen.zig#L22688-L22755) · [Roc callable invoked twice after root returned](https://github.com/roc-lang/roc/blob/f79ae91d2f/test/provided-callable-host/platform/host.zig#L150-L188) · [Hosted ownership contract](https://github.com/roc-lang/roc/blob/f79ae91d2f/design.md#L33069-L33098) · [Glue opaque release contract](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/glue/platform/HostRcPlan.roc#L14-L20) · [Allocator and reset behavior](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/eval/runtime_host.zig#L250-L309)

### Plugin identity and caching

Checked tool artifacts are cached through the normal compiler path. Machine code stays in memory, because the emitter installs current-process host addresses and resolves static data against the current mapping.

A cached tool is reused only on exact identity, using the scheme glue already has. The stamp gains a `tooling` plugin kind and covers the compiler hash, the tooling platform's source hash, the target, the specialization strategy, the tool's own executable identity, and whether the compiler has the IR collectors. The collector bit goes in the stamp and not in the compiler compatibility identity, because it changes which points a plan can request and does not change what the compiler produces for a subject.

[Glue plugin stamp](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/glue/glue.zig#L659) · [Glue output cache key](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/glue/glue.zig#L1069-L1124) · [Compiler identity options](https://github.com/roc-lang/roc/blob/f79ae91d2f/build.zig#L2359)

### Hosted effects

Native hosted calls go through the dev backend's `setHostedSymbolResolver` and the shared natural C ABI lowering. A `RocOps.hosted_fns` table or the interpreter's `HostedCallHandler` does not bind them. The tooling platform has a fixed allowlist of declared symbols, with signatures verified against the checked boundary.

Every hosted symbol emitted for the chosen roots is checked before an executable image is produced. Otherwise the dev emitter generates a crash for a missing binding, with a message written for compile-time evaluation. An unavailable tooling effect is rejected early, by symbol name.

[Native hosted call resolution](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/backend/dev/LirCodeGen.zig#L14916-L14945) · [Hosted native call test](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/backend/dev/LirCodeGen.zig#L26295-L26327) · [Thread-local runtime host](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/builtins/in_process_host.zig#L56-L105)

### Plugin failures

Each plugin entry runs inside the run's `RocOps` and the existing native crash boundary.

- **Crash or stack overflow.** An ordinary Roc `crash` or a recognized evaluation-stack overflow is reported as a plugin failure. Callbacks stop and unpublished output is discarded.
- **Cleanup after an escape.** The driver unwinds, then sweeps run-owned Roc allocations through the host tracker while the image is still mapped. Roc drop entry points are skipped on that path. Roc values stay inside the run allocator or immutable mapped storage, so no host-owned reference survives the sweep.
- **What the boundary does not catch.** Arbitrary hardware faults, compiler bugs and runaway execution.
- **Out of memory.** The general-purpose `RuntimeHostEnv` panics on native allocation failure. Tooling uses an accounted host adaptation that returns the failure to the driver, which reports it as out of memory.
- **`dbg` and `expect`.** Plugin `dbg` output goes to the tooling diagnostic stream on stderr, through a bounded sink so plugin messages cannot grow retained observations. A failed plugin `expect` marks the entry failed and stops delivery after that entry returns.
- **Compile errors.** Diagnostics from compiling the tool are reported as setup diagnostics.

[Plugin host events](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/eval/runtime_host.zig#L446) · [Native crash boundary](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/eval/crash_boundary.zig#L27-L95) · [Runtime host allocation failure](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/eval/runtime_host.zig#L507-L550)

### Supported hosts

`roc tooling` is registered on every build. Native execution is gated separately on the target instruction set, executable mapping, and the guarded evaluation stack. The native emitter covers x86-64 and little-endian AArch64. The guarded stack and unwind paths cover the supported Linux, macOS and Windows combinations. The unit-image loader working on a BSD does not by itself give a supported guarded stack. An unsupported host returns a named setup error, and mapping or protection errors report their actual cause. Whether a build has the IR collectors is independent of whether its host can run plugins.

[Host ISA check](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/backend/dev/isa.zig#L28-L42) · [Guarded evaluation stack](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/base/eval_stack.zig#L49-L62) · [Supported longjmp implementations](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/sljmp/mod.zig#L10-L20) · [Executable memory errors](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/backend/dev/ExecutableMemory.zig#L197-L249)

## Appendix D: Capture inside the compiler

### Driver flow

The driver uses the coordinator to discover, check and finalize the subject, and collects diagnostics after the frontend has drained. If the plan requests runtime LIR, the driver takes the embedding path's checked artifact, imported and relation views, and selected platform-entry roots, and starts one whole-program runtime lowering. Platformless apps go through the normal default-app preparation first. Subject checking and runtime lowering both receive the resolved strategy. Existing root-specific compile-time paths still control what those roots execute. [Embedding sequence](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/compile/README.md#L39)

### Observation context

The CLI or embedding driver owns a `ToolingSession`. It holds the native image owner, the handler manifest, the output files, and active capture storage.

- **How stages see it.** Every lowering takes a `TargetConfig`, and the `Observers` value is copied to and from it. The session adds one optional reference to `Observers`, holding a capability bitmask and a pointer to session-owned tables. Only a lowering the tooling driver starts carries a non-null reference, so the lowerings the compiler runs on its own are never observed by accident.
- **What it is not.** These are invocation options. They stay out of semantic lowering policy, checked module images and subject cache keys.
- **Inactive cost.** A stage observer tests its bit before building a snapshot, and a Zig compile-time gate on `build_options.dev_tooling` precedes that test. Other builds keep the capability descriptor and error path and exclude the collector, worker capture fields and snapshot projection. The traced or untraced path is chosen at a stage, pass or proof-round boundary. Observer tests stay out of per-node loops.
- **Dispatch.** Callbacks are grouped by event at configuration, so dispatch visits only matching subscriptions.

[Existing lowering observers](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/checked_pipeline.zig#L1475)

### Safe points

The ordered executor invokes its item handoff on the thread that called it, in item order. `SegmentBatch.commitItem` is empty today. The driver adds observation delivery there, independent of IR commit. The serial procedure loop calls the same delivery helper after each item.

Workers transfer owned observation data and keep reading the same frozen store. The executor's rule is that a commit must not change anything an item reads, and delivery changes nothing in the store. The plugin runs only on the owner thread, with compiler locks released and outside any guarded evaluation stack.

[Executor owner contract](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/base/post_check_task_executor.zig#L321) · [Fused pass executor](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/proc_passes.zig#L279) · [Serial procedure loop](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/proc_passes.zig#L444) · [Guarded stack entry](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/base/eval_stack.zig#L75)

### Memory bounds

There is no byte budget. Tooling's retained memory is bounded by how observations are produced.

- **Whole-program views are one at a time.** A checkpoint or `Lir.final` is projected on the owner thread at its pipeline position, dispatched, and released before the pipeline continues. Its size is proportional to the program, which is the cost the tool asked for by selecting the point.
- **Per-procedure captures are bounded by the executor's claim window.** Workers claim items in chunks and may not run more than a window ahead of the oldest uncommitted chunk. The window is four chunks per worker, and a segment is divided into about sixteen chunks per worker. Captures are delivered and released at commit, so the captures alive at once belong to about a quarter of the segment at most.
- **That is below what the compiler already holds.** The compiler retains every rewritten procedure of a segment until the segment finishes, then commits them in order. A pair's `after` side is that retained rewrite. Tooling adds only the `before` copy for procedures inside the window, and one projected pair at a time.
- **It is measurable.** The executor already records the peak number of claimed and uncommitted items when asked. The tooling path asks for it and reports it with the peak capture bytes on the diagnostic stream.

A capture or projection that cannot be allocated is an out-of-memory failure, reported like any other.

[Claim window](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/base/post_check_task_executor.zig#L482) · [Chunk sizing](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/base/post_check_task_executor.zig#L441) · [Peak claimed items](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/base/post_check_task_executor.zig#L312) · [Segment retention and commit loop](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/proc_passes.zig#L486)

### Lane producers

Boxy compile-time programs and Boxy library, test and function units are lowered on executor lanes, and their owners receive results in completion order. Step 5 gives each a deterministic position with two parts:

- Workers capture owned records. No plugin code runs on a lane.
- The owner holds a reorder buffer keyed by a stable producer index: the unit index for the CLI's unit loop, and module, phase and member roots for compile-time programs. It releases records to the driver in index order.

A restored or embedded unit, or a warm-cache compile-time result, lowers nothing. It is reported as a skip with its recorded reuse reason. A reused artifact is not a trace of the producer that built it.

Skips are reported only at the scope and granularity the driver records. `--no-cache` disables normal cache use for the subject. It can change which lowering path runs, and it does not invalidate embedded or built-in products on paths that use them. Tests cover a cold compile, a complete hit and a partial rebuild, each with expected event counts and reported skips.

[Compile-time program builds](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/eval/compile_time_finalization.zig#L3217) · [Library unit submission and receipt](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/cli/main.zig#L10815) · [Embedded and disk unit reuse](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/compile/boxy_unit.zig#L547)

### How much to capture

The design is a compiled capture plan plus native rendering callbacks. The plan tells the compiler which points and data shapes to prepare. A callback decides what to do with a selected observation. Native code helps with rendering and traversal. It cannot make a large projection cheap.

| Approach | Cost | Where it fits |
| --- | --- | --- |
| Eager full snapshot | One transfer gives the plugin arbitrary access. The compiler projects the entire view, even if the callback reads only a count. | `Lir.final` and `Lir.checkpoint`, which a model needs complete. |
| Select and project once | The compiler knows the requested observation and selectors before the stage runs. It transfers one compact payload per selected event. Native Roc accessors traverse it with no host call per row. | The default. `Lir.pass(pass)` and `Lir.checkpoint(boundary)` select before capture. |
| Query a scoped compiler view | Cheap to start and useful for sparse access. Each query crosses the host boundary, checks the handle is live, and returns owned data. Callback latency can pin the source view or delay the next phase. | Not used. One hosted query per statement would be especially expensive for the ARC and range models, which walk the graph. |
| Compiler-executed declarative extraction | The compiler fuses a known selection and projection into its traversal. The request language becomes part of the platform, and arbitrary renderers still need plugin code. | Not used. |

### What happens when a point is selected

1. **Compile the plan.** `configure` declares hooks and the selectors known before compilation. They are validated once and lowered into masks, selectors and dispatch slots. Identical captures are combined, so two callbacks for one observation share the projection. A callback can filter further in Roc once it has the observation.
2. **Project at a stable boundary.** On the owner thread, the compiler reads its live data and projects the selected facts once. It transfers one Roc-owned indexed view and releases it after dispatch.
3. **Copy at a transient boundary.** On a worker, before a selected phase runs, the compiler copies the procedure body that the phase is about to rewrite. After the phase, the rewritten body is the `after` side. Projection and delivery happen on the owner thread at commit.
4. **Release.** A delivered observation is released before the next one is projected.

A projector preserves graph sharing and producer-issued IDs. It reuses shared references and does not expand shared tails into a tree.

### Why callbacks remain after the plan is compiled

`Lir.pass(LirPass.box_reuse)` is already a small declarative request: it selects a producer and a payload type before the subject runs. The compiler lowers that declaration to ordinary data and runs the renderer as native Roc. This gets most of the benefit of precompilation without a second language for arbitrary output.

Neither compile-time evaluation nor native code generation can know what a general callback will read when its choices depend on a future IR value. Pruning before capture therefore requires explicit producer-side selectors, which is why checkpoints and passes take one.

## Appendix E: Existing models and migration

A stateless adapter needs a self-contained record, or an explicit identity, for every external table it reads. The API keeps producer-issued identities and source facts. Each adapter chooses its wire format, escapes strings and binary literals, and splits large records into framed chunks.

### ARC model

Consumers: ARC model #13345 and certifier corrections #13378, reading the existing `ROC_LIR_DUMP`.

**What the model reads today, and where the view supplies it.**

| Dump content | View source |
| --- | --- |
| Procedure ID and debug name | `Procedure.id`, `Procedure.debug_name` |
| `borrowed=`, `ret_borrowed=`, `unique=` | `Procedure.ownership` |
| Typed parameters and result | `Procedure.parameters`, `Program.local`, `Procedure.result_layout`, `Program.layout_name` |
| `<no body>` | `Procedure.body` returning `DeclarationOnly` |
| Statements | `Body.statement`, one variant per statement kind |
| RC helper layouts | The `rc` field of `Incref`, `Decref`, `DecrefIfInitialized` and `Free` |

**What improves.**

- Roots come from `Program.roots` with their kind and order. The model currently guesses program boundaries from decreasing procedure IDs, and guesses test and compile-time roots from unnamed zero-argument functions.
- The model's documented gaps for the builtin RC-effect row, refcounted layouts, literal contents and shared tails are closed by facts the view carries.
- A Boxy lowering prints its program twice under the same header today, once before the passes and once after. A tool gets them as two distinct observations: `Lir.checkpoint(LirBoundary.lowered)` and `Lir.final`.

**What does not change.** The model does not support erased calls, packed erased functions, dynamic-value operations, the two store forms, or the two string-match forms. `ArcFixture.roc` matches those variants explicitly and emits what the dump emits for them, so the model's unsupported count is unchanged. The ARC root set and born-unique seeds are not in final LIR and wait for `Arc.inserted`.

[ARC format](https://github.com/GW-Jack/roc/blob/212f8ca570af279262f505aff7901e3321e4ece2/models/arc/FORMAT.md) · [Certifier corrections](https://github.com/roc-lang/roc/pull/13378) · [Current final and early Boxy dump sites](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/lir/checked_pipeline.zig#L2504)

### LIR pass model

Consumers: model #13397 and exporter #13369.

**What the exporter emits today.** A program block at each of the ten boundaries, written on the coordinator. A phase block for each procedure whose rendered text a phase changed, written from worker lanes around each phase, in lane completion order. Each phase block carries the stage of the most recent program block.

**What the checker relies on.** It groups blocks by run and finds a phase block's base by its stage number. Stream order matters only for comparing consecutive program blocks, which is equivalent to sorting by stage. Locals, statements and joins are scoped per procedure. Only procedure IDs, layout IDs and static slots cross-reference.

**What the adapter does.** One stream written in delivery order is a valid ordering of the legacy stream, with no reassembly and no renumbering of statement, local or join IDs. The adapter:

1. maps each `LirBoundary` to the legacy stage label
2. writes the unit ordinal from `Context` as the run, and the checkpoint ordinal as the stage, using `base_ordinal` for each pair
3. writes a layout line for every layout a block references, including the prepared pointer layouts a pair carries
4. skips a pair whose two sides render identically, which is the legacy criterion

Tooling's stream is deterministic where the legacy stream's phase blocks are not.

[LIR pass format](https://github.com/GW-Jack/roc/blob/895d9896334bb2eeac57fda0ef9ab68dc44a0c2b/models/lir-passes/FORMAT.md) · [Checker](https://github.com/GW-Jack/roc/blob/895d9896334bb2eeac57fda0ef9ab68dc44a0c2b/models/lir-passes/check.py#L259) · [Exporter](https://github.com/roc-lang/roc/pull/13369)

### Range proof model

Consumers: model #13398 and exporter #13362.

**Data needed for parity.** For each reported round: the original procedure entry and reachable statement graph, typed locals (integer signedness and width, Bool, list length and so on), values and operands for supported operations, and the ordered applied rewrites keyed to input statements. Rewrite records cover comparisons, overflow flags, proven arithmetic, division, switches, crash, arithmetic-chain operands and SIMD shift bounds.

**Implications.**

- `Range.round` carries a typed rewrite union and the matching input body, even when the final procedure no longer contains the changed statement.
- Round numbering comes from the prover.
- The legacy exporter reports walking rounds with at least one rewrite and omits join-threading rounds. `Range.round` delivers the rounds the prover records, and the adapter applies the legacy filter.
- A work-counter hook is a distinct summary and is not part of this point.

[Range format](https://github.com/GW-Jack/roc/blob/8e88b5507fdcbc09e5e555a449b72a8cc5c69912/models/range-prove/FORMAT.md) · [Exporter](https://github.com/roc-lang/roc/pull/13362)

### Lifted typing and semantics models

Consumers: rows-and-evidence #13404, Lifted semantics #13551, and Lifted exporters #13403 and #13550.

**Data needed for parity.** Both models read Lifted type, local, function, expression, pattern and statement tables. The typing model needs row and nominal shapes, widenings, capture slots, and shaped-call and type relationships. The semantics model also interprets exact literal values, crash messages, string-pattern parts, initialized-payload masks, and ordered roots with request kind. It compares behavior across lift and SpecConstr.

**Implications.**

- One shared Lifted payload serves both. Each adapter emits its own schema, including the version 2 reader's exact header.
- `Lifted.lowered` is delivered whether or not SpecConstr runs, so a typing tool can inspect a program under `--opt=dev`.
- `Lifted.spec_constr` is one observation holding both views, equivalent producer roots, and a single correlation identity.
- Table-scoped ID namespaces are kept.

[Rows format](https://github.com/GW-Jack/roc/blob/730c7469dfb9fd9577435c27377020c65486b041/models/rows-evidence/FORMAT.md) · [Semantics format](https://github.com/GW-Jack/roc/blob/a6af46430dac10c4edbeeb8a3d61a2163cba1533/models/lifted-semantics/FORMAT.md)

### Lambda-set analysis

Consumers: analysis in #13551 and exporter #13550.

**Data needed for parity.** The Lifted-form program that Lambda Solved consumes after owning closure captures, plus the variants actually chosen during direct LIR lowering for each value call. A choice is a finite ordered set of lifted functions, or erased. One source call can have several lowerings.

**Implications.**

- `LambdaSets.input` delivers the view. `LambdaSets.value_call` delivers each decision recorded from `valueCallStep`, in that view's ID namespace. Its local and expression IDs can differ from the after-SpecConstr view.
- Each lowering has an explicit identity tied to the input view.
- The current checker deliberately unions variants across lowerings. That is the adapter's choice.

[Lambda set records](https://github.com/GW-Jack/roc/blob/a6af46430dac10c4edbeeb8a3d61a2163cba1533/models/lifted-semantics/FORMAT.md#call-site-lambda-sets-c-callee-e-finite-n-fn-or-c-callee-e-erased) · [Exporter](https://github.com/roc-lang/roc/pull/13550) · [Lowering site](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/postcheck/solved_lir_lower.zig#L8853)

### What the tooling command does not replace

The Lifted semantics driver's end-to-end test also compares compiled debug effects and failures, and the range driver compares actual binaries. Those drivers keep running the subject themselves. `roc tooling` supplies their IR and does not execute anything.

The cache and Boxy compile-time models compare cache reuse behavior and existing CLI behavior. They need no IR hooks.

[Lifted driver](https://github.com/GW-Jack/roc/blob/a6af46430dac10c4edbeeb8a3d61a2163cba1533/models/lifted-semantics/drive.py) · [Range driver](https://github.com/GW-Jack/roc/blob/8e88b5507fdcbc09e5e555a449b72a8cc5c69912/models/range-prove/driver.py) · [Cache model](https://github.com/roc-lang/roc/pull/13463) · [Boxy CTFE model](https://github.com/roc-lang/roc/pull/13462)

### Parity and migration checks

1. **Run the existing reader unmodified.** Feed each adapter's output to the current Lean, Python or Z3 reader. Compare decoded records from the old and new producers using the same compiler source, subject, flags and seed.
2. **Compare counts and verdicts, not only files.** Track each model's observed programs, roots, checkpoints, procedure pairs, rewrite kinds, value-call decisions, unsupported cases and findings. A pass model with a missing base checkpoint silently skips the pair. A range run can report no rewrites and succeed. A test must establish that the expected records and comparisons happened.
3. **Keep independent fixed fixtures.** Cover shared tails, takes, borrowed and unique ARC facts, a function calling a static initializer through a pair's base checkpoint, a range rewrite that removes its original statement, repeated lowered calls with differing variants, and captured strings. Run generated typed programs beside them. Test warm-cache and source-error skips, Boxy and LSS support boundaries, and byte-identical output across thread counts. Compare subject diagnostics and exit status with the normal command.
4. **Prove each model still detects errors.** Use one deliberately invalid fixture per adapter. Toggle one fact while preserving the file shape, and check the model flags it.

These checks run in `run-check-tooling`. A model's reader joins that step when the model lands in the repository. Until then the step compares each tool's output with a checked-in expected file.

## Appendix F: Performance verification

There are no measured results for the tooling path yet. Performance has four components, measured independently: inactive hooks, plugin compilation and loading, active capture and callback execution, and output.

| Path | Design, and the cost to verify |
| --- | --- |
| Ordinary commands on a stock binary | No collector code and no observer in lowering. Both stock points read existing coordinator reports and outcomes, and only under `roc tooling`. The cost to verify is binary size from the command, the platform sources and the plugin runner. |
| Ordinary commands on a `-Ddev-tooling` binary | The null observer selects the original loop: no added per-node branches, snapshots or callback allocations. The traced worker path is specialized once per segment. Capture storage lives in a side table for active work, so task records stay the same size when collection is off. |
| `roc tooling` with a narrow selection | The tool is compiled and loaded once and subscribes only to the requested points. Masks and selectors are tested before projection. Read-only layout and program tables are shared across callbacks at one point. |
| `roc tooling` with deep traces | Requested bodies are copied while they exist. A checkpoint is projected once, and its pairs refer to it. |

### Comparisons to run

1. **Ordinary commands.** Compare main with the implementation, stock against stock, and main's `-Ddev-diagnostics` build against the implementation's `-Ddev-tooling` build. Use cold no-cache, populated-cache and warm-edit workloads. Include a small startup-sensitive input, the existing `all_syntax_modules` cases, and a large downstream app exercising LIR and ARC. Run with one job and with the default parallel setting. Verify that produced artifacts and cache behavior are unchanged.
2. **Plugin startup.** On one input, measure a tool with an empty hook list. Separate the subject's check and lowering time from the tool's check, dev emission, mapping and configuration. Run cold and with a cached tool. Verify the run used native dev code. Measure callback-only cost with a retained image, and compare with the interpreter in a prototype harness.
3. **Active work.** Measure diagnostics only, final LIR, and a deep range or pass selection. Run each selection three ways: with a no-output callback, with a real renderer writing to an in-memory counting sink, and with the same renderer writing to staging files. Time projection, ABI argument construction and dispatch separately. Record renderer peak allocations separately from capture bytes. Record the time the driver spends in file writes, which is the measurement that would justify a writer thread. Compare one and several callbacks at one point, to verify the compiler projects once. Grow the number of procedures at a fixed job count and compare peak capture bytes with the bytes of rewritten procedures the compiler retains. Compare against the current dump on equivalent views and output.
4. **Static and correctness checks.** Use an optimized build with debug symbols to compare sections and to inspect a disabled hook's machine code and linked references. Exercise both build variants, both specialization paths where supported, typed unavailable errors, safe callback lifetime, and byte-identical output across one and many jobs. Debug correctness testing stays separate from performance measurement.

### Thresholds

The existing paired screening and confirmation workflow applies to ordinary compiler regressions. Its wall-time threshold is 5%. The inactive-hook margin is tighter, at 2%.

- **Pass:** the upper bound of the paired median ratio interval is at or below 1.02 on the selected ordinary-path workloads.
- **Investigate:** the lower bound is above 1.02. Run a fresh paired comparison.
- **Inconclusive:** the interval spans the margin. Take more samples or use a quieter machine before calling the overhead acceptable.

Performance binaries are built with `-Doptimize=ReleaseFast -Dstrip=false` and each is verified with `roc version`. Runs use interleaved pairs and report intervals for elapsed time, plus retired instructions and peak RSS where available. An unchanged wall-time estimate alone does not prove the inactive collector was erased.

[Existing perf threshold](https://github.com/roc-lang/roc/blob/f79ae91d2f/ci/perf/bench.roc#L28) · [Roc profiling guidance](https://github.com/roc-lang/roc/blob/f79ae91d2f/CONTRIBUTING/profiling/README.md) · [Paired perf harness](https://github.com/roc-lang/roc/blob/f79ae91d2f/ci/perf/bench.roc)

## Appendix G: Output machinery left out

The proposal writes synchronously on the driver thread into a directory it trusts. Three mechanisms are left out. Each has a condition that would justify a follow-up proposal.

| Mechanism | What it adds | Justified when |
| --- | --- | --- |
| Writer thread with a bounded queue | The driver hands owned byte packets to a thread that owns the staging files. A write then reports queue acceptance, not completion. That brings a size-limit error, an aborted-session error for writes that arrive after a failure, write errors that surface on a later call, and wake-up and join ordering between driver and writer. | Appendix F shows the driver spending a material share of an active run blocked in file writes. |
| Output-directory lock | An exclusive OS lock on a reserved file in the output root, held from plan validation to publication. A second run against the same root is refused. | Tools run concurrently against one output directory, for example from a parallel test runner. Until then each published file is whole and comes from one run, but a set of files can mix runs. |
| Symlink and reparse-point rejection | The output root is opened once. Descendants are resolved through its directory handles, and parent handles are retained through staging and publication. The rules must be proven on each supported host. | Tools or output directories stop being trusted, for example when tools are fetched by URL or run by a service. |

[Existing file locking use](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/eval/test/parallel_runner.zig#L556) · [Handle-relative directory traversal](https://github.com/roc-lang/roc/blob/f79ae91d2f/src/unbundle/unbundle.zig#L151)
