# Fuzzing

The typed source generators must not hardcode userspace Roc names.

All generated type names, tag names, field names, function names, local names,
module names, and filenames must come from the fuzzer's symbol generator. Do not
add fixture modules, canned domain models, semantic identifiers, or raw Roc
snippets that bake in userspace names.

Do not add catalog-style fuzzers made from handwritten scenario emitters. Fuzzers
should generate small typed language constructs and compose them randomly, so
new features multiply the reachable program space instead of adding one more
fixed example.

Builtin names are the only exception. Hardcoding `Bool`, `Str`, `List`, `Try`,
`Ok`, `Err`, and public builtin associated function names is allowed when the
generated program is deliberately exercising builtin behavior.

Generated platform/app fuzzers must also generate app-provided names, platform
aliases, and platform wrapper names. External ABI symbol strings and target names
are platform data, not userspace Roc identifiers.

On macOS, AFL++ may fail with `shmget() failed` under the default System V
shared-memory limits. Prefix AFL commands with `AFL_MAP_SIZE=2097152` unless the
machine has already been configured with `afl-system-config`.

## Building

This command builds the parser fuzzer with system AFL++ on Linux.

```sh
zig build -Dfuzz -Doptimize=ReleaseSafe -Dtarget=native-native-gnu -Dsystem-afl build-fuzz-parse
```

On Linux, system AFL++ needs the gnu target because its `afl-compiler-rt.o` is
built against glibc. PR CI links `fuzz-tokenize`, `fuzz-parse` and `fuzz-format`
this way. The nightly `fuzz-link` job links every target.

On x86_64 Linux, use the following command to match the roc-compiler-fuzz
release. Zig builds the pinned AFL++ sources and statically links both the
fuzzer and the tools in `zig-out/AFLplusplus/bin` with musl.

```sh
zig build -Dfuzz -Doptimize=ReleaseSafe -Dtarget=x86_64-linux-musl -Dsystem-afl=false build-fuzz-parse
```

If you need to load a shared library as a custom mutator, use the system
AFL++ build. Static musl executables cannot load shared libraries at runtime.

## Corpus replay

`test/fuzzing/corpus/<target>/` holds a small checked-in corpus per fuzz target:
`seed-*` inputs and past crash reproducers: `issue-<number>.roc` is the input
of a crash filed on roc-lang/roc, `dashboard-*` a crash or hang sample from the
roc-compiler-fuzz dashboard, `pr13630-*` a crashing program described in
PR #13630, and `oracle-*` an input that the formatter meaning oracle
(`fmt.formattingPreservesMeaning`) rejected when it was added. Every input must run without crashing.

```sh
zig build run-test-fuzz-corpus                       # every target
zig build run-repro-parse -- test/fuzzing/corpus/parse  # one target
```

`run-repro-<target>` accepts a directory and replays every file in it, in name
order, printing each name before it runs. The nightly `check-once` job runs
`run-test-fuzz-corpus`, so a fixed crash stays fixed.

After fixing a fuzzer crash, add its minimized input here as
`test/fuzzing/corpus/<target>/issue-<number>.roc`. Every file needs an
extension (`.roc` for source, `.bin` for generator bytes): the repository's
`.gitignore` ignores extensionless files. Keep inputs small (the corpus is
replayed in Debug).

Raw-byte targets (`tokenize`, `parse`, `canonicalize`, `cache-decode`) read
their input directly (`cache-decode` uses its first byte to select a persistence
decoder and passes the rest to it), so a reproducer keeps its meaning. Generator
targets (`format`, `check-syntax`, `typecheck`, `build`, `build-errors`,
`build-incremental`, `eval`, `eval-llvm`) turn input bytes into a program through
the generator's sequence of decisions: when that order changes, the same bytes
generate a different program and an old reproducer no longer tests its bug.
Their corpora therefore hold only fixed byte patterns that smoke-test the
generator; keep a generator crash's regression as a Roc source test of the
crashing program (from `run-repro-<target> -- -v`), not as bytes here.

A new fuzz target needs `test/fuzzing/corpus/<target>/` with at least one
input, or `run-test-fuzz-corpus` fails.

## Dictionary

`src/parse/roc.dict` is an AFL++ dictionary of every Roc keyword and
operator/punctuation token, plus string, interpolation and comment delimiters,
for the raw-byte Roc targets (`tokenize`, `parse`, `canonicalize`):

```sh
afl-fuzz -x src/parse/roc.dict -i test/fuzzing/corpus/parse -o /tmp/parse-out -- zig-out/bin/fuzz-parse
afl-fuzz -x src/parse/roc.dict -i test/fuzzing/corpus/canonicalize -o /tmp/canonicalize-out -- zig-out/bin/fuzz-canonicalize
```

It lives beside the tokenizer so `src/parse/test/fuzz_dict_test.zig` can embed
it; `zig build run-test-zig-module-parse` fails when a keyword or fixed-spelling
token in `src/parse/tokenize.zig` has no entry.

For generator-backed syntax/checking targets (`fuzz-format`, `fuzz-check-syntax`,
`fuzz-typecheck`), do **not** rely on raw Roc token text from `-x src/parse/roc.dict`
to mutate generator decision bytes—those targets interpret input bytes as
`FuzzReader` entropy rather than Roc source text (passing `-x src/parse/roc.dict`
is harmlessly ignored as random byte sequences, whereas raw-byte targets
`tokenize`, `parse`, and `canonicalize` benefit directly from it).

## Campaign seeding tips

- **Cross-stage corpus seeding**: Harvesting minimized non-crashing queue
  inputs across stages significantly increases deep-stage discovery (for
  example, seeding `fuzz-canonicalize` from `fuzz-parse` / `fuzz-format` queues
  with `-x src/parse/roc.dict`, and seeding `fuzz-check-syntax` from
  `fuzz-typecheck` / `fuzz-build` queues).
- **Compact seeds for slow differential targets**: AFL++ calibrates each seed
  roughly 8 times during dry run. Keep seed directories for slow multi-step
  targets (`fuzz-eval-debug`, `fuzz-eval-llvm`, `fuzz-build-incremental-debug`)
  compact (around 10–15 high-diversity inputs, and even smaller checked-in
  corpora for `eval-llvm` since `run-test-fuzz-corpus` replays it in Debug) so
  dry-run calibration and corpus replay do not consume excessive time.
- **Spacious AFL++ output directory**: Extended fuzzing campaigns and
  `ASAN`/`Debug` queues/crashes can exhaust small tmpfs mounts (`/tmp`). Point
  `-o` at a spacious disk directory (for example,
  `/home/lbw/Documents/Github/.roc-fuzz-work/<target>-out`) and monitor RSS /
  disk space across concurrent instances.

## Compiler configuration

The harnesses that build a `BuildEnv` compile what a `roc` command compiles.
Each draws its configuration from the input in `CompileConfig.zig`, weighted
toward the CLI defaults, and every combination the CLI can produce is
reachable:

- `fuzz-build` and `fuzz-build-errors` read the specialization strategy
  (`--specialize`) and the opt level (`--opt`) from their first input byte,
  then the target. They declare the runtime lowering before checking with
  `BuildEnv.setRuntimeLowering`, built by `checkedRuntimeLoweringConfig` in
  `src/cli/lowering_policy.zig` exactly as the mirrored command builds it, and
  take the LIR program from the checked program's session as the CLI does.
  Most configurations mirror `roc build --no-cache --opt=<opt>
  --specialize=<yes|no> --target=<target>`. A `.boxy` dev build lowers one unit
  per module and compiles each with a backend, so `.boxy` at `--opt=dev`
  mirrors `roc run --no-cache` instead, on the host target: a dev run without a
  cache lowers the whole program.
- `fuzz-build-incremental` draws the same initial configuration as `fuzz-build`
  followed by 1 to 4 stateful steps (`rebuild_unchanged`, `edit_module`,
  `switch_command`, `switch_strategy`, `sibling_app`) against a fresh
  per-iteration cache directory, and asserts after each step that the warm
  cached build produces identical reports, lowered LIR procedures, static data
  values, and frozen static data as a cold `--no-cache` build.
- `fuzz-cache-decode` dispatches on its first byte across the binary and text
  persistence decoders that must reject arbitrary bytes (`CacheModule`, package
  resolution sidecars, `roc install` manifests, base58/unbundle streams,
  `LirImage`, `RunImage`, and cache artifact framing), requiring clean
  error/null rejection without crashes, panics, or leaks. Cache entries past
  their length framing are read as written, so their decoders are not fuzzed
  (design.md "Cache storage").
- `fuzz-eval` generates well-typed multi-module Roc programs and a pure root
  expression gated on a runtime `dbg` seed barrier (preventing compile-time
  constant folding), lowers them across every `(strategy, opt)` combination
  (`.lss` and `.boxy` × `--opt=dev` and `--opt=speed`), executes each lowered
  variant on every available in-process backend (LIR interpreter, native dev
  backend, and 32-bit wasm via bytebox), verifies the runtime seed `dbg` event
  fired in every execution, and asserts identical outcomes, inspect outputs or
  crash messages, `dbg` transcripts, and `expect_failed` transcripts with zero
  memory leaks.
- `fuzz-eval-llvm` shares `EvalFuzzShared` with `fuzz-eval` to run the same
  generated multi-module Roc programs and `(strategy, opt)` matrix across the
  native backends (`interpreter`, `dev`, and in-process `llvm` `O3` object code
  loaded via `object_image`), keeping `fuzz-eval` and all other fuzz targets
  free of LLVM static linkage while differentially fuzzing `MonoLlvmCodeGen`,
  LLVM optimization/lowering, and native runtime execution.
- `fuzz-typecheck` and `fuzz-check-syntax` read the strategy from their first
  input byte, and
  `fuzz-canonicalize` from its last byte, which is not part of the source. A
  Roc file ending in a newline selects `.boxy`, the `roc check` default.

The repro executables print the configuration an input selects, with the
equivalent `roc` command, before running it:

```
Compiler configuration: strategy=lss opt=speed target=x64musl (as `roc build --no-cache --opt=speed --specialize=yes --target=x64musl`)
```

## Hangs are findings

A compiler that never finishes on a program is a bug: SpecConstr at
`--opt=speed` has hung on real programs. AFL++ saves every input that runs past
its timeout to `<output>/default/hangs/`, so check that directory as well as
`crashes/`, and do not set `AFL_IGNORE_TIMEOUTS`. Reproduce a hang under a
timeout, for example
`timeout 600 ./zig-out/bin/repro-build <output>/default/hangs/<file>`.

AFL++ keeps a timed-out input only when its coverage is new to the hangs it
has seen; `fuzzer_stats` counts every timeout in `total_tmouts`. Setting
`AFL_HANG_TMOUT` (milliseconds) above the `-t` timeout re-runs each timeout with
that budget before saving it, so an input that is only slow is not saved.

The build targets are run with `-t 480000+`. With a single seed AFL++ does not
auto-scale that timeout, so an input is reported as a hang only after it has
run for 480 seconds. With several seeds the timeout drops to 1.2 times the
slowest seed's run time, capped at 480 seconds.

## Build lanes

Every fuzz target is built in two lanes. Run the main lane for volume and the
Debug lane beside it at lower volume.

| Lane  | AFL++ executable     | Repro executable      | Fuzzed code is built |
| ----- | -------------------- | --------------------- | -------------------- |
| Main  | `fuzz-<name>`        | `repro-<name>`        | ReleaseSafe (Debug on macOS) |
| Debug | `fuzz-<name>-debug`  | `repro-<name>-debug`  | Debug                |

The main lane keeps `std.debug.assert` and `base.invariant`, but compiles out
every check behind `builtin.mode == .debug`. Those are the compiler's expensive
cross-checks: the ARC certifier, the LIR store chunk check, the Monotype
identity shadow, the second inhabitedness solver and the others. A bug that
only a Debug compiler reports is invisible to the main lane.

The Debug lane runs all of them, and honors the developer-diagnostic
environment variables, as every Debug compiler does. Each execution is much
slower, so give it a fraction of the cores the main lane gets. It is not
part of `zig build -Dfuzz` or `zig build`: build it by name.

```sh
# Main lane: every target (Linux with system AFL++ needs the gnu ABI).
zig build -Dfuzz -Dtarget=native-native-gnu

# Debug lane: one target.
zig build -Dfuzz -Dtarget=native-native-gnu build-fuzz-build-debug

# The same with AFL++ built from source, on any supported OS.
zig build -Dfuzz -Dsystem-afl=false build-fuzz-build-debug
```

Run a Debug lane executable as you run the main one, with a longer timeout:

```sh
afl-fuzz -t 960000+ -i /tmp/roc-build-corpus -o /tmp/roc-build-debug-out zig-out/bin/fuzz-build-debug
```

Reproduce a Debug lane finding with the Debug lane's repro executable. The main
lane's `repro-<name>` builds the fuzzed code ReleaseSafe, so it may not see the
failure:

```sh
zig build run-repro-build-debug -- --verbose <crash_file>
```

### The ARC certifier in the main lane

The main lane can also run the ARC certifier without the rest of the Debug
checks. Build it with `-Ddev-diagnostics`, which makes it honor the
developer-diagnostic environment variables, and set `ROC_VERIFY_ARC` when
fuzzing. AFL++ passes its environment to the target:

```sh
zig build -Dfuzz -Dtarget=native-native-gnu -Ddev-diagnostics build-fuzz-build
ROC_VERIFY_ARC=1 afl-fuzz -t 480000+ -i /tmp/roc-build-corpus -o /tmp/roc-build-out zig-out/bin/fuzz-build
```

Reproduce its findings the same way:

```sh
ROC_VERIFY_ARC=1 zig build -Ddev-diagnostics run-repro-build -- --verbose <crash_file>
```

Without `-Ddev-diagnostics` a ReleaseSafe executable ignores `ROC_VERIFY_ARC`.
The Debug lane does not need it: Debug always runs the certifier.
