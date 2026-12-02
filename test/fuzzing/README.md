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

Fuzz executables are linked as roc-compiler-fuzz's scheduled job links them:

```sh
zig build -Dfuzz -Doptimize=ReleaseSafe -Dtarget=native-native-gnu -Dsystem-afl build-fuzz-parse
```

On Linux, system AFL++ needs the gnu target because its `afl-compiler-rt.o` is
built against glibc. `-Dsystem-afl=false` builds AFL++ from source instead.
PR CI links `fuzz-tokenize`, `fuzz-parse` and `fuzz-format` this way; the
nightly `fuzz-link` job in `.github/workflows/ci_zig.yml` links every target.

## Corpus replay

`test/fuzzing/corpus/<target>/` holds a small checked-in corpus per fuzz target:
`seed-*` inputs and past crash reproducers: `issue-<number>.roc` is the input
of a crash filed on roc-lang/roc, `dashboard-*` a crash or hang sample from the
roc-compiler-fuzz dashboard, and `pr13630-*` a crashing program described in
PR #13630. Every input must run without crashing.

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

Raw-byte targets (`tokenize`, `parse`, `canonicalize`) read their input as Roc
source, so a reproducer keeps its meaning. Generator targets (`format`,
`typecheck`, `build`, `build-errors`) turn input bytes into a program through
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
for the raw-byte targets:

```sh
afl-fuzz -x src/parse/roc.dict -i test/fuzzing/corpus/parse -o /tmp/parse-out -- zig-out/bin/fuzz-parse
```

It lives beside the tokenizer so `src/parse/test/fuzz_dict_test.zig` can embed
it; `zig build run-test-zig-module-parse` fails when a keyword or fixed-spelling
token in `src/parse/tokenize.zig` has no entry.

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
- `fuzz-typecheck` reads the strategy from its first input byte, and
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
