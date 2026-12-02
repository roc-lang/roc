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
