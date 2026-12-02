# Fuzzing Roc

Roc uses [zig-afl-kit](https://github.com/kristoff-it/zig-afl-kit) for fuzzing, which provides integration with [AFL++](https://aflplus.plus) for coverage-guided fuzzing.

## Prerequisites

### Ubuntu/Debian

```bash
sudo apt install afl++
```

Zig instruments the fuzz targets itself (`-fsanitize-coverage=trace-pc-guard`),
and the build links them against the system's `afl-compiler-rt.o`, which it
finds next to `afl-cc` on your `PATH`. No `afl-cc` reads Zig's LLVM bitcode, so
the distribution's AFL++ works whatever LLVM version it was built with.

That runtime is built against glibc, so on Linux build the fuzz targets for the
gnu ABI rather than the default musl:

```bash
zig build -j1 -Dfuzz -Doptimize=ReleaseSafe -Dtarget=native-native-gnu
```

### macOS

```bash
brew install afl++
```

### Without a system AFL++

`-Dsystem-afl=false` builds AFL++ 4.21c from source instead, with no AFL++ or
LLVM needed on the system:

```bash
zig build -j2 -Dfuzz -Dsystem-afl=false build-fuzz-parse
```

This installs `afl-fuzz`, `afl-showmap`, `afl-tmin` and `afl-analyze` to
`zig-out/AFLplusplus/bin`. Run the fuzz executables with that `afl-fuzz`: they
link this AFL++ version's runtime, whose fork server older AFL++ releases cannot
talk to (4.09c, for example, aborts on the dry run).

## Building Fuzz Targets

From your Roc checkout, build the fuzz executables with:

```bash
zig build -j2 -Dfuzz -Doptimize=ReleaseSafe -Dtarget=native-native-gnu
```

On Linux with system AFL++, `-Dtarget=native-native-gnu` is required: the
default musl target cannot link the system's glibc `afl-compiler-rt.o`, and the
build stops with an error saying so. On macOS, drop the `-Dtarget` flag.

This builds:
- `zig-out/bin/fuzz-*` - Fuzz targets for AFL++
- `zig-out/bin/repro-*` - Reproduction executables for debugging crashes

Available fuzz targets:
- `fuzz-parse` - Parser and formatter stability and comment preservation testing
- `fuzz-format` - Formatter comment preservation and stability testing on generated programs with comments between their tokens
- `fuzz-tokenize` - Tokenizer testing
- `fuzz-canonicalize` - Canonicalization testing
- `fuzz-typecheck` - Type checking generated well-typed Roc programs
- `fuzz-check-syntax` - `roc check` on the generator behind `fuzz-format`: mostly ill-typed modules that use nearly all of Roc's syntax, with a crash-only oracle
- `fuzz-build` - Building generated well-typed apps against a generated platform
- `fuzz-build-errors` - Lowering generated programs with expressions written at a wrong type, which must still lower

## Generating a Corpus

Generate a seed corpus from the snapshot tests:

```bash
mkdir -p /tmp/corpus
zig build -j2 run-snapshot-tool -- --fuzz-corpus /tmp/corpus
```

This extracts source code from all snapshot tests. For REPL snapshots, it strips the `»` delimiters and creates separate corpus files for each expression.

## Running the Fuzzer

Basic single-threaded fuzzing:

```bash
afl-fuzz -i /tmp/corpus -o /tmp/parse-out zig-out/bin/fuzz-parse
```

The typecheck and format fuzzers generate Roc source from arbitrary input
bytes, so they can start from a tiny byte corpus:

```bash
mkdir -p /tmp/typecheck-corpus
printf '\0' > /tmp/typecheck-corpus/seed
afl-fuzz -i /tmp/typecheck-corpus -o /tmp/typecheck-out zig-out/bin/fuzz-typecheck
afl-fuzz -i /tmp/typecheck-corpus -o /tmp/format-out zig-out/bin/fuzz-format
```

You may need to set environment variables to skip certain checks:

```bash
AFL_SKIP_CPUFREQ=1 AFL_I_DONT_CARE_ABOUT_MISSING_CRASHES=1 \
  afl-fuzz -i /tmp/corpus -o /tmp/parse-out zig-out/bin/fuzz-parse
```

The fuzzer will report:
- **edges_found** - Number of code paths discovered
- **stability** - Should be close to 100%
- **saved_crashes** - Crashes found (these are bugs!)

Crashes are saved to `/tmp/parse-out/default/crashes/`, and inputs that ran
past the timeout to `/tmp/parse-out/default/hangs/`. A hang is a finding too
(see `test/fuzzing/README.md`).

## Reproducing Crashes

Use the repro executable to debug a crash:

```bash
./zig-out/bin/repro-parse /tmp/parse-out/default/crashes/<crash-file>
```

Use the matching repro executable for each fuzz target, for example:

```bash
./zig-out/bin/repro-typecheck /tmp/typecheck-out/default/crashes/<crash-file>
```

The repro executables include extra debug output and full stack traces. The
build, build-errors, typecheck, check-syntax and canonicalize repros also print the compiler configuration
the input selects, as the `roc` command it mirrors.

## Minimizing Test Cases

Create a minimal reproduction case:

```bash
afl-tmin -i /tmp/parse-out/default/crashes/<crash-file> \
         -o /tmp/minimized.roc \
         zig-out/bin/fuzz-parse
```

## Adding Crash Cases to Tests

If you find a crash that reveals a bug:

1. Minimize the test case with `afl-tmin`
2. Fix the bug
3. Add a snapshot test covering the case (especially if complex or interesting)
4. Submit a PR

## Advanced Usage

### Multiple Cores

Run multiple fuzzer instances for better performance. See the [AFL++ documentation on using multiple cores](https://aflplus.plus/docs/fuzzing_in_depth/#c-using-multiple-cores).

### Corpus Management

Keep your corpus between sessions for incremental improvement:

```bash
# First run - generate initial corpus
zig build -j2 run-snapshot-tool -- --fuzz-corpus ~/roc-fuzz-corpus

# Subsequent runs - AFL++ will add new interesting inputs
afl-fuzz -i ~/roc-fuzz-corpus -o /tmp/parse-out zig-out/bin/fuzz-parse
```

### Performance Tips

For better fuzzing performance, you may want to modify `std.mem.backend_can_use_eql_bytes` to return `false` in your Zig stdlib. This allows AFL++ to observe character-by-character string comparisons.

Find the file with:
```bash
zig env  # Look for std_dir, then edit $std_dir/mem.zig
```

**Remember to revert this change when done!**

## Troubleshooting

### Low edge count or 0% stability

If you see very few edges (< 100) or 0% stability, the coverage instrumentation may not be working. Ensure you built with `-Dfuzz`, and that you run the targets with an `afl-fuzz` from the same AFL++ installation whose `afl-compiler-rt.o` they link.

### "Hmm, your system is configured to send core dump notifications..."

Set `AFL_I_DONT_CARE_ABOUT_MISSING_CRASHES=1` or configure core dumps:

```bash
echo core | sudo tee /proc/sys/kernel/core_pattern
```

### CPU scaling governor warnings

Set `AFL_SKIP_CPUFREQ=1` or configure the CPU governor:

```bash
echo performance | sudo tee /sys/devices/system/cpu/cpu*/cpufreq/scaling_governor
```

## Resources

- [AFL++ Documentation](https://aflplus.plus/docs/)
- [AFL++ Fuzzing in Depth](https://aflplus.plus/docs/fuzzing_in_depth/)
- [zig-afl-kit](https://github.com/kristoff-it/zig-afl-kit)
