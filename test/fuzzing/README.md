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
