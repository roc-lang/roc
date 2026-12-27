# Building the new Roc compiler from source

If you run into any problems getting Roc built from source, please ask for help in the `#beginners` channel on [Roc Zulip](https://roc.zulipchat.com) (the fastest way), or create an issue in this repo!

See [Supported Systems](docs/supported-systems.md#building-the-compiler) for the systems you can build on, and the memory and disk space a build needs.

## Recommended way

[Download Zig 0.17.1](https://ziglang.org/download/) and add it to your PATH.
[Search "Setting up PATH"](https://ziglang.org/learn/getting-started/) for more details.

Do a test run with
```
zig build roc
./zig-out/bin/roc version
```

For fast local compiler edit/rebuild/test loops, build a host-only compiler instead:
```
zig build roc-debug
./zig-out/bin/roc version
```

For an even faster live edit/rebuild loop, keep Zig's incremental compiler alive under `--watch` (note: `-Dincremental` is only faster with `--watch`; omit it for one-shot builds):
```
zig build roc-debug -Dhost-only -Dincremental --watch
```

`zig build roc-debug` embeds only the host OS and architecture target objects
(including the baseline `v1` twins and host libc variants), skips all
cross-compilation targets (`wasm32`, Binaryen, other operating systems, other
architectures), symlinks `zig-out/bin/roc` directly to the cached artifact on
POSIX hosts without byte-copying, and on Linux glibc hosts links bundled
LLVM/LLD once into a cached `libroc_llvm_deps.so`. Pass `-Dstrip=true` when you
do not need DWARF line info for a debugger or panic stack traces. Host programs
behave identically under `--opt=interpreter`, `--opt=dev`, and `--opt=speed`;
requesting a non-host target reports an explicit error telling you to use
`zig build roc`.

To run existing test or check steps against the host-only compiler and host-only
test platforms without building cross-targets, pass `-Dhost-only`:
```
zig build run-test-cli -Dhost-only -- --suite echo --filter "hello"
zig build minici -- --minici-fast
```
`--minici-fast` skips `build-ci` and `-Dembed-builtin-unit=true`, passes
`-Dhost-only=true`, and skips cross-target, wasm, ReleaseSafe, and heavy
full-CI jobs. Reserve full `zig build roc` and `zig build minici` for
cross-compilation/release work and final pre-PR verification.

## Using Nix

If you're familiar with nix and like using it, you can build the compiler like this:
```
nix develop ./src
buildcmd
./zig-out/bin/roc version
```

The Nix dependency farm supplies ordinary compiler dependencies by default.
The package build does not declare fuzz steps. `zig build --system` activates
every supplied package, including its build script, so the three AFL entries
are an explicit opt-in: pass `includeFuzzingDependencies = true` when calling
`build.zig.zon.nix`. Their pins are retained, but the bundled AFL wrapper still
uses removed Zig build APIs and needs a separate migration before this
optional farm can configure with Zig 0.17. System AFL builds use `afl_kit`'s C
adapter and an installed AFL compiler; they do not build the bundled wrapper.

## Local dependency bundles and caching

A compatible roc-bootstrap bundle contains `include/` and `lib/` for the
compiler's target, including LLVM 22, LLD, and Binaryen. Build against a local
bundle with:

```sh
zig build roc -Droc-deps-path=/path/to/bundle
```

This option uses the same LLVM/LLD/Binaryen configuration as a downloaded
bundle. It cannot be combined with `-Dllvm-path` or `-Dsystem-llvm`, which select
legacy LLVM dependency modes. Bundle headers and libraries at mutable paths
participate by content in the cache identity. Verified immutable Nix bundles
use their full store path to avoid copying and hashing several gigabytes of
libraries. A stable store path reuses the identity; reassembling identical
headers and libraries at a different store path conservatively invalidates it,
including when only bundle metadata changed.

The displayed Git version is separate from application-cache compatibility.
Compatibility tracks compiler/runtime/vendor sources, the build recipe and
pinned dependency manifest, the exact Zig executable and library tree, semantic
options, and each compiler executable's actual mode, target, and CPU features.
Dirty production edits invalidate cached applications without changing `HEAD`.
Ordinary compiler builds preserve other compiler builds' application caches.
Generated compiler embedding assets live in Zig's cache.
The complete Zig library and mutable dependency contents have independent
cached digest stages. Production edits reuse those unchanged large input trees;
the final compatibility identity includes their declared content digests.

Deleting an installed executable under `zig-out/` restores it from the cached
compile. Files inside Zig's local cache must remain together with their cache
manifests: cached Run, WriteFiles, and Options steps do not recover individually
deleted generated files. If those internal files are missing, rebuild with a
fresh `--cache-dir /new/cache/path` or discard the affected local cache.

Integration tests prepare their fixture trees and generated host libraries in
Zig's cache, then run in private temporary copies. Concurrent build modes and
cache directories therefore do not overwrite the checkout's hosts or each
other's generated test executables. Test runners use absolute paths to their
compiler and prebuilt applications. `build-test-hosts` only builds the cached
hosts. For manual commands against checkout fixtures, publish them explicitly:

```sh
zig build update-test-fixtures
```

Dedicated audited `src/*/test/` directories are excluded from the production
source identity. Inline tests, test helpers outside those directories, vendored
tests, and Zig library tests remain conservatively included: editing them may
invalidate application caches. Changes to `build.zig` also invalidate identity,
even when an edit only affects a build comment or a test leaf.

Runtime filters preserve the compiled test binary and select matching tests:

```sh
zig build run-test-zig-minici -- --test-filter "parseMiniArgs"
```

Use repeatable `-Dtest-filter="pattern"` options when the filter should also
limit test compilation. The build-input identity regression check uses a small
Debug test binary and checks production/test-only edits at unchanged `HEAD`:

```sh
python3 ci/test_build_identity.py /path/to/zig
python3 ci/test_fixture_isolation.py /path/to/zig
python3 ci/test_build_cache.py /path/to/zig
python3 ci/test_compiler_artifact_identity.py /path/to/zig
```

The third check builds the Debug builtin compiler in a private source snapshot.
It compares three independently executed bakes, verifies reuse after version,
documentation, dedicated test, unrelated CLI, and dependency header changes,
and verifies invalidation after a builtin-compiler edit while restoring reuses
the original results. The check also changes the surrounding build mode and
target, including a native ABI, while preserving the Debug host bake graph. Pass
`--work-dir /new/path` to preserve its graph logs and results for review.

The artifact identity check imports the actual generated compiler options into
small objects. It verifies mode, target, CPU features and complete OS version
ranges, including kernel bounds, glibc versions and Android API levels.

## CPU requirements

Builds target the oldest CPUs the compiler supports, so the `roc` binary you
build runs on the same CPUs as a released one: any x86-64 CPU, or any arm64 CPU
with the SHA-256 instructions. You do not need to pick a build for your specific
CPU. [Supported Systems](docs/supported-systems.md#running-the-compiler) says
which machines those are.

To trade that portability for speed on a machine you know, pass `-Dcpu`:

```
zig build build-release -Dcpu=x86_64_v3   # AVX2, BMI2, FMA: Haswell (2013) and later, any AMD Zen
zig build build-release -Dcpu=native      # this exact machine; the result may not run elsewhere
```

`zig build -Dcpu=...` works the same way for non-release builds. `zig build --help`
lists the CPU names Zig accepts.

A binary built for a CPU level above the one it runs on dies with `Illegal
instruction` (SIGILL) at startup, before printing anything.

This is the CPU level of the `roc` binary itself. The CPU level that compiled
Roc *programs* target is a separate setting with its own floor, described in
[CPU Levels](docs/supported-systems.md#cpu-levels).

## Windows Notes

Due to a [Zig bug](https://github.com/ziglang/zig/issues/17652) related to extracting dependencies from tarball files containing symlinks (which is not allowed by default on Windows), you might encounter permission denial issues. The workaround is to enable the `Developer Mode` option on Windows, which could be found under `Settings > System > Advanced`. If that does not work, please review the aforementioned bug for any additional clues.

`zig build minici` on Windows needs the tools the Windows CI job has:

- `bash` on `PATH`, for example by running it from Git Bash.
- `objdump` on `PATH`, for `run-check-match-extension-codegen`.
- The x64 and ARM64 MSVC build tools and the Windows SDK, for `run-check-glue-abi` and the linking tests.
- Rust with the `wasm32-unknown-unknown` target (`rustup target add wasm32-unknown-unknown`), for `run-check-glue-abi` and the glue cases of `run-test-cli`.
- Node.js on `PATH`, for `run-test-repl-wasm`.

Run it from a desktop session rather than over OpenSSH: there Windows refuses to follow symlinks that a non-administrator created, which breaks the rustup proxies, Zig's versioned shared-library links and roc's LSP symlink tests.
