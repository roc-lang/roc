# Contributing

## Code of Conduct

We are committed to providing a friendly, safe and welcoming environment for all. See our [Code of Conduct](../code_of_conduct.md) for details.

## How to contribute

All contributions are appreciated! Typo fixes, bug fixes, feature requests,
bug reports...

For ideas, proposals and feature request, [click here](https://www.roc-lang.org/community#ideas), for all other contributions, read on.

For a good place to start, check out [good first issues](https://github.com/roc-lang/roc/issues?q=is%3Aopen+is%3Aissue+label%3A%22good+first+issue%22) or reach out on the `#contributing` channel on [our zulip group chat][roc-zulip].
Before making your first pull request, create a new topic in the contributing channel on [zulip][roc-zulip] to discuss what you plan to do! This can avoid duplicated effort or a rejection because the change doesn't fit with the goals of the language.

If you are interested in larger, implementation- or research-heavy projects
related to Roc, check out [Roc Project Ideas][project-ideas] and reach out to us
on [zulip][roc-zulip]! These projects may be suitable for academic theses, internships,
independent research, or just valuable projects to learn from and improve Roc with.

## Building from Source

Check [Building from source](../BUILDING_FROM_SOURCE.md) for instructions.

## Glue Code Generation

Roc platforms use generated glue to connect Roc values to host-language code in
C, Zig, and Rust. The `roc glue` command compiles a platform, reads the checked
type, layout, and ownership metadata emitted by the compiler, and runs a glue
script such as `CGlue.roc`, `ZigGlue.roc`, or `RustGlue.roc` to generate the
host-facing interface.

Glue exists so platform authors can depend on generated, idiomatic helpers
instead of hand-writing Roc ABI layout, ownership, and refcount logic. This also
gives Roc a path to evolve the ABI: consumers regenerate glue rather than
maintaining private bindings to compiler internals.

For the glue architecture, generated-helper contract, and ABI risk register,
see [src/glue/README.md](../src/glue/README.md).

## Build Step Names

Build steps follow a build/run split:

- `build-*` steps compile, install, generate files, or prepare inputs.
- `run-*` steps execute tools after their build inputs are ready.
- `run-check-*` steps run checks.
- `run-test-*` steps run tests.

Do not add duplicate alias steps. When adding CI or MiniCI coverage, wire prep
work into a `build-*` step and add that step to `build-ci`; add the executable
test or check as a leaf `run-*` step.

## Running Tests

Most contributors should run MiniCI before pushing their code:

```sh
zig build minici
```

MiniCI is the local orchestrator for the CI-shaped set of checks and tests. It
first builds the inputs behind `build-ci`, then runs the leaf `run-check-*` and
`run-test-*` jobs with separate logs and report entries. It actually runs the
tests; it does not just build them.

### Test prerequisites

Only the JavaScript cell tests in `run-test-repl-wasm` require
[Node.js](https://nodejs.org/) **22.7.0 or newer**, available as `node` on your
`PATH`. Node.js is not required to use Roc, build the compiler, or develop Roc
in general. MiniCI includes this test, so running MiniCI also requires Node.js
for this test alone.

This version is needed because the test imports a `.js` ES module without a
`package.json` declaring its module type; Node.js 22.7.0 enabled
[module syntax detection by default](https://nodejs.org/download/release/v22.7.0/docs/api/packages.html#syntax-detection).
Check your version with `node --version`. To run just these JavaScript tests
from the repository root:

```sh
node --test test/repl-wasm-test/cells.test.mjs
```

The `run-test-cli` job includes the glue test suite, which compiles generated
Rust glue for the `wasm32` target. Install a Rust toolchain (via [rustup]) with
the WebAssembly target so those cases can build:

```sh
rustup target add wasm32-unknown-unknown
```

Without it, the glue cases fail with `error[E0463]: can't find crate for std`
(`the wasm32-unknown-unknown target may not be installed`).

On Linux, `run-check-glue-abi` and `run-test-cli-glue-arm32` also compile
generated Rust glue for 32-bit Arm, so add that target too:

```sh
rustup target add armv7-unknown-linux-musleabihf
```

On Linux, MiniCI also builds arm32 programs and tests and runs them under
`qemu-arm-static`, so install it (`qemu-user-static` on Debian and Ubuntu). The
largest of those compiles needs about 21 GB of memory. `--minici-fast` skips
these jobs.

After each run, MiniCI writes a report directory:

- `zig-out/minici/index.html` is a static dashboard you can open directly in a
  browser. It shows the run timeline, failures, job details, slowest harness
  cases, and per-case timing for harness-backed tests.
- `zig-out/minici/report.json` is the machine-readable run summary. It contains
  `schema_version`, `run_started_unix_ms`, `build_ci`, and `jobs`. Each result
  includes `status`, `start_ns`, `end_ns`, `duration_ns`, `log_path`, `command`,
  and `stats_path`.
- `zig-out/minici/logs/*.txt` contains captured stdout and stderr for each
  build, check, and test job.
- `zig-out/minici/raw/*.json` contains harness runner statistics for jobs with a
  `stats_path`. These files include `runner`, `summary`, and `events` with case
  names, statuses, timings, worker indexes, parent ids, and per-stage details.

Agents and scripts should read `zig-out/minici/report.json` first, then follow
`log_path` for raw command output and `stats_path` for per-case statistics. If a
job fails, rerun the failed command from the report or from MiniCI's terminal
hint.

For focused local iteration, use the fast host-only debug loop as your primary
workflow (`-Dhost-only` builds only host-target compiler objects, host bitcode,
and host test platforms, skips cross-target CLI cases, avoids copying the binary
into `zig-out/bin/roc`, and on Linux glibc links bundled LLVM/LLD once into a
cached `libroc_llvm_deps.so`):

```sh
zig build roc-debug
zig build roc-debug -Dhost-only -Dincremental --watch   # live ~1 s incremental loop
zig build run-test-cli -Dhost-only -- --suite echo --filter "case name"
zig build minici -- --minici-fast
zig build run-test-zig -- --test-filter "name of test"
```

Reserve full `zig build minici` (and `zig build roc`) for cross-target/wasm/release
changes and final verification before opening a PR.

## Contribution Tips

- If you've never made a pull request on github before, [this](https://www.freecodecamp.org/news/how-to-make-your-first-pull-request-on-github-3/) will be a good place to start.
- You can find good first issues [here][good-first-issues]. Once you have gained some experience you can take a look at the [intermediate issues](https://github.com/roc-lang/roc/issues?q=is%3Aopen+is%3Aissue+label%3A%22intermediate+issue%22).
- It's a good idea to open a draft pull request as you begin working on something. This way, others can see that you're working on it, which avoids duplicate effort, and others can give important feedback sooner rather than later. Click the button "ready for review" when it's ready.
- The [Glossary](../Glossary.md) file explains terms commonly used in the compiler.

### Bidirectional source controls

MiniCI rejects literal Unicode `Bidi_Control` characters in tracked text,
filenames, and symlink targets to protect against CVE-2021-42574. Run the gate
locally with `zig build run-check-source-bidi`. It scans bytes even in malformed
UTF-8 or NUL-containing text and recognizes UTF-16/32 byte order marks. Known
binary extensions are listed explicitly in `ci/check_source_bidi.zig`; changes
to that list need review. The gate has no inline suppression syntax.

Construct security test inputs with escaped code points, rather than placing
invisible controls in fixtures. Roc strings can use `\u(202E)`; Zig tests can
use `\u{202E}`. Ordinary Arabic and Hebrew text is allowed. Enable your editor's
invisible-character warnings when reviewing Unicode changes. Remove a reported
control from comments, or explicitly escape it in a literal when it is intended
as runtime data; `roc fmt` refuses to rewrite affected source.

### Predicates shared across compiler phases

When one phase publishes a classification that a later phase consumes with its
own hand-enumerated switch (for example, which checked expression kinds can be
marked divergent), the two must not be kept in agreement by hand. Prefer one
shared predicate that both phases call, as `pattern_refutability.zig` and
`exhaustiveness_context.zig` do. When the consumer's switch has to stay
separate, put the classification in one comptime-callable function next to the
producer, make the consumer's arms check it at compile time, and add a parity
test that drives the producer over every variant (enumerated from the type
itself) and compares its answer with the classification, naming the variant
that drifted. `checkedExprDivergence` in `src/check/checked_artifact.zig` and
its "checked divergence parity" tests are the reference example.

### Debugging tips

If you need to do some debugging, check out [our tips](../devtools/debug_tips.md).

### Code coverage

To measure eval interpreter code coverage and find untested code paths, see the [eval coverage guide](eval_coverage.md).

### Commit signing

All your commits need to be signed [to prevent impersonation](https://dev.to/martiliones/how-i-got-linus-torvalds-in-my-contributors-on-github-3k4g).  
Check out [our guide for commit signing](../devtools/signing.md).

<details>
<summary>⚠️ Tip for NixOS users</summary>

On NixOS pinentry can cause problems, the following setup works well for those with a KDE desktop. From `/etc/nixos/configuration.nix`:
```
programs.gnupg.agent = {
    enable = true;
    pinentryFlavor = "qt";
    enableSSHSupport = true;
  };
```
</details>

<details>
<summary>Forgot to sign commits?</summary>

:exclamation: Make sure [to set up signing on your device](devtools/signing.md) first, then continue below.

You can view your commits on github, those without the "Verified" badge still need to be signed.
If any of those is a merge commit, follow [these steps](https://stackoverflow.com/a/9958215/4200103) instead of the ones below.

If you have only one commit, running `git commit --amend --no-edit -S` would sign the latest commit 🚀.

In case you have multiple commits, you can sign them in two ways:
 1. Switching to interactive rebase mode and editing the file:
       - Enter into interactive mode, by running `git rebase -i HEAD~n` where `n` is the number of commits up to the most current commit you would like to see.
       - This would display a set of commits in a text file like below:
           ```
           pick hash2 commit message 2
           pick hash1 commit message 1
           ```
       - On a new line below a commit you want to sign, add `exec git commit --amend --no-edit -S`. Do this for all your unsigned commits.
 2. Or run git rebase recursively:
       - Find the oldest commit you want to sign, using the `git log --show-signature` command. 
       - Run the command `git rebase --exec 'git commit --amend --no-edit -n -S' -i HASH` which would sign all commits up to commit `HASH`.

If you already pushed unsigned commits, you may have to do a force push with `git push origin -f <branch_name>`.

</details>

## Can we do better?

Feel free to open an issue if you think this document can be improved!

[roc-zulip]: https://roc.zulipchat.com
[rustup]: https://rustup.rs
[good-first-issues]: https://github.com/roc-lang/roc/issues?q=is%3Aopen+is%3Aissue+label%3A%22good+first+issue%22
[project-ideas]: https://docs.google.com/document/d/1mMaxIi7vxyUyNAUCs98d68jYj6C9Fpq4JIZRU735Kwg/edit?usp=sharing
