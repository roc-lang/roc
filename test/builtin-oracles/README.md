# Builtin oracles

Each application under `targets/` checks one builtin, or one small family of
builtins, in an optimized program compiled by the compiler under test. A
target states the builtin's contract as a [roc-star](vendor/README.md)
property: an independent reference result, the ownership of every input and
output, and allocation limits. These checks cover how builtin implementations
interact with ARC, specialization and code generation, which Zig unit tests of
a builtin alone cannot see.

## Running

```sh
zig build roc -Doptimize=ReleaseFast -Dstrip=false
python3 ci/builtin_oracles.py --smoke                 # every routine target
python3 ci/builtin_oracles.py --smoke --deep          # include *Deep stress targets
python3 ci/builtin_oracles.py --smoke listConcat      # selected targets
python3 ci/builtin_oracles.py --replay input.bin strFromUtf8
python3 ci/builtin_oracles.py --bench listConcat      # growth workloads, local only
python3 ci/builtin_oracles.py --fuzz --time 60 listConcat
python3 ci/builtin_oracles.py --roc-star ../roc-fuzz/platform/main.roc --smoke
python3 ci/builtin_oracles.py --coverage              # the coverage listing
python3 ci/test_builtin_oracles.py                    # negative tests of the gates
```

`--roc` selects another compiler and `--jobs` limits how many targets build
and run at once. By default, the runner resolves roc-star and rocsat from the
archives in `vendor/` with `--replace-dep`, so it needs no network access;
`--roc-star <path>` overrides the vendored `roc-star` dependency with a local
`main.roc` file or platform directory (while keeping `rocsat` from `vendor/`).
It builds every target with `--opt=speed` and writes reports (including
`summary.txt`, `build.txt`, and per-target wall-clock `timings.tsv`) to
`.zig-cache/builtin-oracles/reports`. A failure prints the end of the build and
run logs and the command that reproduces it.

Smoke is deterministic and budgeted to stay fast across the full suite. It
runs each target's `check` command, which executes every declared example and
requires every declared coverage goal, and then replays the target's original
seed from `inventory.txt`. A target fails smoke when it declares no examples,
leaves a goal unreached, rejects an example, records an incomplete measurement,
declares no `mutant:` goal, or crashes, leaks or times out. Every
`inventory.txt` row names a target, its application and its seed in
hexadecimal, and the runner rejects an application missing from the inventory.

Expensive checks are kept out of routine `--smoke` via explicit gates:
* **`--deep` (`*Deep` targets):** Targets whose `inventory.txt` name ends in
  `Deep` (e.g. `targets/**/*Deep.roc`) are excluded when running all targets
  under `--smoke`, `--fuzz`, or `--bench` unless `--deep` is passed (or the
  target is named explicitly on the CLI). Place deep queued-teardown stress,
  large stack/TRMC chains, or large exhaustive grids in `*Deep` targets.
* **`--bench`:** Runs `Bench.workload` and `Bench.in_place` asymptotic scaling
  workloads locally (`--smoke` skips `Bench` execution).
* **`--fuzz`:** Runs coverage-guided exploration (`roc-star explore`) for
  multi-step and boundary discovery beyond deterministic smoke examples.

Each run records per-target `build_s`, `check_s`, `replay_s`, and `total_s`
quietly in `timings.tsv` inside the report directory. Per `AGENTS.md`, evaluate
suite timings and `--bench` results only with an optimized `ReleaseFast`
compiler build (never benchmark or report timings from a Debug compiler).

Coverage-guided exploration and long campaigns are not part of PR CI. See
[roc-lang/roc-compiler-fuzz#21](https://github.com/roc-lang/roc-compiler-fuzz/issues/21).

## Coverage listing

`coverage/*.txt` says how the suite covers every public builtin function,
constants included. The files group functions by family, and a function may
appear in several of them. Each line is one of:

* `Qualified.name target1,target2`: these targets cover the function.
* `Qualified.name - reason`: the file excludes the function for the concrete
  reason given, such as another family's file covering it or no Roc code
  being able to reach it.
* `context:name target1,target2`: these targets compose the delivery context
  `name`. It is not a function.
* `# ...`: a comment.

A name is the function's path below `Builtin`, such as `Str.concat`,
`Encoding.Json.encode_bool` or `Crypto.BLAKE3.Digest.from_hex`. The types
under `Num` (the number and SIMD types, `Numeral` and `Range`) are written
without `Num.`, as Roc code names them: `U8.plus`, `Numeral.is_negative`.

`--coverage` checks the listing against `roc docs --builtins` of the compiler
under test. The public functions are exactly the values those docs document:
internal types such as `Encoding.JsonEncoding`, and the helpers
`Builtin.roc` declares outside the `Builtin` type, are absent and must not be
listed. The check fails when a public function is listed in no file, a line
names a function the docs do not document or a target missing from
`inventory.txt`, a line has neither form, an exclusion has no reason, or a
file lists a function twice. CI runs it before smoke. Adding a public builtin
therefore needs a coverage line in the same change.

## What a target checks

* **Reference.** Expected results come from an independent model that does not
  call the builtin under test, such as an insertion sort, a linear list of
  pairs for `Dict`, or a scalar decoder for UTF-8.
* **Generators.** Inputs compose small typed pieces at random. A target does
  not enumerate handwritten scenarios.
* **Examples.** Named deterministic examples cover the boundaries: empty
  inputs, each width, SIMD chunk edges, and every error class.
* **Goals.** `Star.mark!` and `with_goals` show that each significant case ran.
* **Storage shape.** Logically equal inputs differ in ownership. Targets build
  unique, shared, sliced, spare-capacity and refcounted-element inputs inside
  the property, keep aliases alive past the operation, and compare them with
  independent snapshots.
* **Allocations.** `Star.measure!` wraps only the operation under test, never
  input preparation or the reference. A limit is a ceiling ("at most") unless
  an exact count is the contract.
* **Growth.** `Bench` workloads describe the expected complexity. They run
  locally with `--bench`, not in PR CI.
* **Mutants.** Each `mutant:` goal applies a realistic defect to a copy of the
  result, and the target requires its own properties to reject it on an input
  where the real result passes. A crash, rejection or timeout does not count
  as detection.
* **Crash contracts.** Integer overflow and division-by-zero traps are verified
  under isolated child processes via `Star.expect_crash!` (e.g. `intAddSub`,
  `intDivide`, `intTimes`).
* **Paired symbolic proofs.** Bit-vector identities (e.g. `intBits`) pair a
  certified `Solve.Prop` / `Solve.prove_and_check_derived` proof with a derived
  compiled-code cross-check inside a `Star.spec_suite`.

## Maintenance

* Keep routine `--smoke` targets fast and lean: reference models and default
  generators should stay small and linear (no quadratic $O(N^2)$ model loops,
  multi-thousand-node teardown chains, or huge exhaustive grids in default
  `check`). Route genuinely expensive workloads to `*Deep` targets (`--deep`),
  `Bench` (`--bench`), or coverage-guided fuzzing (`--fuzz`).
* Never weaken an assertion, skip inputs or add an accommodation to get past a
  compiler defect. Fix the compiler, and give the fix its own regression test
  outside this suite.
* Raising an allocation ceiling needs a justification in review. Prefer a
  ceiling that permits a legitimate optimization to one that pins the current
  implementation.
* Keep a minimized input for every defect a target finds as a named example,
  shrunk to the smallest input that preserves boundary coverage.
* A change to a generator must not drop a coverage goal.

## Provenance

The initial targets, helper modules, Set model and replay seeds come from
[roc-star at 8ab3995](https://github.com/lukewilliamboswell/roc-star/tree/8ab3995a06f134e972a1f79a651f1b283d0eb4db/tests),
under the [MIT license](LICENSE).
