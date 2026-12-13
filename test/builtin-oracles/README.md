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
python3 ci/builtin_oracles.py --smoke                 # every target
python3 ci/builtin_oracles.py --smoke listConcat      # selected targets
python3 ci/builtin_oracles.py --replay input.bin strFromUtf8
python3 ci/builtin_oracles.py --bench listConcat      # growth workloads, local only
python3 ci/test_builtin_oracles.py                    # negative tests of the gate
```

`--roc` selects another compiler and `--jobs` limits how many targets build
and run at once. The runner resolves roc-star and rocsat from the archives in
`vendor/` with `--replace-dep`, so it needs no network access. It builds every
target with `--opt=speed` and writes reports to
`.zig-cache/builtin-oracles/reports`. A failure prints the end of the build and
run logs and the command that reproduces it.

Smoke is deterministic. It runs each target's `check` command, which executes
every declared example and requires every declared coverage goal, and then
replays the target's original seed from `inventory.txt`. A target fails smoke
when it declares no examples, leaves a goal unreached, rejects an example,
records an incomplete measurement, declares no `mutant:` goal, or crashes,
leaks or times out. Every `inventory.txt` row names a target, its application
and its seed in hexadecimal, and the runner rejects an application missing
from the inventory.

Coverage-guided exploration and long campaigns are not part of PR CI. See
[roc-lang/roc-compiler-fuzz#21](https://github.com/roc-lang/roc-compiler-fuzz/issues/21).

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

## Maintenance

* Never weaken an assertion, skip inputs or add an accommodation to get past a
  compiler defect. Fix the compiler, and give the fix its own regression test
  outside this suite.
* Raising an allocation ceiling needs a justification in review. Prefer a
  ceiling that permits a legitimate optimization to one that pins the current
  implementation.
* Keep a minimized input for every defect a target finds as a named example.
* A change to a generator must not drop a coverage goal.

## Provenance

The initial targets, helper modules, Set model and replay seeds come from
[roc-star at 8ab3995](https://github.com/lukewilliamboswell/roc-star/tree/8ab3995a06f134e972a1f79a651f1b283d0eb4db/tests),
under the [MIT license](LICENSE).
