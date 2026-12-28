# Custom Iter and Stream checks

Run the five checks from the repository root.

```sh
python3 ci/builtin_oracles.py --roc zig-out/bin/roc --smoke iterCustom streamCustomCollect streamCustomBadHint streamCustomLazyMap streamCustomLeaks
```

Each app accepts generated lists of up to 80 strings. The property checks
decoded inputs again and enforces 256 UTF-8 bytes per item. Examples include
repeated values, empty strings, multibyte text and multiple references to
the same long string. After every run, a separate byte copy of each
original string verifies that the source survived unchanged.

## What is observed

* `iterCustom` compares direct collection, mapped collection and a manual
  walk against the original list and source indices. An iterator's known
  size is an upper bound. Inputs that violate the caller's promise are
  outside the contract.
* `streamCustomCollect` and `streamCustomBadHint` check every value, its
  index and the countdown before each step. A stream can outlive its
  reservation. After the first excess item, the expected hint is
  `Err(Unknown)`. Both apps count actual advance callbacks, including the
  final call for `Done`. Repeating the last pull must still give `Done`.
* `streamCustomLazyMap` forbids callbacks during construction and hint
  inspection. It requires one advance per item, one extra advance only
  when demand passes the end, and one transform per active layer per
  emitted item. Expected strings use an independent table of suffixes.
* `streamCustomLeaks` checks all emitted values from the finite, infinite
  and terminal-error producers. It compares live allocations before and
  after dropping the result of each scenario. A failure at exactly the
  source length still emits one error followed by the terminal state.

## Mutation witnesses

The unmodified result must pass before the property accepts a specific
failure from the same checker. These goals appeared in the migration smoke
reports for all applicable targets.

| Input | Fault | Required rejection |
| --- | --- | --- |
| Two identical payloads | repeat the previous index | WrongIndex |
| Singleton | drop the last entry or change its payload | WrongLength or WrongValue respectively |
| Known length, first pull | retain the initial hint | WrongHint |
| 80 items | copy every prefix of 32-byte records | OverBudget |
| One slot short | stop at the reservation | WrongLength |
| Short demand with maps | emit one extra value or omit the transforms | PulledTooFar or ChangedItems respectively |
| Demand past end | omit the terminal observation | WrongEnd |
| Heap-backed collection | observe the actual result while still retained | Retained |
| Finite prefix or terminal error | add an extra item or drop the error | ChangedOutput |

The budgets cover step closures and geometric list growth, plus space for
the advertised reservation. Construction and driving a lazy map are
separate measurements. The growing infinite producer appends to a shared
list on each advance, so its budget includes the copied state. The
terminal-error benchmark keeps that producer-specific cost separate.

## Local growth check

Use `--bench` with the same target names on a host with instruction
counters. The migration used Linux x86-64, ReleaseFast compiler
`1d6190c3fd`, roc-star 0.10.0, applications built with
`--opt=speed --debug` and doubling sizes from 64 through 4096. The linear
limit applies to fixed-size items and a fixed number of mapping layers.

To reproduce the planted regression, replace `run: List.from_iter` in a
temporary copy of `iterCustom.roc` with this all-pairs rank calculation.

```roc
run: |iterator| {
    items = List.from_iter(iterator)
    var $sum = 0.U64
    for item in items {
        for other in items {
            if other.index < item.index {
                $sum = $sum + 1
            }
        }
    }
    $sum
},
```

The original passed its linear bound. The extra scan drove instruction
growth above linear and the command exited with code 1. Allocation growth
stayed linear, so the byte checks alone would have missed this change.
