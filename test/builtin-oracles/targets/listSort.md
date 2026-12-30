# Sort properties

Run a specific target from the repository root with the compiler built from
this checkout.

```sh
python3 ci/builtin_oracles.py --smoke listSortWideElements
python3 ci/builtin_oracles.py --bench listSortWideElements
```

The examples straddle the 32-item scratch-buffer threshold
(`sort_scratchless_len`) and the 16-item insertion-sort threshold
(`sort_small_len`) in `src/build/roc/Builtin.roc`. They also include empty and
singleton lists, and lengths on both sides of 96 and 132 items, which take
several rounds of splitting. The examples are encoded
and then decoded as runtime inputs. The property constructs slices, retained
aliases and spare capacity after decoding.

| Target | Independent check | Distinguishing cases |
| --- | --- | --- |
| listSortNumbers, listSortReversed | Insert into a separate buffer in ascending or descending order | Zero, maximum, repeated values and distinct extremes |
| listSortAliasing | Compare with insertion sort and re-read the entire source against its snapshot | Nonzero offsets, clamped windows, shared inputs and unique spare capacity |
| listSortBy, listSortByReversed, listSortWith, listSortWithReversed | Check each item by its original position, then check adjacent keys and tie positions | Mixed keys, all ties and distinct keys in both directions |
| listSortInconsistentCmp | Check that each original position occurs once with its original value | Both operands compare before each other. Swapping the output pair must remain valid |
| listSortPatterns | Recompute each key from its position, then check stable ordering | Eight 2,000-item shapes including sawtooth and organ pipe |
| listSortStrings | Compare the byte iterator comparator against materialized UTF-8 byte pairs | Equal strings, Unicode, prefixes, 23/24-byte storage boundary and long heap-backed runs |
| listSortWideElements | Verify every record field and its original index, then check stable ordering | Direct 96-byte items and indirectly permuted 104-byte items |

`SortIndexed` tests length, original position, content and multiplicity
before ordering. Its deterministic mutants drop an item, invent an index,
duplicate an item, corrupt a payload, and swap an ordered or tied pair.
Each mutant must trigger its specific diagnosis. A goal records the kill
only after the unmodified result passes the same checker.
`SortNumbers` tests a shorter list, swapped extremes and a duplicated
extreme against the independently built result. Its word-boundary
example also rejects an order by the low 32 bits, and its two-item
pairs reject returning the input unchanged. `SortKeys` keeps the whole
value as the key for a zero modulus, so a key comparison that drops the
high word fails on its wide-key example. The aliasing target also
feeds the reordered result to its retained-source check to simulate a
write through an alias.

The allocation window encloses only the sort. `SortProbe` permits one
scratch buffer above the insertion-sort threshold, a copy for a shared or
sliced list, index storage for wide items, and decoration and extraction
buffers for key projection. It bounds calls and requested bytes separately,
including room for two header words per allocation. A separate control at
length 132 builds every prefix length and must violate the byte ceiling.
A five-prefix control stays within the byte budget but exceeds the call limit.

Local benchmarks double the size across seven cases. They use
`Bench.in_place` to hand over unique storage and `Bench.workload` to retain
an alias intentionally. Only the operation is timed. The ordinary growth
ceiling is N log N, with a linear ceiling for detecting an ascending run.
