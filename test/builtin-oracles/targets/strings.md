# String properties

Run a single property and its original seed from the repository root.
The second command runs only its size series.

```sh
python3 ci/builtin_oracles.py --smoke strSplit
python3 ci/builtin_oracles.py --bench strSplit
```

`TextProbe` decodes up to 1,024 bytes per string with roc-star's
capacity-varying generator. The properties enforce that same limit on
decoded examples. They snapshot the source through its byte iterator,
build views with retained bytes on both sides, and inspect the entire
backing string again after the operation. The 23- and 24-byte examples
straddle the inline limit on 64-bit hosts.

| Target | Independent model | Distinguishing cases |
| --- | --- | --- |
| strConcat | Append byte lists and check both retained operands | Dropped, duplicated and swapped operands, write through a live alias, self and interior overlap |
| strRepeat | Check the product length and each byte at its index modulo the pattern length | Zero, identity, 512 copies, one copy too few, byte fill and an incorrectly aligned final partial doubling |
| strSplit | Scan bytes left to right and compare each field, including empty ones | Empty delimiter, skipped split that still rejoins, lost empty fields, reordered fields and overlapping matches |
| strStartsWith, strEndsWith | Compare bytes at the selected offset after a length check | Empty or overlong needle, wrong end, interior match and ignored final byte |
| strIsEmpty | Check presence of bytes in the snapshot and agreement with byte count | Reserved empty, blank, leading NUL and a 256-byte string |
| strTrim, strTrimLeft, strTrimRight | Scan forward for the first and last nonspace bytes | Wrong end, ASCII only, deleted interior space, removed zero-width space and wrong slice offset |

The trim fixtures exercise Unicode White_Space plus U+200E and U+200F,
which Roc also trims. U+200B and U+FEFF remain content. The reference
matches UTF-8 sequences directly. It never calls a trim function.
Two-sided trim is also checked against the composition of the one-sided
operations. Split retains the rejoin check as a second property.

The legacy seed for `strEndsWith` uses the empty suffix. The `strSplit`
seed contains no match for the decoded separator. Named examples force
positive and negative cases for both. The `strConcat` seed decodes to
`Hello` and `, 世`, while `strRepeat` repeats `ab` 260 times.

## Storage and scaling

Only the operation is measured. The checks count allocations and
reallocations together, and bound requested bytes independently.

* Predicates and trim allocate nothing. The trim targets test retained,
  interior and uniquely owned inputs separately.
* Concatenation into reserved space or an inline result allocates nothing.
  A growing result can request one buffer with room for the initial
  64-byte capacity or twice the final size, plus one header word.
* Repeat allocates nothing for inline output, including zero copies.
  Heap output gets one request for the payload and one header word.
* Split gets one request for 24 bytes per field and two header words.
  Heap-backed fields must share storage. The property reads them after
  the unique source goes out of scope.

Each 24-byte boundary witness also measures a separate triangular series
of prefix copies. The same budget checker must report excess bytes.
Allocating operations additionally get a pair of tiny requests within
the byte ceiling that must fail on call count. Each semantic or resource
mutation is credited only on its expected diagnosis after a passing
control. On the initial ReleaseFast compiler at `1d6190c3`, the nine
optimized targets passed all 102 examples and nine seed replays. All
104 goals were explicitly marked, including 55 mutant rejections.

Local workloads double from 256 to 32,768 bytes or repetitions.
They check a constant ceiling for emptiness and linear ceilings for
the other operations. The edge workloads compare an entire matching
needle. Split tests dense and missing fixed-width delimiters separately.
Timing stays outside smoke.
