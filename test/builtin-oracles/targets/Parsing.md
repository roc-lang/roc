# Numeric and JSON oracles

From the repository root, pass one or more inventory names to the driver.
Each smoke invocation runs named inputs and the original entropy seed. A
goal beginning with `mutant:` records that a deliberately corrupted result
failed the same check and for the expected reason, after the original passed.

```sh
python3 ci/builtin_oracles.py --roc zig-out/bin/roc --smoke strToI128 strToF32 jsonToStr numPrefixFloat
python3 ci/builtin_oracles.py --roc zig-out/bin/roc --replay finding.bin numPrefixAlloc
python3 ci/builtin_oracles.py --roc zig-out/bin/roc --bench strToU64
```

## Inputs and ownership

The whole-number generator mixes bounded byte lists, rendered integers,
complete signed scientific literals and compositions of individual numeric
tokens. Malformed UTF-8 becomes replacement characters for the string APIs.
The prefix targets additionally parse the original bytes, including invalid
UTF-8 tails. The property checks decoded lengths even when the input came
directly from a saved example.

Whole-number and float tests measure both a retained string and an
independent copy. The prefix ownership target checks exact token boundaries
when the input is retained and after its last other reference is dropped.
A chain of string parses steps over one complete Unicode delimiter at a
time. The byte-list chain instead skips one byte between numbers.

## Reference calculations

* The ten integer widths share a grammar scanner and checked magnitude
  accumulator in [NumText](numFromStrPrefix/NumText.roc). The whole-input
  tests cover the minimum, maximum, both adjacent rejections in decimal and
  hexadecimal, negative zero, radices, separators, powers and trailing junk. A prefix can be valid even
  when a whole number is invalid. A valid token that exceeds the requested
  width has a distinct prefix error from a missing token.
* Dec tests scale the coefficient to a signed count of attoseconds using
  digit lists. Extra zeros may be exact. Any discarded nonzero digit is a
  failure to represent that input. JSON adds a signed 64-bit exponent limit.
* [FloatOracle](numFromStrPrefix/FloatOracle.roc) tests the proposed result
  by constructing its *exact* rounding interval. A finite nonnegative IEEE
  number with integer significand `m` and exponent `e` has upper midpoint
  `(2m + 1) * 2^(e - 1)`. The midpoint below it belongs to the previous
  bit pattern, including at changes in precision. Negative exponents are
  converted to decimal with powers of five. Hexadecimal inputs use binary
  digits directly. The comparisons check ties to even, subnormals, signed
  zero and overflow without another floating-point parser or a tolerance.
  NaN tests compare the canonical bits returned by Roc.
* JSON numbers use [JsonGrammar](numFromStrPrefix/JsonGrammar.roc) to trim
  exactly the four JSON whitespace characters and reject extra syntax such
  as `+`, `_` and base prefixes. The U64 and Dec oracles independently
  compute the value. The cross-type JSON target additionally checks the
  relationship to the ordinary numeric parser and re-encoding.
* The JSON string model copies literal UTF-8, handles simple escapes and
  groups consecutive Unicode escapes into a UTF-16 byte sequence. Strict
  UTF-16 decoding independently checks surrogate pairing. Every successful
  result also undergoes an encode/decode round trip.

## Cases that distinguish faulty implementations

| Target | Witness | Deliberate change |
| --- | --- | --- |
| strToI* and strToU* | one above maximum | accept a wrapped zero |
| strToI* and strToU* | hex above maximum | wrap a radix accumulator |
| strToI*, strToU* and strToDec | 1e39 | wrap while scaling by the exponent |
| strToI* and strToU* | 010 | read a leading zero as octal |
| strToDec | 1e-19 | truncate instead of rejecting |
| strToDec | 0.0000000000000000001 | truncate a nineteenth fractional digit |
| strToF32 and strToF64 | minimum subnormal | flip the low bit |
| strToF32 and strToF64 | negative zero | discard the sign |
| strToF32 and strToF64 | 1e4294967297 | wrap a 32-bit exponent accumulator |
| strToF32 and strToF64 | 0.000…1e338 | reject a literal exponent past the format's range |
| jsonToU64, jsonToDec, jsonToStr | trailing data | discard a non-whitespace suffix |
| jsonToU64, jsonToDec, jsonToStr | long valid | copy the entire document once per byte |
| jsonNumberPrefix | 1_0 | allow a Roc-only separator |
| numPrefixInt, numPrefixFloat, numPrefixDec | 42 followed by a duck emoji | consume one extra UTF-8 byte |
| numPrefixAlloc | shared heap suffix | copy the suffix or change the backing store |
| numPrefixRoundTrip | negative zero and a tail | discard the sign, terminator or tail |

The numeric parsers must make no allocation, even for invalid data. JSON
decoding keeps the original allocation-count bound and adds a linear bound
on requested bytes. The measurements exclude construction, reference work
and mutant checks. A byte ceiling does not detect repeated reads of the same
buffer, so each application also includes a local size-series benchmark.
The zero-padded numbers force a full scan without overflowing. The suffix
workloads separate parsing a fixed-length prefix from growing its borrowed
remainder. Time or instruction growth is assessed only in local benchmarks.

## Checking the growth limits

Run `--bench strToU64 numPrefixRoundTrip` on Linux with hardware
instruction counting enabled. The migration checks used x86-64, ReleaseFast
compiler `1d6190c3fd`, roc-star 0.10.0 and applications built with
`--opt=speed --debug` (symbols enabled, no coverage instrumentation).
Each comparison used identical doubling sizes from 128 through 8192.
Both original benchmarks exited successfully. The changes below were
tested in temporary copies, each with the same driver and flags.

* The ordinary zero-padded `strToU64` workload measured linear instruction
  growth. To reproduce the quadratic control, replace `run: parse` in
  `WholeNumber.roc` with this function. Re-parsing every prefix violated
  `Linear` with an instruction growth exponent of 1.99 and exit code 1.

  ```roc
  run: |s| {
      var $count = 0.U64
      for i in (0.U64).until(s.count_utf8_bytes()) {
          prefix = s.drop_last_bytes(i) ?? crash "digit boundary"
          match parse(prefix) {
              Ok(_) => { $count = $count + 1 }
              Err(_) => {}
          }
      }
      $count
  },
  ```

* The `numPrefixRoundTrip` benchmark measured constant instruction count.
  Replace `run: U64.from_str_prefix` with the following function to scan
  the entire suffix. The measured growth was linear, violating `Constant`
  with exit code 1.

  ```roc
  run: |s| {
      result = U64.from_str_prefix(s)
      result.map_ok(|v| v.rest.to_utf8().count_if(|b| b == 'a'))
  },
  ```

These controls exercise the two limits. A result without a growth
classification gives no evidence for either bound.
