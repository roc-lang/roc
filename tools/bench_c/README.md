# Head-to-Head C vs. Roc Benchmark Suite (`tools/bench_c/`)

Compares Roc (built by a `ReleaseFast` compiler) against two C versions of 16 workloads:

- **`c_idiomatic/`** (`clang -O3`): straightforward C using the standard library (`malloc`/`free` per node, `qsort`, `snprintf`, `strtok_r`/`strtoll`).
- **`c_tuned/`** (`clang -O3 -march=native -flto`): the same problem with the source changed where a C programmer chasing speed would change it. For about half the workloads there is nothing to change and the tuned source is the idiomatic algorithm; the table below says which.

This is harness revision 2. Entries it writes are marked `(harness rev 2)` and are not comparable with earlier entries in the log, which used raw wall-time ratios and smaller problem sizes.

## What the numbers mean

- **Net time is the primary number.** Each timed sample is the wall time of a whole process, and an empty process costs about 2 ms here. Every round also times a no-op C binary and a no-op Roc app, and the harness reports `net = median(wall) - median(no-op of the same toolchain in the same rounds)`. Ratios and geomeans use net times.
- **Raw wall time is secondary.** It is printed in a second table as min / median / max. Raw ratios are pulled toward 1.0 by the process start cost, more so the shorter the workload.
- **Interleaving.** A round runs each variant once (no-op C, C idiomatic, C tuned, no-op Roc, Roc); the order rotates every round. Default is 15 rounds (`--runs`).
- **Spread.** Each net cell shows `±` = (MAD of the wall samples + MAD of the no-op samples) / net.
- **Too short.** A ratio whose C net time is under 5 ms (`--min-net-ms`) is marked `†`. At 5 ms, the few tenths of a millisecond by which a no-op median moves between samples is under roughly 5-10% of the denominator; below that the ratio is mostly noise. Two geomeans are reported: all workloads, and measurable ratios only.
- **Secondary Roc opt levels** (for example `--opts speed,dev`) are timed in a separate short pass and appear only in the raw table.

## What is checked before a number is reported

- **Compiler identity.** The log header records the roc binary's path, modification time and reported version. The harness refuses to run when the version is not `release-fast-<commit>`, when that commit is not `HEAD`, or when `src/`, `build.zig` or `build.zig.zon` have uncommitted changes. `--allow-stale-compiler` runs anyway and writes the mismatch into the log header. The harness never rebuilds the compiler.
- **Environment.** Every timed or verified child gets exactly `LC_ALL=C PATH=/usr/bin:/bin`, nothing inherited. The header prints that environment, the allocator-relevant variables in it, and any allocator-relevant variables (`Malloc*`, `MALLOC_*`, `DYLD_*`, `LD_*`, `GLIBC_TUNABLES`) that were in the caller's environment and withheld. This matters: with `MallocNanoZone=0` inherited, Roc `binary_trees` runs about 1.7x slower, idiomatic C about 1.25x slower, and tuned C the same. To measure under such a setting on purpose, pass `--child-env KEY=VALUE`; it is recorded.
- **Output agreement.** Each binary is run with the default input and with a perturbed input (three extra `argv` entries; every C program adds `argc - 1` to its size or seed, and the Roc host passes a string of that length which every Roc program adds to the same quantity). Outputs are compared against `c_idiomatic`. The `Agree` column reads `exact` (identical stdout), `tol <rel> (<targets>)` (float workloads only, relative difference under `1e-6`), or `DIFF`. The two float workloads agree only within tolerance for Roc: Roc prints the shortest round-trip decimal where C prints `%.15g`, and clang contracts `a * b + c` into a fused multiply-add on arm64 by default.
- **Runtime inputs on both sides.** No Roc workload ignores its input, so the Roc compiler cannot evaluate a size-dependent input at compile time while C computes it at run time. (In revision 1 the Roc sort binary contained the pre-built unsorted list.)

## Workloads

"Tuned differs?" compares the two C sources. "No" means the tuned file is the idiomatic algorithm with cosmetic changes (`restrict`, stack instead of heap arrays, bit masks for `%`) and times the same.

| Workload | Size | Idiomatic C | Tuned differs? |
|---|---|---|---|
| `collatz_400k` | step counts for 1..400,000 | plain loop | No |
| `list_sum_200m` | 200,000 `u64`, summed 1,000 times | plain loop | No |
| `aoc_parse_960k` | 8 lines parsed 120,000 times | `strdup` of the input and of each line, `strtok_r`, `strtoll`, a `malloc`ed array per line | Yes: in-place integer parser, no allocation |
| `dict_800k` | 800,000 inserts, 800,000 lookups | separate chaining, `malloc` per node, 2^20 buckets | Yes: flat linear-probing table, 2^21 slots |
| `json_to_str_2m` | 500 records encoded 4,000 times | `snprintf` per record into a growable buffer allocated per encode | Yes: hand-written integer formatting into a reused buffer |
| `sort_2m` | 2,000,000 `u64` | `qsort` with a comparator callback | Yes: LSD radix sort |
| `nbody_f64` | 5 bodies, 1,000,000 steps | arrays on the heap | No |
| `matmul_f64` | 256 x 256, 8 times | dot products over a pre-transposed B | Yes: `i-k-j` order that vectorizes |
| `dec_finance` | 400,000 fixed-point (10^18) steps | 128-bit multiply and divide | No (a fast path for small products, about 10%) |
| `binary_trees` | depth-15 tree kept alive; depths 4-14, `2^(18 - depth)` trees each | `malloc`/`free` per node | Yes: bump arena reset per tree |
| `bytecode_vm` | 2,000,000 loop iterations of a 14-opcode stack VM | `switch` dispatch, heap arrays | Yes: computed-goto dispatch, stack arrays |
| `sha256_4mb` | 65,536 blocks | portable C | No (no SHA intrinsics) |
| `json_parse_100k` | a 160-copy document tokenized 625 times | helper functions returning structs | Same algorithm inlined by hand; not measurably faster |
| `closure_pipe` | 800,000 records, 25 filter/map/fold rounds | materialized filter and map arrays, function-pointer callback | Yes: one fused pass, no arrays (about 10%) |
| `sieve_2m` | sieve to 2,000,000, 8 times | byte sieve, buffer allocated per pass | No (buffer reused) |
| `dijkstra_512` | 512 nodes, degree 8, 3,000 sources | binary heap, arrays allocated per source | Same algorithm, arrays reused; not measurably faster |

Notes on what "idiomatic" and "tuned" mean here:

- `c_idiomatic/aoc_parse_960k.c` deliberately mirrors Roc's allocation pattern (`Str.split_on` produces a list per split; the C copies the input and each line and allocates an array per line). A C programmer parsing this input would more likely walk the buffer with `strtoll` and its end pointer, which is roughly 2.5x faster than this file. Read "Roc vs. idiomatic C" on this workload as "same allocation behaviour", not "C as usually written".
- `c_idiomatic/dict_800k.c` (a `malloc` per entry) and `c_idiomatic/json_to_str_2m.c` (`snprintf` per record) are common C idioms and also the slow way to do it; the tuned versions are 4x and 14x faster.
- The tuned versions are not the fastest possible C. `sha256_4mb` uses no hardware SHA instructions, `sieve_2m` is not a bit or wheel sieve, `collatz_400k` does not use `ctz`, and `nbody_f64` is not hand-vectorized.
- On Apple Silicon with Apple clang, `-march=native` selects the same target CPU as the default (the log header prints both) and `-flto` has nothing to act on in a single translation unit, so `c_tuned` differs from `c_idiomatic` by source only. The flags are kept because they can matter elsewhere: on x86-64 `-march=native` may enable instructions beyond the fixed feature level Roc targets, which would favour C.

## Known limitations

- Several workloads repeat an identical pure computation (`list_sum_200m`, `aoc_parse_960k`, `json_to_str_2m`, `matmul_f64`, `json_parse_100k`, `sieve_2m`). The C versions force every repetition with `noinline` and an empty-`asm` memory barrier; Roc has no equivalent, so a Roc optimization that hoists or caches a pure call out of the repeat loop would do a fraction of the work C does. A large Roc improvement on one of these should be checked for that before it is reported.
- Wall time of a whole process is sensitive to machine load. The header records the load average at the start; compare runs taken under similar conditions.
- `roc_platform/host.c` calls libc `malloc`/`free` directly, the same allocator the C programs use. Its over-aligned `roc_realloc` path only copies the old contents on macOS.

## Usage

```bash
# Build a ReleaseFast Roc compiler first (the harness does not build it):
zig build roc -Doptimize=ReleaseFast

# Full comparison, appended to docs/superpowers/plans/bench_c_log.md:
python3 tools/bench_c/bench_c.py --phase "stage-1b-arena"

# A specific roc binary and opt levels (the first opt is the primary):
python3 tools/bench_c/bench_c.py --roc /path/to/roc --opts native,speed --phase "native"

# C only, nothing written:
python3 tools/bench_c/bench_c.py --c-only --no-log
```

Other options: `--runs N`, `--min-net-ms X`, `--filter SUBSTR`, `--log-path FILE`, `--repo-root DIR` (the tree the roc binary must match), `--allow-stale-compiler`, `--child-env KEY=VALUE`, `-j N` (parallel builds).
