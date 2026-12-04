# Head-to-Head C vs. Roc ReleaseFast Benchmark Log

## baseline-main-llvm (2026-12-03 11:09:44 ET)
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`)
- Roc compiler: `Roc compiler version release-fast-2d4cb192` (opts: `speed, dev`, host: libc `malloc`/`free`, process spawn floor: `~2.79 ms`)
| Workload | Category | C-idio ms | C-tuned ms | Roc(speed) ms | Roc(dev) ms | Roc/C-idio | Roc/C-tuned | Build ms (idio/tuned/speed) | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|:---:|
| `collatz_400k` | int/branch | 36.84 | 36.53 | **47.02** | 264.28 | **1.28x** | **1.29x** | 51/56/107 | YES |
| `list_sum_6m` | list/loop | 3.05 | 3.16 | **4.51** | 41.15 | **1.48x** | **1.43x** | 60/65/140 | YES |
| `aoc_parse_160k` | str/parse | 11.97 | 3.99 | **13.44** | 130.83 | **1.12x** | **3.37x** | 66/67/284 | YES |
| `dict_100k` | hash/dict | 5.33 | 3.44 | **6.54** | 53.43 | **1.23x** | **1.90x** | 57/60/298 | YES |
| `json_to_str_50k` | str/build | 7.23 | 2.62 | **5.28** | 75.02 | **0.73x** | **2.02x** | 70/80/266 | YES |
| `sort_100k` | sort/cmp | 7.82 | 5.85 | **4.54** | 63.82 | **0.58x** | **0.78x** | 62/70/731 | YES |
| `nbody_f64` | fp/physics | 7.34 | 6.95 | **11.12** | 1145.51 | **1.51x** | **1.60x** | 102/114/228 | YES (1.5e-13) |
| `matmul_f64` | fp/linalg | 4.41 | 3.32 | **6.60** | 221.13 | **1.49x** | **1.99x** | 65/68/252 | YES (7.9e-15) |
| `dec_finance` | dec/i128 | 19.60 | 17.71 | **17.16** | 25.97 | **0.88x** | **0.97x** | 86/90/152 | YES |
| `binary_trees` | adt/arc | 7.02 | 3.97 | **17.93** | 26.65 | **2.55x** | **4.51x** | 62/65/119 | YES |
| `bytecode_vm` | vm/switch | 10.59 | 6.27 | **26.52** | 417.46 | **2.50x** | **4.23x** | 59/61/148 | YES |
| `sha256_4mb` | crypto/u32 | 11.28 | 11.38 | **13.56** | 370.63 | **1.20x** | **1.19x** | 61/64/137 | YES |
| `json_parse_20k` | parse/fsm | 4.87 | 5.12 | **5.19** | 62.43 | **1.07x** | **1.01x** | 61/61/146 | YES |
| `closure_pipe` | hof/closure | 6.25 | 5.86 | **9.49** | 135.35 | **1.52x** | **1.62x** | 65/61/150 | YES |
| `sieve_2m` | arr/strided | 8.01 | 8.13 | **11.33** | 248.25 | **1.41x** | **1.39x** | 72/62/113 | YES |
| `dijkstra_512` | graph/heap | 3.82 | 3.81 | **4.33** | 507.46 | **1.13x** | **1.14x** | 70/72/138 | YES |
| **GEOMEAN (16)** | all | - | - | - | - | **1.27x** | **1.66x** | - | **YES** |

## stage-1b-arena-native (2026-12-04 00:49:48 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 1.81 2.89 5.18
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 00:49:32 ET, reports `Roc compiler version release-fast-7f9996bb`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 5 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig, and 2 more), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 33.65 ±0% | 33.69 ±0% | **33.74 ±0%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 12.85 ±1% | 12.99 ±0% | **23.17 ±1%** | **1.80x** | **1.78x** | yes | exact |
| `aoc_parse_960k` | str/parse | 53.42 ±1% | 8.21 ±1% | **66.31 ±1%** | **1.24x** | **8.08x** | yes | exact |
| `dict_800k` | hash/dict | 32.88 ±1% | 11.68 ±1% | **28.28 ±1%** | **0.86x** | **2.42x** | yes | exact |
| `json_to_str_2m` | str/build | 169.59 ±1% | 12.37 ±1% | **189.93 ±0%** | **1.12x** | **15.36x** | yes | exact |
| `sort_2m` | sort/cmp | 127.05 ±1% | 9.84 ±2% | **109.88 ±1%** | **0.86x** | **11.16x** | yes | exact |
| `nbody_f64` | fp/physics | 16.37 ±1% | 15.57 ±1% | **35.63 ±0%** | **2.18x** | **2.29x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 38.33 ±0% | 14.80 ±1% | **68.86 ±0%** | **1.80x** | **4.65x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 16.57 ±0% | 14.76 ±1% | **7.72 ±1%** | **0.47x** | **0.52x** | yes | exact |
| `binary_trees` | adt/arc | 29.86 ±1% | 9.11 ±1% | **105.84 ±1%** | **3.54x** | **11.62x** | yes | exact |
| `bytecode_vm` | vm/switch | 30.25 ±1% | 15.23 ±1% | **58.53 ±0%** | **1.94x** | **3.84x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 8.50 ±1% | 8.58 ±1% | **9.95 ±1%** | **1.17x** | **1.16x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.19 ±1% | 13.39 ±1% | **10.73 ±2%** | **0.88x** | **0.80x** | yes | exact |
| `closure_pipe` | hof/closure | 14.13 ±0% | 12.59 ±1% | **27.07 ±0%** | **1.92x** | **2.15x** | yes | exact |
| `sieve_2m` | arr/strided | 13.80 ±1% | 13.04 ±3% | **20.21 ±2%** | **1.46x** | **1.55x** | yes | exact |
| `dijkstra_512` | graph/heap | 10.69 ±1% | 9.79 ±1% | **16.92 ±1%** | **1.58x** | **1.73x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.03 / 1.09 / 30.48 | 1.08 / 1.17 / 40.36 | 34.61 / 34.75 / 37.34 | 34.69 / 34.78 / 34.90 | 34.77 / 34.91 / 38.25 | 44.11 / 44.45 / 45.52 | 1.00x | 1.00x | 50/95/54 |
| `list_sum_200m` | 1.00 / 1.07 / 1.29 | 1.09 / 1.15 / 1.40 | 13.77 / 13.92 / 14.92 | 13.83 / 14.06 / 14.22 | 24.06 / 24.32 / 26.29 | 45.62 / 45.83 / 46.39 | 1.75x | 1.73x | 65/90/46 |
| `aoc_parse_960k` | 0.98 / 1.12 / 1.21 | 1.07 / 1.12 / 1.23 | 53.98 / 54.54 / 55.10 | 8.56 / 9.33 / 9.86 | 65.50 / 67.43 / 70.38 | 65.82 / 66.68 / 67.28 | 1.24x | 7.22x | 66/73/58 |
| `dict_800k` | 1.08 / 1.25 / 1.37 | 1.38 / 1.45 / 1.58 | 33.69 / 34.13 / 35.48 | 12.29 / 12.93 / 13.23 | 29.08 / 29.73 / 30.24 | 30.66 / 32.51 / 33.19 | 0.87x | 2.30x | 58/58/94 |
| `json_to_str_2m` | 0.98 / 1.19 / 1.40 | 1.08 / 1.18 / 1.28 | 169.07 / 170.78 / 178.13 | 12.56 / 13.56 / 13.73 | 190.20 / 191.11 / 192.35 | 94.55 / 98.18 / 100.21 | 1.12x | 14.09x | 63/75/70 |
| `sort_2m` | 1.01 / 1.27 / 1.41 | 1.18 / 1.37 / 1.47 | 125.82 / 128.32 / 131.36 | 10.75 / 11.11 / 11.36 | 110.52 / 111.26 / 112.18 | 94.11 / 94.46 / 94.94 | 0.87x | 10.01x | 53/86/199 |
| `nbody_f64` | 0.94 / 1.06 / 1.14 | 1.03 / 1.10 / 1.25 | 17.22 / 17.43 / 17.88 | 16.49 / 16.63 / 16.83 | 36.51 / 36.73 / 37.31 | 30.28 / 30.32 / 30.37 | 2.11x | 2.21x | 96/111/120 |
| `matmul_f64` | 0.94 / 1.04 / 1.15 | 1.05 / 1.09 / 1.13 | 38.99 / 39.37 / 39.87 | 15.56 / 15.84 / 16.70 | 69.25 / 69.94 / 70.73 | 76.71 / 76.92 / 77.32 | 1.78x | 4.42x | 64/69/47 |
| `dec_finance` | 0.95 / 1.00 / 1.14 | 1.01 / 1.04 / 1.20 | 17.39 / 17.56 / 18.26 | 15.64 / 15.76 / 16.55 | 8.58 / 8.76 / 9.36 | 15.24 / 15.30 / 15.34 | 0.50x | 0.56x | 80/82/38 |
| `binary_trees` | 0.97 / 1.09 / 1.21 | 1.02 / 1.11 / 1.28 | 30.06 / 30.95 / 31.96 | 10.11 / 10.20 / 11.03 | 104.91 / 106.95 / 118.25 | 109.82 / 111.84 / 114.64 | 3.46x | 10.49x | 58/60/42 |
| `bytecode_vm` | 0.94 / 0.98 / 1.18 | 1.01 / 1.07 / 1.16 | 30.90 / 31.23 / 31.81 | 15.71 / 16.21 / 16.52 | 59.42 / 59.60 / 60.05 | 96.36 / 96.48 / 97.05 | 1.91x | 3.68x | 53/60/67 |
| `sha256_4mb` | 0.94 / 1.04 / 1.18 | 1.04 / 1.10 / 1.21 | 9.49 / 9.54 / 11.18 | 9.52 / 9.62 / 10.98 | 10.94 / 11.05 / 11.16 | 11.31 / 11.34 / 12.05 | 1.16x | 1.15x | 59/60/65 |
| `json_parse_100k` | 0.95 / 0.98 / 1.15 | 1.02 / 1.06 / 1.13 | 12.88 / 13.18 / 13.80 | 14.05 / 14.37 / 14.68 | 11.37 / 11.79 / 12.28 | 12.74 / 12.89 / 13.16 | 0.89x | 0.82x | 61/60/56 |
| `closure_pipe` | 1.00 / 1.31 / 1.42 | 1.16 / 1.22 / 1.49 | 15.20 / 15.43 / 15.60 | 13.46 / 13.89 / 14.10 | 27.87 / 28.29 / 28.52 | 21.52 / 21.67 / 22.04 | 1.83x | 2.04x | 62/59/46 |
| `sieve_2m` | 0.96 / 1.06 / 1.20 | 1.03 / 1.10 / 1.31 | 14.52 / 14.86 / 15.25 | 13.63 / 14.10 / 14.64 | 20.86 / 21.31 / 22.42 | 23.05 / 23.40 / 23.68 | 1.43x | 1.51x | 95/66/41 |
| `dijkstra_512` | 0.96 / 1.05 / 1.16 | 1.05 / 1.12 / 1.24 | 11.42 / 11.75 / 12.13 | 10.49 / 10.84 / 11.36 | 17.65 / 18.04 / 18.48 | 16.59 / 16.85 / 17.08 | 1.54x | 1.66x | 66/74/75 |

- **Net geomean, all workloads:** Roc/C-idio = **1.34x** (n=16) | Roc/C-tuned = **2.70x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **1.34x** (n=16 of 16) | Roc/C-tuned = **2.70x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 1.33x | Roc/C-tuned = 2.59x
- No-op process medians across workloads: C 0.98-1.31 ms, Roc 1.04-1.45 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.
