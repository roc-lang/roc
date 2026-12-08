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

## stage-1b4-arena-trmc (2026-12-04 08:39:32 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 3.52 3.13 2.90
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 08:39:15 ET, reports `Roc compiler version release-fast-8cb5fea2`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 5 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig, and 2 more), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 35.52 ±4% | 35.56 ±4% | **35.47 ±1%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 13.07 ±1% | 13.09 ±1% | **23.58 ±1%** | **1.80x** | **1.80x** | yes | exact |
| `aoc_parse_960k` | str/parse | 54.98 ±0% | 8.39 ±3% | **67.66 ±1%** | **1.23x** | **8.06x** | yes | exact |
| `dict_800k` | hash/dict | 34.85 ±2% | 11.95 ±1% | **28.73 ±1%** | **0.82x** | **2.41x** | yes | exact |
| `json_to_str_2m` | str/build | 180.42 ±1% | 12.53 ±3% | **191.74 ±0%** | **1.06x** | **15.30x** | yes | exact |
| `sort_2m` | sort/cmp | 131.35 ±1% | 10.25 ±3% | **111.89 ±1%** | **0.85x** | **10.92x** | yes | exact |
| `nbody_f64` | fp/physics | 16.65 ±1% | 15.94 ±1% | **36.35 ±0%** | **2.18x** | **2.28x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 39.20 ±1% | 15.10 ±2% | **69.44 ±0%** | **1.77x** | **4.60x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 16.66 ±1% | 14.87 ±1% | **7.82 ±2%** | **0.47x** | **0.53x** | yes | exact |
| `binary_trees` | adt/arc | 30.62 ±1% | 9.44 ±1% | **17.94 ±1%** | **0.59x** | **1.90x** | yes | exact |
| `bytecode_vm` | vm/switch | 30.56 ±1% | 15.34 ±1% | **59.36 ±0%** | **1.94x** | **3.87x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 8.66 ±1% | 8.62 ±0% | **9.98 ±1%** | **1.15x** | **1.16x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.09 ±1% | 13.41 ±1% | **10.75 ±2%** | **0.89x** | **0.80x** | yes | exact |
| `closure_pipe` | hof/closure | 14.33 ±1% | 12.72 ±1% | **27.50 ±1%** | **1.92x** | **2.16x** | yes | exact |
| `sieve_2m` | arr/strided | 14.31 ±1% | 13.34 ±2% | **20.39 ±1%** | **1.42x** | **1.53x** | yes | exact |
| `dijkstra_512` | graph/heap | 11.02 ±1% | 10.02 ±2% | **17.08 ±1%** | **1.55x** | **1.70x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.12 / 1.26 / 31.85 | 1.13 / 1.52 / 33.09 | 34.72 / 36.79 / 39.20 | 34.77 / 36.83 / 39.77 | 34.87 / 36.99 / 38.04 | 44.28 / 44.87 / 46.03 | 1.01x | 1.00x | 57/100/60 |
| `list_sum_200m` | 0.98 / 1.12 / 1.60 | 1.10 / 1.16 / 1.38 | 14.01 / 14.18 / 14.68 | 14.06 / 14.20 / 14.81 | 24.56 / 24.74 / 26.88 | 46.44 / 47.45 / 48.30 | 1.74x | 1.74x | 65/96/52 |
| `aoc_parse_960k` | 1.00 / 1.19 / 1.43 | 1.10 / 1.20 / 1.37 | 55.65 / 56.17 / 57.00 | 9.30 / 9.58 / 10.10 | 66.94 / 68.85 / 71.18 | 65.48 / 68.33 / 69.10 | 1.23x | 7.19x | 68/70/55 |
| `dict_800k` | 1.10 / 1.34 / 1.44 | 1.43 / 1.50 / 1.67 | 35.18 / 36.19 / 42.19 | 12.57 / 13.29 / 13.66 | 29.44 / 30.24 / 31.00 | 31.45 / 32.71 / 33.76 | 0.84x | 2.28x | 58/59/94 |
| `json_to_str_2m` | 1.03 / 1.38 / 1.63 | 1.14 / 1.28 / 1.62 | 180.35 / 181.81 / 186.46 | 13.34 / 13.92 / 14.74 | 191.07 / 193.02 / 203.74 | 93.91 / 95.89 / 98.27 | 1.06x | 13.87x | 65/77/70 |
| `sort_2m` | 1.15 / 1.44 / 1.58 | 1.38 / 1.48 / 1.60 | 131.19 / 132.79 / 139.11 | 11.13 / 11.69 / 12.07 | 112.04 / 113.36 / 119.14 | 94.63 / 95.75 / 96.80 | 0.85x | 9.70x | 53/89/211 |
| `nbody_f64` | 0.97 / 1.10 / 1.30 | 1.10 / 1.18 / 1.38 | 17.49 / 17.75 / 17.92 | 16.75 / 17.04 / 17.37 | 37.31 / 37.53 / 37.79 | 30.69 / 30.79 / 30.86 | 2.11x | 2.20x | 95/112/117 |
| `matmul_f64` | 1.05 / 1.17 / 1.43 | 1.11 / 1.19 / 1.40 | 40.01 / 40.37 / 42.13 | 15.91 / 16.27 / 16.66 | 70.25 / 70.63 / 72.77 | 77.58 / 78.12 / 78.36 | 1.75x | 4.34x | 67/69/50 |
| `dec_finance` | 0.96 / 1.03 / 1.18 | 1.07 / 1.13 / 1.48 | 17.56 / 17.70 / 18.30 | 15.71 / 15.91 / 16.07 | 8.67 / 8.95 / 9.10 | 15.36 / 15.40 / 15.43 | 0.51x | 0.56x | 83/87/37 |
| `binary_trees` | 0.99 / 1.11 / 1.21 | 1.06 / 1.13 / 1.28 | 31.20 / 31.73 / 33.10 | 10.35 / 10.56 / 10.87 | 18.64 / 19.07 / 19.39 | 18.81 / 19.39 / 19.79 | 0.60x | 1.81x | 61/58/41 |
| `bytecode_vm` | 0.97 / 1.14 / 1.41 | 1.14 / 1.20 / 1.41 | 31.20 / 31.70 / 32.68 | 16.24 / 16.48 / 16.86 | 60.32 / 60.56 / 62.08 | 98.00 / 98.09 / 98.18 | 1.91x | 3.67x | 59/61/69 |
| `sha256_4mb` | 0.95 / 1.02 / 1.86 | 1.07 / 1.13 / 1.20 | 9.55 / 9.69 / 12.71 | 9.60 / 9.64 / 11.18 | 10.97 / 11.11 / 11.24 | 11.34 / 11.41 / 11.47 | 1.15x | 1.15x | 57/60/63 |
| `json_parse_100k` | 0.99 / 1.04 / 1.38 | 1.06 / 1.09 / 1.21 | 12.80 / 13.13 / 13.68 | 13.79 / 14.44 / 14.75 | 11.23 / 11.85 / 12.72 | 12.71 / 12.87 / 13.05 | 0.90x | 0.82x | 57/61/50 |
| `closure_pipe` | 0.99 / 1.36 / 1.47 | 1.21 / 1.33 / 1.41 | 15.53 / 15.68 / 16.35 | 13.69 / 14.08 / 14.35 | 28.57 / 28.83 / 29.97 | 22.01 / 22.25 / 22.75 | 1.84x | 2.05x | 62/62/45 |
| `sieve_2m` | 0.95 / 1.07 / 1.39 | 1.13 / 1.21 / 1.40 | 14.77 / 15.38 / 15.71 | 13.97 / 14.41 / 15.08 | 20.98 / 21.59 / 22.27 | 23.60 / 23.87 / 24.38 | 1.40x | 1.50x | 97/59/42 |
| `dijkstra_512` | 0.98 / 1.14 / 1.39 | 1.14 / 1.19 / 1.36 | 11.80 / 12.16 / 12.77 | 10.85 / 11.15 / 11.86 | 18.12 / 18.26 / 19.37 | 16.51 / 16.92 / 17.17 | 1.50x | 1.64x | 68/70/75 |

- **Net geomean, all workloads:** Roc/C-idio = **1.18x** (n=16) | Roc/C-tuned = **2.40x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **1.18x** (n=16 of 16) | Roc/C-tuned = **2.40x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 1.18x | Roc/C-tuned = 2.31x
- No-op process medians across workloads: C 1.02-1.44 ms, Roc 1.09-1.52 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## stage-2b1a-vec-wire (2026-12-04 11:49:31 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 4.22 4.02 3.52
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 11:49:15 ET, reports `Roc compiler version release-fast-6535ef87`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 35.53 ±1% | 35.78 ±1% | **35.71 ±1%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 13.06 ±2% | 13.26 ±1% | **24.52 ±1%** | **1.88x** | **1.85x** | yes | exact |
| `aoc_parse_960k` | str/parse | 56.78 ±0% | 8.78 ±2% | **69.17 ±1%** | **1.22x** | **7.88x** | yes | exact |
| `dict_800k` | hash/dict | 52.59 ±4% | 14.01 ±2% | **32.49 ±5%** | **0.62x** | **2.32x** | yes | exact |
| `json_to_str_2m` | str/build | 184.22 ±0% | 12.95 ±2% | **201.97 ±0%** | **1.10x** | **15.59x** | yes | exact |
| `sort_2m` | sort/cmp | 138.67 ±1% | 10.83 ±2% | **118.17 ±0%** | **0.85x** | **10.91x** | yes | exact |
| `nbody_f64` | fp/physics | 16.72 ±1% | 16.17 ±2% | **36.71 ±1%** | **2.20x** | **2.27x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 40.37 ±1% | 15.57 ±2% | **73.05 ±0%** | **1.81x** | **4.69x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 17.61 ±1% | 15.70 ±1% | **8.29 ±2%** | **0.47x** | **0.53x** | yes | exact |
| `binary_trees` | adt/arc | 30.28 ±1% | 9.73 ±1% | **18.65 ±2%** | **0.62x** | **1.92x** | yes | exact |
| `bytecode_vm` | vm/switch | 32.06 ±1% | 15.53 ±2% | **62.27 ±0%** | **1.94x** | **4.01x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 8.96 ±2% | 9.01 ±2% | **10.53 ±2%** | **1.18x** | **1.17x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.74 ±1% | 14.19 ±1% | **11.26 ±3%** | **0.88x** | **0.79x** | yes | exact |
| `closure_pipe` | hof/closure | 15.01 ±2% | 13.26 ±1% | **28.82 ±1%** | **1.92x** | **2.17x** | yes | exact |
| `sieve_2m` | arr/strided | 14.87 ±2% | 14.11 ±2% | **21.72 ±1%** | **1.46x** | **1.54x** | yes | exact |
| `dijkstra_512` | graph/heap | 11.41 ±2% | 10.48 ±2% | **17.66 ±1%** | **1.55x** | **1.69x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.32 / 1.47 / 57.23 | 1.42 / 1.62 / 57.87 | 35.11 / 37.00 / 40.33 | 36.56 / 37.25 / 38.19 | 36.33 / 37.33 / 37.70 | 46.86 / 47.24 / 48.12 | 1.01x | 1.00x | 52/57/58 |
| `list_sum_200m` | 1.14 / 1.39 / 1.63 | 1.35 / 1.42 / 1.61 | 14.26 / 14.45 / 14.79 | 14.41 / 14.64 / 14.83 | 25.43 / 25.94 / 29.64 | 48.22 / 49.06 / 49.27 | 1.80x | 1.77x | 58/64/51 |
| `aoc_parse_960k` | 1.18 / 1.52 / 1.77 | 1.25 / 1.39 / 1.63 | 57.19 / 58.30 / 59.59 | 9.94 / 10.30 / 10.79 | 69.52 / 70.56 / 72.04 | 67.99 / 69.95 / 70.80 | 1.21x | 6.85x | 67/66/54 |
| `dict_800k` | 1.15 / 1.63 / 1.93 | 1.66 / 1.75 / 1.94 | 40.76 / 54.22 / 58.54 | 13.65 / 15.63 / 16.16 | 32.53 / 34.24 / 50.44 | 32.43 / 33.52 / 38.61 | 0.63x | 2.19x | 59/62/127 |
| `json_to_str_2m` | 1.17 / 1.60 / 1.90 | 1.24 / 1.58 / 1.81 | 183.95 / 185.82 / 188.17 | 13.47 / 14.55 / 15.01 | 201.67 / 203.55 / 204.79 | 93.54 / 97.87 / 104.98 | 1.10x | 13.99x | 67/80/82 |
| `sort_2m` | 1.17 / 1.65 / 1.74 | 1.54 / 1.69 / 2.04 | 138.39 / 140.33 / 141.62 | 12.00 / 12.49 / 13.60 | 118.94 / 119.86 / 121.50 | 100.81 / 102.73 / 103.12 | 0.85x | 9.60x | 57/89/299 |
| `nbody_f64` | 1.35 / 1.52 / 1.65 | 1.37 / 1.65 / 1.80 | 17.96 / 18.24 / 18.89 | 17.40 / 17.69 / 18.15 | 38.13 / 38.36 / 38.89 | 31.02 / 31.22 / 31.36 | 2.10x | 2.17x | 97/118/138 |
| `matmul_f64` | 1.06 / 1.52 / 1.74 | 1.22 / 1.50 / 1.72 | 41.55 / 41.90 / 42.66 | 16.60 / 17.09 / 17.51 | 73.99 / 74.56 / 75.25 | 81.60 / 82.07 / 82.63 | 1.78x | 4.36x | 71/72/54 |
| `dec_finance` | 0.98 / 1.09 / 1.43 | 1.11 / 1.21 / 1.46 | 18.47 / 18.70 / 19.04 | 16.62 / 16.79 / 17.20 | 9.17 / 9.50 / 9.76 | 15.68 / 16.34 / 16.47 | 0.51x | 0.57x | 87/86/39 |
| `binary_trees` | 1.06 / 1.34 / 1.45 | 1.22 / 1.34 / 1.54 | 31.08 / 31.62 / 34.86 | 10.92 / 11.07 / 11.24 | 19.35 / 20.00 / 20.58 | 19.50 / 19.73 / 19.99 | 0.63x | 1.81x | 59/64/45 |
| `bytecode_vm` | 1.11 / 1.38 / 1.58 | 1.20 / 1.39 / 3.13 | 33.03 / 33.44 / 34.08 | 16.56 / 16.91 / 17.25 | 63.37 / 63.66 / 64.58 | 99.47 / 99.86 / 100.19 | 1.90x | 3.77x | 57/59/75 |
| `sha256_4mb` | 1.02 / 1.18 / 1.41 | 1.06 / 1.22 / 1.44 | 10.04 / 10.14 / 11.54 | 10.04 / 10.20 / 10.38 | 11.56 / 11.74 / 12.06 | 11.89 / 11.94 / 12.09 | 1.16x | 1.15x | 63/64/70 |
| `json_parse_100k` | 1.03 / 1.20 / 1.35 | 1.22 / 1.31 / 1.50 | 13.58 / 13.95 / 14.34 | 15.21 / 15.40 / 15.84 | 12.06 / 12.57 / 13.08 | 13.38 / 14.01 / 15.18 | 0.90x | 0.82x | 64/67/58 |
| `closure_pipe` | 1.13 / 1.47 / 1.52 | 1.35 / 1.51 / 1.66 | 16.12 / 16.48 / 17.03 | 14.27 / 14.73 / 14.86 | 29.87 / 30.33 / 31.02 | 23.06 / 23.43 / 23.72 | 1.84x | 2.06x | 69/71/51 |
| `sieve_2m` | 1.05 / 1.12 / 1.59 | 1.10 / 1.32 / 1.50 | 15.50 / 15.99 / 16.59 | 14.55 / 15.23 / 16.19 | 22.11 / 23.04 / 23.64 | 24.63 / 25.11 / 25.68 | 1.44x | 1.51x | 106/72/45 |
| `dijkstra_512` | 1.13 / 1.34 / 1.49 | 1.30 / 1.36 / 1.57 | 12.20 / 12.75 / 13.22 | 11.53 / 11.82 / 12.47 | 18.59 / 19.02 / 19.53 | 17.35 / 17.77 / 18.11 | 1.49x | 1.61x | 70/79/85 |

- **Net geomean, all workloads:** Roc/C-idio = **1.18x** (n=16) | Roc/C-tuned = **2.41x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **1.18x** (n=16 of 16) | Roc/C-tuned = **2.41x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 1.17x | Roc/C-tuned = 2.30x
- No-op process medians across workloads: C 1.09-1.65 ms, Roc 1.21-1.75 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## stage-2b1a-neon-vec (2026-12-04 12:39:42 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 16.33 8.79 5.38
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 12:39:22 ET, reports `Roc compiler version release-fast-ba222ad0`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 42.90 ±1% | 42.95 ±2% | **46.45 ±3%** | **1.08x** | **1.08x** | yes | exact |
| `list_sum_200m` | list/loop | 18.31 ±8% | 17.40 ±7% | **56.41 ±5%** | **3.08x** | **3.24x** | yes | exact |
| `aoc_parse_960k` | str/parse | 69.14 ±2% | 11.88 ±4% | **87.49 ±2%** | **1.27x** | **7.37x** | yes | exact |
| `dict_800k` | hash/dict | 86.04 ±4% | 20.12 ±12% | **67.73 ±7%** | **0.79x** | **3.37x** | yes | exact |
| `json_to_str_2m` | str/build | 218.53 ±1% | 15.74 ±5% | **229.21 ±3%** | **1.05x** | **14.56x** | yes | exact |
| `sort_2m` | sort/cmp | 163.17 ±2% | 14.65 ±4% | **141.79 ±1%** | **0.87x** | **9.68x** | yes | exact |
| `nbody_f64` | fp/physics | 21.62 ±7% | 18.97 ±8% | **50.47 ±1%** | **2.33x** | **2.66x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 55.72 ±2% | 21.55 ±5% | **80.45 ±6%** | **1.44x** | **3.73x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 20.28 ±6% | 17.95 ±5% | **9.99 ±13%** | **0.49x** | **0.56x** | yes | exact |
| `binary_trees` | adt/arc | 41.02 ±3% | 12.88 ±8% | **22.88 ±4%** | **0.56x** | **1.78x** | yes | exact |
| `bytecode_vm` | vm/switch | 36.37 ±8% | 23.44 ±2% | **73.47 ±3%** | **2.02x** | **3.13x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 12.59 ±5% | 13.07 ±4% | **13.72 ±6%** | **1.09x** | **1.05x** | yes | exact |
| `json_parse_100k` | parse/fsm | 17.11 ±4% | 18.27 ±3% | **14.88 ±3%** | **0.87x** | **0.81x** | yes | exact |
| `closure_pipe` | hof/closure | 21.10 ±3% | 19.65 ±2% | **43.09 ±2%** | **2.04x** | **2.19x** | yes | exact |
| `sieve_2m` | arr/strided | 18.02 ±10% | 16.77 ±9% | **26.17 ±6%** | **1.45x** | **1.56x** | yes | exact |
| `dijkstra_512` | graph/heap | 14.19 ±7% | 13.79 ±11% | **24.85 ±6%** | **1.75x** | **1.80x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 2.01 / 2.27 / 68.15 | 2.08 / 2.65 / 53.76 | 44.07 / 45.17 / 52.69 | 44.48 / 45.23 / 47.21 | 46.96 / 49.10 / 56.76 | 52.21 / 54.52 / 57.00 | 1.09x | 1.09x | 70/85/54 |
| `list_sum_200m` | 2.00 / 2.40 / 3.02 | 2.07 / 2.69 / 4.11 | 17.56 / 20.71 / 23.57 | 16.92 / 19.79 / 23.86 | 52.65 / 59.10 / 64.81 | 55.11 / 61.99 / 68.19 | 2.85x | 2.99x | 78/85/55 |
| `aoc_parse_960k` | 1.96 / 2.27 / 2.70 | 2.06 / 2.32 / 4.08 | 68.74 / 71.42 / 73.28 | 13.60 / 14.15 / 15.34 | 86.96 / 89.80 / 92.31 | 89.98 / 91.57 / 92.47 | 1.26x | 6.35x | 87/92/73 |
| `dict_800k` | 1.94 / 2.25 / 2.71 | 1.99 / 2.35 / 3.12 | 74.35 / 88.29 / 99.52 | 19.43 / 22.37 / 25.28 | 58.34 / 70.08 / 84.38 | 65.29 / 71.60 / 85.30 | 0.79x | 3.13x | 82/87/158 |
| `json_to_str_2m` | 1.77 / 2.38 / 3.38 | 2.24 / 2.49 / 4.73 | 212.30 / 220.91 / 226.59 | 16.60 / 18.12 / 20.93 | 218.73 / 231.69 / 242.82 | 129.01 / 133.33 / 142.94 | 1.05x | 12.79x | 90/102/102 |
| `sort_2m` | 2.11 / 2.38 / 2.94 | 2.11 / 2.54 / 3.05 | 161.13 / 165.56 / 172.76 | 15.96 / 17.03 / 18.88 | 141.07 / 144.33 / 148.60 | 120.67 / 125.43 / 139.42 | 0.87x | 8.48x | 71/135/502 |
| `nbody_f64` | 1.97 / 2.24 / 2.89 | 2.25 / 2.53 / 3.30 | 21.50 / 23.86 / 26.50 | 19.51 / 21.21 / 24.39 | 51.70 / 53.00 / 55.37 | 40.36 / 41.82 / 46.57 | 2.22x | 2.50x | 125/158/210 |
| `matmul_f64` | 2.03 / 2.42 / 3.80 | 2.33 / 2.55 / 3.49 | 56.01 / 58.14 / 63.81 | 22.06 / 23.98 / 25.98 | 77.19 / 83.00 / 97.75 | 95.34 / 96.30 / 101.93 | 1.43x | 3.46x | 94/94/63 |
| `dec_finance` | 2.05 / 2.32 / 3.14 | 2.02 / 2.55 / 3.37 | 21.12 / 22.60 / 24.88 | 18.49 / 20.27 / 24.35 | 10.64 / 12.55 / 13.97 | 20.04 / 21.88 / 22.47 | 0.56x | 0.62x | 110/125/65 |
| `binary_trees` | 2.07 / 2.38 / 2.67 | 2.30 / 2.55 / 3.11 | 40.07 / 43.39 / 48.08 | 13.05 / 15.25 / 16.79 | 24.08 / 25.43 / 29.03 | 22.64 / 29.86 / 30.67 | 0.59x | 1.67x | 86/91/69 |
| `bytecode_vm` | 2.03 / 2.40 / 2.83 | 2.20 / 2.42 / 3.11 | 35.25 / 38.77 / 49.31 | 24.45 / 25.84 / 26.53 | 71.77 / 75.89 / 81.71 | 112.09 / 116.30 / 121.10 | 1.96x | 2.94x | 94/89/95 |
| `sha256_4mb` | 2.20 / 2.54 / 3.77 | 2.14 / 2.70 / 3.53 | 14.58 / 15.12 / 16.63 | 14.37 / 15.61 / 17.21 | 15.02 / 16.42 / 20.42 | 15.93 / 17.07 / 17.96 | 1.09x | 1.05x | 79/89/90 |
| `json_parse_100k` | 1.99 / 2.24 / 3.45 | 2.13 / 2.54 / 2.91 | 18.27 / 19.35 / 21.12 | 19.61 / 20.51 / 23.05 | 16.72 / 17.42 / 18.76 | 15.80 / 17.18 / 18.85 | 0.90x | 0.85x | 95/90/81 |
| `closure_pipe` | 1.95 / 2.27 / 2.61 | 1.95 / 2.49 / 3.19 | 22.39 / 23.37 / 24.85 | 20.72 / 21.92 / 23.24 | 44.15 / 45.57 / 47.12 | 35.91 / 36.64 / 37.15 | 1.95x | 2.08x | 94/93/59 |
| `sieve_2m` | 2.05 / 2.36 / 2.64 | 2.26 / 2.49 / 2.65 | 17.91 / 20.38 / 24.46 | 16.91 / 19.13 / 21.37 | 24.78 / 28.66 / 34.12 | 26.24 / 29.81 / 32.91 | 1.41x | 1.50x | 149/86/56 |
| `dijkstra_512` | 2.18 / 2.40 / 3.07 | 2.03 / 2.40 / 3.08 | 14.87 / 16.58 / 19.54 | 13.96 / 16.18 / 18.44 | 24.57 / 27.25 / 29.70 | 21.70 / 24.62 / 25.94 | 1.64x | 1.68x | 107/107/118 |

- **Net geomean, all workloads:** Roc/C-idio = **1.23x** (n=16) | Roc/C-tuned = **2.48x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **1.23x** (n=16 of 16) | Roc/C-tuned = **2.48x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 1.22x | Roc/C-tuned = 2.35x
- No-op process medians across workloads: C 2.24-2.54 ms, Roc 2.32-2.70 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## stage-2b1a-neon-4x (2026-12-04 13:21:17 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 5.18 3.38 3.31
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 13:20:51 ET, reports `Roc compiler version release-fast-c40ba121`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 35.86 ±0% | 35.98 ±0% | **35.90 ±0%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 13.32 ±2% | 13.44 ±1% | **18.99 ±1%** | **1.43x** | **1.41x** | yes | exact |
| `aoc_parse_960k` | str/parse | 56.97 ±1% | 8.71 ±2% | **68.93 ±1%** | **1.21x** | **7.91x** | yes | exact |
| `dict_800k` | hash/dict | 37.37 ±2% | 12.53 ±3% | **30.23 ±1%** | **0.81x** | **2.41x** | yes | exact |
| `json_to_str_2m` | str/build | 183.70 ±1% | 12.62 ±2% | **201.27 ±0%** | **1.10x** | **15.95x** | yes | exact |
| `sort_2m` | sort/cmp | 138.33 ±0% | 10.60 ±3% | **117.53 ±0%** | **0.85x** | **11.09x** | yes | exact |
| `nbody_f64` | fp/physics | 16.74 ±2% | 16.18 ±1% | **36.68 ±1%** | **2.19x** | **2.27x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 40.41 ±1% | 15.55 ±1% | **72.71 ±0%** | **1.80x** | **4.68x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 17.62 ±1% | 15.69 ±1% | **8.12 ±2%** | **0.46x** | **0.52x** | yes | exact |
| `binary_trees` | adt/arc | 30.83 ±1% | 9.74 ±2% | **18.86 ±1%** | **0.61x** | **1.94x** | yes | exact |
| `bytecode_vm` | vm/switch | 32.03 ±1% | 15.53 ±1% | **62.22 ±0%** | **1.94x** | **4.01x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 8.98 ±1% | 9.09 ±1% | **10.43 ±1%** | **1.16x** | **1.15x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.87 ±2% | 14.20 ±1% | **11.29 ±3%** | **0.88x** | **0.80x** | yes | exact |
| `closure_pipe` | hof/closure | 14.43 ±1% | 13.14 ±1% | **28.36 ±1%** | **1.97x** | **2.16x** | yes | exact |
| `sieve_2m` | arr/strided | 14.64 ±2% | 14.00 ±3% | **21.40 ±1%** | **1.46x** | **1.53x** | yes | exact |
| `dijkstra_512` | graph/heap | 11.43 ±1% | 10.58 ±2% | **17.49 ±1%** | **1.53x** | **1.65x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.18 / 1.48 / 35.65 | 1.47 / 1.57 / 32.83 | 37.02 / 37.34 / 37.67 | 37.14 / 37.46 / 37.72 | 37.13 / 37.47 / 37.83 | 47.08 / 47.35 / 47.57 | 1.00x | 1.00x | 51/59/43 |
| `list_sum_200m` | 1.15 / 1.39 / 1.67 | 1.36 / 1.49 / 1.67 | 14.45 / 14.72 / 15.30 | 14.50 / 14.83 / 15.07 | 20.14 / 20.49 / 20.89 | 48.61 / 49.49 / 50.17 | 1.39x | 1.38x | 61/64/45 |
| `aoc_parse_960k` | 1.26 / 1.55 / 1.66 | 1.37 / 1.48 / 1.68 | 57.72 / 58.52 / 60.04 | 10.00 / 10.26 / 10.95 | 69.03 / 70.41 / 71.95 | 67.62 / 68.75 / 69.42 | 1.20x | 6.86x | 69/70/56 |
| `dict_800k` | 1.10 / 1.43 / 1.65 | 1.55 / 1.61 / 1.72 | 36.98 / 38.80 / 47.02 | 13.16 / 13.96 / 15.04 | 31.13 / 31.84 / 37.93 | 32.61 / 33.01 / 34.51 | 0.82x | 2.28x | 59/63/131 |
| `json_to_str_2m` | 1.09 / 1.46 / 1.61 | 1.26 / 1.36 / 1.65 | 183.06 / 185.16 / 187.97 | 13.21 / 14.08 / 14.71 | 201.90 / 202.64 / 203.77 | 92.95 / 95.25 / 99.31 | 1.09x | 14.39x | 63/74/82 |
| `sort_2m` | 1.24 / 1.65 / 1.76 | 1.47 / 1.65 / 1.78 | 138.18 / 139.98 / 140.97 | 11.99 / 12.25 / 12.59 | 118.48 / 119.18 / 119.96 | 101.09 / 101.96 / 102.20 | 0.85x | 9.73x | 57/95/300 |
| `nbody_f64` | 1.10 / 1.40 / 1.61 | 1.40 / 1.48 / 1.96 | 17.91 / 18.14 / 18.50 | 17.37 / 17.58 / 17.84 | 37.94 / 38.15 / 38.59 | 31.07 / 31.18 / 31.49 | 2.10x | 2.17x | 99/117/135 |
| `matmul_f64` | 1.06 / 1.45 / 1.62 | 1.32 / 1.48 / 1.61 | 41.66 / 41.86 / 42.24 | 16.64 / 17.00 / 17.26 | 73.89 / 74.19 / 74.77 | 81.59 / 82.02 / 82.34 | 1.77x | 4.36x | 67/72/49 |
| `dec_finance` | 1.08 / 1.22 / 1.49 | 1.22 / 1.40 / 1.57 | 18.62 / 18.84 / 19.20 | 16.70 / 16.91 / 17.60 | 9.30 / 9.52 / 9.97 | 16.26 / 16.37 / 16.44 | 0.51x | 0.56x | 87/89/38 |
| `binary_trees` | 1.01 / 1.28 / 1.43 | 1.18 / 1.30 / 1.53 | 31.25 / 32.11 / 35.02 | 10.80 / 11.02 / 11.37 | 19.78 / 20.16 / 20.54 | 19.85 / 20.12 / 20.34 | 0.63x | 1.83x | 63/65/43 |
| `bytecode_vm` | 1.09 / 1.29 / 1.61 | 1.21 / 1.39 / 1.65 | 32.95 / 33.32 / 34.17 | 16.56 / 16.82 / 17.32 | 63.22 / 63.61 / 64.04 | 99.22 / 99.74 / 99.92 | 1.91x | 3.78x | 60/59/65 |
| `sha256_4mb` | 1.06 / 1.15 / 1.28 | 1.23 / 1.32 / 1.38 | 10.07 / 10.13 / 10.40 | 10.12 / 10.25 / 10.34 | 11.64 / 11.75 / 11.94 | 11.95 / 12.03 / 12.12 | 1.16x | 1.15x | 59/62/70 |
| `json_parse_100k` | 1.02 / 1.11 / 1.60 | 1.16 / 1.26 / 1.38 | 13.60 / 13.97 / 14.18 | 14.71 / 15.30 / 15.41 | 11.93 / 12.55 / 13.92 | 13.45 / 14.07 / 14.16 | 0.90x | 0.82x | 62/68/53 |
| `closure_pipe` | 1.13 / 1.50 / 1.58 | 1.36 / 1.51 / 1.72 | 15.67 / 15.93 / 16.69 | 14.17 / 14.64 / 14.92 | 29.56 / 29.87 / 30.48 | 22.47 / 22.59 / 23.05 | 1.88x | 2.04x | 68/68/49 |
| `sieve_2m` | 1.02 / 1.24 / 1.89 | 1.14 / 1.25 / 1.49 | 15.51 / 15.88 / 16.31 | 14.66 / 15.24 / 15.95 | 22.08 / 22.65 / 23.30 | 24.75 / 25.12 / 25.75 | 1.43x | 1.49x | 99/67/41 |
| `dijkstra_512` | 1.08 / 1.23 / 1.33 | 1.25 / 1.31 / 1.61 | 12.23 / 12.65 / 13.18 | 11.51 / 11.81 / 12.25 | 18.29 / 18.80 / 19.42 | 17.55 / 17.85 / 18.20 | 1.49x | 1.59x | 70/76/82 |

- **Net geomean, all workloads:** Roc/C-idio = **1.17x** (n=16) | Roc/C-tuned = **2.37x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **1.17x** (n=16 of 16) | Roc/C-tuned = **2.37x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 1.17x | Roc/C-tuned = 2.27x
- No-op process medians across workloads: C 1.11-1.65 ms, Roc 1.25-1.65 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## stage-2b1b-float-simd (2026-12-04 16:17:20 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 2.94 3.25 3.07
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 16:16:38 ET, reports `Roc compiler version release-fast-2561bdf1`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 33.72 ±0% | 33.83 ±0% | **33.80 ±1%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 13.00 ±1% | 13.04 ±1% | **18.28 ±1%** | **1.41x** | **1.40x** | yes | exact |
| `aoc_parse_960k` | str/parse | 54.87 ±0% | 8.18 ±3% | **66.93 ±1%** | **1.22x** | **8.18x** | yes | exact |
| `dict_800k` | hash/dict | 35.41 ±1% | 12.26 ±2% | **28.92 ±1%** | **0.82x** | **2.36x** | yes | exact |
| `json_to_str_2m` | str/build | 177.39 ±1% | 12.39 ±2% | **191.25 ±0%** | **1.08x** | **15.43x** | yes | exact |
| `sort_2m` | sort/cmp | 130.19 ±1% | 10.20 ±2% | **111.08 ±0%** | **0.85x** | **10.89x** | yes | exact |
| `nbody_f64` | fp/physics | 16.54 ±1% | 15.91 ±1% | **36.51 ±0%** | **2.21x** | **2.29x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 39.24 ±1% | 15.13 ±1% | **69.93 ±0%** | **1.78x** | **4.62x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 16.81 ±1% | 14.98 ±1% | **7.86 ±2%** | **0.47x** | **0.52x** | yes | exact |
| `binary_trees` | adt/arc | 30.87 ±2% | 9.83 ±5% | **18.51 ±4%** | **0.60x** | **1.88x** | yes | exact |
| `bytecode_vm` | vm/switch | 31.47 ±2% | 15.63 ±2% | **60.55 ±1%** | **1.92x** | **3.87x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 8.74 ±2% | 8.77 ±1% | **10.08 ±2%** | **1.15x** | **1.15x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.15 ±1% | 13.58 ±1% | **10.74 ±4%** | **0.88x** | **0.79x** | yes | exact |
| `closure_pipe` | hof/closure | 14.57 ±1% | 12.88 ±1% | **27.99 ±1%** | **1.92x** | **2.17x** | yes | exact |
| `sieve_2m` | arr/strided | 13.97 ±2% | 13.41 ±2% | **20.54 ±1%** | **1.47x** | **1.53x** | yes | exact |
| `dijkstra_512` | graph/heap | 10.92 ±2% | 9.97 ±2% | **17.06 ±1%** | **1.56x** | **1.71x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 0.97 / 1.16 / 33.57 | 1.13 / 1.25 / 35.15 | 34.65 / 34.88 / 37.65 | 34.76 / 34.99 / 35.12 | 34.91 / 35.06 / 37.72 | 44.49 / 45.27 / 48.10 | 1.01x | 1.00x | 48/96/56 |
| `list_sum_200m` | 0.95 / 1.09 / 1.20 | 1.10 / 1.18 / 1.29 | 13.86 / 14.09 / 14.50 | 13.98 / 14.13 / 14.43 | 19.30 / 19.46 / 19.80 | 46.57 / 47.17 / 49.08 | 1.38x | 1.38x | 60/92/50 |
| `aoc_parse_960k` | 1.09 / 1.27 / 1.46 | 1.13 / 1.21 / 1.35 | 55.37 / 56.14 / 56.53 | 9.15 / 9.45 / 10.01 | 66.78 / 68.14 / 68.98 | 64.46 / 66.49 / 69.01 | 1.21x | 7.21x | 66/64/54 |
| `dict_800k` | 1.04 / 1.32 / 1.52 | 1.44 / 1.50 / 1.62 | 36.06 / 36.72 / 42.88 | 12.81 / 13.58 / 14.01 | 29.81 / 30.42 / 31.33 | 30.85 / 31.26 / 33.47 | 0.83x | 2.24x | 54/54/94 |
| `json_to_str_2m` | 1.02 / 1.39 / 2.23 | 1.19 / 1.37 / 1.62 | 175.40 / 178.78 / 192.33 | 13.41 / 13.78 / 14.84 | 191.83 / 192.62 / 203.90 | 93.98 / 95.56 / 105.84 | 1.08x | 13.98x | 61/72/69 |
| `sort_2m` | 1.01 / 1.42 / 1.55 | 1.32 / 1.49 / 2.16 | 129.72 / 131.61 / 136.93 | 11.29 / 11.62 / 13.45 | 112.10 / 112.56 / 117.07 | 96.18 / 97.11 / 100.11 | 0.86x | 9.69x | 50/84/210 |
| `nbody_f64` | 1.00 / 1.23 / 1.43 | 1.13 / 1.23 / 1.33 | 17.60 / 17.77 / 18.08 | 16.91 / 17.14 / 17.47 | 37.50 / 37.74 / 37.99 | 30.98 / 31.15 / 31.33 | 2.12x | 2.20x | 97/111/121 |
| `matmul_f64` | 0.98 / 1.28 / 1.42 | 1.18 / 1.25 / 1.51 | 40.25 / 40.52 / 41.02 | 16.17 / 16.41 / 16.60 | 70.71 / 71.18 / 72.23 | 77.99 / 78.37 / 78.52 | 1.76x | 4.34x | 63/68/49 |
| `dec_finance` | 0.95 / 1.08 / 1.55 | 1.16 / 1.22 / 1.37 | 17.49 / 17.89 / 18.19 | 15.90 / 16.06 / 16.29 | 8.79 / 9.08 / 9.33 | 15.52 / 15.61 / 15.82 | 0.51x | 0.57x | 86/88/38 |
| `binary_trees` | 0.96 / 1.25 / 1.56 | 1.14 / 1.29 / 1.66 | 31.18 / 32.12 / 33.01 | 10.56 / 11.08 / 11.46 | 19.03 / 19.80 / 20.86 | 19.78 / 20.12 / 20.29 | 0.62x | 1.79x | 58/58/41 |
| `bytecode_vm` | 1.06 / 1.49 / 1.60 | 1.27 / 1.52 / 1.79 | 32.02 / 32.96 / 33.92 | 16.62 / 17.12 / 17.38 | 60.78 / 62.07 / 63.94 | 98.84 / 99.32 / 99.60 | 1.88x | 3.63x | 53/58/68 |
| `sha256_4mb` | 0.98 / 1.07 / 1.26 | 1.12 / 1.19 / 1.35 | 9.68 / 9.81 / 10.48 | 9.75 / 9.84 / 10.42 | 11.12 / 11.27 / 11.91 | 11.44 / 11.52 / 11.65 | 1.15x | 1.15x | 55/56/66 |
| `json_parse_100k` | 0.96 / 1.04 / 1.31 | 1.06 / 1.18 / 1.32 | 13.03 / 13.19 / 13.57 | 14.35 / 14.62 / 14.97 | 11.30 / 11.92 / 13.30 | 12.87 / 12.97 / 13.41 | 0.90x | 0.82x | 53/58/53 |
| `closure_pipe` | 1.04 / 1.39 / 1.46 | 1.26 / 1.34 / 1.53 | 15.65 / 15.96 / 16.56 | 13.84 / 14.27 / 14.70 | 29.02 / 29.33 / 30.01 | 22.07 / 22.60 / 23.06 | 1.84x | 2.06x | 61/61/46 |
| `sieve_2m` | 0.98 / 1.21 / 1.42 | 1.07 / 1.18 / 1.53 | 14.91 / 15.18 / 15.55 | 14.12 / 14.62 / 15.14 | 21.30 / 21.72 / 22.30 | 23.64 / 24.20 / 24.37 | 1.43x | 1.49x | 102/62/41 |
| `dijkstra_512` | 1.03 / 1.13 / 1.21 | 1.12 / 1.17 / 1.26 | 11.84 / 12.05 / 12.40 | 10.75 / 11.10 / 11.43 | 17.88 / 18.23 / 18.64 | 16.77 / 17.04 / 17.21 | 1.51x | 1.64x | 71/68/75 |

- **Net geomean, all workloads:** Roc/C-idio = **1.17x** (n=16) | Roc/C-tuned = **2.36x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **1.17x** (n=16 of 16) | Roc/C-tuned = **2.36x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 1.17x | Roc/C-tuned = 2.27x
- No-op process medians across workloads: C 1.04-1.49 ms, Roc 1.17-1.52 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## stage-2b1c-affine-bounds (2026-12-04 17:57:34 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 1.78 2.21 2.77
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 17:57:18 ET, reports `Roc compiler version release-fast-db74f990`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 33.62 ±0% | 33.71 ±0% | **33.74 ±0%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 12.78 ±1% | 12.85 ±1% | **18.11 ±0%** | **1.42x** | **1.41x** | yes | exact |
| `aoc_parse_960k` | str/parse | 53.76 ±0% | 8.15 ±1% | **65.90 ±1%** | **1.23x** | **8.09x** | yes | exact |
| `dict_800k` | hash/dict | 32.64 ±1% | 11.66 ±1% | **28.23 ±1%** | **0.87x** | **2.42x** | yes | exact |
| `json_to_str_2m` | str/build | 176.00 ±1% | 12.20 ±2% | **189.94 ±0%** | **1.08x** | **15.57x** | yes | exact |
| `sort_2m` | sort/cmp | 128.41 ±1% | 9.84 ±2% | **109.85 ±1%** | **0.86x** | **11.16x** | yes | exact |
| `nbody_f64` | fp/physics | 16.30 ±1% | 15.53 ±1% | **35.41 ±0%** | **2.17x** | **2.28x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 38.31 ±0% | 14.71 ±1% | **50.07 ±0%** | **1.31x** | **3.40x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 16.65 ±1% | 14.81 ±0% | **7.77 ±1%** | **0.47x** | **0.52x** | yes | exact |
| `binary_trees` | adt/arc | 30.03 ±1% | 9.21 ±1% | **17.59 ±1%** | **0.59x** | **1.91x** | yes | exact |
| `bytecode_vm` | vm/switch | 30.30 ±1% | 15.08 ±1% | **58.89 ±0%** | **1.94x** | **3.90x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 8.46 ±0% | 8.49 ±1% | **9.86 ±0%** | **1.16x** | **1.16x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.19 ±3% | 13.40 ±1% | **10.58 ±2%** | **0.87x** | **0.79x** | yes | exact |
| `closure_pipe` | hof/closure | 14.06 ±1% | 12.46 ±1% | **25.06 ±1%** | **1.78x** | **2.01x** | yes | exact |
| `sieve_2m` | arr/strided | 13.90 ±2% | 13.14 ±2% | **20.05 ±1%** | **1.44x** | **1.53x** | yes | exact |
| `dijkstra_512` | graph/heap | 10.73 ±1% | 9.80 ±1% | **17.02 ±1%** | **1.59x** | **1.74x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.02 / 1.08 / 29.42 | 1.10 / 1.15 / 33.20 | 34.60 / 34.70 / 36.65 | 34.66 / 34.79 / 35.22 | 34.72 / 34.90 / 37.36 | 44.37 / 44.49 / 44.79 | 1.01x | 1.00x | 52/57/54 |
| `list_sum_200m` | 0.96 / 1.04 / 1.20 | 1.04 / 1.12 / 1.17 | 13.70 / 13.81 / 14.38 | 13.74 / 13.88 / 15.14 | 19.14 / 19.23 / 19.69 | 45.67 / 46.22 / 46.60 | 1.39x | 1.38x | 65/67/51 |
| `aoc_parse_960k` | 1.01 / 1.10 / 1.19 | 1.08 / 1.11 / 1.19 | 54.24 / 54.85 / 55.35 | 9.08 / 9.25 / 9.76 | 65.65 / 67.01 / 69.75 | 65.37 / 65.66 / 66.40 | 1.22x | 7.25x | 63/64/52 |
| `dict_800k` | 1.05 / 1.27 / 1.32 | 1.40 / 1.47 / 1.63 | 33.55 / 33.91 / 35.11 | 12.37 / 12.93 / 13.12 | 29.05 / 29.70 / 30.95 | 31.07 / 32.76 / 33.14 | 0.88x | 2.30x | 55/57/91 |
| `json_to_str_2m` | 1.07 / 1.14 / 1.43 | 1.12 / 1.19 / 1.42 | 173.48 / 177.14 / 180.54 | 12.90 / 13.34 / 13.81 | 189.73 / 191.13 / 192.66 | 93.87 / 95.66 / 98.71 | 1.08x | 14.32x | 65/76/67 |
| `sort_2m` | 1.02 / 1.29 / 1.37 | 1.24 / 1.36 / 1.45 | 125.56 / 129.70 / 132.12 | 10.80 / 11.13 / 11.34 | 110.54 / 111.22 / 114.71 | 95.22 / 95.45 / 95.70 | 0.86x | 9.99x | 53/86/220 |
| `nbody_f64` | 0.94 / 1.00 / 1.17 | 1.03 / 1.09 / 1.17 | 17.16 / 17.30 / 17.81 | 16.46 / 16.53 / 17.01 | 36.23 / 36.50 / 37.76 | 30.00 / 30.14 / 30.22 | 2.11x | 2.21x | 95/110/136 |
| `matmul_f64` | 0.98 / 1.03 / 1.15 | 1.06 / 1.13 / 1.35 | 39.08 / 39.34 / 40.02 | 15.64 / 15.74 / 15.92 | 50.87 / 51.20 / 51.41 | 76.68 / 76.83 / 78.33 | 1.30x | 3.25x | 69/67/47 |
| `dec_finance` | 0.97 / 1.00 / 1.11 | 1.03 / 1.09 / 1.15 | 17.38 / 17.65 / 18.30 | 15.69 / 15.82 / 15.94 | 8.64 / 8.86 / 9.01 | 15.18 / 15.35 / 15.51 | 0.50x | 0.56x | 86/88/38 |
| `binary_trees` | 0.95 / 1.04 / 1.17 | 1.03 / 1.10 / 1.40 | 30.11 / 31.07 / 34.61 | 10.07 / 10.25 / 10.44 | 18.31 / 18.69 / 19.11 | 18.18 / 18.39 / 18.63 | 0.60x | 1.82x | 61/60/40 |
| `bytecode_vm` | 0.99 / 1.07 / 1.17 | 1.05 / 1.12 / 1.16 | 31.09 / 31.37 / 31.72 | 15.92 / 16.15 / 16.46 | 58.85 / 60.00 / 60.28 | 95.71 / 95.85 / 96.04 | 1.91x | 3.72x | 56/59/65 |
| `sha256_4mb` | 0.91 / 0.96 / 1.12 | 1.01 / 1.04 / 1.10 | 9.40 / 9.42 / 10.57 | 9.38 / 9.46 / 10.98 | 10.84 / 10.89 / 11.13 | 11.17 / 12.29 / 13.02 | 1.16x | 1.15x | 58/60/63 |
| `json_parse_100k` | 0.98 / 1.01 / 1.12 | 1.03 / 1.07 / 1.24 | 12.83 / 13.19 / 13.96 | 13.96 / 14.41 / 14.67 | 11.31 / 11.65 / 12.56 | 12.61 / 12.85 / 13.01 | 0.88x | 0.81x | 61/62/51 |
| `closure_pipe` | 1.00 / 1.34 / 1.39 | 1.16 / 1.27 / 1.43 | 15.26 / 15.40 / 15.70 | 13.46 / 13.79 / 13.93 | 26.02 / 26.33 / 26.61 | 21.23 / 21.43 / 21.88 | 1.71x | 1.91x | 63/63/46 |
| `sieve_2m` | 0.94 / 1.02 / 1.14 | 1.03 / 1.07 / 1.28 | 14.60 / 14.93 / 15.91 | 13.56 / 14.17 / 14.68 | 20.70 / 21.12 / 22.17 | 23.66 / 23.91 / 24.03 | 1.42x | 1.49x | 93/65/40 |
| `dijkstra_512` | 1.02 / 1.09 / 1.15 | 1.09 / 1.14 / 1.28 | 11.53 / 11.82 / 12.09 | 10.63 / 10.89 / 11.53 | 17.67 / 18.16 / 18.59 | 16.73 / 16.87 / 16.98 | 1.54x | 1.67x | 65/67/73 |

- **Net geomean, all workloads:** Roc/C-idio = **1.14x** (n=16) | Roc/C-tuned = **2.32x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **1.14x** (n=16 of 16) | Roc/C-tuned = **2.32x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 1.14x | Roc/C-tuned = 2.24x
- No-op process medians across workloads: C 0.96-1.34 ms, Roc 1.04-1.47 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-1-list-sroa (2026-12-04 19:40:34 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 2.16 2.66 3.45
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 19:40:19 ET, reports `Roc compiler version release-fast-b94428a2`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 33.74 ±0% | 33.81 ±1% | **33.78 ±1%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 12.92 ±1% | 12.97 ±1% | **17.79 ±0%** | **1.38x** | **1.37x** | yes | exact |
| `aoc_parse_960k` | str/parse | 54.24 ±1% | 8.41 ±3% | **66.87 ±1%** | **1.23x** | **7.95x** | yes | exact |
| `dict_800k` | hash/dict | 35.87 ±3% | 12.26 ±2% | **27.08 ±2%** | **0.76x** | **2.21x** | yes | exact |
| `json_to_str_2m` | str/build | 177.00 ±0% | 12.39 ±2% | **73.13 ±0%** | **0.41x** | **5.90x** | yes | exact |
| `sort_2m` | sort/cmp | 129.41 ±1% | 10.09 ±2% | **110.60 ±1%** | **0.85x** | **10.96x** | yes | exact |
| `nbody_f64` | fp/physics | 16.53 ±1% | 15.82 ±1% | **29.29 ±1%** | **1.77x** | **1.85x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 38.48 ±1% | 14.86 ±1% | **51.52 ±1%** | **1.34x** | **3.47x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 16.54 ±1% | 14.79 ±1% | **7.79 ±3%** | **0.47x** | **0.53x** | yes | exact |
| `binary_trees` | adt/arc | 30.61 ±1% | 9.47 ±2% | **17.85 ±1%** | **0.58x** | **1.89x** | yes | exact |
| `bytecode_vm` | vm/switch | 30.22 ±1% | 15.14 ±1% | **35.73 ±2%** | **1.18x** | **2.36x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 8.51 ±1% | 8.52 ±1% | **9.91 ±1%** | **1.16x** | **1.16x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.21 ±2% | 13.52 ±1% | **10.42 ±3%** | **0.85x** | **0.77x** | yes | exact |
| `closure_pipe` | hof/closure | 14.18 ±1% | 12.60 ±1% | **17.30 ±1%** | **1.22x** | **1.37x** | yes | exact |
| `sieve_2m` | arr/strided | 14.15 ±2% | 13.59 ±2% | **20.50 ±1%** | **1.45x** | **1.51x** | yes | exact |
| `dijkstra_512` | graph/heap | 10.73 ±2% | 9.78 ±2% | **15.09 ±1%** | **1.41x** | **1.54x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.01 / 1.16 / 110.71 | 1.16 / 1.31 / 106.77 | 34.73 / 34.91 / 45.67 | 34.72 / 34.97 / 37.25 | 34.68 / 35.09 / 45.81 | 44.57 / 44.80 / 44.83 | 1.01x | 1.00x | 55/61/57 |
| `list_sum_200m` | 1.00 / 1.10 / 1.19 | 1.12 / 1.16 / 1.34 | 13.87 / 14.02 / 14.26 | 13.92 / 14.07 / 14.30 | 18.86 / 18.95 / 19.14 | 45.81 / 46.65 / 47.56 | 1.35x | 1.35x | 61/65/50 |
| `aoc_parse_960k` | 1.01 / 1.20 / 1.44 | 1.14 / 1.21 / 1.35 | 54.66 / 55.44 / 56.59 | 9.16 / 9.61 / 10.06 | 66.40 / 68.08 / 70.27 | 65.56 / 66.56 / 67.21 | 1.23x | 7.08x | 77/68/53 |
| `dict_800k` | 1.13 / 1.33 / 1.58 | 1.46 / 1.56 / 1.80 | 35.78 / 37.20 / 54.25 | 12.80 / 13.59 / 14.06 | 28.23 / 28.64 / 39.19 | 32.39 / 32.79 / 33.31 | 0.77x | 2.11x | 59/62/101 |
| `json_to_str_2m` | 1.04 / 1.31 / 1.45 | 1.17 / 1.25 / 1.47 | 175.74 / 178.31 / 181.27 | 13.11 / 13.70 / 14.47 | 74.04 / 74.38 / 75.16 | 92.68 / 97.86 / 105.13 | 0.42x | 5.43x | 63/72/70 |
| `sort_2m` | 1.18 / 1.44 / 2.52 | 1.34 / 1.50 / 1.70 | 125.34 / 130.85 / 133.60 | 11.06 / 11.53 / 12.57 | 110.54 / 112.09 / 119.07 | 95.05 / 96.41 / 101.24 | 0.86x | 9.73x | 54/81/222 |
| `nbody_f64` | 0.99 / 1.07 / 1.21 | 1.09 / 1.19 / 1.50 | 17.35 / 17.61 / 17.99 | 16.62 / 16.90 / 17.86 | 30.22 / 30.48 / 30.66 | 30.53 / 30.85 / 30.94 | 1.73x | 1.80x | 94/109/115 |
| `matmul_f64` | 0.95 / 1.02 / 1.17 | 1.05 / 1.17 / 1.41 | 39.25 / 39.50 / 39.99 | 15.67 / 15.88 / 16.52 | 52.38 / 52.69 / 53.08 | 77.00 / 77.38 / 79.11 | 1.33x | 3.32x | 67/69/49 |
| `dec_finance` | 0.95 / 1.03 / 1.43 | 1.03 / 1.12 / 1.61 | 17.40 / 17.57 / 20.32 | 15.64 / 15.83 / 17.22 | 8.56 / 8.90 / 9.20 | 15.09 / 15.19 / 15.31 | 0.51x | 0.56x | 87/89/37 |
| `binary_trees` | 0.97 / 1.10 / 1.40 | 1.07 / 1.18 / 1.41 | 30.98 / 31.71 / 32.46 | 10.34 / 10.57 / 10.82 | 18.59 / 19.03 / 20.22 | 18.71 / 18.95 / 19.77 | 0.60x | 1.80x | 62/62/43 |
| `bytecode_vm` | 0.98 / 1.11 / 1.32 | 1.01 / 1.16 / 1.38 | 30.87 / 31.33 / 32.17 | 15.89 / 16.25 / 16.64 | 35.32 / 36.89 / 39.18 | 96.70 / 97.18 / 97.45 | 1.18x | 2.27x | 57/60/66 |
| `sha256_4mb` | 0.95 / 0.98 / 1.32 | 1.01 / 1.07 / 1.23 | 9.39 / 9.49 / 12.02 | 9.42 / 9.50 / 11.20 | 10.86 / 10.98 / 12.54 | 11.22 / 11.26 / 12.66 | 1.16x | 1.16x | 59/59/66 |
| `json_parse_100k` | 1.01 / 1.06 / 1.34 | 1.09 / 1.17 / 1.27 | 12.95 / 13.27 / 14.66 | 14.21 / 14.58 / 15.01 | 10.81 / 11.59 / 13.12 | 12.64 / 13.07 / 13.33 | 0.87x | 0.79x | 64/64/52 |
| `closure_pipe` | 0.96 / 1.32 / 1.52 | 1.18 / 1.24 / 1.43 | 15.37 / 15.51 / 16.71 | 13.62 / 13.92 / 14.53 | 18.39 / 18.54 / 19.89 | 21.47 / 21.70 / 21.82 | 1.20x | 1.33x | 66/62/48 |
| `sieve_2m` | 1.03 / 1.11 / 1.38 | 1.11 / 1.19 / 1.34 | 14.81 / 15.25 / 16.24 | 13.93 / 14.70 / 15.29 | 21.29 / 21.69 / 22.26 | 23.69 / 24.08 / 24.33 | 1.42x | 1.48x | 97/65/40 |
| `dijkstra_512` | 1.01 / 1.06 / 1.34 | 1.03 / 1.14 / 1.28 | 11.40 / 11.79 / 13.37 | 10.34 / 10.84 / 12.10 | 15.72 / 16.23 / 17.29 | 16.61 / 16.76 / 17.01 | 1.38x | 1.50x | 68/73/79 |

- **Net geomean, all workloads:** Roc/C-idio = **0.99x** (n=16) | Roc/C-tuned = **2.00x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.99x** (n=16 of 16) | Roc/C-tuned = **2.00x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.99x | Roc/C-tuned = 1.94x
- No-op process medians across workloads: C 0.98-1.44 ms, Roc 1.07-1.56 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-2-threaded-jt (2026-12-04 20:44:03 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 10.22 10.97 13.10
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 20:43:54 ET, reports `Roc compiler version release-fast-bb32c77d`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 36.72 ±1% | 36.77 ±1% | **36.80 ±1%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 14.68 ±3% | 14.59 ±2% | **21.07 ±4%** | **1.44x** | **1.44x** | yes | exact |
| `aoc_parse_960k` | str/parse | 58.61 ±2% | 9.31 ±4% | **72.16 ±2%** | **1.23x** | **7.75x** | yes | exact |
| `dict_800k` | hash/dict | 59.95 ±4% | 14.73 ±4% | **40.58 ±3%** | **0.68x** | **2.75x** | yes | exact |
| `json_to_str_2m` | str/build | 188.94 ±1% | 13.51 ±4% | **81.35 ±3%** | **0.43x** | **6.02x** | yes | exact |
| `sort_2m` | sort/cmp | 146.75 ±1% | 13.07 ±8% | **125.51 ±1%** | **0.86x** | **9.60x** | yes | exact |
| `nbody_f64` | fp/physics | 18.30 ±3% | 17.15 ±2% | **33.74 ±1%** | **1.84x** | **1.97x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 45.87 ±2% | 17.38 ±2% | **58.32 ±1%** | **1.27x** | **3.36x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 18.69 ±2% | 16.90 ±2% | **8.51 ±5%** | **0.46x** | **0.50x** | yes | exact |
| `binary_trees` | adt/arc | 33.56 ±2% | 10.54 ±3% | **20.47 ±3%** | **0.61x** | **1.94x** | yes | exact |
| `bytecode_vm` | vm/switch | 33.20 ±2% | 18.03 ±5% | **36.50 ±6%** | **1.10x** | **2.02x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 10.55 ±8% | 11.30 ±6% | **12.64 ±9%** | **1.20x** | **1.12x** | yes | exact |
| `json_parse_100k` | parse/fsm | 14.60 ±3% | 15.98 ±2% | **12.47 ±5%** | **0.85x** | **0.78x** | yes | exact |
| `closure_pipe` | hof/closure | 18.67 ±4% | 17.11 ±4% | **24.55 ±7%** | **1.31x** | **1.43x** | yes | exact |
| `sieve_2m` | arr/strided | 16.23 ±2% | 15.02 ±4% | **23.90 ±3%** | **1.47x** | **1.59x** | yes | exact |
| `dijkstra_512` | graph/heap | 12.83 ±2% | 12.07 ±1% | **18.42 ±2%** | **1.44x** | **1.53x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.34 / 1.77 / 26.67 | 1.75 / 1.95 / 85.98 | 37.45 / 38.49 / 39.08 | 37.81 / 38.53 / 39.32 | 37.91 / 38.75 / 41.36 | 48.23 / 48.37 / 49.54 | 1.01x | 1.01x | 63/72/61 |
| `list_sum_200m` | 1.62 / 1.91 / 2.22 | 1.74 / 1.98 / 2.25 | 15.72 / 16.58 / 17.32 | 15.72 / 16.50 / 17.53 | 21.88 / 23.05 / 25.25 | 52.33 / 53.28 / 53.43 | 1.39x | 1.40x | 73/82/56 |
| `aoc_parse_960k` | 1.31 / 1.82 / 2.28 | 1.59 / 1.79 / 2.37 | 58.36 / 60.43 / 62.55 | 10.87 / 11.13 / 13.01 | 71.26 / 73.95 / 77.30 | 72.25 / 72.37 / 74.72 | 1.22x | 6.64x | 91/82/65 |
| `dict_800k` | 1.33 / 1.70 / 2.48 | 1.70 / 1.84 / 2.11 | 59.12 / 61.65 / 69.39 | 15.84 / 16.43 / 16.95 | 40.52 / 42.42 / 49.57 | 45.83 / 46.07 / 48.05 | 0.69x | 2.58x | 72/70/108 |
| `json_to_str_2m` | 1.69 / 1.93 / 2.28 | 1.82 / 1.98 / 2.34 | 188.04 / 190.87 / 198.43 | 14.53 / 15.43 / 16.36 | 79.97 / 83.33 / 91.78 | 106.26 / 113.37 / 115.99 | 0.44x | 5.40x | 76/87/84 |
| `sort_2m` | 1.65 / 2.10 / 6.39 | 1.91 / 2.34 / 6.63 | 146.92 / 148.85 / 195.68 | 13.72 / 15.17 / 19.30 | 125.58 / 127.85 / 159.74 | 108.90 / 110.62 / 111.99 | 0.86x | 8.43x | 67/103/283 |
| `nbody_f64` | 1.56 / 1.99 / 2.37 | 2.01 / 2.12 / 2.30 | 19.70 / 20.29 / 22.89 | 18.79 / 19.15 / 20.89 | 34.57 / 35.86 / 36.69 | 34.08 / 35.10 / 35.68 | 1.77x | 1.87x | 112/131/133 |
| `matmul_f64` | 1.69 / 2.04 / 2.19 | 2.03 / 2.18 / 3.35 | 44.83 / 47.91 / 49.64 | 18.06 / 19.42 / 21.63 | 59.04 / 60.50 / 62.26 | 85.85 / 87.09 / 88.24 | 1.26x | 3.12x | 78/102/66 |
| `dec_finance` | 1.31 / 1.81 / 2.15 | 1.72 / 1.97 / 2.25 | 19.79 / 20.50 / 20.84 | 17.83 / 18.71 / 19.29 | 10.15 / 10.48 / 11.27 | 17.57 / 18.04 / 18.96 | 0.51x | 0.56x | 97/99/44 |
| `binary_trees` | 1.50 / 1.87 / 2.20 | 1.76 / 2.07 / 2.36 | 34.38 / 35.43 / 39.77 | 12.00 / 12.41 / 12.76 | 21.52 / 22.54 / 25.25 | 21.58 / 21.71 / 22.14 | 0.64x | 1.82x | 71/74/50 |
| `bytecode_vm` | 1.39 / 2.05 / 4.37 | 1.82 / 2.21 / 3.11 | 33.67 / 35.25 / 40.03 | 18.84 / 20.09 / 23.60 | 36.52 / 38.71 / 42.81 | 100.36 / 102.53 / 104.89 | 1.10x | 1.93x | 61/68/75 |
| `sha256_4mb` | 1.43 / 1.96 / 2.58 | 1.89 / 2.16 / 4.41 | 11.53 / 12.51 / 15.12 | 11.67 / 13.25 / 18.20 | 12.82 / 14.80 / 18.35 | 13.90 / 14.43 / 15.31 | 1.18x | 1.12x | 65/69/74 |
| `json_parse_100k` | 1.69 / 1.85 / 2.17 | 1.79 / 2.02 / 2.16 | 15.41 / 16.45 / 17.72 | 16.80 / 17.84 / 18.50 | 13.54 / 14.50 / 16.03 | 15.11 / 15.73 / 16.73 | 0.88x | 0.81x | 69/72/57 |
| `closure_pipe` | 1.62 / 2.06 / 3.08 | 1.93 / 2.12 / 4.14 | 19.73 / 20.73 / 23.43 | 17.02 / 19.17 / 20.87 | 23.82 / 26.67 / 33.28 | 28.72 / 29.60 / 32.69 | 1.29x | 1.39x | 76/75/55 |
| `sieve_2m` | 1.71 / 2.07 / 3.05 | 1.99 / 2.17 / 3.44 | 17.69 / 18.30 / 18.96 | 16.46 / 17.09 / 17.75 | 24.67 / 26.07 / 27.68 | 27.59 / 28.02 / 29.68 | 1.42x | 1.53x | 116/76/46 |
| `dijkstra_512` | 1.77 / 1.91 / 2.25 | 1.83 / 2.02 / 2.36 | 14.30 / 14.74 / 15.61 | 13.63 / 13.99 / 14.85 | 19.29 / 20.44 / 22.06 | 20.09 / 20.79 / 21.19 | 1.39x | 1.46x | 77/83/89 |

- **Net geomean, all workloads:** Roc/C-idio = **0.99x** (n=16) | Roc/C-tuned = **2.01x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.99x** (n=16 of 16) | Roc/C-tuned = **2.01x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 1.00x | Roc/C-tuned = 1.92x
- No-op process medians across workloads: C 1.70-2.10 ms, Roc 1.79-2.34 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-3-sieve-simd (2026-12-04 21:31:28 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 25.46 20.80 14.82
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 21:31:08 ET, reports `Roc compiler version release-fast-3f39e7f9`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 41.11 ±3% | 41.09 ±5% | **43.63 ±3%** | **1.06x** | **1.06x** | yes | exact |
| `list_sum_200m` | list/loop | 16.58 ±9% | 17.44 ±12% | **27.40 ±8%** | **1.65x** | **1.57x** | yes | exact |
| `aoc_parse_960k` | str/parse | 70.07 ±12% | 11.88 ±14% | **87.83 ±14%** | **1.25x** | **7.40x** | yes | exact |
| `dict_800k` | hash/dict | 97.91 ±10% | 19.32 ±12% | **70.64 ±12%** | **0.72x** | **3.66x** | yes | exact |
| `json_to_str_2m` | str/build | 209.60 ±6% | 14.51 ±10% | **104.51 ±7%** | **0.50x** | **7.20x** | yes | exact |
| `sort_2m` | sort/cmp | 156.90 ±3% | 13.55 ±4% | **135.58 ±3%** | **0.86x** | **10.01x** | yes | exact |
| `nbody_f64` | fp/physics | 20.39 ±2% | 20.27 ±6% | **37.69 ±2%** | **1.85x** | **1.86x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 52.03 ±10% | 19.97 ±10% | **66.28 ±8%** | **1.27x** | **3.32x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 19.43 ±3% | 17.73 ±5% | **9.46 ±6%** | **0.49x** | **0.53x** | yes | exact |
| `binary_trees` | adt/arc | 42.37 ±2% | 12.99 ±9% | **24.86 ±6%** | **0.59x** | **1.91x** | yes | exact |
| `bytecode_vm` | vm/switch | 34.98 ±2% | 20.60 ±4% | **40.84 ±3%** | **1.17x** | **1.98x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 11.82 ±3% | 12.15 ±5% | **13.05 ±6%** | **1.10x** | **1.07x** | yes | exact |
| `json_parse_100k` | parse/fsm | 19.26 ±7% | 20.94 ±9% | **16.54 ±10%** | **0.86x** | **0.79x** | yes | exact |
| `closure_pipe` | hof/closure | 21.09 ±5% | 17.98 ±7% | **30.02 ±5%** | **1.42x** | **1.67x** | yes | exact |
| `sieve_2m` | arr/strided | 17.12 ±6% | 15.69 ±5% | **15.85 ±5%** | **0.93x** | **1.01x** | yes | exact |
| `dijkstra_512` | graph/heap | 15.22 ±10% | 14.59 ±10% | **22.63 ±5%** | **1.49x** | **1.55x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.95 / 2.15 / 145.11 | 2.01 / 2.35 / 140.04 | 41.02 / 43.26 / 48.01 | 40.49 / 43.24 / 49.65 | 42.42 / 45.98 / 51.33 | 58.03 / 62.06 / 68.78 | 1.06x | 1.06x | 112/178/89 |
| `list_sum_200m` | 1.92 / 2.24 / 9.99 | 2.14 / 2.51 / 4.22 | 16.51 / 18.82 / 23.91 | 17.38 / 19.68 / 26.62 | 26.03 / 29.91 / 49.97 | 68.39 / 69.19 / 84.64 | 1.59x | 1.52x | 124/166/89 |
| `aoc_parse_960k` | 1.92 / 2.21 / 3.23 | 2.07 / 2.52 / 4.57 | 61.41 / 72.28 / 99.80 | 11.73 / 14.09 / 19.40 | 74.84 / 90.35 / 112.18 | 80.44 / 82.78 / 87.42 | 1.25x | 6.41x | 97/101/82 |
| `dict_800k` | 2.10 / 3.27 / 10.86 | 2.34 / 3.33 / 5.43 | 77.68 / 101.18 / 118.38 | 19.73 / 22.58 / 29.85 | 64.10 / 73.97 / 93.85 | 69.05 / 81.91 / 87.30 | 0.73x | 3.28x | 84/87/138 |
| `json_to_str_2m` | 1.79 / 2.54 / 4.71 | 2.13 / 2.42 / 3.04 | 200.23 / 212.13 / 244.48 | 15.49 / 17.05 / 21.35 | 89.75 / 106.93 / 117.44 | 135.91 / 140.61 / 145.73 | 0.50x | 6.27x | 94/109/103 |
| `sort_2m` | 1.80 / 2.32 / 3.91 | 2.09 / 2.32 / 3.13 | 151.60 / 159.22 / 183.32 | 14.28 / 15.87 / 19.44 | 131.09 / 137.90 / 154.20 | 122.99 / 124.61 / 134.33 | 0.87x | 8.69x | 87/121/328 |
| `nbody_f64` | 1.88 / 2.29 / 2.59 | 1.99 / 2.36 / 2.57 | 21.23 / 22.67 / 24.43 | 19.22 / 22.56 / 28.84 | 38.40 / 40.06 / 43.94 | 41.09 / 42.04 / 44.16 | 1.77x | 1.78x | 144/166/174 |
| `matmul_f64` | 1.89 / 2.28 / 3.39 | 2.21 / 2.39 / 2.70 | 45.31 / 54.31 / 67.81 | 19.77 / 22.25 / 25.73 | 61.29 / 68.67 / 82.88 | 85.97 / 86.46 / 88.31 | 1.26x | 3.09x | 95/98/66 |
| `dec_finance` | 1.99 / 2.18 / 2.40 | 2.14 / 2.45 / 2.69 | 20.72 / 21.61 / 22.85 | 18.24 / 19.92 / 25.88 | 10.05 / 11.91 / 12.72 | 19.49 / 20.26 / 21.05 | 0.55x | 0.60x | 128/128/51 |
| `binary_trees` | 1.91 / 2.52 / 4.47 | 2.16 / 2.53 / 9.92 | 41.24 / 44.89 / 50.54 | 13.06 / 15.51 / 20.29 | 25.19 / 27.39 / 32.74 | 26.23 / 29.80 / 30.15 | 0.61x | 1.77x | 95/99/61 |
| `bytecode_vm` | 1.67 / 2.24 / 2.52 | 2.12 / 2.36 / 2.74 | 35.20 / 37.22 / 39.73 | 20.12 / 22.84 / 26.16 | 38.74 / 43.20 / 47.12 | 105.55 / 106.54 / 110.70 | 1.16x | 1.89x | 84/86/98 |
| `sha256_4mb` | 1.93 / 2.36 / 14.36 | 2.09 / 2.42 / 3.84 | 13.50 / 14.18 / 30.13 | 12.90 / 14.50 / 16.27 | 14.41 / 15.47 / 26.19 | 16.46 / 17.72 / 18.70 | 1.09x | 1.07x | 91/84/95 |
| `json_parse_100k` | 2.11 / 2.51 / 7.01 | 2.45 / 3.08 / 12.98 | 18.35 / 21.77 / 32.11 | 19.17 / 23.45 / 36.19 | 18.39 / 19.63 / 35.35 | 18.88 / 20.25 / 21.64 | 0.90x | 0.84x | 83/86/81 |
| `closure_pipe` | 1.89 / 2.24 / 4.78 | 2.12 / 2.41 / 3.05 | 21.76 / 23.33 / 27.78 | 18.60 / 20.22 / 22.74 | 27.21 / 32.43 / 36.89 | 37.62 / 38.58 / 39.07 | 1.39x | 1.60x | 92/91/71 |
| `sieve_2m` | 1.84 / 2.27 / 2.47 | 2.21 / 2.46 / 2.65 | 17.59 / 19.39 / 22.27 | 16.26 / 17.96 / 21.85 | 16.84 / 18.31 / 23.35 | 26.68 / 33.45 / 34.25 | 0.94x | 1.02x | 143/105/61 |
| `dijkstra_512` | 2.01 / 2.43 / 2.73 | 2.25 / 2.51 / 3.54 | 15.54 / 17.65 / 22.25 | 14.55 / 17.02 / 20.19 | 22.28 / 25.14 / 27.58 | 22.45 / 25.16 / 28.59 | 1.42x | 1.48x | 106/104/116 |

- **Net geomean, all workloads:** Roc/C-idio = **1.00x** (n=16) | Roc/C-tuned = **2.04x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **1.00x** (n=16 of 16) | Roc/C-tuned = **2.04x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 1.00x | Roc/C-tuned = 1.95x
- No-op process medians across workloads: C 2.15-3.27 ms, Roc 2.32-3.33 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-4-str-split-fast (2026-12-04 22:00:03 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 13.35 16.37 16.33
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 21:59:51 ET, reports `Roc compiler version release-fast-cb03d3b1`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 49.98 ±4% | 50.86 ±4% | **52.73 ±1%** | **1.06x** | **1.04x** | yes | exact |
| `list_sum_200m` | list/loop | 17.03 ±4% | 17.55 ±4% | **24.15 ±3%** | **1.42x** | **1.38x** | yes | exact |
| `aoc_parse_960k` | str/parse | 74.00 ±6% | 12.13 ±10% | **60.66 ±6%** | **0.82x** | **5.00x** | yes | exact |
| `dict_800k` | hash/dict | 68.16 ±2% | 17.24 ±4% | **52.64 ±4%** | **0.77x** | **3.05x** | yes | exact |
| `json_to_str_2m` | str/build | 247.48 ±5% | 17.41 ±9% | **111.42 ±2%** | **0.45x** | **6.40x** | yes | exact |
| `sort_2m` | sort/cmp | 157.44 ±4% | 13.13 ±6% | **136.53 ±3%** | **0.87x** | **10.39x** | yes | exact |
| `nbody_f64` | fp/physics | 24.53 ±5% | 22.58 ±8% | **44.93 ±6%** | **1.83x** | **1.99x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 58.92 ±2% | 22.28 ±4% | **74.84 ±4%** | **1.27x** | **3.36x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 23.08 ±6% | 20.65 ±5% | **9.89 ±16%** | **0.43x** | **0.48x** | yes | exact |
| `binary_trees` | adt/arc | 41.39 ±6% | 12.44 ±8% | **24.47 ±10%** | **0.59x** | **1.97x** | yes | exact |
| `bytecode_vm` | vm/switch | 39.04 ±4% | 21.09 ±4% | **42.15 ±3%** | **1.08x** | **2.00x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 12.18 ±4% | 12.48 ±6% | **13.35 ±3%** | **1.10x** | **1.07x** | yes | exact |
| `json_parse_100k` | parse/fsm | 17.08 ±4% | 18.98 ±4% | **14.76 ±5%** | **0.86x** | **0.78x** | yes | exact |
| `closure_pipe` | hof/closure | 20.02 ±4% | 17.62 ±4% | **26.15 ±4%** | **1.31x** | **1.48x** | yes | exact |
| `sieve_2m` | arr/strided | 17.91 ±3% | 16.06 ±3% | **17.13 ±4%** | **0.96x** | **1.07x** | yes | exact |
| `dijkstra_512` | graph/heap | 14.06 ±5% | 13.07 ±6% | **19.66 ±7%** | **1.40x** | **1.50x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.50 / 2.29 / 105.36 | 2.13 / 2.38 / 105.91 | 48.89 / 52.28 / 56.00 | 48.42 / 53.15 / 55.59 | 50.77 / 55.11 / 58.32 | 59.75 / 63.16 / 68.88 | 1.05x | 1.04x | 68/129/70 |
| `list_sum_200m` | 1.88 / 1.98 / 2.32 | 1.93 / 2.29 / 2.78 | 17.89 / 19.01 / 20.09 | 17.93 / 19.53 / 20.53 | 25.54 / 26.44 / 27.98 | 63.41 / 68.32 / 70.94 | 1.39x | 1.35x | 88/126/73 |
| `aoc_parse_960k` | 2.06 / 2.16 / 2.92 | 2.00 / 2.33 / 2.73 | 67.86 / 76.17 / 85.78 | 12.64 / 14.29 / 15.82 | 56.53 / 62.99 / 70.08 | 65.04 / 67.51 / 70.79 | 0.83x | 4.41x | 104/115/85 |
| `dict_800k` | 1.49 / 1.95 / 2.49 | 1.88 / 2.13 / 2.73 | 67.35 / 70.12 / 91.30 | 17.18 / 19.20 / 23.26 | 49.67 / 54.77 / 65.29 | 65.81 / 72.40 / 79.65 | 0.78x | 2.85x | 94/101/128 |
| `json_to_str_2m` | 1.89 / 2.24 / 3.48 | 2.05 / 2.27 / 4.93 | 219.67 / 249.72 / 273.93 | 16.16 / 19.65 / 22.35 | 98.91 / 113.68 / 116.31 | 103.38 / 112.02 / 115.96 | 0.46x | 5.79x | 95/115/103 |
| `sort_2m` | 1.49 / 1.96 / 2.69 | 1.83 / 2.03 / 2.37 | 152.13 / 159.40 / 185.24 | 14.05 / 15.10 / 19.70 | 130.55 / 138.56 / 165.68 | 137.79 / 144.26 / 149.08 | 0.87x | 9.18x | 105/192/426 |
| `nbody_f64` | 1.87 / 2.34 / 3.41 | 2.22 / 2.66 / 7.86 | 23.38 / 26.87 / 33.40 | 22.05 / 24.93 / 42.41 | 42.55 / 47.58 / 56.87 | 44.82 / 45.90 / 49.55 | 1.77x | 1.91x | 168/300/216 |
| `matmul_f64` | 1.95 / 2.23 / 3.68 | 2.19 / 2.44 / 4.31 | 56.53 / 61.15 / 64.56 | 22.37 / 24.51 / 26.52 | 69.88 / 77.28 / 81.62 | 101.82 / 106.72 / 110.84 | 1.26x | 3.15x | 107/126/84 |
| `dec_finance` | 2.01 / 2.25 / 3.66 | 2.15 / 2.51 / 3.61 | 21.73 / 25.33 / 27.96 | 20.01 / 22.90 / 30.44 | 10.48 / 12.41 / 14.81 | 22.11 / 23.87 / 24.95 | 0.49x | 0.54x | 138/164/64 |
| `binary_trees` | 1.82 / 2.13 / 2.47 | 1.97 / 2.23 / 2.87 | 39.05 / 43.51 / 48.93 | 13.20 / 14.57 / 17.09 | 23.52 / 26.70 / 30.36 | 26.71 / 27.44 / 28.09 | 0.61x | 1.83x | 104/116/82 |
| `bytecode_vm` | 1.72 / 2.05 / 2.77 | 1.99 / 2.14 / 3.31 | 37.52 / 41.09 / 44.47 | 21.93 / 23.14 / 25.41 | 41.15 / 44.29 / 50.27 | 114.36 / 121.22 / 124.67 | 1.08x | 1.91x | 105/112/107 |
| `sha256_4mb` | 1.81 / 2.00 / 2.54 | 1.88 / 2.08 / 3.12 | 13.30 / 14.18 / 15.42 | 13.33 / 14.48 / 15.88 | 14.98 / 15.43 / 16.60 | 15.22 / 15.86 / 16.25 | 1.09x | 1.07x | 102/104/108 |
| `json_parse_100k` | 1.78 / 1.99 / 2.31 | 1.91 / 2.21 / 2.44 | 17.77 / 19.07 / 20.27 | 18.38 / 20.97 / 22.50 | 15.08 / 16.97 / 18.26 | 17.12 / 17.94 / 18.66 | 0.89x | 0.81x | 126/129/123 |
| `closure_pipe` | 1.76 / 2.09 / 2.37 | 1.93 / 2.11 / 2.46 | 21.05 / 22.11 / 23.28 | 18.65 / 19.71 / 21.11 | 25.90 / 28.25 / 29.68 | 34.16 / 35.64 / 37.69 | 1.28x | 1.43x | 137/112/80 |
| `sieve_2m` | 1.84 / 2.03 / 2.62 | 1.86 / 2.10 / 2.86 | 18.97 / 19.94 / 21.59 | 16.99 / 18.09 / 19.54 | 18.35 / 19.23 / 26.28 | 30.10 / 30.55 / 32.92 | 0.96x | 1.06x | 163/100/59 |
| `dijkstra_512` | 1.62 / 2.02 / 3.10 | 1.84 / 2.16 / 2.75 | 14.12 / 16.07 / 17.68 | 13.98 / 15.08 / 17.04 | 20.45 / 21.81 / 24.91 | 22.69 / 22.83 / 23.62 | 1.36x | 1.45x | 107/121/126 |

- **Net geomean, all workloads:** Roc/C-idio = **0.94x** (n=16) | Roc/C-tuned = **1.93x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.94x** (n=16 of 16) | Roc/C-tuned = **1.93x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.95x | Roc/C-tuned = 1.86x
- No-op process medians across workloads: C 1.95-2.34 ms, Roc 2.03-2.66 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-5-tostr-sort (2026-12-04 22:24:18 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 11.90 14.09 14.11
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-04 22:24:09 ET, reports `Roc compiler version release-fast-6f8ec070`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- **COMPILER CHECK OVERRIDDEN (`--allow-stale-compiler`): these numbers may not describe the current source tree.** Reasons: the source tree has 3 uncommitted path(s) under src/ or build.zig (src/builtins/scoped_arena.zig, src/lir/escape_arena.zig, src/lir/escape_arena_fuzz_test.zig), which the binary's commit hash does not reflect.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 35.62 ±1% | 35.78 ±1% | **35.59 ±0%** | **1.00x** | **0.99x** | yes | exact |
| `list_sum_200m` | list/loop | 13.11 ±1% | 13.29 ±1% | **18.13 ±1%** | **1.38x** | **1.36x** | yes | exact |
| `aoc_parse_960k` | str/parse | 57.25 ±1% | 8.93 ±3% | **47.24 ±3%** | **0.83x** | **5.29x** | yes | exact |
| `dict_800k` | hash/dict | 43.01 ±1% | 13.17 ±2% | **29.97 ±2%** | **0.70x** | **2.28x** | yes | exact |
| `json_to_str_2m` | str/build | 185.80 ±1% | 12.96 ±4% | **76.43 ±2%** | **0.41x** | **5.90x** | yes | exact |
| `sort_2m` | sort/cmp | 143.95 ±1% | 11.30 ±2% | **46.57 ±1%** | **0.32x** | **4.12x** | yes | exact |
| `nbody_f64` | fp/physics | 17.27 ±2% | 16.79 ±2% | **30.82 ±1%** | **1.78x** | **1.84x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 41.26 ±1% | 16.06 ±1% | **56.08 ±1%** | **1.36x** | **3.49x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 17.53 ±1% | 15.90 ±1% | **8.17 ±2%** | **0.47x** | **0.51x** | yes | exact |
| `binary_trees` | adt/arc | 31.89 ±1% | 9.99 ±2% | **18.18 ±1%** | **0.57x** | **1.82x** | yes | exact |
| `bytecode_vm` | vm/switch | 32.59 ±1% | 15.99 ±1% | **32.62 ±3%** | **1.00x** | **2.04x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 9.17 ±4% | 9.27 ±2% | **10.57 ±3%** | **1.15x** | **1.14x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.83 ±2% | 14.41 ±1% | **11.22 ±4%** | **0.87x** | **0.78x** | yes | exact |
| `closure_pipe` | hof/closure | 15.57 ±1% | 13.70 ±3% | **19.50 ±2%** | **1.25x** | **1.42x** | yes | exact |
| `sieve_2m` | arr/strided | 14.69 ±1% | 14.21 ±2% | **14.29 ±2%** | **0.97x** | **1.01x** | yes | exact |
| `dijkstra_512` | graph/heap | 11.68 ±2% | 10.97 ±2% | **16.18 ±1%** | **1.38x** | **1.48x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.15 / 1.42 / 26.78 | 1.32 / 1.51 / 26.47 | 36.88 / 37.04 / 37.44 | 36.85 / 37.20 / 37.60 | 36.92 / 37.10 / 37.62 | 47.09 / 47.47 / 47.95 | 1.00x | 1.00x | 53/63/56 |
| `list_sum_200m` | 1.03 / 1.32 / 1.53 | 1.28 / 1.45 / 1.59 | 14.33 / 14.42 / 14.77 | 14.33 / 14.61 / 14.95 | 19.49 / 19.58 / 19.93 | 48.78 / 49.21 / 49.44 | 1.36x | 1.34x | 61/70/48 |
| `aoc_parse_960k` | 1.07 / 1.44 / 1.78 | 1.28 / 1.39 / 1.81 | 57.49 / 58.69 / 59.65 | 9.69 / 10.37 / 10.81 | 46.59 / 48.64 / 50.62 | 56.50 / 57.48 / 58.88 | 0.83x | 4.69x | 77/70/57 |
| `dict_800k` | 1.08 / 1.49 / 1.67 | 1.55 / 1.63 / 1.84 | 43.37 / 44.50 / 46.81 | 14.03 / 14.66 / 15.56 | 30.77 / 31.60 / 34.56 | 35.48 / 36.84 / 38.58 | 0.71x | 2.16x | 65/65/96 |
| `json_to_str_2m` | 1.08 / 1.60 / 2.04 | 1.50 / 1.63 / 2.07 | 184.01 / 187.40 / 192.15 | 14.01 / 14.56 / 15.35 | 76.78 / 78.06 / 109.01 | 102.18 / 103.45 / 107.85 | 0.42x | 5.36x | 66/77/75 |
| `sort_2m` | 1.32 / 1.73 / 2.18 | 1.73 / 1.83 / 2.54 | 142.62 / 145.68 / 155.28 | 12.52 / 13.03 / 13.92 | 47.20 / 48.39 / 51.51 | 42.63 / 43.22 / 43.29 | 0.33x | 3.71x | 57/100/232 |
| `nbody_f64` | 1.21 / 1.70 / 2.19 | 1.60 / 1.76 / 2.14 | 18.66 / 18.98 / 19.58 | 18.02 / 18.49 / 19.02 | 31.99 / 32.58 / 33.21 | 32.33 / 32.57 / 33.20 | 1.72x | 1.76x | 121/137/130 |
| `matmul_f64` | 1.28 / 1.73 / 1.84 | 1.55 / 1.73 / 1.89 | 42.45 / 42.98 / 43.85 | 17.48 / 17.78 / 18.22 | 56.68 / 57.82 / 59.76 | 82.69 / 83.07 / 83.51 | 1.35x | 3.25x | 67/73/50 |
| `dec_finance` | 1.13 / 1.55 / 1.73 | 1.49 / 1.60 / 1.81 | 18.84 / 19.08 / 19.45 | 17.05 / 17.46 / 17.62 | 9.42 / 9.77 / 10.08 | 16.56 / 16.94 / 17.07 | 0.51x | 0.56x | 88/96/42 |
| `binary_trees` | 1.26 / 1.57 / 2.03 | 1.53 / 1.75 / 1.88 | 32.78 / 33.46 / 34.06 | 11.22 / 11.56 / 11.92 | 19.67 / 19.93 / 20.32 | 19.97 / 20.27 / 20.60 | 0.60x | 1.72x | 65/65/47 |
| `bytecode_vm` | 1.31 / 1.49 / 1.67 | 1.45 / 1.66 / 2.11 | 33.40 / 34.08 / 34.22 | 17.03 / 17.47 / 19.17 | 32.12 / 34.28 / 36.60 | 100.66 / 101.36 / 102.17 | 1.01x | 1.96x | 60/62/71 |
| `sha256_4mb` | 1.15 / 1.47 / 1.95 | 1.37 / 1.65 / 1.89 | 10.30 / 10.64 / 11.52 | 10.41 / 10.73 / 12.19 | 11.98 / 12.22 / 13.56 | 12.18 / 12.38 / 12.55 | 1.15x | 1.14x | 62/64/67 |
| `json_parse_100k` | 1.17 / 1.56 / 1.80 | 1.54 / 1.67 / 2.14 | 13.94 / 14.39 / 14.87 | 15.18 / 15.97 / 16.29 | 12.15 / 12.89 / 13.87 | 14.02 / 14.67 / 14.85 | 0.90x | 0.81x | 66/68/57 |
| `closure_pipe` | 1.09 / 1.53 / 1.72 | 1.48 / 1.62 / 1.83 | 16.44 / 17.10 / 17.59 | 14.54 / 15.24 / 15.87 | 20.42 / 21.13 / 23.25 | 23.45 / 23.94 / 24.42 | 1.24x | 1.39x | 66/64/50 |
| `sieve_2m` | 1.10 / 1.53 / 1.72 | 1.45 / 1.57 / 1.83 | 15.95 / 16.22 / 16.61 | 14.78 / 15.73 / 16.11 | 15.34 / 15.86 / 16.58 | 25.12 / 25.79 / 26.01 | 0.98x | 1.01x | 102/64/43 |
| `dijkstra_512` | 1.35 / 1.54 / 1.66 | 1.49 / 1.63 / 1.94 | 12.86 / 13.22 / 13.71 | 11.96 / 12.51 / 12.76 | 17.24 / 17.81 / 18.68 | 18.27 / 18.54 / 19.02 | 1.35x | 1.42x | 71/75/83 |

- **Net geomean, all workloads:** Roc/C-idio = **0.87x** (n=16) | Roc/C-tuned = **1.77x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.87x** (n=16 of 16) | Roc/C-tuned = **1.77x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.88x | Roc/C-tuned = 1.71x
- No-op process medians across workloads: C 1.32-1.73 ms, Roc 1.39-1.83 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## post-rebase-pr-native (2026-12-05 00:24:11 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 12.35 11.09 9.49
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-05 00:23:57 ET, reports `Roc compiler version release-fast-64e68313`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- Compiler check: binary commit `64e68313` matches HEAD and `src/` is clean.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 37.12 ±3% | 37.58 ±2% | **37.08 ±3%** | **1.00x** | **0.99x** | yes | exact |
| `list_sum_200m` | list/loop | 14.55 ±2% | 14.75 ±2% | **19.46 ±1%** | **1.34x** | **1.32x** | yes | exact |
| `aoc_parse_960k` | str/parse | 59.23 ±1% | 9.50 ±4% | **47.77 ±1%** | **0.81x** | **5.03x** | yes | exact |
| `dict_800k` | hash/dict | 53.99 ±11% | 14.00 ±5% | **42.05 ±8%** | **0.78x** | **3.00x** | yes | exact |
| `json_to_str_2m` | str/build | 193.37 ±2% | 13.32 ±2% | **75.18 ±3%** | **0.39x** | **5.64x** | yes | exact |
| `sort_2m` | sort/cmp | 144.11 ±2% | 11.27 ±5% | **47.98 ±1%** | **0.33x** | **4.26x** | yes | exact |
| `nbody_f64` | fp/physics | 17.86 ±1% | 17.18 ±2% | **31.25 ±1%** | **1.75x** | **1.82x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 41.54 ±2% | 15.97 ±2% | **53.71 ±1%** | **1.29x** | **3.36x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 17.94 ±1% | 16.08 ±2% | **8.33 ±3%** | **0.46x** | **0.52x** | yes | exact |
| `binary_trees` | adt/arc | 32.62 ±3% | 10.21 ±4% | **19.80 ±4%** | **0.61x** | **1.94x** | yes | exact |
| `bytecode_vm` | vm/switch | 33.50 ±1% | 16.69 ±2% | **32.97 ±1%** | **0.98x** | **1.98x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 9.62 ±4% | 9.71 ±4% | **11.02 ±2%** | **1.15x** | **1.14x** | yes | exact |
| `json_parse_100k` | parse/fsm | 13.45 ±3% | 15.14 ±3% | **11.81 ±3%** | **0.88x** | **0.78x** | yes | exact |
| `closure_pipe` | hof/closure | 15.13 ±1% | 13.53 ±2% | **19.37 ±1%** | **1.28x** | **1.43x** | yes | exact |
| `sieve_2m` | arr/strided | 15.91 ±4% | 15.12 ±3% | **15.42 ±3%** | **0.97x** | **1.02x** | yes | exact |
| `dijkstra_512` | graph/heap | 11.73 ±3% | 11.01 ±2% | **16.54 ±2%** | **1.41x** | **1.50x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.41 / 1.68 / 28.20 | 1.70 / 1.85 / 32.90 | 37.36 / 38.81 / 41.08 | 38.00 / 39.26 / 40.68 | 37.93 / 38.93 / 40.69 | 47.54 / 47.83 / 49.16 | 1.00x | 0.99x | 58/104/58 |
| `list_sum_200m` | 1.42 / 1.74 / 2.13 | 1.82 / 2.09 / 2.24 | 15.08 / 16.29 / 17.33 | 15.12 / 16.49 / 17.27 | 21.15 / 21.55 / 22.98 | 50.52 / 52.37 / 54.27 | 1.32x | 1.31x | 71/99/57 |
| `aoc_parse_960k` | 1.29 / 1.84 / 2.39 | 1.70 / 2.06 / 2.49 | 58.79 / 61.07 / 63.87 | 10.73 / 11.35 / 12.24 | 47.73 / 49.82 / 54.22 | 60.06 / 60.64 / 61.97 | 0.82x | 4.39x | 74/78/58 |
| `dict_800k` | 1.29 / 1.74 / 2.26 | 1.69 / 1.85 / 2.23 | 49.36 / 55.73 / 67.05 | 15.01 / 15.73 / 17.67 | 39.75 / 43.90 / 58.60 | 48.01 / 52.29 / 55.02 | 0.79x | 2.79x | 62/67/88 |
| `json_to_str_2m` | 1.25 / 1.78 / 2.44 | 1.46 / 1.80 / 2.62 | 186.52 / 195.15 / 200.45 | 14.01 / 15.10 / 16.21 | 73.11 / 76.98 / 81.64 | 102.05 / 109.64 / 119.47 | 0.39x | 5.10x | 74/85/80 |
| `sort_2m` | 1.27 / 1.80 / 2.49 | 1.69 / 1.89 / 2.35 | 141.76 / 145.91 / 152.70 | 12.19 / 13.07 / 13.77 | 47.99 / 49.87 / 52.53 | 41.61 / 42.00 / 42.21 | 0.34x | 3.82x | 60/98/195 |
| `nbody_f64` | 1.38 / 1.77 / 2.05 | 1.70 / 1.95 / 2.47 | 19.32 / 19.63 / 20.44 | 18.49 / 18.94 / 19.45 | 32.81 / 33.20 / 34.05 | 33.03 / 34.34 / 37.31 | 1.69x | 1.75x | 104/122/128 |
| `matmul_f64` | 1.19 / 1.70 / 1.94 | 1.57 / 1.77 / 2.41 | 42.39 / 43.24 / 45.58 | 17.23 / 17.67 / 18.92 | 54.96 / 55.49 / 57.50 | 86.65 / 87.48 / 89.69 | 1.28x | 3.14x | 72/78/53 |
| `dec_finance` | 1.19 / 1.49 / 2.16 | 1.50 / 1.62 / 2.06 | 19.21 / 19.43 / 20.45 | 17.13 / 17.57 / 18.14 | 9.52 / 9.95 / 10.46 | 16.76 / 17.00 / 17.47 | 0.51x | 0.57x | 97/99/41 |
| `binary_trees` | 1.30 / 1.82 / 2.31 | 1.61 / 1.88 / 2.56 | 33.15 / 34.44 / 36.07 | 11.51 / 12.03 / 12.53 | 20.63 / 21.68 / 25.10 | 20.47 / 21.52 / 21.94 | 0.63x | 1.80x | 65/70/46 |
| `bytecode_vm` | 1.70 / 1.75 / 2.09 | 1.79 / 1.97 / 2.45 | 34.59 / 35.24 / 35.89 | 17.93 / 18.44 / 20.21 | 33.20 / 34.94 / 36.41 | 103.71 / 104.77 / 105.52 | 0.99x | 1.90x | 64/67/71 |
| `sha256_4mb` | 1.26 / 1.76 / 2.25 | 1.53 / 1.74 / 2.19 | 10.64 / 11.39 / 12.15 | 10.91 / 11.47 / 12.22 | 12.41 / 12.76 / 13.34 | 13.12 / 13.50 / 14.38 | 1.12x | 1.11x | 64/69/73 |
| `json_parse_100k` | 1.45 / 1.84 / 2.24 | 1.74 / 1.78 / 2.20 | 14.84 / 15.29 / 15.90 | 16.25 / 16.98 / 18.08 | 13.00 / 13.59 / 15.50 | 14.65 / 15.25 / 15.32 | 0.89x | 0.80x | 64/73/58 |
| `closure_pipe` | 1.17 / 1.61 / 1.90 | 1.51 / 1.67 / 1.99 | 16.55 / 16.74 / 17.79 | 14.68 / 15.14 / 15.91 | 20.64 / 21.04 / 21.95 | 23.28 / 23.96 / 24.41 | 1.26x | 1.39x | 69/70/50 |
| `sieve_2m` | 1.53 / 1.77 / 1.98 | 1.79 / 1.98 / 2.21 | 16.82 / 17.69 / 18.75 | 15.83 / 16.90 / 17.40 | 16.28 / 17.40 / 18.00 | 26.81 / 27.37 / 27.92 | 0.98x | 1.03x | 114/73/46 |
| `dijkstra_512` | 1.19 / 1.58 / 1.94 | 1.44 / 1.67 / 2.04 | 12.96 / 13.30 / 14.23 | 12.11 / 12.59 / 13.06 | 17.53 / 18.21 / 20.06 | 18.21 / 18.77 / 18.88 | 1.37x | 1.45x | 80/83/95 |

- **Net geomean, all workloads:** Roc/C-idio = **0.88x** (n=16) | Roc/C-tuned = **1.79x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.88x** (n=16 of 16) | Roc/C-tuned = **1.79x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.88x | Roc/C-tuned = 1.72x
- No-op process medians across workloads: C 1.49-1.84 ms, Roc 1.62-2.09 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-6-nbody-slp (2026-12-05 03:26:37 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 2.01 2.07 2.17
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-05 03:26:18 ET, reports `Roc compiler version release-fast-0da5dafb`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- Compiler check: binary commit `0da5dafb` matches HEAD and `src/` is clean.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 33.64 ±0% | 33.72 ±0% | **33.72 ±0%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 12.74 ±1% | 12.82 ±1% | **17.57 ±1%** | **1.38x** | **1.37x** | yes | exact |
| `aoc_parse_960k` | str/parse | 53.94 ±0% | 8.41 ±2% | **43.78 ±2%** | **0.81x** | **5.21x** | yes | exact |
| `dict_800k` | hash/dict | 33.44 ±1% | 11.78 ±1% | **28.55 ±1%** | **0.85x** | **2.42x** | yes | exact |
| `json_to_str_2m` | str/build | 175.42 ±1% | 12.09 ±2% | **67.57 ±0%** | **0.39x** | **5.59x** | yes | exact |
| `sort_2m` | sort/cmp | 126.57 ±1% | 9.85 ±1% | **42.76 ±0%** | **0.34x** | **4.34x** | yes | exact |
| `nbody_f64` | fp/physics | 16.32 ±0% | 15.40 ±0% | **24.08 ±1%** | **1.48x** | **1.56x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 38.06 ±0% | 14.64 ±1% | **49.79 ±0%** | **1.31x** | **3.40x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 16.64 ±1% | 14.81 ±1% | **7.91 ±1%** | **0.48x** | **0.53x** | yes | exact |
| `binary_trees` | adt/arc | 30.33 ±3% | 9.15 ±1% | **17.48 ±1%** | **0.58x** | **1.91x** | yes | exact |
| `bytecode_vm` | vm/switch | 30.65 ±1% | 15.07 ±1% | **34.96 ±3%** | **1.14x** | **2.32x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 8.46 ±1% | 8.49 ±1% | **9.87 ±1%** | **1.17x** | **1.16x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.14 ±1% | 13.31 ±1% | **10.64 ±1%** | **0.88x** | **0.80x** | yes | exact |
| `closure_pipe` | hof/closure | 13.88 ±1% | 12.34 ±1% | **16.98 ±1%** | **1.22x** | **1.38x** | yes | exact |
| `sieve_2m` | arr/strided | 13.75 ±2% | 13.05 ±3% | **13.32 ±1%** | **0.97x** | **1.02x** | yes | exact |
| `dijkstra_512` | graph/heap | 10.80 ±1% | 9.96 ±2% | **15.18 ±1%** | **1.41x** | **1.52x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.01 / 1.09 / 28.51 | 1.12 / 1.20 / 33.75 | 34.61 / 34.73 / 36.77 | 34.64 / 34.81 / 35.20 | 34.82 / 34.92 / 37.09 | 44.10 / 44.32 / 44.87 | 1.01x | 1.00x | 50/95/38 |
| `list_sum_200m` | 0.99 / 1.06 / 1.14 | 1.08 / 1.12 / 1.31 | 13.72 / 13.80 / 14.15 | 13.74 / 13.88 / 14.47 | 18.50 / 18.69 / 19.32 | 45.43 / 46.23 / 46.63 | 1.35x | 1.35x | 60/91/40 |
| `aoc_parse_960k` | 0.97 / 1.08 / 1.20 | 1.10 / 1.17 / 1.28 | 54.26 / 55.02 / 56.49 | 9.28 / 9.49 / 10.37 | 43.22 / 44.95 / 47.25 | 55.51 / 56.98 / 58.52 | 0.82x | 4.74x | 70/71/53 |
| `dict_800k` | 1.06 / 1.29 / 1.40 | 1.44 / 1.50 / 1.59 | 34.31 / 34.74 / 35.91 | 12.33 / 13.08 / 13.54 | 29.79 / 30.05 / 31.29 | 36.87 / 37.47 / 38.18 | 0.87x | 2.30x | 55/59/84 |
| `json_to_str_2m` | 1.02 / 1.12 / 1.29 | 1.13 / 1.22 / 1.52 | 172.74 / 176.54 / 180.33 | 12.65 / 13.21 / 13.85 | 68.37 / 68.80 / 69.99 | 89.59 / 95.62 / 102.02 | 0.39x | 5.21x | 65/76/72 |
| `sort_2m` | 1.05 / 1.24 / 1.40 | 1.27 / 1.35 / 1.45 | 125.76 / 127.81 / 132.40 | 10.88 / 11.09 / 11.50 | 43.79 / 44.11 / 44.49 | 37.79 / 37.94 / 38.10 | 0.35x | 3.98x | 54/86/179 |
| `nbody_f64` | 0.97 / 1.01 / 1.14 | 1.04 / 1.09 / 1.17 | 17.16 / 17.34 / 17.62 | 16.30 / 16.42 / 17.39 | 25.01 / 25.18 / 26.33 | 30.42 / 30.46 / 30.58 | 1.45x | 1.53x | 96/117/119 |
| `matmul_f64` | 0.95 / 1.02 / 1.19 | 1.03 / 1.08 / 1.17 | 38.95 / 39.07 / 39.52 | 15.49 / 15.66 / 15.84 | 50.65 / 50.88 / 51.26 | 76.68 / 76.82 / 77.14 | 1.30x | 3.25x | 66/69/52 |
| `dec_finance` | 0.96 / 1.03 / 1.10 | 1.06 / 1.11 / 1.34 | 17.51 / 17.67 / 18.55 | 15.75 / 15.84 / 16.71 | 8.63 / 9.02 / 9.24 | 15.34 / 15.40 / 15.45 | 0.51x | 0.57x | 86/89/38 |
| `binary_trees` | 0.97 / 1.02 / 1.06 | 1.04 / 1.08 / 1.28 | 30.30 / 31.34 / 33.91 | 10.03 / 10.17 / 10.27 | 18.27 / 18.57 / 18.73 | 18.69 / 19.22 / 20.71 | 0.59x | 1.83x | 60/60/41 |
| `bytecode_vm` | 0.97 / 1.05 / 1.20 | 1.06 / 1.15 / 1.23 | 31.07 / 31.70 / 33.62 | 15.98 / 16.12 / 16.43 | 32.61 / 36.11 / 38.06 | 95.07 / 95.61 / 100.43 | 1.14x | 2.24x | 56/58/67 |
| `sha256_4mb` | 0.95 / 1.01 / 1.15 | 1.03 / 1.06 / 1.22 | 9.42 / 9.48 / 10.86 | 9.46 / 9.50 / 9.88 | 10.86 / 10.94 / 11.19 | 11.42 / 11.51 / 11.54 | 1.15x | 1.15x | 58/59/69 |
| `json_parse_100k` | 1.00 / 1.02 / 1.17 | 1.04 / 1.08 / 1.17 | 12.90 / 13.15 / 13.64 | 13.90 / 14.33 / 14.62 | 11.19 / 11.72 / 12.20 | 13.21 / 13.42 / 13.64 | 0.89x | 0.82x | 61/65/54 |
| `closure_pipe` | 0.99 / 1.32 / 1.41 | 1.14 / 1.18 / 1.43 | 15.13 / 15.20 / 15.55 | 13.32 / 13.66 / 13.84 | 17.90 / 18.16 / 18.34 | 20.70 / 21.12 / 21.29 | 1.19x | 1.33x | 61/60/48 |
| `sieve_2m` | 0.92 / 1.03 / 1.10 | 0.99 / 1.08 / 1.19 | 14.54 / 14.78 / 15.19 | 13.53 / 14.08 / 14.77 | 14.13 / 14.40 / 14.86 | 23.57 / 23.86 / 23.88 | 0.97x | 1.02x | 99/65/42 |
| `dijkstra_512` | 0.98 / 1.09 / 1.18 | 1.10 / 1.15 / 1.28 | 11.47 / 11.89 / 12.27 | 10.86 / 11.05 / 11.83 | 15.91 / 16.34 / 16.78 | 16.38 / 16.62 / 16.79 | 1.37x | 1.48x | 66/72/77 |

- **Net geomean, all workloads:** Roc/C-idio = **0.88x** (n=16) | Roc/C-tuned = **1.78x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.88x** (n=16 of 16) | Roc/C-tuned = **1.78x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.88x | Roc/C-tuned = 1.73x
- No-op process medians across workloads: C 1.01-1.32 ms, Roc 1.06-1.50 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-7-dijkstra (2026-12-05 23:57:03 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 3.21 3.99 4.25
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-05 23:56:47 ET, reports `Roc compiler version release-fast-99004214`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- Compiler check: binary commit `99004214` matches HEAD and `src/` is clean.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 35.62 ±0% | 35.85 ±0% | **35.74 ±0%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 13.29 ±2% | 13.43 ±2% | **18.20 ±1%** | **1.37x** | **1.36x** | yes | exact |
| `aoc_parse_960k` | str/parse | 57.48 ±1% | 9.13 ±2% | **45.32 ±2%** | **0.79x** | **4.96x** | yes | exact |
| `dict_800k` | hash/dict | 46.80 ±14% | 13.31 ±6% | **37.34 ±7%** | **0.80x** | **2.81x** | yes | exact |
| `json_to_str_2m` | str/build | 184.76 ±0% | 12.72 ±2% | **73.92 ±0%** | **0.40x** | **5.81x** | yes | exact |
| `sort_2m` | sort/cmp | 137.91 ±0% | 10.69 ±2% | **45.67 ±0%** | **0.33x** | **4.27x** | yes | exact |
| `nbody_f64` | fp/physics | 16.67 ±1% | 16.11 ±1% | **25.14 ±1%** | **1.51x** | **1.56x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 40.44 ±0% | 15.56 ±1% | **52.87 ±0%** | **1.31x** | **3.40x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 17.65 ±1% | 15.80 ±2% | **8.21 ±2%** | **0.47x** | **0.52x** | yes | exact |
| `binary_trees` | adt/arc | 31.36 ±2% | 9.76 ±2% | **18.77 ±1%** | **0.60x** | **1.92x** | yes | exact |
| `bytecode_vm` | vm/switch | 32.27 ±1% | 15.49 ±2% | **34.12 ±7%** | **1.06x** | **2.20x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 9.01 ±2% | 9.14 ±3% | **10.46 ±2%** | **1.16x** | **1.14x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.76 ±1% | 14.16 ±1% | **11.52 ±5%** | **0.90x** | **0.81x** | yes | exact |
| `closure_pipe` | hof/closure | 14.60 ±1% | 13.20 ±1% | **17.93 ±1%** | **1.23x** | **1.36x** | yes | exact |
| `sieve_2m` | arr/strided | 14.69 ±2% | 13.99 ±2% | **13.97 ±2%** | **0.95x** | **1.00x** | yes | exact |
| `dijkstra_512` | graph/heap | 11.34 ±2% | 10.57 ±3% | **14.66 ±2%** | **1.29x** | **1.39x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.23 / 1.56 / 52.47 | 1.53 / 1.65 / 64.64 | 37.03 / 37.18 / 37.47 | 37.08 / 37.41 / 37.74 | 37.23 / 37.39 / 37.94 | 47.42 / 47.74 / 48.41 | 1.01x | 1.00x | 53/101/58 |
| `list_sum_200m` | 1.26 / 1.39 / 1.69 | 1.27 / 1.50 / 1.67 | 14.35 / 14.68 / 15.14 | 14.40 / 14.82 / 15.20 | 19.33 / 19.70 / 19.90 | 49.56 / 50.01 / 50.17 | 1.34x | 1.33x | 66/98/54 |
| `aoc_parse_960k` | 1.36 / 1.59 / 2.11 | 1.41 / 1.58 / 1.82 | 57.73 / 59.07 / 61.20 | 10.16 / 10.73 / 10.95 | 44.37 / 46.90 / 50.17 | 57.54 / 59.82 / 62.20 | 0.79x | 4.37x | 73/74/58 |
| `dict_800k` | 1.13 / 1.56 / 1.74 | 1.51 / 1.71 / 1.90 | 39.49 / 48.36 / 57.92 | 13.70 / 14.87 / 16.86 | 31.62 / 39.05 / 45.79 | 53.22 / 55.71 / 60.32 | 0.81x | 2.63x | 60/61/94 |
| `json_to_str_2m` | 1.17 / 1.54 / 1.67 | 1.38 / 1.54 / 1.74 | 179.39 / 186.30 / 188.12 | 13.77 / 14.27 / 14.93 | 74.98 / 75.46 / 77.48 | 93.67 / 97.95 / 104.07 | 0.41x | 5.29x | 66/79/82 |
| `sort_2m` | 1.11 / 1.50 / 1.67 | 1.52 / 1.59 / 1.73 | 135.37 / 139.42 / 140.63 | 11.81 / 12.19 / 13.03 | 46.98 / 47.27 / 48.03 | 40.74 / 40.83 / 41.30 | 0.34x | 3.88x | 56/95/202 |
| `nbody_f64` | 1.08 / 1.41 / 1.56 | 1.31 / 1.45 / 1.55 | 17.80 / 18.09 / 18.34 | 17.34 / 17.52 / 17.72 | 26.47 / 26.59 / 26.83 | 31.10 / 31.34 / 31.58 | 1.47x | 1.52x | 103/119/119 |
| `matmul_f64` | 1.12 / 1.51 / 1.58 | 1.46 / 1.54 / 1.71 | 41.81 / 41.95 / 42.32 | 16.78 / 17.07 / 17.24 | 54.09 / 54.41 / 55.02 | 81.62 / 81.91 / 82.08 | 1.30x | 3.19x | 68/75/51 |
| `dec_finance` | 1.02 / 1.18 / 1.40 | 1.20 / 1.32 / 1.82 | 18.47 / 18.83 / 19.38 | 16.74 / 16.98 / 17.73 | 9.24 / 9.53 / 9.80 | 15.91 / 16.37 / 17.46 | 0.51x | 0.56x | 90/90/40 |
| `binary_trees` | 1.00 / 1.40 / 1.68 | 1.21 / 1.40 / 1.83 | 31.31 / 32.76 / 34.81 | 10.80 / 11.16 / 12.41 | 19.75 / 20.17 / 20.89 | 19.84 / 19.94 / 20.14 | 0.62x | 1.81x | 65/67/46 |
| `bytecode_vm` | 1.06 / 1.41 / 1.61 | 1.22 / 1.42 / 1.83 | 33.20 / 33.68 / 34.29 | 16.55 / 16.90 / 17.32 | 31.97 / 35.54 / 40.60 | 99.53 / 99.62 / 100.33 | 1.06x | 2.10x | 57/63/73 |
| `sha256_4mb` | 1.08 / 1.31 / 1.67 | 1.19 / 1.43 / 1.61 | 10.14 / 10.32 / 10.74 | 10.22 / 10.45 / 11.95 | 11.66 / 11.89 / 12.11 | 12.16 / 12.39 / 14.05 | 1.15x | 1.14x | 61/64/73 |
| `json_parse_100k` | 1.04 / 1.27 / 1.49 | 1.20 / 1.37 / 1.65 | 13.38 / 14.03 / 14.25 | 15.06 / 15.43 / 15.87 | 12.04 / 12.89 / 13.52 | 13.77 / 14.05 / 14.85 | 0.92x | 0.84x | 63/65/57 |
| `closure_pipe` | 1.14 / 1.46 / 1.67 | 1.41 / 1.54 / 1.67 | 15.84 / 16.06 / 16.67 | 14.20 / 14.66 / 14.88 | 19.03 / 19.47 / 19.94 | 22.06 / 22.54 / 23.16 | 1.21x | 1.33x | 65/67/51 |
| `sieve_2m` | 1.07 / 1.27 / 1.49 | 1.21 / 1.36 / 1.61 | 15.67 / 15.96 / 16.62 | 14.80 / 15.26 / 15.74 | 14.74 / 15.33 / 16.04 | 24.64 / 24.95 / 25.68 | 0.96x | 1.00x | 107/69/47 |
| `dijkstra_512` | 1.08 / 1.32 / 1.56 | 1.24 / 1.38 / 2.44 | 12.26 / 12.66 / 13.26 | 11.43 / 11.89 / 12.34 | 15.51 / 16.04 / 16.95 | 17.45 / 17.74 / 18.20 | 1.27x | 1.35x | 74/78/85 |

- **Net geomean, all workloads:** Roc/C-idio = **0.87x** (n=16) | Roc/C-tuned = **1.77x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.87x** (n=16 of 16) | Roc/C-tuned = **1.77x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.87x | Roc/C-tuned = 1.71x
- No-op process medians across workloads: C 1.18-1.59 ms, Roc 1.32-1.71 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-8-arena-growable-gated (2026-12-06 00:59:23 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 3.08 3.27 3.68
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-06 00:59:07 ET, reports `Roc compiler version release-fast-b3234480`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- Compiler check: binary commit `b3234480` matches HEAD and `src/` is clean.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 33.76 ±1% | 33.83 ±1% | **33.66 ±1%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 12.79 ±1% | 13.06 ±1% | **17.92 ±1%** | **1.40x** | **1.37x** | yes | exact |
| `aoc_parse_960k` | str/parse | 54.49 ±1% | 8.53 ±3% | **43.97 ±2%** | **0.81x** | **5.15x** | yes | exact |
| `dict_800k` | hash/dict | 41.38 ±3% | 12.44 ±2% | **29.56 ±1%** | **0.71x** | **2.38x** | yes | exact |
| `json_to_str_2m` | str/build | 175.00 ±1% | 12.47 ±2% | **72.96 ±0%** | **0.42x** | **5.85x** | yes | exact |
| `sort_2m` | sort/cmp | 130.72 ±1% | 10.31 ±3% | **43.63 ±1%** | **0.33x** | **4.23x** | yes | exact |
| `nbody_f64` | fp/physics | 16.62 ±1% | 15.94 ±1% | **24.59 ±1%** | **1.48x** | **1.54x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 38.64 ±1% | 14.83 ±1% | **50.71 ±0%** | **1.31x** | **3.42x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 16.51 ±1% | 14.72 ±1% | **7.75 ±2%** | **0.47x** | **0.53x** | yes | exact |
| `binary_trees` | adt/arc | 30.38 ±2% | 9.49 ±2% | **17.88 ±1%** | **0.59x** | **1.88x** | yes | exact |
| `bytecode_vm` | vm/switch | 30.44 ±0% | 15.31 ±1% | **32.68 ±2%** | **1.07x** | **2.14x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 8.64 ±2% | 8.64 ±2% | **9.89 ±2%** | **1.14x** | **1.14x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.24 ±2% | 13.53 ±2% | **10.81 ±2%** | **0.88x** | **0.80x** | yes | exact |
| `closure_pipe` | hof/closure | 14.57 ±2% | 12.82 ±2% | **17.71 ±1%** | **1.22x** | **1.38x** | yes | exact |
| `sieve_2m` | arr/strided | 14.06 ±1% | 13.51 ±2% | **13.39 ±1%** | **0.95x** | **0.99x** | yes | exact |
| `dijkstra_512` | graph/heap | 10.77 ±2% | 10.10 ±1% | **13.99 ±1%** | **1.30x** | **1.39x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.06 / 1.33 / 64.89 | 1.25 / 1.45 / 53.58 | 34.63 / 35.09 / 35.63 | 34.87 / 35.16 / 36.33 | 34.90 / 35.12 / 39.97 | 44.69 / 45.17 / 45.45 | 1.00x | 1.00x | 51/100/56 |
| `list_sum_200m` | 1.03 / 1.33 / 1.41 | 1.27 / 1.37 / 1.68 | 13.98 / 14.12 / 14.64 | 14.21 / 14.38 / 14.73 | 19.12 / 19.29 / 20.96 | 45.68 / 46.87 / 47.90 | 1.37x | 1.34x | 65/96/52 |
| `aoc_parse_960k` | 1.07 / 1.29 / 1.53 | 1.17 / 1.33 / 1.48 | 54.79 / 55.78 / 56.25 | 9.49 / 9.83 / 10.26 | 43.84 / 45.31 / 47.62 | 56.27 / 57.11 / 59.41 | 0.81x | 4.61x | 70/73/57 |
| `dict_800k` | 1.23 / 1.38 / 1.60 | 1.47 / 1.54 / 1.70 | 37.02 / 42.76 / 43.89 | 12.84 / 13.83 / 14.81 | 30.15 / 31.10 / 35.91 | 39.01 / 40.23 / 41.71 | 0.73x | 2.25x | 61/63/87 |
| `json_to_str_2m` | 1.07 / 1.38 / 1.59 | 1.27 / 1.34 / 1.63 | 173.62 / 176.37 / 178.70 | 13.16 / 13.85 / 14.29 | 73.60 / 74.30 / 75.18 | 91.28 / 94.15 / 107.71 | 0.42x | 5.37x | 66/76/81 |
| `sort_2m` | 1.15 / 1.45 / 1.66 | 1.38 / 1.52 / 1.82 | 126.95 / 132.17 / 135.36 | 11.14 / 11.76 / 15.01 | 43.85 / 45.14 / 52.32 | 38.83 / 39.13 / 39.24 | 0.34x | 3.84x | 58/88/191 |
| `nbody_f64` | 1.00 / 1.15 / 1.57 | 1.15 / 1.32 / 1.58 | 17.56 / 17.77 / 18.47 | 16.80 / 17.09 / 17.33 | 25.70 / 25.90 / 26.41 | 30.65 / 30.89 / 31.04 | 1.46x | 1.52x | 98/117/121 |
| `matmul_f64` | 1.05 / 1.34 / 1.50 | 1.20 / 1.31 / 1.57 | 39.62 / 39.98 / 40.56 | 15.98 / 16.17 / 16.41 | 51.73 / 52.02 / 53.81 | 77.57 / 77.72 / 78.07 | 1.30x | 3.22x | 69/71/50 |
| `dec_finance` | 0.95 / 0.99 / 1.35 | 1.03 / 1.08 / 1.31 | 17.30 / 17.50 / 19.55 | 15.56 / 15.71 / 16.26 | 8.51 / 8.83 / 9.22 | 15.43 / 15.45 / 15.56 | 0.50x | 0.56x | 89/90/39 |
| `binary_trees` | 1.02 / 1.20 / 1.49 | 1.12 / 1.27 / 1.43 | 30.99 / 31.58 / 34.16 | 10.39 / 10.69 / 10.96 | 18.77 / 19.15 / 20.22 | 18.41 / 18.88 / 18.95 | 0.61x | 1.79x | 60/65/43 |
| `bytecode_vm` | 1.02 / 1.22 / 1.44 | 1.15 / 1.25 / 1.48 | 31.32 / 31.67 / 31.98 | 16.32 / 16.53 / 16.78 | 32.21 / 33.93 / 35.93 | 97.17 / 97.90 / 97.98 | 1.07x | 2.05x | 59/60/72 |
| `sha256_4mb` | 1.00 / 1.14 / 1.51 | 1.20 / 1.29 / 1.48 | 9.59 / 9.78 / 11.07 | 9.64 / 9.77 / 10.33 | 11.01 / 11.18 / 11.95 | 11.64 / 11.72 / 11.85 | 1.14x | 1.14x | 59/65/63 |
| `json_parse_100k` | 1.01 / 1.13 / 1.39 | 1.09 / 1.17 / 1.57 | 13.00 / 13.37 / 14.34 | 14.16 / 14.66 / 15.47 | 11.24 / 11.98 / 12.70 | 13.36 / 13.63 / 13.69 | 0.90x | 0.82x | 59/68/58 |
| `closure_pipe` | 0.99 / 1.37 / 1.56 | 1.28 / 1.41 / 1.68 | 15.56 / 15.94 / 16.42 | 13.83 / 14.19 / 14.98 | 18.61 / 19.12 / 19.85 | 21.06 / 21.54 / 21.84 | 1.20x | 1.35x | 63/62/49 |
| `sieve_2m` | 1.01 / 1.20 / 1.45 | 1.19 / 1.27 / 1.36 | 15.01 / 15.26 / 15.69 | 14.04 / 14.71 / 14.91 | 14.33 / 14.66 / 15.37 | 23.76 / 24.17 / 24.71 | 0.96x | 1.00x | 103/65/43 |
| `dijkstra_512` | 1.06 / 1.15 / 1.39 | 1.17 / 1.23 / 1.44 | 11.72 / 11.93 / 12.67 | 10.92 / 11.25 / 11.48 | 14.86 / 15.22 / 15.45 | 16.86 / 17.10 / 17.37 | 1.28x | 1.35x | 71/77/83 |

- **Net geomean, all workloads:** Roc/C-idio = **0.86x** (n=16) | Roc/C-tuned = **1.75x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.86x** (n=16 of 16) | Roc/C-tuned = **1.75x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.87x | Roc/C-tuned = 1.70x
- No-op process medians across workloads: C 0.99-1.45 ms, Roc 1.08-1.54 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-9-list-fusion (2026-12-06 12:05:24 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 3.69 4.38 4.52
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-06 12:04:55 ET, reports `Roc compiler version release-fast-bba54ef9`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- Compiler check: binary commit `bba54ef9` matches HEAD and `src/` is clean.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 35.84 ±1% | 36.12 ±0% | **35.92 ±1%** | **1.00x** | **0.99x** | yes | exact |
| `list_sum_200m` | list/loop | 13.51 ±1% | 13.61 ±1% | **18.69 ±2%** | **1.38x** | **1.37x** | yes | exact |
| `aoc_parse_960k` | str/parse | 56.99 ±3% | 9.50 ±3% | **45.88 ±2%** | **0.81x** | **4.83x** | yes | exact |
| `dict_800k` | hash/dict | 51.61 ±1% | 13.66 ±2% | **33.70 ±2%** | **0.65x** | **2.47x** | yes | exact |
| `json_to_str_2m` | str/build | 184.61 ±0% | 12.74 ±3% | **75.13 ±1%** | **0.41x** | **5.90x** | yes | exact |
| `sort_2m` | sort/cmp | 138.16 ±1% | 10.61 ±2% | **45.60 ±1%** | **0.33x** | **4.30x** | yes | exact |
| `nbody_f64` | fp/physics | 16.96 ±1% | 16.21 ±0% | **25.37 ±0%** | **1.50x** | **1.56x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 40.76 ±1% | 15.57 ±2% | **53.22 ±0%** | **1.31x** | **3.42x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 17.69 ±1% | 15.86 ±1% | **8.32 ±3%** | **0.47x** | **0.52x** | yes | exact |
| `binary_trees` | adt/arc | 32.18 ±5% | 10.37 ±7% | **19.14 ±4%** | **0.59x** | **1.85x** | yes | exact |
| `bytecode_vm` | vm/switch | 32.34 ±2% | 15.78 ±4% | **33.55 ±3%** | **1.04x** | **2.13x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 9.12 ±2% | 9.21 ±2% | **10.55 ±2%** | **1.16x** | **1.15x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.83 ±2% | 14.15 ±2% | **11.59 ±3%** | **0.90x** | **0.82x** | yes | exact |
| `closure_pipe` | hof/closure | 16.93 ±3% | 15.15 ±6% | **16.17 ±11%** | **0.96x** | **1.07x** | yes | exact |
| `sieve_2m` | arr/strided | 16.00 ±1% | 14.81 ±2% | **15.18 ±3%** | **0.95x** | **1.03x** | yes | exact |
| `dijkstra_512` | graph/heap | 12.81 ±1% | 11.81 ±2% | **16.76 ±1%** | **1.31x** | **1.42x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.24 / 1.58 / 90.01 | 1.59 / 1.70 / 69.52 | 37.14 / 37.41 / 37.77 | 37.22 / 37.70 / 38.09 | 37.20 / 37.62 / 38.10 | 47.52 / 48.27 / 48.73 | 1.01x | 1.00x | 55/60/41 |
| `list_sum_200m` | 1.27 / 1.50 / 1.81 | 1.45 / 1.63 / 1.96 | 14.81 / 15.01 / 15.28 | 14.58 / 15.10 / 15.44 | 19.85 / 20.31 / 21.19 | 50.18 / 50.81 / 51.74 | 1.35x | 1.34x | 63/62/45 |
| `aoc_parse_960k` | 1.27 / 1.54 / 2.08 | 1.39 / 1.62 / 1.83 | 56.59 / 58.53 / 61.57 | 9.96 / 11.04 / 11.84 | 45.68 / 47.50 / 53.05 | 57.53 / 59.70 / 60.43 | 0.81x | 4.30x | 71/73/56 |
| `dict_800k` | 1.33 / 1.62 / 1.80 | 1.64 / 1.76 / 2.14 | 48.19 / 53.23 / 57.25 | 14.48 / 15.27 / 15.82 | 33.72 / 35.46 / 36.26 | 50.17 / 50.74 / 51.51 | 0.67x | 2.32x | 62/60/102 |
| `json_to_str_2m` | 1.25 / 1.65 / 2.03 | 1.54 / 1.67 / 1.92 | 184.31 / 186.26 / 191.05 | 13.77 / 14.39 / 15.09 | 75.84 / 76.80 / 81.54 | 95.61 / 97.19 / 110.99 | 0.41x | 5.34x | 66/80/85 |
| `sort_2m` | 1.08 / 1.47 / 1.69 | 1.42 / 1.65 / 1.81 | 137.40 / 139.64 / 140.92 | 11.49 / 12.09 / 12.48 | 46.64 / 47.25 / 47.70 | 40.39 / 40.57 / 40.77 | 0.34x | 3.91x | 58/94/196 |
| `nbody_f64` | 1.10 / 1.22 / 1.34 | 1.23 / 1.26 / 1.49 | 17.91 / 18.19 / 18.62 | 17.27 / 17.44 / 17.60 | 26.54 / 26.63 / 26.93 | 31.40 / 31.54 / 33.38 | 1.46x | 1.53x | 103/114/123 |
| `matmul_f64` | 1.01 / 1.33 / 1.63 | 1.15 / 1.37 / 1.63 | 41.82 / 42.09 / 48.42 | 16.59 / 16.90 / 19.45 | 54.36 / 54.59 / 59.75 | 82.07 / 82.17 / 82.85 | 1.30x | 3.23x | 69/74/51 |
| `dec_finance` | 1.14 / 1.22 / 1.57 | 1.25 / 1.34 / 1.52 | 18.66 / 18.91 / 19.57 | 16.78 / 17.08 / 17.51 | 9.21 / 9.66 / 10.02 | 16.10 / 16.47 / 16.85 | 0.51x | 0.57x | 88/95/38 |
| `binary_trees` | 1.09 / 1.49 / 1.90 | 1.29 / 1.60 / 1.78 | 32.18 / 33.67 / 37.53 | 10.95 / 11.86 / 12.48 | 19.98 / 20.73 / 22.66 | 19.72 / 19.97 / 20.14 | 0.62x | 1.75x | 68/62/43 |
| `bytecode_vm` | 1.02 / 1.47 / 1.83 | 1.22 / 1.58 / 2.04 | 33.18 / 33.82 / 34.67 | 16.69 / 17.25 / 18.44 | 33.28 / 35.13 / 37.88 | 100.59 / 101.72 / 102.86 | 1.04x | 2.04x | 60/60/71 |
| `sha256_4mb` | 1.30 / 1.48 / 1.76 | 1.45 / 1.55 / 1.99 | 10.32 / 10.60 / 11.75 | 10.48 / 10.68 / 12.03 | 11.89 / 12.09 / 12.60 | 12.62 / 12.69 / 12.88 | 1.14x | 1.13x | 60/64/68 |
| `json_parse_100k` | 1.12 / 1.43 / 1.62 | 1.35 / 1.54 / 2.09 | 13.98 / 14.27 / 14.70 | 15.07 / 15.58 / 16.89 | 12.63 / 13.12 / 13.96 | 14.06 / 14.41 / 15.05 | 0.92x | 0.84x | 65/67/55 |
| `closure_pipe` | 1.53 / 1.91 / 2.03 | 1.56 / 1.94 / 2.16 | 16.48 / 18.84 / 20.89 | 15.05 / 17.06 / 19.63 | 15.83 / 18.11 / 22.69 | 17.02 / 19.41 / 21.05 | 0.96x | 1.06x | 69/65/47 |
| `sieve_2m` | 1.37 / 1.68 / 1.94 | 1.55 / 1.86 / 2.00 | 17.01 / 17.68 / 18.04 | 16.14 / 16.49 / 17.12 | 16.00 / 17.04 / 17.57 | 26.21 / 27.63 / 27.68 | 0.96x | 1.03x | 102/69/43 |
| `dijkstra_512` | 1.59 / 1.65 / 1.79 | 1.61 / 1.76 / 2.06 | 14.13 / 14.46 / 14.94 | 13.13 / 13.47 / 13.84 | 17.89 / 18.52 / 19.35 | 19.12 / 20.10 / 20.61 | 1.28x | 1.38x | 73/78/83 |

- **Net geomean, all workloads:** Roc/C-idio = **0.85x** (n=16) | Roc/C-tuned = **1.73x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.85x** (n=16 of 16) | Roc/C-tuned = **1.73x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.85x | Roc/C-tuned = 1.68x
- No-op process medians across workloads: C 1.22-1.91 ms, Roc 1.26-1.94 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-10-real-world-list-fusion (2026-12-06 21:32:34 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 17.94 30.90 25.71
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-06 21:31:42 ET, reports `Roc compiler version release-fast-d8e8e895`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- Compiler check: binary commit `d8e8e895` matches HEAD and `src/` is clean.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 35.51 ±1% | 35.96 ±1% | **35.72 ±1%** | **1.01x** | **0.99x** | yes | exact |
| `list_sum_200m` | list/loop | 13.44 ±2% | 13.67 ±1% | **18.40 ±2%** | **1.37x** | **1.35x** | yes | exact |
| `aoc_parse_960k` | str/parse | 56.42 ±1% | 9.09 ±3% | **45.96 ±2%** | **0.81x** | **5.05x** | yes | exact |
| `dict_800k` | hash/dict | 52.06 ±6% | 15.00 ±5% | **31.36 ±5%** | **0.60x** | **2.09x** | yes | exact |
| `json_to_str_2m` | str/build | 189.72 ±1% | 13.07 ±2% | **75.92 ±1%** | **0.40x** | **5.81x** | yes | exact |
| `sort_2m` | sort/cmp | 138.11 ±1% | 10.89 ±2% | **45.67 ±1%** | **0.33x** | **4.19x** | yes | exact |
| `nbody_f64` | fp/physics | 16.85 ±2% | 16.18 ±2% | **25.31 ±1%** | **1.50x** | **1.56x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 40.65 ±1% | 15.55 ±2% | **53.07 ±0%** | **1.31x** | **3.41x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 17.61 ±1% | 15.87 ±1% | **8.19 ±2%** | **0.46x** | **0.52x** | yes | exact |
| `binary_trees` | adt/arc | 31.29 ±2% | 9.88 ±1% | **18.60 ±1%** | **0.59x** | **1.88x** | yes | exact |
| `bytecode_vm` | vm/switch | 32.17 ±1% | 15.65 ±1% | **34.89 ±4%** | **1.08x** | **2.23x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 9.07 ±3% | 9.14 ±2% | **10.45 ±1%** | **1.15x** | **1.14x** | yes | exact |
| `json_parse_100k` | parse/fsm | 12.70 ±1% | 14.15 ±1% | **11.36 ±2%** | **0.89x** | **0.80x** | yes | exact |
| `closure_pipe` | hof/closure | 15.27 ±2% | 13.37 ±2% | **14.15 ±2%** | **0.93x** | **1.06x** | yes | exact |
| `sieve_2m` | arr/strided | 14.81 ±2% | 14.34 ±2% | **14.02 ±3%** | **0.95x** | **0.98x** | yes | exact |
| `dijkstra_512` | graph/heap | 11.38 ±1% | 10.76 ±2% | **14.78 ±1%** | **1.30x** | **1.37x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.19 / 1.54 / 81.94 | 1.54 / 1.67 / 73.22 | 36.79 / 37.05 / 37.83 | 36.86 / 37.51 / 38.23 | 37.02 / 37.40 / 38.09 | 46.89 / 47.80 / 48.61 | 1.01x | 1.00x | 51/98/42 |
| `list_sum_200m` | 1.19 / 1.53 / 1.72 | 1.48 / 1.66 / 1.85 | 14.57 / 14.97 / 15.87 | 14.48 / 15.20 / 15.47 | 19.57 / 20.06 / 21.11 | 49.33 / 50.02 / 50.45 | 1.34x | 1.32x | 63/94/44 |
| `aoc_parse_960k` | 1.14 / 1.58 / 1.86 | 1.50 / 1.63 / 2.00 | 57.60 / 58.01 / 59.39 | 9.81 / 10.67 / 11.99 | 44.17 / 47.58 / 50.92 | 58.13 / 59.85 / 60.64 | 0.82x | 4.46x | 73/83/57 |
| `dict_800k` | 1.23 / 1.60 / 2.23 | 1.60 / 1.71 / 3.34 | 47.64 / 53.66 / 63.26 | 14.95 / 16.60 / 20.62 | 30.74 / 33.07 / 51.46 | 47.79 / 48.93 / 67.32 | 0.62x | 1.99x | 60/64/97 |
| `json_to_str_2m` | 1.14 / 1.66 / 2.15 | 1.51 / 1.73 / 2.16 | 186.23 / 191.38 / 197.17 | 14.21 / 14.73 / 15.07 | 75.72 / 77.66 / 80.42 | 93.72 / 97.91 / 103.09 | 0.41x | 5.27x | 68/81/83 |
| `sort_2m` | 1.15 / 1.57 / 1.67 | 1.51 / 1.67 / 1.92 | 135.93 / 139.68 / 142.31 | 11.84 / 12.46 / 13.22 | 46.98 / 47.34 / 48.21 | 40.56 / 41.40 / 41.81 | 0.34x | 3.80x | 58/92/197 |
| `nbody_f64` | 1.09 / 1.26 / 1.58 | 1.14 / 1.31 / 1.75 | 17.77 / 18.11 / 18.82 | 17.07 / 17.44 / 18.28 | 26.08 / 26.63 / 27.12 | 30.83 / 31.22 / 31.51 | 1.47x | 1.53x | 108/121/123 |
| `matmul_f64` | 1.14 / 1.51 / 1.67 | 1.32 / 1.49 / 1.69 | 41.85 / 42.16 / 42.57 | 16.56 / 17.06 / 17.65 | 54.18 / 54.56 / 55.57 | 81.64 / 81.82 / 81.94 | 1.29x | 3.20x | 72/75/53 |
| `dec_finance` | 1.11 / 1.29 / 1.43 | 1.39 / 1.48 / 1.60 | 18.77 / 18.90 / 19.25 | 16.86 / 17.16 / 17.31 | 9.46 / 9.66 / 9.98 | 15.64 / 16.59 / 16.72 | 0.51x | 0.56x | 91/94/40 |
| `binary_trees` | 1.06 / 1.21 / 1.56 | 1.15 / 1.29 / 1.61 | 31.62 / 32.50 / 35.13 | 10.75 / 11.08 / 11.33 | 19.57 / 19.89 / 20.29 | 19.81 / 19.91 / 20.04 | 0.61x | 1.79x | 63/67/44 |
| `bytecode_vm` | 1.09 / 1.43 / 1.49 | 1.36 / 1.49 / 1.63 | 33.15 / 33.60 / 34.40 | 16.85 / 17.07 / 17.38 | 32.22 / 36.37 / 40.29 | 99.26 / 99.43 / 99.77 | 1.08x | 2.13x | 60/64/74 |
| `sha256_4mb` | 1.11 / 1.26 / 1.43 | 1.22 / 1.34 / 1.81 | 10.10 / 10.33 / 11.17 | 10.09 / 10.40 / 11.90 | 11.65 / 11.79 / 12.57 | 12.17 / 12.44 / 12.83 | 1.14x | 1.13x | 60/65/69 |
| `json_parse_100k` | 1.07 / 1.34 / 3.00 | 1.36 / 1.42 / 1.56 | 13.85 / 14.04 / 14.37 | 15.17 / 15.48 / 15.82 | 12.35 / 12.78 / 13.64 | 13.97 / 14.14 / 14.52 | 0.91x | 0.83x | 68/72/57 |
| `closure_pipe` | 1.05 / 1.38 / 1.51 | 1.28 / 1.51 / 1.74 | 16.04 / 16.65 / 17.10 | 14.09 / 14.74 / 15.24 | 15.19 / 15.66 / 16.21 | 14.88 / 14.93 / 15.27 | 0.94x | 1.06x | 72/68/49 |
| `sieve_2m` | 1.07 / 1.37 / 1.54 | 1.34 / 1.48 / 1.58 | 15.46 / 16.18 / 16.69 | 15.03 / 15.72 / 16.10 | 15.16 / 15.50 / 16.30 | 25.20 / 25.48 / 25.98 | 0.96x | 0.99x | 104/69/44 |
| `dijkstra_512` | 1.12 / 1.25 / 1.35 | 1.24 / 1.31 / 1.46 | 12.33 / 12.62 / 13.01 | 11.31 / 12.00 / 12.37 | 15.58 / 16.09 / 16.56 | 17.29 / 17.58 / 17.84 | 1.27x | 1.34x | 75/78/86 |

- **Net geomean, all workloads:** Roc/C-idio = **0.84x** (n=16) | Roc/C-tuned = **1.71x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.84x** (n=16 of 16) | Roc/C-tuned = **1.71x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.85x | Roc/C-tuned = 1.66x
- No-op process medians across workloads: C 1.21-1.66 ms, Roc 1.29-1.73 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.

## opt-11-perceus-box-reuse (2026-12-07 04:26:35 ET) (harness rev 2)
- Method: net ms = median(wall) - median(no-op process of the same toolchain, timed in the same rounds); 15 interleaved rounds per workload, order rotated each round; `±` is (MAD of wall + MAD of no-op) / net. A ratio is too short (†) when its C net time is under 5 ms. Not comparable with entries from harness rev 1 (raw wall ratios, smaller problem sizes).
- Host: Darwin arm64, 18 CPUs, load average at start 11.09 5.97 4.17
- C compiler: `Apple clang version 21.0.0 (clang-2100.3.34.2)` (`c_idiomatic`: `-O3`, `c_tuned`: `-O3 -march=native -flto`; target-cpu `apple-m1` by default and `apple-m1` with `-march=native` (the same CPU, so `-march=native` changes nothing here))
- Roc compiler: `/Users/jack/code/roc/.claude/worktrees/beat-c-campaign/zig-out/bin/roc` (modified 2026-12-07 04:23:50 ET, reports `Roc compiler version release-fast-6607971a`; opts: `native, speed`, primary `native`; host: libc `malloc`/`free`)
- Compiler check: binary commit `6607971a` matches HEAD and `src/` is clean.
- Environment of every timed child (complete): `LC_ALL=C PATH=/usr/bin:/bin`. Allocator-relevant variables set in it: none (system default allocator settings). Allocator-relevant variables present in the harness's own environment and withheld from children: none.

Net of process start (primary):

| Workload | Category | C-idio net ms | C-tuned net ms | Roc(native) net ms | net Roc/C-idio | net Roc/C-tuned | Measurable | Agree |
|---|---|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | int/branch | 36.20 ±1% | 36.29 ±1% | **36.30 ±1%** | **1.00x** | **1.00x** | yes | exact |
| `list_sum_200m` | list/loop | 13.79 ±1% | 13.97 ±1% | **18.84 ±1%** | **1.37x** | **1.35x** | yes | exact |
| `aoc_parse_960k` | str/parse | 56.58 ±1% | 9.03 ±4% | **45.16 ±1%** | **0.80x** | **5.00x** | yes | exact |
| `dict_800k` | hash/dict | 77.52 ±9% | 18.39 ±14% | **49.08 ±13%** | **0.63x** | **2.67x** | yes | exact |
| `json_to_str_2m` | str/build | 196.54 ±3% | 13.78 ±6% | **80.87 ±5%** | **0.41x** | **5.87x** | yes | exact |
| `sort_2m` | sort/cmp | 143.97 ±3% | 11.64 ±4% | **48.27 ±3%** | **0.34x** | **4.15x** | yes | exact |
| `nbody_f64` | fp/physics | 17.47 ±3% | 16.77 ±3% | **26.08 ±2%** | **1.49x** | **1.56x** | yes | tol 3.1e-13 (roc_native, roc_speed) |
| `matmul_f64` | fp/linalg | 41.21 ±2% | 15.99 ±2% | **53.88 ±1%** | **1.31x** | **3.37x** | yes | tol 6.2e-15 (roc_native, roc_speed) |
| `dec_finance` | dec/i128 | 17.98 ±1% | 16.23 ±1% | **8.18 ±3%** | **0.45x** | **0.50x** | yes | exact |
| `binary_trees` | adt/arc | 31.06 ±2% | 10.00 ±2% | **18.91 ±2%** | **0.61x** | **1.89x** | yes | exact |
| `bytecode_vm` | vm/switch | 32.69 ±2% | 16.32 ±3% | **33.72 ±4%** | **1.03x** | **2.07x** | yes | exact |
| `sha256_4mb` | crypto/u32 | 9.54 ±7% | 9.92 ±7% | **10.78 ±5%** | **1.13x** | **1.09x** | yes | exact |
| `json_parse_100k` | parse/fsm | 13.64 ±6% | 15.45 ±7% | **12.78 ±7%** | **0.94x** | **0.83x** | yes | exact |
| `closure_pipe` | hof/closure | 20.79 ±11% | 16.08 ±5% | **17.08 ±5%** | **0.82x** | **1.06x** | yes | exact |
| `sieve_2m` | arr/strided | 15.91 ±5% | 15.46 ±4% | **15.82 ±4%** | **0.99x** | **1.02x** | yes | exact |
| `dijkstra_512` | graph/heap | 12.00 ±4% | 11.24 ±3% | **15.28 ±2%** | **1.27x** | **1.36x** | yes | exact |

Raw wall ms, min / median / max (secondary; raw ratios include process start and are compressed toward 1.0; builds ran 8 at a time, so build ms is indicative only):

| Workload | no-op C | no-op Roc | C-idio | C-tuned | Roc(native) | Roc(speed) | raw Roc/C-idio | raw Roc/C-tuned | Build ms (idio/tuned/native) |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `collatz_400k` | 1.35 / 1.67 / 48.04 | 1.68 / 1.80 / 47.62 | 37.34 / 37.87 / 38.24 | 37.61 / 37.96 / 38.61 | 37.54 / 38.10 / 39.71 | 47.69 / 48.56 / 48.75 | 1.01x | 1.00x | 57/63/44 |
| `list_sum_200m` | 1.44 / 1.72 / 1.84 | 1.69 / 1.80 / 2.12 | 15.13 / 15.51 / 15.94 | 15.38 / 15.69 / 15.98 | 20.25 / 20.64 / 21.20 | 50.60 / 50.67 / 51.15 | 1.33x | 1.32x | 68/77/47 |
| `aoc_parse_960k` | 1.27 / 1.60 / 2.01 | 1.60 / 1.74 / 2.05 | 57.33 / 58.19 / 61.35 | 10.12 / 10.63 / 11.35 | 45.66 / 46.89 / 48.60 | 58.47 / 59.79 / 61.66 | 0.81x | 4.41x | 80/85/71 |
| `dict_800k` | 1.58 / 2.03 / 5.28 | 1.72 / 2.37 / 3.04 | 58.28 / 79.55 / 100.83 | 15.70 / 20.42 / 26.49 | 38.47 / 51.45 / 73.21 | 101.59 / 141.78 / 204.14 | 0.65x | 2.52x | 73/76/108 |
| `json_to_str_2m` | 1.56 / 1.82 / 2.86 | 1.82 / 1.97 / 3.47 | 186.43 / 198.36 / 212.57 | 14.72 / 15.60 / 21.60 | 76.51 / 82.84 / 94.03 | 104.20 / 108.04 / 121.17 | 0.42x | 5.31x | 77/95/94 |
| `sort_2m` | 1.36 / 1.87 / 3.01 | 1.77 / 2.11 / 2.50 | 141.59 / 145.84 / 157.96 | 12.73 / 13.51 / 15.85 | 48.75 / 50.38 / 54.90 | 43.09 / 43.26 / 44.69 | 0.35x | 3.73x | 67/105/208 |
| `nbody_f64` | 1.43 / 1.87 / 2.31 | 1.65 / 1.99 / 2.47 | 18.84 / 19.35 / 21.33 | 18.26 / 18.64 / 20.59 | 27.30 / 28.08 / 35.37 | 32.99 / 33.30 / 42.80 | 1.45x | 1.51x | 110/131/136 |
| `matmul_f64` | 1.34 / 1.76 / 3.47 | 1.70 / 1.85 / 3.50 | 42.16 / 42.97 / 50.37 | 17.38 / 17.75 / 20.09 | 54.79 / 55.73 / 58.59 | 83.63 / 83.84 / 84.05 | 1.30x | 3.14x | 76/82/57 |
| `dec_finance` | 1.45 / 1.63 / 1.86 | 1.79 / 1.88 / 1.96 | 19.40 / 19.61 / 20.63 | 17.38 / 17.86 / 18.43 | 9.70 / 10.06 / 10.58 | 16.85 / 17.75 / 18.26 | 0.51x | 0.56x | 100/100/44 |
| `binary_trees` | 1.23 / 1.59 / 2.33 | 1.48 / 1.70 / 1.84 | 31.86 / 32.65 / 34.85 | 11.18 / 11.59 / 11.87 | 20.15 / 20.61 / 21.70 | 20.10 / 20.27 / 20.95 | 0.63x | 1.78x | 71/71/48 |
| `bytecode_vm` | 1.28 / 1.76 / 2.74 | 1.68 / 1.84 / 4.09 | 33.61 / 34.45 / 35.80 | 17.03 / 18.08 / 19.58 | 33.41 / 35.57 / 38.54 | 101.12 / 104.97 / 106.93 | 1.03x | 1.97x | 68/70/80 |
| `sha256_4mb` | 1.23 / 1.79 / 2.64 | 1.66 / 1.96 / 2.55 | 10.52 / 11.33 / 12.49 | 10.75 / 11.71 / 13.86 | 12.09 / 12.74 / 15.96 | 12.74 / 13.03 / 14.62 | 1.12x | 1.09x | 69/72/75 |
| `json_parse_100k` | 1.57 / 2.05 / 2.92 | 1.64 / 1.93 / 2.78 | 14.49 / 15.69 / 19.66 | 16.42 / 17.50 / 21.89 | 13.27 / 14.72 / 16.82 | 15.68 / 15.80 / 16.47 | 0.94x | 0.84x | 70/72/60 |
| `closure_pipe` | 1.41 / 1.97 / 2.62 | 1.74 / 2.14 / 2.80 | 19.40 / 22.75 / 26.05 | 16.71 / 18.04 / 21.75 | 17.37 / 19.22 / 21.79 | 18.00 / 19.47 / 21.73 | 0.84x | 1.07x | 75/74/52 |
| `sieve_2m` | 1.22 / 1.69 / 2.59 | 1.71 / 2.07 / 3.47 | 16.35 / 17.60 / 20.10 | 15.49 / 17.15 / 17.85 | 16.20 / 17.89 / 18.56 | 27.75 / 27.82 / 28.64 | 1.02x | 1.04x | 112/75/47 |
| `dijkstra_512` | 1.49 / 1.70 / 2.17 | 1.63 / 1.82 / 2.88 | 13.24 / 13.71 / 15.28 | 12.12 / 12.95 / 13.94 | 16.52 / 17.10 / 18.96 | 19.67 / 19.94 / 20.95 | 1.25x | 1.32x | 78/86/94 |

- **Net geomean, all workloads:** Roc/C-idio = **0.84x** (n=16) | Roc/C-tuned = **1.72x** (n=16)
- **Net geomean, measurable only (C net >= 5 ms):** Roc/C-idio = **0.84x** (n=16 of 16) | Roc/C-tuned = **1.72x** (n=16 of 16)
- Raw wall geomean (secondary): Roc/C-idio = 0.85x | Roc/C-tuned = 1.67x
- No-op process medians across workloads: C 1.59-2.05 ms, Roc 1.70-2.37 ms
- Agreement (default and perturbed input, against `c_idiomatic`): 14 exact, 2 within 1e-06 relative tolerance, 0 DIFF. The perturbed input changed the C output on 14 of 16 workloads.
