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
