# Head-to-Head C vs. Roc Benchmark Suite (`tools/bench_c/`)

Fair, reproducible comparison of Roc (`ReleaseFast`) against two C baselines across 16 diverse workloads matching `tools/bench_native/bench_native.py`:

- **`c_idiomatic/` (`clang -O3`):** Clean, idiomatic production C (`malloc`/`free` per tree node, `qsort`, separate-chaining hash map, `snprintf` dynamic buffer, `strtok_r`/`strtoll`, standard loops).
- **`c_tuned/` (`clang -O3 -march=native -flto`):** Hand-tuned C (manual bump arena in `binary_trees`, inlined quicksort, flat power-of-2 linear-probing hash table, zero-alloc inline parsers, `restrict` `i-k-j` matmul, computed-goto VM dispatch, fused filter+map+fold, scratch-buffer reuse).

## Fairness & Verification Guarantees

- **Strict `ReleaseFast` gate:** `bench_c.py` refuses to measure any Roc binary whose `roc version` does not contain `release-fast`.
- **Stdout agreement:** All 14 exact workloads verify bit-exact stdout equality across `c_idiomatic`, `c_tuned`, and every Roc target. The 2 floating-point workloads (`nbody_f64`, `matmul_f64`) check exact agreement or `< 1e-6` relative tolerance for FMA contraction.
- **No dead-code elimination:** Every C workload derives its trip count or input seed from `argc - 1` (plus volatile memory barriers on repeated passes) so `clang -O3` cannot constant-fold the work away.
- **Zero JSON:** Logs plain Markdown tables with `ET` timestamps to `docs/superpowers/plans/bench_c_log.md`.

## Usage

```bash
# Build a ReleaseFast Roc compiler first:
zig build roc -Doptimize=ReleaseFast

# Run full 16-workload head-to-head comparison (auto-detects --opt=native if supported):
python3 tools/bench_c/bench_c.py --phase "baseline"

# Compare against a specific ReleaseFast roc binary (e.g., after rebasing native backend):
python3 tools/bench_c/bench_c.py --roc /path/to/release-fast/roc --opts native,speed --phase "stage-1b-arena"

# Quick C-only sanity check:
python3 tools/bench_c/bench_c.py --c-only --no-log
```
