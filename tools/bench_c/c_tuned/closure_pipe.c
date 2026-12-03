#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
    uint64_t key;
    int64_t val;
    uint8_t tag;
} Rec;

/* Hand-tuned C: fused single-pass filter + map + fold with zero intermediate arrays. */
__attribute__((noinline))
static int64_t apply_pipeline_fused(
    const Rec * restrict xs, size_t n, uint64_t stride, int64_t bias, int64_t scale
) {
    int64_t acc = 0;
    for (size_t i = 0; i < n; i++) {
        Rec r = xs[i];
        if ((r.key % stride) != 0 && r.val > bias) {
            acc += r.val * scale + (int64_t)r.tag * 7 + bias;
        }
    }
    return acc;
}

int main(int argc, char **argv) {
    (void)argv;
    size_t n = 200000ULL + (size_t)(argc - 1);
    Rec *xs = (Rec *)malloc(n * sizeof(Rec));
    if (!xs) return 1;
    for (size_t i = 0; i < n; i++) {
        xs[i].key = (uint64_t)i;
        xs[i].val = (int64_t)((i * 37ULL + 11ULL) % 1000ULL) - 400;
        xs[i].tag = (uint8_t)(i % 5);
    }

    int64_t total = 0;
    for (uint64_t round = 1; round <= 25; round++) {
        int64_t scale = (int64_t)(round * 3 + 1);
        int64_t off = (int64_t)(round * 17) - 100;
        total += apply_pipeline_fused(xs, n, (round % 5) + 2, off, scale);
    }
    free(xs);
    printf("pipe=%lld\n", (long long)total);
    return 0;
}
