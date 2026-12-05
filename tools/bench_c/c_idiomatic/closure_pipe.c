#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
    uint64_t key;
    int64_t val;
    uint8_t tag;
} Rec;

typedef struct {
    int64_t scale;
} WeightCtx;

static int64_t weight_cb(Rec r, void *ctx) {
    WeightCtx *w = (WeightCtx *)ctx;
    return r.val * w->scale + (int64_t)r.tag * 7;
}

__attribute__((noinline))
static int64_t apply_pipeline(
    const Rec *xs, size_t n, uint64_t stride, int64_t bias,
    int64_t (*weight_fn)(Rec, void *), void *ctx
) {
    Rec *filtered = (Rec *)malloc(n * sizeof(Rec));
    if (!filtered) exit(1);
    size_t flen = 0;
    for (size_t i = 0; i < n; i++) {
        if ((xs[i].key % stride) != 0 && xs[i].val > bias) {
            filtered[flen++] = xs[i];
        }
    }
    int64_t *mapped = (int64_t *)malloc(flen * sizeof(int64_t));
    if (!mapped && flen > 0) exit(1);
    for (size_t i = 0; i < flen; i++) {
        mapped[i] = weight_fn(filtered[i], ctx) + bias;
    }
    int64_t acc = 0;
    for (size_t i = 0; i < flen; i++) {
        acc += mapped[i];
    }
    free(mapped);
    free(filtered);
    return acc;
}

int main(int argc, char **argv) {
    (void)argv;
    size_t n = 800000ULL + (size_t)(argc - 1);
    Rec *xs = (Rec *)malloc(n * sizeof(Rec));
    if (!xs) return 1;
    for (size_t i = 0; i < n; i++) {
        xs[i].key = (uint64_t)i;
        xs[i].val = (int64_t)((i * 37ULL + 11ULL) % 1000ULL) - 400;
        xs[i].tag = (uint8_t)(i % 5);
    }

    int64_t total = 0;
    for (uint64_t round = 1; round <= 25; round++) {
        WeightCtx ctx = { .scale = (int64_t)(round * 3 + 1) };
        int64_t off = (int64_t)(round * 17) - 100;
        total += apply_pipeline(xs, n, (round % 5) + 2, off, weight_cb, &ctx);
    }
    free(xs);
    printf("pipe=%lld\n", (long long)total);
    return 0;
}
