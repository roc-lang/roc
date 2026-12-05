#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* Hand-tuned C: LSD radix sort for arbitrary 64-bit keys. One counting pass
   builds all eight 8-bit histograms; a byte position where every key has the
   same value is skipped, so only the varying bytes cost a scatter pass. */
static void radix_sort_u64(uint64_t *a, size_t n) {
    if (n < 2) return;
    uint64_t *scratch = (uint64_t *)malloc(n * sizeof(uint64_t));
    if (!scratch) exit(1);
    static size_t counts[8][256];
    memset(counts, 0, sizeof(counts));
    for (size_t i = 0; i < n; i++) {
        uint64_t v = a[i];
        for (int pass = 0; pass < 8; pass++) {
            counts[pass][(v >> (8 * pass)) & 0xff]++;
        }
    }
    uint64_t *src = a;
    uint64_t *dst = scratch;
    for (int pass = 0; pass < 8; pass++) {
        size_t *c = counts[pass];
        int shift = 8 * pass;
        if (c[(src[0] >> shift) & 0xff] == n) continue;
        size_t offset = 0;
        for (int k = 0; k < 256; k++) {
            size_t count = c[k];
            c[k] = offset;
            offset += count;
        }
        for (size_t i = 0; i < n; i++) {
            uint64_t v = src[i];
            dst[c[(v >> shift) & 0xff]++] = v;
        }
        uint64_t *tmp = src;
        src = dst;
        dst = tmp;
    }
    if (src != a) memcpy(a, src, n * sizeof(uint64_t));
    free(scratch);
}

int main(int argc, char **argv) {
    (void)argv;
    size_t n = 2000000ULL + (size_t)(argc - 1);
    uint64_t *xs = (uint64_t *)malloc(n * sizeof(uint64_t));
    if (!xs) return 1;
    uint64_t state = 123456789ULL;
    for (size_t i = 0; i < n; i++) {
        state = (state * 1103515245ULL + 12345ULL) & 2147483647ULL;
        xs[i] = state;
    }
    radix_sort_u64(xs, n);
    /* Order-sensitive checksum: sum of xs[i] * (i + 1), wrapping. */
    uint64_t chk = 0;
    for (size_t i = 0; i < n; i++) {
        chk += xs[i] * (uint64_t)(i + 1);
    }
    printf("sort=%zu:%llu:%llu:%llu\n", n, (unsigned long long)xs[0], (unsigned long long)xs[n - 1],
           (unsigned long long)chk);
    free(xs);
    return 0;
}
