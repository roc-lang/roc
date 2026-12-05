#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

static int cmp_u64(const void *a, const void *b) {
    uint64_t x = *(const uint64_t *)a;
    uint64_t y = *(const uint64_t *)b;
    return (x > y) - (x < y);
}

int main(int argc, char **argv) {
    (void)argv;
    size_t n = 2000000ULL + (size_t)(argc - 1);
    uint64_t *xs = (uint64_t *)malloc(n * sizeof(uint64_t));
    if (!xs) return 1;
    uint64_t state = 123456789ULL;
    for (size_t i = 0; i < n; i++) {
        state = (state * 1103515245ULL + 12345ULL) % 2147483648ULL;
        xs[i] = state;
    }
    qsort(xs, n, sizeof(uint64_t), cmp_u64);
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
