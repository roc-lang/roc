#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
    uint64_t key;
    uint64_t val;
    uint8_t used;
} Slot;

static inline uint64_t hash_u64(uint64_t x) {
    x ^= x >> 33;
    x *= 0xff51afd7ed558ccdULL;
    x ^= x >> 33;
    return x;
}

int main(int argc, char **argv) {
    (void)argv;
    uint64_t n = 800000ULL + (uint64_t)(argc - 1);
    const size_t cap = 2097152;
    const size_t mask = cap - 1;
    Slot * restrict slots = (Slot *)calloc(cap, sizeof(Slot));
    if (!slots) return 1;

    for (uint64_t i = 0; i < n; i++) {
        size_t idx = (size_t)hash_u64(i) & mask;
        while (slots[idx].used && slots[idx].key != i) {
            idx = (idx + 1) & mask;
        }
        slots[idx].key = i;
        slots[idx].val = i * 3ULL + 7ULL;
        slots[idx].used = 1;
    }

    uint64_t sum = 0;
    for (uint64_t j = 0; j < n; j++) {
        size_t idx = (size_t)hash_u64(j) & mask;
        while (slots[idx].used) {
            if (slots[idx].key == j) {
                sum += slots[idx].val;
                break;
            }
            idx = (idx + 1) & mask;
        }
    }
    free(slots);
    printf("dict=%llu\n", (unsigned long long)sum);
    return 0;
}
