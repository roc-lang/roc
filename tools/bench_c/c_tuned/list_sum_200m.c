#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

__attribute__((noinline))
static uint64_t sum_array(const uint64_t * restrict xs, size_t n) {
    uint64_t acc = 0;
    for (size_t i = 0; i < n; i++) {
        acc += xs[i];
    }
    return acc;
}

int main(int argc, char **argv) {
    (void)argv;
    size_t n = 200000ULL + (size_t)(argc - 1);
    uint64_t *xs = (uint64_t *)malloc(n * sizeof(uint64_t));
    if (!xs) return 1;
    for (size_t i = 0; i < n; i++) {
        xs[i] = (i * 7ULL + 3ULL) & 1023ULL;
    }
    uint64_t total = 0;
    for (size_t rep = 0; rep < 1000; rep++) {
        __asm__ volatile("" : "+r"(xs) : : "memory");
        total += sum_array(xs, n);
    }
    free(xs);
    printf("list_sum=%llu\n", (unsigned long long)total);
    return 0;
}
