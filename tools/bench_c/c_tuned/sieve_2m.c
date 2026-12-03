#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

__attribute__((noinline))
static uint64_t run_sieve(uint8_t * restrict is_prime, size_t limit) {
    memset(is_prime, 1, limit + 1);
    for (size_t p = 2; p * p <= limit; p++) {
        if (is_prime[p]) {
            for (size_t m = p * p; m <= limit; m += p) {
                is_prime[m] = 0;
            }
        }
    }
    uint64_t count = 0;
    for (size_t i = 2; i <= limit; i++) {
        count += is_prime[i];
    }
    return count;
}

int main(int argc, char **argv) {
    (void)argv;
    size_t limit = 2000000ULL + (size_t)(argc - 1);
    uint8_t *is_prime = (uint8_t *)malloc(limit + 1);
    if (!is_prime) return 1;
    uint64_t grand = 0;
    for (int rep = 0; rep < 3; rep++) {
        __asm__ volatile("" : "+r"(is_prime) : : "memory");
        grand += run_sieve(is_prime, limit);
    }
    free(is_prime);
    printf("sieve=%llu\n", (unsigned long long)grand);
    return 0;
}
