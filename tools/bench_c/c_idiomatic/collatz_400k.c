#include <stdint.h>
#include <stdio.h>

static uint64_t collatz_steps(uint64_t start) {
    uint64_t n = start;
    uint64_t steps = 0;
    while (n > 1) {
        if (n % 2 == 0) {
            n = n / 2;
        } else {
            n = 3 * n + 1;
        }
        steps++;
    }
    return steps;
}

int main(int argc, char **argv) {
    (void)argv;
    uint64_t limit = 400000ULL + (uint64_t)(argc - 1);
    uint64_t total = 0;
    for (uint64_t i = 1; i <= limit; i++) {
        total += collatz_steps(i);
    }
    printf("collatz=%llu\n", (unsigned long long)total);
    return 0;
}
