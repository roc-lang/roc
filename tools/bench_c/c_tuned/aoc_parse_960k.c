#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>

static inline bool is_safe(const int64_t * restrict nums, size_t len) {
    if (len < 2) return true;
    bool inc = true;
    bool dec = true;
    for (size_t i = 1; i < len; i++) {
        int64_t diff = nums[i] - nums[i - 1];
        if (diff < 1 || diff > 3) inc = false;
        if (diff > -1 || diff < -3) dec = false;
    }
    return inc || dec;
}

static inline uint64_t run_one(const char * restrict p) {
    uint64_t safe = 0;
    int64_t nums[32];
    while (*p != '\0') {
        size_t len = 0;
        while (*p != '\0' && *p != '\n') {
            while (*p == ' ') p++;
            if (*p == '\0' || *p == '\n') break;
            bool neg = false;
            if (*p == '-') {
                neg = true;
                p++;
            }
            int64_t v = 0;
            bool any = false;
            while (*p >= '0' && *p <= '9') {
                v = v * 10 + (*p - '0');
                any = true;
                p++;
            }
            if (any && len < 32) {
                nums[len++] = neg ? -v : v;
            }
            while (*p != '\0' && *p != ' ' && *p != '\n') p++;
        }
        if (is_safe(nums, len)) safe++;
        if (*p == '\n') p++;
    }
    return safe;
}

int main(int argc, char **argv) {
    (void)argv;
    const char *sample_input =
        "7 6 4 2 1\n1 2 7 8 9\n9 7 6 2 1\n1 3 2 4 5\n"
        "8 6 4 4 1\n1 3 6 7 9\n10 12 15 17 20\n50 48 45 44 41";
    uint64_t reps = 120000ULL + (uint64_t)(argc - 1);
    uint64_t safe_count = 0;
    for (uint64_t rep = 0; rep < reps; rep++) {
        __asm__ volatile("" : "+r"(sample_input) : : "memory");
        safe_count += run_one(sample_input);
    }
    printf("safe=%llu\n", (unsigned long long)safe_count);
    return 0;
}
