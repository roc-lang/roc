#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static bool is_safe(const int64_t *nums, size_t len) {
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

static int64_t *parse_line(const char *line, size_t *out_len) {
    size_t cap = 8;
    size_t len = 0;
    int64_t *out = (int64_t *)malloc(cap * sizeof(int64_t));
    if (!out) exit(1);
    char *copy = strdup(line);
    if (!copy) exit(1);
    char *save = NULL;
    for (char *tok = strtok_r(copy, " ", &save); tok != NULL; tok = strtok_r(NULL, " ", &save)) {
        char *end = NULL;
        long long val = strtoll(tok, &end, 10);
        if (end != tok && *end == '\0') {
            if (len == cap) {
                cap *= 2;
                out = (int64_t *)realloc(out, cap * sizeof(int64_t));
                if (!out) exit(1);
            }
            out[len++] = (int64_t)val;
        }
    }
    free(copy);
    *out_len = len;
    return out;
}

int main(int argc, char **argv) {
    (void)argv;
    const char *sample_input =
        "7 6 4 2 1\n1 2 7 8 9\n9 7 6 2 1\n1 3 2 4 5\n"
        "8 6 4 4 1\n1 3 6 7 9\n10 12 15 17 20\n50 48 45 44 41";
    uint64_t reps = 120000ULL + (uint64_t)(argc - 1);
    uint64_t safe_count = 0;
    for (uint64_t rep = 0; rep < reps; rep++) {
        char *buf = strdup(sample_input);
        if (!buf) return 1;
        char *save = NULL;
        for (char *line = strtok_r(buf, "\n", &save); line != NULL; line = strtok_r(NULL, "\n", &save)) {
            size_t len = 0;
            int64_t *nums = parse_line(line, &len);
            if (is_safe(nums, len)) safe_count++;
            free(nums);
        }
        free(buf);
    }
    printf("safe=%llu\n", (unsigned long long)safe_count);
    return 0;
}
