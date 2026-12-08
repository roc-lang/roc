#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

__attribute__((noinline))
static uint64_t parse_stream(const uint8_t * restrict bs, size_t len) {
    const uint8_t *p = bs;
    const uint8_t *end = bs + len;
    uint64_t acc = 0;
    uint64_t tokens = 0;
    while (p < end) {
        uint8_t c = *p;
        while (c == 32 || c == 9 || c == 10 || c == 13) {
            p++;
            if (p >= end) goto done;
            c = *p;
        }
        if (c == 34) {
            p++;
            uint64_t h = 1469598103934665603ULL;
            while (p < end) {
                uint8_t ch = *p;
                if (ch == 34) {
                    p++;
                    break;
                } else if (ch == 92) {
                    p += 2;
                    h = (h ^ 92ULL) * 1099511628211ULL;
                } else {
                    h = (h ^ (uint64_t)ch) * 1099511628211ULL;
                    p++;
                }
            }
            acc += h;
            tokens++;
        } else if (c == 45 || (uint8_t)(c - 48) <= 9) {
            bool neg = false;
            if (c == 45) {
                neg = true;
                p++;
            }
            int64_t v = 0;
            while (p < end) {
                uint8_t d = (uint8_t)(*p - 48);
                if (d <= 9) {
                    v = v * 10 + (int64_t)d;
                    p++;
                } else {
                    break;
                }
            }
            acc += (uint64_t)(neg ? -v : v);
            tokens++;
        } else if (c == 116) {
            p += 4;
            acc += 1;
            tokens++;
        } else if (c == 102) {
            p += 5;
            tokens++;
        } else if (c == 110) {
            p += 4;
            tokens++;
        } else {
            p++;
        }
    }
done:
    return acc + tokens;
}

int main(int argc, char **argv) {
    (void)argv;
    const char *base =
        "[{\"id\":1042,\"name\":\"alpha\\\"beta\",\"score\":-98765,\"active\":true,\"tags\":[1,2,300,-42,null]},"
        "{\"id\":2084,\"name\":\"gamma_delta\",\"score\":123456,\"active\":false,\"tags\":[10,20,30,40,50]}]";
    size_t base_len = strlen(base);
    size_t copies = 160 + (size_t)(argc - 1);
    size_t total_len = base_len * copies;
    uint8_t *buf = (uint8_t *)malloc(total_len + 8);
    if (!buf) return 1;
    for (size_t c = 0; c < copies; c++) {
        memcpy(buf + c * base_len, base, base_len);
    }

    uint64_t total = 0;
    for (int rep = 0; rep < 625; rep++) {
        __asm__ volatile("" : "+r"(buf) : : "memory");
        total += parse_stream(buf, total_len);
    }
    free(buf);
    printf("jparse=%llu\n", (unsigned long long)total);
    return 0;
}
