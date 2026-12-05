#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
    size_t next;
    uint64_t hash;
} StrScan;

typedef struct {
    size_t next;
    int64_t val;
} IntScan;

static size_t skip_ws(const uint8_t *bs, size_t pos, size_t len) {
    while (pos < len) {
        uint8_t c = bs[pos];
        if (c == 32 || c == 9 || c == 10 || c == 13) {
            pos++;
        } else {
            break;
        }
    }
    return pos;
}

static StrScan scan_string(const uint8_t *bs, size_t pos, size_t len) {
    size_t p = pos + 1;
    uint64_t h = 1469598103934665603ULL;
    while (p < len) {
        uint8_t c = bs[p];
        if (c == 34) {
            p++;
            break;
        } else if (c == 92) {
            p += 2;
            h = (h ^ 92ULL) * 1099511628211ULL;
        } else {
            h = (h ^ (uint64_t)c) * 1099511628211ULL;
            p++;
        }
    }
    return (StrScan){p, h};
}

static IntScan scan_int(const uint8_t *bs, size_t pos, size_t len) {
    size_t p = pos;
    bool neg = false;
    if (p < len && bs[p] == 45) {
        neg = true;
        p++;
    }
    int64_t acc = 0;
    while (p < len) {
        uint8_t c = bs[p];
        if (c >= 48 && c <= 57) {
            acc = acc * 10 + (int64_t)(c - 48);
            p++;
        } else {
            break;
        }
    }
    return (IntScan){p, neg ? -acc : acc};
}

__attribute__((noinline))
static uint64_t parse_stream(const uint8_t *bs, size_t len) {
    size_t p = 0;
    uint64_t acc = 0;
    uint64_t tokens = 0;
    while (p < len) {
        p = skip_ws(bs, p, len);
        if (p >= len) break;
        uint8_t c = bs[p];
        if (c == 34) {
            StrScan r = scan_string(bs, p, len);
            p = r.next;
            acc += r.hash;
            tokens++;
        } else if (c == 45 || (c >= 48 && c <= 57)) {
            IntScan r = scan_int(bs, p, len);
            p = r.next;
            acc += (uint64_t)r.val;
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
