#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
    uint64_t id;
    const char *name;
    size_t name_len;
    bool active;
    uint64_t score;
} Item;

static inline char *write_u64(char *p, uint64_t v) {
    char tmp[24];
    size_t n = 0;
    do {
        tmp[n++] = (char)('0' + (v % 10));
        v /= 10;
    } while (v != 0);
    while (n > 0) {
        *p++ = tmp[--n];
    }
    return p;
}

static size_t encode_items_buf(const Item * restrict items, size_t count, char * restrict out) {
    char *p = out;
    *p++ = '[';
    for (size_t i = 0; i < count; i++) {
        if (i > 0) *p++ = ',';
        memcpy(p, "{\"active\":", 10);
        p += 10;
        if (items[i].active) {
            memcpy(p, "true,\"id\":", 10);
            p += 10;
        } else {
            memcpy(p, "false,\"id\":", 11);
            p += 11;
        }
        p = write_u64(p, items[i].id);
        memcpy(p, ",\"name\":\"", 9);
        p += 9;
        memcpy(p, items[i].name, items[i].name_len);
        p += items[i].name_len;
        memcpy(p, "\",\"score\":", 10);
        p += 10;
        p = write_u64(p, items[i].score);
        *p++ = '}';
    }
    *p++ = ']';
    return (size_t)(p - out);
}

int main(int argc, char **argv) {
    (void)argv;
    size_t count = 500ULL + (size_t)(argc - 1);
    Item *items = (Item *)malloc(count * sizeof(Item));
    char *name_pool = (char *)malloc(count * 32);
    char *out_buf = (char *)malloc(count * 128 + 16);
    if (!items || !name_pool || !out_buf) return 1;

    for (size_t i = 0; i < count; i++) {
        char *dst = name_pool + i * 32;
        memcpy(dst, "item_", 5);
        char *end = write_u64(dst + 5, (uint64_t)i);
        *end = '\0';
        items[i].id = (uint64_t)i;
        items[i].name = dst;
        items[i].name_len = (size_t)(end - dst);
        items[i].active = ((i & 1) == 0);
        items[i].score = (uint64_t)i * 17ULL;
    }

    uint64_t total_bytes = 0;
    for (int rep = 0; rep < 4000; rep++) {
        __asm__ volatile("" : "+r"(out_buf) : : "memory");
        total_bytes += (uint64_t)encode_items_buf(items, count, out_buf);
    }

    free(out_buf);
    free(name_pool);
    free(items);
    printf("json=%llu\n", (unsigned long long)total_bytes);
    return 0;
}
