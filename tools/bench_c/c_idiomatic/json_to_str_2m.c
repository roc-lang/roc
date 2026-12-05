#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
    uint64_t id;
    char *name;
    bool active;
    uint64_t score;
} Item;

typedef struct {
    char *data;
    size_t len;
    size_t cap;
} StrBuf;

static void sb_reserve(StrBuf *sb, size_t add) {
    if (sb->len + add + 1 <= sb->cap) return;
    size_t next = sb->cap ? sb->cap * 2 : 1024;
    while (next < sb->len + add + 1) next *= 2;
    sb->data = (char *)realloc(sb->data, next);
    if (!sb->data) exit(1);
    sb->cap = next;
}

static void sb_append(StrBuf *sb, const char *s, size_t n) {
    sb_reserve(sb, n);
    memcpy(sb->data + sb->len, s, n);
    sb->len += n;
    sb->data[sb->len] = '\0';
}

static char *encode_items(const Item *items, size_t count, size_t *out_len) {
    StrBuf sb = {0};
    sb_append(&sb, "[", 1);
    char tmp[128];
    for (size_t i = 0; i < count; i++) {
        if (i > 0) sb_append(&sb, ",", 1);
        int n = snprintf(
            tmp, sizeof(tmp),
            "{\"active\":%s,\"id\":%llu,\"name\":\"%s\",\"score\":%llu}",
            items[i].active ? "true" : "false",
            (unsigned long long)items[i].id,
            items[i].name,
            (unsigned long long)items[i].score
        );
        sb_append(&sb, tmp, (size_t)n);
    }
    sb_append(&sb, "]", 1);
    *out_len = sb.len;
    return sb.data;
}

int main(int argc, char **argv) {
    (void)argv;
    size_t count = 500ULL + (size_t)(argc - 1);
    Item *items = (Item *)malloc(count * sizeof(Item));
    if (!items) return 1;
    for (size_t i = 0; i < count; i++) {
        char buf[32];
        int n = snprintf(buf, sizeof(buf), "item_%zu", i);
        items[i].id = (uint64_t)i;
        items[i].name = (char *)malloc((size_t)n + 1);
        if (!items[i].name) return 1;
        memcpy(items[i].name, buf, (size_t)n + 1);
        items[i].active = (i % 2 == 0);
        items[i].score = (uint64_t)i * 17ULL;
    }

    uint64_t total_bytes = 0;
    for (int rep = 0; rep < 4000; rep++) {
        size_t len = 0;
        char *encoded = encode_items(items, count, &len);
        total_bytes += (uint64_t)len;
        free(encoded);
    }

    for (size_t i = 0; i < count; i++) free(items[i].name);
    free(items);
    printf("json=%llu\n", (unsigned long long)total_bytes);
    return 0;
}
