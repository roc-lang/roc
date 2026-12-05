#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct Node {
    uint64_t key;
    uint64_t val;
    struct Node *next;
} Node;

typedef struct {
    Node **buckets;
    size_t cap;
} Dict;

static uint64_t hash_u64(uint64_t x) {
    x = (x ^ (x >> 30)) * 0xbf58476d1ce4e5b9ULL;
    x = (x ^ (x >> 27)) * 0x94d049bb133111ebULL;
    return x ^ (x >> 31);
}

static void dict_insert(Dict *d, uint64_t key, uint64_t val) {
    size_t idx = (size_t)(hash_u64(key) & (d->cap - 1));
    for (Node *cur = d->buckets[idx]; cur != NULL; cur = cur->next) {
        if (cur->key == key) {
            cur->val = val;
            return;
        }
    }
    Node *n = (Node *)malloc(sizeof(Node));
    if (!n) exit(1);
    n->key = key;
    n->val = val;
    n->next = d->buckets[idx];
    d->buckets[idx] = n;
}

static uint64_t dict_get(const Dict *d, uint64_t key) {
    size_t idx = (size_t)(hash_u64(key) & (d->cap - 1));
    for (Node *cur = d->buckets[idx]; cur != NULL; cur = cur->next) {
        if (cur->key == key) return cur->val;
    }
    return 0;
}

int main(int argc, char **argv) {
    (void)argv;
    uint64_t n = 800000ULL + (uint64_t)(argc - 1);
    Dict d;
    d.cap = 1048576;
    d.buckets = (Node **)calloc(d.cap, sizeof(Node *));
    if (!d.buckets) return 1;

    for (uint64_t i = 0; i < n; i++) {
        dict_insert(&d, i, i * 3ULL + 7ULL);
    }
    uint64_t sum = 0;
    for (uint64_t j = 0; j < n; j++) {
        sum += dict_get(&d, j);
    }
    for (size_t b = 0; b < d.cap; b++) {
        Node *cur = d.buckets[b];
        while (cur) {
            Node *next = cur->next;
            free(cur);
            cur = next;
        }
    }
    free(d.buckets);
    printf("dict=%llu\n", (unsigned long long)sum);
    return 0;
}
