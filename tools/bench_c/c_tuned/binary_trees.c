#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct Node {
    struct Node *left;
    uint64_t val;
    struct Node *right;
} Node;

/* Manual bump arena matching the gold-standard target for Stage 1 scoped arena inference. */
typedef struct Slab {
    struct Slab *prev;
    size_t cap;
    uint8_t data[];
} Slab;

typedef struct {
    Slab *current;
    uint8_t *cursor;
    uint8_t *end;
} Arena;

static void arena_grow(Arena *a, size_t min_bytes) {
    size_t cap = a->current ? a->current->cap * 2 : 65536;
    if (cap > 1048576) cap = 1048576;
    if (cap < min_bytes) cap = min_bytes;
    Slab *s = (Slab *)malloc(sizeof(Slab) + cap);
    if (!s) exit(1);
    s->prev = a->current;
    s->cap = cap;
    a->current = s;
    a->cursor = s->data;
    a->end = s->data + cap;
}

static inline Node *arena_alloc_node(Arena *a) {
    if (a->cursor + sizeof(Node) > a->end) {
        arena_grow(a, sizeof(Node));
    }
    Node *n = (Node *)a->cursor;
    a->cursor += sizeof(Node);
    return n;
}

static void arena_reset_retaining_first(Arena *a) {
    if (!a->current) return;
    while (a->current->prev) {
        Slab *drop = a->current;
        a->current = drop->prev;
        free(drop);
    }
    a->cursor = a->current->data;
    a->end = a->current->data + a->current->cap;
}

static void arena_deinit(Arena *a) {
    Slab *cur = a->current;
    while (cur) {
        Slab *prev = cur->prev;
        free(cur);
        cur = prev;
    }
    a->current = NULL;
    a->cursor = NULL;
    a->end = NULL;
}

static Node *make_tree(Arena *a, uint64_t depth, uint64_t item) {
    if (depth == 0) return NULL;
    Node *n = arena_alloc_node(a);
    n->left = make_tree(a, depth - 1, item * 2);
    n->val = item;
    n->right = make_tree(a, depth - 1, item * 2 + 1);
    return n;
}

static uint64_t check_tree(const Node *t) {
    if (!t) return 1;
    return 1 + (t->val % 7) + check_tree(t->left) + check_tree(t->right);
}

int main(int argc, char **argv) {
    (void)argv;
    uint64_t extra = (uint64_t)(argc - 1);
    Arena long_arena = {0};
    Arena iter_arena = {0};

    Node *long_lived = make_tree(&long_arena, 15, 1 + extra);
    uint64_t total = 0;
    for (uint64_t depth = 4; depth <= 14; depth++) {
        uint64_t iters = 1ULL << (15 - depth);
        for (uint64_t k = 0; k < iters; k++) {
            arena_reset_retaining_first(&iter_arena);
            Node *t = make_tree(&iter_arena, depth, k + 1);
            total += check_tree(t);
        }
    }
    total += check_tree(long_lived);
    arena_deinit(&iter_arena);
    arena_deinit(&long_arena);
    printf("trees=%llu\n", (unsigned long long)total);
    return 0;
}
