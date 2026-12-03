#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct Node {
    struct Node *left;
    uint64_t val;
    struct Node *right;
} Node;

static Node *make_tree(uint64_t depth, uint64_t item) {
    if (depth == 0) return NULL;
    Node *n = (Node *)malloc(sizeof(Node));
    if (!n) exit(1);
    n->left = make_tree(depth - 1, item * 2);
    n->val = item;
    n->right = make_tree(depth - 1, item * 2 + 1);
    return n;
}

static uint64_t check_tree(const Node *t) {
    if (!t) return 1;
    return 1 + (t->val % 7) + check_tree(t->left) + check_tree(t->right);
}

static void free_tree(Node *t) {
    if (!t) return;
    free_tree(t->left);
    free_tree(t->right);
    free(t);
}

int main(int argc, char **argv) {
    (void)argv;
    uint64_t extra = (uint64_t)(argc - 1);
    Node *long_lived = make_tree(15, 1 + extra);
    uint64_t total = 0;
    for (uint64_t depth = 4; depth <= 14; depth++) {
        uint64_t iters = 1ULL << (15 - depth);
        for (uint64_t k = 0; k < iters; k++) {
            Node *t = make_tree(depth, k + 1);
            total += check_tree(t);
            free_tree(t);
        }
    }
    total += check_tree(long_lived);
    free_tree(long_lived);
    printf("trees=%llu\n", (unsigned long long)total);
    return 0;
}
