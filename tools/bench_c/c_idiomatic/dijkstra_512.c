#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef struct {
    uint64_t dist;
    uint64_t node;
} HeapEntry;

static uint64_t dijkstra(size_t n, size_t deg, const uint64_t *adj_to, const uint64_t *adj_w, size_t src) {
    const uint64_t inf = 1000000000000ULL;
    uint64_t *dist = (uint64_t *)malloc(n * sizeof(uint64_t));
    HeapEntry *heap = (HeapEntry *)malloc((n * deg + 4) * sizeof(HeapEntry));
    if (!dist || !heap) exit(1);
    for (size_t i = 0; i < n; i++) dist[i] = inf;
    dist[src] = 0;
    heap[0] = (HeapEntry){0, (uint64_t)src};
    size_t hsize = 1;

    while (hsize > 0) {
        HeapEntry top = heap[0];
        hsize--;
        if (hsize > 0) {
            heap[0] = heap[hsize];
            size_t pos = 0;
            for (;;) {
                size_t l = pos * 2 + 1;
                if (l >= hsize) break;
                size_t r = l + 1;
                size_t smallest = (r < hsize && heap[r].dist < heap[l].dist) ? r : l;
                if (heap[smallest].dist < heap[pos].dist) {
                    HeapEntry tmp = heap[pos];
                    heap[pos] = heap[smallest];
                    heap[smallest] = tmp;
                    pos = smallest;
                } else {
                    break;
                }
            }
        }
        size_t u = (size_t)top.node;
        uint64_t du = top.dist;
        if (du <= dist[u]) {
            size_t base = u * deg;
            for (size_t e = 0; e < deg; e++) {
                size_t v = (size_t)adj_to[base + e];
                uint64_t nd = du + adj_w[base + e];
                if (nd < dist[v]) {
                    dist[v] = nd;
                    size_t p = hsize++;
                    heap[p] = (HeapEntry){nd, (uint64_t)v};
                    while (p > 0) {
                        size_t par = (p - 1) / 2;
                        if (heap[p].dist < heap[par].dist) {
                            HeapEntry tmp = heap[par];
                            heap[par] = heap[p];
                            heap[p] = tmp;
                            p = par;
                        } else {
                            break;
                        }
                    }
                }
            }
        }
    }

    uint64_t sum = 0;
    for (size_t i = 0; i < n; i++) {
        if (dist[i] < inf) sum += dist[i];
    }
    free(heap);
    free(dist);
    return sum;
}

int main(int argc, char **argv) {
    (void)argv;
    const size_t n = 512;
    const size_t deg = 8;
    uint64_t *adj_to = (uint64_t *)malloc(n * deg * sizeof(uint64_t));
    uint64_t *adj_w = (uint64_t *)malloc(n * deg * sizeof(uint64_t));
    if (!adj_to || !adj_w) return 1;

    uint64_t state = 987654321ULL + (uint64_t)(argc - 1);
    for (size_t i = 0; i < n * deg; i++) {
        state = (state * 1103515245ULL + 12345ULL) % 2147483648ULL;
        adj_to[i] = state % n;
        state = (state * 1103515245ULL + 12345ULL) % 2147483648ULL;
        adj_w[i] = (state % 100ULL) + 1ULL;
    }

    uint64_t total = 0;
    for (size_t s = 0; s < 3000; s++) {
        total += dijkstra(n, deg, adj_to, adj_w, (s * 13) % n);
    }
    free(adj_w);
    free(adj_to);
    printf("dijkstra=%llu\n", (unsigned long long)total);
    return 0;
}
