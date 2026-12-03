#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

static void insertion_sort(uint64_t * restrict a, size_t n) {
    for (size_t i = 1; i < n; i++) {
        uint64_t key = a[i];
        size_t j = i;
        while (j > 0 && a[j - 1] > key) {
            a[j] = a[j - 1];
            j--;
        }
        a[j] = key;
    }
}

static void quicksort_u64(uint64_t * restrict a, size_t n) {
    while (n > 24) {
        size_t mid = n >> 1;
        uint64_t x = a[0], y = a[mid], z = a[n - 1];
        uint64_t pivot = (x < y) ? ((y < z) ? y : ((x < z) ? z : x))
                                 : ((x < z) ? x : ((y < z) ? z : y));
        size_t i = 0, j = n - 1;
        for (;;) {
            while (a[i] < pivot) i++;
            while (a[j] > pivot) j--;
            if (i >= j) break;
            uint64_t tmp = a[i];
            a[i] = a[j];
            a[j] = tmp;
            i++;
            j--;
        }
        size_t left = j + 1;
        size_t right = n - left;
        if (left < right) {
            quicksort_u64(a, left);
            a += left;
            n = right;
        } else {
            quicksort_u64(a + left, right);
            n = left;
        }
    }
    insertion_sort(a, n);
}

int main(int argc, char **argv) {
    (void)argv;
    size_t n = 100000ULL + (size_t)(argc - 1);
    uint64_t *xs = (uint64_t *)malloc(n * sizeof(uint64_t));
    if (!xs) return 1;
    uint64_t state = 123456789ULL;
    for (size_t i = 0; i < n; i++) {
        state = (state * 1103515245ULL + 12345ULL) & 2147483647ULL;
        xs[i] = state;
    }
    quicksort_u64(xs, n);
    printf("sort=%zu:%llu:%llu\n", n, (unsigned long long)xs[0], (unsigned long long)xs[n - 1]);
    free(xs);
    return 0;
}
