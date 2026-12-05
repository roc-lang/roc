#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

__attribute__((noinline))
static double matmul_sum(const double *a, const double *bt, size_t n) {
    double checksum = 0.0;
    for (size_t i = 0; i < n; i++) {
        size_t row_a = i * n;
        for (size_t j = 0; j < n; j++) {
            size_t row_b = j * n;
            double acc = 0.0;
            for (size_t k = 0; k < n; k++) {
                acc += a[row_a + k] * bt[row_b + k];
            }
            checksum += acc;
        }
    }
    return checksum;
}

int main(int argc, char **argv) {
    (void)argv;
    size_t n = 256 + (size_t)(argc - 1);
    size_t nn = n * n;
    double *a = (double *)malloc(nn * sizeof(double));
    double *b = (double *)malloc(nn * sizeof(double));
    double *bt = (double *)malloc(nn * sizeof(double));
    if (!a || !b || !bt) return 1;

    for (size_t idx = 0; idx < nn; idx++) {
        a[idx] = (double)((idx * 3 + 1) % 97) * 0.01;
        b[idx] = (double)((idx * 5 + 7) % 89) * 0.01;
    }
    for (size_t r = 0; r < n; r++) {
        for (size_t c = 0; c < n; c++) {
            bt[c * n + r] = b[r * n + c];
        }
    }

    double checksum = 0.0;
    for (int rep = 0; rep < 8; rep++) {
        __asm__ volatile("" : "+r"(a), "+r"(bt) : : "memory");
        checksum += matmul_sum(a, bt, n);
    }
    printf("matmul=%.15g\n", checksum);
    free(a); free(b); free(bt);
    return 0;
}
