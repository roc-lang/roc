#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

/* Hand-tuned C: i-k-j loop order with restrict pointers so clang vectorizes
   contiguous FMA across j with zero cross-lane float reassociation. */
__attribute__((noinline))
static double matmul_sum_ikj(const double * restrict a, const double * restrict b, double * restrict c, size_t n) {
    for (size_t i = 0; i < n * n; i++) c[i] = 0.0;
    for (size_t i = 0; i < n; i++) {
        double * restrict ci = c + i * n;
        const double * restrict ai = a + i * n;
        for (size_t k = 0; k < n; k++) {
            double aik = ai[k];
            const double * restrict bk = b + k * n;
            for (size_t j = 0; j < n; j++) {
                ci[j] += aik * bk[j];
            }
        }
    }
    double checksum = 0.0;
    for (size_t i = 0; i < n * n; i++) checksum += c[i];
    return checksum;
}

int main(int argc, char **argv) {
    (void)argv;
    size_t n = 128 + (size_t)(argc - 1);
    size_t nn = n * n;
    double *a = (double *)malloc(nn * sizeof(double));
    double *b = (double *)malloc(nn * sizeof(double));
    double *c = (double *)malloc(nn * sizeof(double));
    if (!a || !b || !c) return 1;

    for (size_t idx = 0; idx < nn; idx++) {
        a[idx] = (double)((idx * 3 + 1) % 97) * 0.01;
        b[idx] = (double)((idx * 5 + 7) % 89) * 0.01;
    }

    double checksum = 0.0;
    for (int rep = 0; rep < 4; rep++) {
        __asm__ volatile("" : "+r"(a), "+r"(b) : : "memory");
        checksum += matmul_sum_ikj(a, b, c, n);
    }
    printf("matmul=%.15g\n", checksum);
    free(a); free(b); free(c);
    return 0;
}
