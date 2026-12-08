#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

typedef __int128 i128;
typedef unsigned __int128 u128;

#define DEC_SCALE 1000000000000000000ULL

static void mul_u128(u128 a, u128 b, u128 *hi_out, u128 *lo_out) {
    uint64_t a_lo = (uint64_t)a, a_hi = (uint64_t)(a >> 64);
    uint64_t b_lo = (uint64_t)b, b_hi = (uint64_t)(b >> 64);
    u128 p0 = (u128)a_lo * b_lo;
    u128 p1 = (u128)a_lo * b_hi;
    u128 p2 = (u128)a_hi * b_lo;
    u128 p3 = (u128)a_hi * b_hi;

    u128 mid = (p0 >> 64) + (uint64_t)p1 + (uint64_t)p2;
    *lo_out = (p0 & 0xffffffffffffffffULL) | (mid << 64);
    *hi_out = p3 + (p1 >> 64) + (p2 >> 64) + (mid >> 64);
}

static u128 udiv_u256_by_u64(u128 hi, u128 lo, uint64_t d) {
    uint64_t r = (uint64_t)(hi % d);
    u128 w1 = ((u128)r << 64) | (uint64_t)(lo >> 64);
    uint64_t q1 = (uint64_t)(w1 / d);
    uint64_t r1 = (uint64_t)(w1 % d);
    u128 w0 = ((u128)r1 << 64) | (uint64_t)lo;
    uint64_t q0 = (uint64_t)(w0 / d);
    return ((u128)q1 << 64) | q0;
}

static i128 dec_mul(i128 a, i128 b) {
    int neg = (a < 0) != (b < 0);
    u128 ua = a < 0 ? (u128)(-(a + 1)) + 1 : (u128)a;
    u128 ub = b < 0 ? (u128)(-(b + 1)) + 1 : (u128)b;
    u128 hi, lo;
    mul_u128(ua, ub, &hi, &lo);
    u128 mag = udiv_u256_by_u64(hi, lo, DEC_SCALE);
    return neg ? -(i128)mag : (i128)mag;
}

static i128 dec_div(i128 a, i128 b) {
    int neg = (a < 0) != (b < 0);
    u128 ua = a < 0 ? (u128)(-(a + 1)) + 1 : (u128)a;
    u128 ub = b < 0 ? (u128)(-(b + 1)) + 1 : (u128)b;
    u128 hi, lo;
    mul_u128(ua, (u128)DEC_SCALE, &hi, &lo);
    if (hi == 0) {
        u128 q = lo / ub;
        return neg ? -(i128)q : (i128)q;
    }
    u128 q = 0, rem = hi;
    for (int bit = 127; bit >= 0; bit--) {
        rem = (rem << 1) | ((lo >> bit) & 1);
        q <<= 1;
        if (rem >= ub) {
            rem -= ub;
            q |= 1;
        }
    }
    return neg ? -(i128)q : (i128)q;
}

static void print_dec(i128 v) {
    if (v < 0) {
        putchar('-');
        v = -v;
    }
    u128 uv = (u128)v;
    u128 whole = uv / DEC_SCALE;
    uint64_t frac = (uint64_t)(uv % DEC_SCALE);
    char wbuf[64];
    int wn = 0;
    do {
        wbuf[wn++] = (char)('0' + (int)(whole % 10));
        whole /= 10;
    } while (whole != 0);
    while (wn > 0) putchar(wbuf[--wn]);
    putchar('.');
    if (frac == 0) {
        putchar('0');
        return;
    }
    char fbuf[20];
    for (int i = 17; i >= 0; i--) {
        fbuf[i] = (char)('0' + (int)(frac % 10));
        frac /= 10;
    }
    int end = 18;
    while (end > 1 && fbuf[end - 1] == '0') end--;
    fwrite(fbuf, 1, (size_t)end, stdout);
}

int main(int argc, char **argv) {
    (void)argv;
    i128 balance = (i128)10000 * DEC_SCALE;
    i128 fees = 0;
    i128 tax = 0;
    const i128 rate = (i128)1000125000000000000ULL;
    const i128 fee_rate = (i128)250000000000000ULL;
    const i128 tax_rate = (i128)150000000000000000ULL;
    const i128 threshold = (i128)50000 * DEC_SCALE;
    const i128 deposit = (i128)12345000000000000000ULL;
    const i128 two = (i128)2 * DEC_SCALE;

    uint64_t iters = 400000ULL + (uint64_t)(argc - 1);
    for (uint64_t i = 0; i < iters; i++) {
        i128 grown = dec_mul(balance, rate) + deposit;
        i128 fee = dec_mul(grown, fee_rate);
        i128 net = grown - fee;
        fees += fee;
        if (net > threshold) {
            i128 excess = net - threshold;
            i128 t = dec_mul(excess, tax_rate);
            tax += t;
            balance = threshold + dec_div(excess - t, two);
        } else {
            balance = net;
        }
    }
    i128 total = balance + fees + tax;
    fputs("dec=", stdout);
    print_dec(total);
    putchar('\n');
    return 0;
}
