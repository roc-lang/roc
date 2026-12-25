#include "roc_platform_abi.h"

#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static size_t alloc_count = 0;
static size_t dealloc_count = 0;
static size_t failure_count = 0;
static char report[512];

static uintptr_t align_forward(uintptr_t value, size_t alignment) {
    return (value + alignment - 1u) & ~(uintptr_t)(alignment - 1u);
}

static void record_failure(const char *fmt, ...) {
    if (failure_count == 0) {
        va_list args;
        va_start(args, fmt);
        int prefix_len = snprintf(report, sizeof(report), "FAIL scalar-layout-probe CGlue: ");
        if (prefix_len > 0 && (size_t)prefix_len < sizeof(report)) {
            vsnprintf(report + prefix_len, sizeof(report) - (size_t)prefix_len, fmt, args);
        }
        va_end(args);
    }
    failure_count += 1;
}

/* roc_alloc and roc_realloc must not return to Roc without an allocation,
   so an allocation failure ends the program with its report. */
static _Noreturn void abort_allocation(void) {
    fprintf(stderr, "%s\n", report[0] == '\0' ? "allocation failed" : report);
    exit(1);
}

void *roc_alloc(size_t length, size_t alignment) {
    const size_t total = length + alignment - 1u + sizeof(void *);
    uint8_t *raw = (uint8_t *)malloc(total == 0 ? 1 : total);
    if (raw == NULL) {
        record_failure("malloc failed");
        abort_allocation();
    }
    uintptr_t aligned = align_forward((uintptr_t)(raw + sizeof(void *)), alignment);
    ((void **)aligned)[-1] = raw;
    alloc_count += 1;
    return (void *)aligned;
}

void roc_dealloc(void *ptr, size_t alignment) {
    (void)alignment;
    if (ptr == NULL) {
        return;
    }
    free(((void **)ptr)[-1]);
    dealloc_count += 1;
}

void *roc_realloc(void *ptr, size_t new_length, size_t alignment) {
    void *new_ptr = roc_alloc(new_length, alignment);
    if (ptr != NULL) {
        roc_dealloc(ptr, alignment);
    }
    return new_ptr;
}

void roc_dbg(const uint8_t *bytes, size_t len) {
    fwrite(bytes, 1, len, stderr);
    fputc('\n', stderr);
}

void roc_expect_failed(const uint8_t *bytes, size_t len) {
    fwrite(bytes, 1, len, stderr);
    fputc('\n', stderr);
    record_failure("roc_expect_failed");
}

void roc_crashed(const uint8_t *bytes, size_t len) {
    fwrite(bytes, 1, len, stderr);
    fputc('\n', stderr);
    record_failure("roc_crashed");
    exit(1);
}

ProbeLayoutProbe roc_probe_roundtrip(ProbeLayoutProbe arg0) {
    return arg0;
}

ProbeZeroSizedWrapper roc_probe_roundtrip_zero_sized_wrapper(ProbeZeroSizedWrapper arg0) {
    arg0.only += 1.0;
    return arg0;
}

ProbeNestedFloatHfa roc_probe_spill_float_hfa(
    double arg0, double arg1, double arg2, double arg3, double arg4, double arg5, double arg6,
    ProbeNestedFloatHfa arg7) {
    (void)arg0; (void)arg1; (void)arg2; (void)arg3; (void)arg4; (void)arg5; (void)arg6;
    return arg7;
}

ProbeIntegerPair roc_probe_spill_integer_pair(
    int64_t arg0, int64_t arg1, int64_t arg2, int64_t arg3, int64_t arg4, int64_t arg5, int64_t arg6,
    ProbeIntegerPair arg7) {
    (void)arg0; (void)arg1; (void)arg2; (void)arg3; (void)arg4; (void)arg5; (void)arg6;
    return arg7;
}

__int128 roc_probe_align_i128(int64_t arg0, __int128 arg1) { (void)arg0; return arg1; }
__int128 roc_probe_spill_i128(int64_t arg0, int64_t arg1, int64_t arg2, int64_t arg3, int64_t arg4, __int128 arg5) {
    (void)arg0; (void)arg1; (void)arg2; (void)arg3; (void)arg4;
    return arg5;
}
uint64_t roc_probe_compact_stack(
    int64_t arg0, int64_t arg1, int64_t arg2, int64_t arg3,
    int64_t arg4, int64_t arg5, int64_t arg6, int64_t arg7,
    uint8_t tiny, uint16_t short_value, uint32_t word) {
    (void)arg0; (void)arg1; (void)arg2; (void)arg3;
    (void)arg4; (void)arg5; (void)arg6; (void)arg7;
    return (uint64_t)tiny + (uint64_t)short_value + (uint64_t)word;
}

static void check_provided_abi(void) {
    ProbeZeroSizedWrapper zero_sized = { .only = 6.5 };
    if (roc_provide_zero_sized_wrapper(zero_sized).only != 7.5) record_failure("provided zero-sized wrapper mismatch");

    ProbeNestedFloatHfa nested_hfa = { .wrapped = 12.5, .raw = -7.25 };
    ProbeNestedFloatHfa nested_hfa_back = roc_provide_spill_float_hfa(
        0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, nested_hfa);
    if (memcmp(&nested_hfa_back, &nested_hfa, sizeof(nested_hfa)) != 0) record_failure("provided spilled HFA mismatch");

    ProbeIntegerPair pair_value = { .first = -0x102030405060708LL, .second = 0x8877665544332211ULL };
    ProbeIntegerPair pair_value_back = roc_provide_spill_integer_pair(1, 2, 3, 4, 5, 6, 7, pair_value);
    if (memcmp(&pair_value_back, &pair_value, sizeof(pair_value)) != 0) record_failure("provided spilled integer pair mismatch");

    const __int128 wide_i128 = ((__int128)0x0011223344556677ULL << 64) | (__int128)0x8899aabbccddeeffULL;
    if (roc_provide_align_i128(9, wide_i128) != wide_i128) record_failure("provided aligned i128 mismatch");
    if (roc_provide_spill_i128(1, 2, 3, 4, 5, wide_i128) != wide_i128) record_failure("provided spilled i128 mismatch");
    const uint64_t compact = roc_provide_compact_stack(1, 2, 3, 4, 5, 6, 7, 8, 0x12, 0x3456, 0x789abcde);
    if (compact != 0x12ULL + 0x3456ULL + 0x789abcdeULL) record_failure("provided compact stack mismatch");
}

int main(void) {
    roc_main();
    check_provided_abi();
    if (failure_count != 0) {
        fprintf(stderr, "%s\n", report[0] == 0 ? "FAIL scalar-layout-probe CGlue: unknown failure" : report);
        return 1;
    }
    fprintf(stderr, "PASS glue-runtime scalar-layout-probe CGlue native alloc=%zu dealloc=%zu\n", alloc_count, dealloc_count);
    return 0;
}
