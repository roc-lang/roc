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

/* RocI128 and RocU128 are 128-bit integers where the compiler has them and
 * two words otherwise (32-bit Arm). */
static RocI128 make_i128(uint64_t hi, uint64_t lo) {
#if defined(__SIZEOF_INT128__)
    return (RocI128)(((unsigned __int128)hi << 64) | lo);
#else
    RocI128 value = { .lo = lo, .hi = (int64_t)hi };
    return value;
#endif
}

static RocU128 make_u128(uint64_t hi, uint64_t lo) {
#if defined(__SIZEOF_INT128__)
    return ((RocU128)hi << 64) | lo;
#else
    RocU128 value = { .lo = lo, .hi = hi };
    return value;
#endif
}

static uintptr_t align_forward(uintptr_t value, size_t alignment) {
    return (value + alignment - 1u) & ~(uintptr_t)(alignment - 1u);
}

static void record_failure(const char *fmt, ...) {
    if (failure_count == 0) {
        va_list args;
        va_start(args, fmt);
        int prefix_len = snprintf(report, sizeof(report), "FAIL type-catalog CGlue: ");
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

EmptyOrPairOrPayloadOrRecursive roc_catalog_roundtrip(EmptyOrPairOrPayloadOrRecursive arg0) {
    return arg0;
}

void roc_catalog_single_no_payload(void) {}

CatalogPayload roc_catalog_single_payload_roundtrip(CatalogPayload arg0) {
    return arg0;
}

Stepped roc_catalog_multi_payload_roundtrip(Stepped arg0) {
    if (arg0._0 != 21 || arg0._1.length != 3) {
        record_failure("multi-payload argument mismatch");
    }
    arg0._0 += 1;
    return arg0;
}

static size_t roc_str_len(const RocStr *str) {
    if ((intptr_t)str->length < 0) {
        return ((const uint8_t *)str)[sizeof(RocStr) - 1u] ^ 0x80u;
    }
    return str->length;
}

static const uint8_t *roc_str_bytes(const RocStr *str) {
    if ((intptr_t)str->length < 0) {
        return (const uint8_t *)str;
    }
    return str->bytes;
}

static int roc_str_eq(const RocStr *str, const char *expected) {
    const size_t expected_len = strlen(expected);
    return roc_str_len(str) == expected_len && memcmp(roc_str_bytes(str), expected, expected_len) == 0;
}

static void run_contract(void) {
    __typeof__(roc_point()) point = roc_point();
    if (point.x != -17 || point.y != 42) {
        record_failure("point bytes mismatch");
    }

    __typeof__(roc_structural()) structural = roc_structural();
    if (structural.count != 19) {
        record_failure("structural count mismatch");
    }
    if (!roc_str_eq(&structural.name, "catalog")) {
        record_failure("structural name mismatch");
    }
    if (structural.nested.byte != 7 || !structural.nested.flag) {
        record_failure("structural nested bytes mismatch");
    }

    AResult result_a = roc_result_a();
    if (result_a.tag != AResultTag_Ok) {
        record_failure("A.Result tag mismatch");
    }
    RocStr result_a_payload = AResult_payload_ok(&result_a);
    if (!roc_str_eq(&result_a_payload, "alpha")) {
        record_failure("A.Result payload mismatch");
    }

    BResult result_b = roc_result_b();
    if (result_b.tag != BResultTag_Err) {
        record_failure("B.Result tag mismatch");
    }
    BResultErr result_b_payload = BResult_payload_err(&result_b);
    if (result_b_payload.code != 5) {
        record_failure("B.Result code mismatch");
    }
    if (!roc_str_eq(&result_b_payload.message, "bravo")) {
        record_failure("B.Result message mismatch");
    }

    RocDec dec = { .num = make_i128(0, 1250000000000000000ULL) };
    RocDec dec_back = roc_dec(dec);
    if (memcmp(&dec_back, &dec, sizeof(dec)) != 0) {
        record_failure("Dec identity mismatch");
    }
    const RocI128 i128_value = make_i128(UINT64_MAX, (uint64_t)-123456789LL);
    const RocI128 i128_back = roc_i128(i128_value);
    if (memcmp(&i128_back, &i128_value, sizeof(i128_value)) != 0) {
        record_failure("I128 identity mismatch");
    }
    const RocU128 u128_value = make_u128(0, 123456789u);
    const RocU128 u128_back = roc_u128(u128_value);
    if (memcmp(&u128_back, &u128_value, sizeof(u128_value)) != 0) {
        record_failure("U128 identity mismatch");
    }

    Stepped stepped = roc_multi_payload();
    if (stepped._0 != 22) {
        record_failure("multi-payload first payload mismatch");
    }
    const uint64_t *steps = (const uint64_t *)stepped._1.elements;
    if (stepped._1.length != 3 || steps[0] != 3 || steps[1] != 5 || steps[2] != 8) {
        record_failure("multi-payload second payload mismatch");
    }

    CatalogZeroSizedWrapper zero_sized = { .only = 6.5 };
    if (roc_zero_sized_wrapper(zero_sized).only != 7.5) {
        record_failure("zero-sized wrapper mismatch");
    }
}

int main(void) {
    run_contract();
    if (failure_count != 0) {
        fprintf(stderr, "%s\nalloc=%zu dealloc=%zu\n", report[0] == 0 ? "FAIL type-catalog CGlue: unknown failure" : report, alloc_count, dealloc_count);
        return 1;
    }
    fprintf(stderr, "PASS glue-runtime type-catalog CGlue native alloc=%zu dealloc=%zu\n", alloc_count, dealloc_count);
    return 0;
}
