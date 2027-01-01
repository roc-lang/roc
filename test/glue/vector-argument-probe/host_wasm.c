#include "roc_platform_abi.h"

#include <stddef.h>
#include <stdint.h>

#define WASM_EXPORT(name) __attribute__((export_name(name))) __attribute__((used))

static char report[512];
static size_t report_len = 0;
static size_t failure_count = 0;
static size_t alloc_count = 0;
static size_t dealloc_count = 0;
static uintptr_t heap_cursor = 0;

static size_t cstr_len(const char *bytes) {
    size_t len = 0;
    while (bytes[len] != 0) {
        len += 1;
    }
    return len;
}

static void memory_copy(void *dst_void, const void *src_void, size_t len) {
    uint8_t *dst = (uint8_t *)dst_void;
    const uint8_t *src = (const uint8_t *)src_void;
    for (size_t i = 0; i < len; i += 1) {
        dst[i] = src[i];
    }
}

static int memory_equal(const void *lhs_void, const void *rhs_void, size_t len) {
    const uint8_t *lhs = (const uint8_t *)lhs_void;
    const uint8_t *rhs = (const uint8_t *)rhs_void;
    for (size_t i = 0; i < len; i += 1) {
        if (lhs[i] != rhs[i]) {
            return 0;
        }
    }
    return 1;
}

static uintptr_t align_forward(uintptr_t value, size_t alignment) {
    return (value + alignment - 1u) & ~(uintptr_t)(alignment - 1u);
}

static void set_report(const char *prefix, const char *message) {
    if (failure_count != 0) {
        return;
    }
    const size_t prefix_len = cstr_len(prefix);
    const size_t message_len = cstr_len(message);
    size_t written = 0;
    while (written < prefix_len && written + 1u < sizeof(report)) {
        report[written] = prefix[written];
        written += 1;
    }
    for (size_t i = 0; i < message_len && written + 1u < sizeof(report); i += 1) {
        report[written] = message[i];
        written += 1;
    }
    report[written] = 0;
    report_len = written;
}

static void record_failure(const char *message) {
    set_report("FAIL vector-argument-probe CGlue wasm32: ", message);
    failure_count += 1;
}

static void finish_pass(void) {
    const char *message = "PASS glue-runtime vector-argument-probe CGlue wasm32";
    report_len = cstr_len(message);
    memory_copy(report, message, report_len);
    report[report_len] = 0;
}

/* roc_alloc and roc_realloc must not return to Roc without an allocation,
   so an allocation failure traps with its report recorded. */
static _Noreturn void abort_allocation(void) {
    __builtin_trap();
}

void *roc_alloc(size_t length, size_t alignment) {
    const size_t page_size = 65536;
    if (heap_cursor == 0) {
        heap_cursor = (uintptr_t)(__builtin_wasm_memory_size(0) * page_size);
    }
    const uintptr_t ptr = align_forward(heap_cursor, alignment);
    const uintptr_t end = ptr + length;
    const size_t required_pages = ((size_t)end + page_size - 1u) / page_size;
    const size_t current_pages = __builtin_wasm_memory_size(0);
    if (required_pages > current_pages) {
        if (__builtin_wasm_memory_grow(0, required_pages - current_pages) == (size_t)-1) {
            record_failure("wasm memory grow failed");
            abort_allocation();
        }
    }
    heap_cursor = end;
    alloc_count += 1;
    return (void *)ptr;
}

void roc_dealloc(void *ptr, size_t alignment) {
    (void)ptr;
    (void)alignment;
    dealloc_count += 1;
}

void *roc_realloc(void *ptr, size_t new_length, size_t alignment) {
    (void)ptr;
    return roc_alloc(new_length, alignment);
}

void roc_dbg(const uint8_t *bytes, size_t len) {
    (void)bytes;
    (void)len;
}

void roc_expect_failed(const uint8_t *bytes, size_t len) {
    (void)bytes;
    (void)len;
    record_failure("roc_expect_failed");
}

void roc_crashed(const uint8_t *bytes, size_t len) {
    (void)bytes;
    (void)len;
    record_failure("roc_crashed");
}

RocU8x16 roc_probe_roundtrip_u8x16(RocU8x16 arg0) { return arg0; }
RocI8x16 roc_probe_roundtrip_i8x16(RocI8x16 arg0) { return arg0; }
RocU16x8 roc_probe_roundtrip_u16x8(RocU16x8 arg0) { return arg0; }
RocI16x8 roc_probe_roundtrip_i16x8(RocI16x8 arg0) { return arg0; }
RocU32x4 roc_probe_roundtrip_u32x4(RocU32x4 arg0) { return arg0; }
RocI32x4 roc_probe_roundtrip_i32x4(RocI32x4 arg0) { return arg0; }
RocU64x2 roc_probe_roundtrip_u64x2(RocU64x2 arg0) { return arg0; }
RocI64x2 roc_probe_roundtrip_i64x2(RocI64x2 arg0) { return arg0; }

RocU8x16 roc_probe_exhaust_registers(
    int64_t arg0, int64_t arg1, int64_t arg2, int64_t arg3, int64_t arg4, int64_t arg5,
    double arg6, double arg7, double arg8, double arg9, double arg10, double arg11, double arg12, double arg13,
    RocU8x16 arg14) {
    (void)arg0; (void)arg1; (void)arg2; (void)arg3; (void)arg4; (void)arg5;
    (void)arg6; (void)arg7; (void)arg8; (void)arg9; (void)arg10; (void)arg11; (void)arg12; (void)arg13;
    return arg14;
}

static void check_provided_abi(void) {
    const uint8_t expected[16] = {
        0x10, 0x21, 0x32, 0x43, 0x54, 0x65, 0x76, 0x87,
        0x98, 0xa9, 0xba, 0xcb, 0xdc, 0xed, 0xfe, 0x0f,
    };

#define CHECK_PROVIDED_VECTOR(TYPE, FN, LABEL) do { \
    TYPE input; \
    memory_copy(&input, expected, sizeof(input)); \
    TYPE output = FN(input); \
    if (!memory_equal(&output, expected, sizeof(output))) record_failure("provided " LABEL " mismatch"); \
} while (0)

    CHECK_PROVIDED_VECTOR(RocU8x16, roc_provide_u8x16, "U8x16");
    CHECK_PROVIDED_VECTOR(RocI8x16, roc_provide_i8x16, "I8x16");
    CHECK_PROVIDED_VECTOR(RocU16x8, roc_provide_u16x8, "U16x8");
    CHECK_PROVIDED_VECTOR(RocI16x8, roc_provide_i16x8, "I16x8");
    CHECK_PROVIDED_VECTOR(RocU32x4, roc_provide_u32x4, "U32x4");
    CHECK_PROVIDED_VECTOR(RocI32x4, roc_provide_i32x4, "I32x4");
    CHECK_PROVIDED_VECTOR(RocU64x2, roc_provide_u64x2, "U64x2");
    CHECK_PROVIDED_VECTOR(RocI64x2, roc_provide_i64x2, "I64x2");

#undef CHECK_PROVIDED_VECTOR

    RocU8x16 bytes;
    memory_copy(&bytes, expected, sizeof(bytes));
    RocU8x16 exhausted = roc_provide_exhaust_registers(
        1, 2, 3, 4, 5, 6,
        0.5, 1.5, 2.5, 3.5, 4.5, 5.5, 6.5, 7.5,
        bytes);
    if (!memory_equal(&exhausted, &bytes, sizeof(bytes))) record_failure("provided exhausted-register vector mismatch");
}

WASM_EXPORT("wasm_main")
const uint8_t *wasm_main(void) {
    failure_count = 0;
    report_len = 0;
    report[0] = 0;
    roc_main();
    check_provided_abi();
    if (failure_count == 0) {
        finish_pass();
    } else if (report_len == 0) {
        set_report("FAIL vector-argument-probe CGlue wasm32: ", "unknown failure");
    }
    return (const uint8_t *)report;
}

WASM_EXPORT("wasm_result_len")
size_t wasm_result_len(void) {
    return report_len;
}

WASM_EXPORT("wasm_alloc_count")
size_t wasm_alloc_count(void) {
    return alloc_count;
}

WASM_EXPORT("wasm_dealloc_count")
size_t wasm_dealloc_count(void) {
    return dealloc_count;
}
