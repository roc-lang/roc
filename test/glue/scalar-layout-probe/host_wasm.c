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
    set_report("FAIL scalar-layout-probe CGlue wasm32: ", message);
    failure_count += 1;
}

static void finish_pass(void) {
    const char *message = "PASS glue-runtime scalar-layout-probe CGlue wasm32";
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
    if (!memory_equal(&nested_hfa_back, &nested_hfa, sizeof(nested_hfa))) record_failure("provided spilled HFA mismatch");

    ProbeIntegerPair pair_value = { .first = -0x102030405060708LL, .second = 0x8877665544332211ULL };
    ProbeIntegerPair pair_value_back = roc_provide_spill_integer_pair(1, 2, 3, 4, 5, 6, 7, pair_value);
    if (!memory_equal(&pair_value_back, &pair_value, sizeof(pair_value))) record_failure("provided spilled integer pair mismatch");

    const __int128 wide_i128 = ((__int128)0x0011223344556677ULL << 64) | (__int128)0x8899aabbccddeeffULL;
    if (roc_provide_align_i128(9, wide_i128) != wide_i128) record_failure("provided aligned i128 mismatch");
    if (roc_provide_spill_i128(1, 2, 3, 4, 5, wide_i128) != wide_i128) record_failure("provided spilled i128 mismatch");
    const uint64_t compact = roc_provide_compact_stack(1, 2, 3, 4, 5, 6, 7, 8, 0x12, 0x3456, 0x789abcde);
    if (compact != 0x12ULL + 0x3456ULL + 0x789abcdeULL) record_failure("provided compact stack mismatch");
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
        set_report("FAIL scalar-layout-probe CGlue wasm32: ", "unknown failure");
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
