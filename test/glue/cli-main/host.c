#include "roc_platform_abi.h"

#include <stdarg.h>
#include <stddef.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

enum {
    MAX_ALLOCATIONS = 512,
    CANARY_SIZE = 16,
    CANARY_BYTE = 0xA5,
    POISON_BYTE = 0xCC,
};

typedef struct {
    uint8_t *raw;
    uint8_t *user;
    size_t length;
    size_t total;
    size_t alignment;
    int live;
} Allocation;

static Allocation allocations[MAX_ALLOCATIONS];
static size_t alloc_count = 0;
static size_t dealloc_count = 0;
static size_t live_alloc_count = 0;
static size_t allocator_error_count = 0;
static size_t failure_count = 0;
static size_t log_count = 0;
static size_t checksum_count = 0;
static char report[1024];

static void record_failure(const char *fmt, ...) {
    if (failure_count == 0) {
        va_list args;
        va_start(args, fmt);
        int prefix_len = snprintf(report, sizeof(report), "FAIL cli-main: ");
        if (prefix_len > 0 && (size_t)prefix_len < sizeof(report)) {
            vsnprintf(report + prefix_len, sizeof(report) - (size_t)prefix_len, fmt, args);
        }
        va_end(args);
    }
    failure_count += 1;
}

static void record_allocator_failure(const char *fmt, ...) {
    allocator_error_count += 1;
    if (failure_count == 0) {
        va_list args;
        va_start(args, fmt);
        int prefix_len = snprintf(report, sizeof(report), "FAIL cli-main: allocator: ");
        if (prefix_len > 0 && (size_t)prefix_len < sizeof(report)) {
            vsnprintf(report + prefix_len, sizeof(report) - (size_t)prefix_len, fmt, args);
        }
        va_end(args);
    }
    failure_count += 1;
}

static int is_power_of_two(size_t value) {
    return value != 0 && (value & (value - 1)) == 0;
}

static uintptr_t align_forward(uintptr_t value, size_t alignment) {
    return (value + alignment - 1u) & ~(uintptr_t)(alignment - 1u);
}

static Allocation *find_allocation(void *ptr) {
    for (size_t i = 0; i < MAX_ALLOCATIONS; i += 1) {
        if (allocations[i].live && allocations[i].user == (uint8_t *)ptr) {
            return &allocations[i];
        }
    }
    return NULL;
}

static int check_canaries(const Allocation *allocation) {
    for (size_t i = 0; i < CANARY_SIZE; i += 1) {
        if (allocation->user[-(ptrdiff_t)CANARY_SIZE + (ptrdiff_t)i] != CANARY_BYTE) {
            record_allocator_failure("prefix canary changed");
            return 1;
        }
        if (allocation->user[allocation->length + i] != CANARY_BYTE) {
            record_allocator_failure("suffix canary changed");
            return 1;
        }
    }
    return 0;
}

/* roc_alloc and roc_realloc must not return to Roc without an allocation,
   so an allocation failure ends the program with its report. */
static _Noreturn void abort_allocation(void) {
    fprintf(stderr, "%s\n", report[0] == '\0' ? "allocation failed" : report);
    exit(1);
}

static void *contract_alloc(size_t length, size_t alignment) {
    if (!is_power_of_two(alignment)) {
        record_allocator_failure("invalid alignment %zu", alignment);
        abort_allocation();
    }
    if (length > SIZE_MAX - CANARY_SIZE - CANARY_SIZE - alignment) {
        record_allocator_failure("allocation size overflow length=%zu alignment=%zu", length, alignment);
        abort_allocation();
    }

    const size_t total = CANARY_SIZE + alignment - 1u + length + CANARY_SIZE;
    uint8_t *raw = malloc(total == 0 ? 1 : total);
    if (raw == NULL) {
        record_allocator_failure("malloc failed length=%zu alignment=%zu", length, alignment);
        abort_allocation();
    }

    uint8_t *user = (uint8_t *)align_forward((uintptr_t)(raw + CANARY_SIZE), alignment);
    if (((uintptr_t)user % alignment) != 0) {
        free(raw);
        record_allocator_failure("returned pointer is not aligned to %zu", alignment);
        abort_allocation();
    }

    Allocation *slot = NULL;
    for (size_t i = 0; i < MAX_ALLOCATIONS; i += 1) {
        if (!allocations[i].live) {
            slot = &allocations[i];
            break;
        }
    }
    if (slot == NULL) {
        free(raw);
        record_allocator_failure("allocation table exhausted");
        abort_allocation();
    }

    memset(user - CANARY_SIZE, CANARY_BYTE, CANARY_SIZE);
    memset(user, POISON_BYTE, length);
    memset(user + length, CANARY_BYTE, CANARY_SIZE);

    *slot = (Allocation){
        .raw = raw,
        .user = user,
        .length = length,
        .total = total,
        .alignment = alignment,
        .live = 1,
    };
    alloc_count += 1;
    live_alloc_count += 1;
    return user;
}

static void contract_dealloc(void *ptr, size_t alignment) {
    if (ptr == NULL) {
        return;
    }
    Allocation *allocation = find_allocation(ptr);
    if (allocation == NULL) {
        record_allocator_failure("unknown or double free for %p", ptr);
        return;
    }
    if (allocation->alignment != alignment) {
        record_allocator_failure("dealloc alignment mismatch allocated=%zu freed=%zu", allocation->alignment, alignment);
    }
    (void)check_canaries(allocation);
    memset(allocation->user, 0xDD, allocation->length);
    free(allocation->raw);
    allocation->live = 0;
    dealloc_count += 1;
    live_alloc_count -= 1;
}

static void *contract_realloc(void *ptr, size_t new_length, size_t alignment) {
    if (ptr == NULL) {
        return contract_alloc(new_length, alignment);
    }
    Allocation *old = find_allocation(ptr);
    if (old == NULL) {
        record_allocator_failure("realloc unknown pointer %p", ptr);
        abort_allocation();
    }
    if (old->alignment != alignment) {
        record_allocator_failure("realloc alignment mismatch allocated=%zu requested=%zu", old->alignment, alignment);
        abort_allocation();
    }
    if (check_canaries(old) != 0) {
        abort_allocation();
    }

    const size_t old_length = old->length;
    const size_t copy_length = old_length < new_length ? old_length : new_length;
    void *new_ptr = contract_alloc(new_length, alignment);
    memcpy(new_ptr, ptr, copy_length);
    if (memcmp(new_ptr, ptr, copy_length) != 0) {
        record_allocator_failure("realloc did not preserve old bytes");
    }
    contract_dealloc(ptr, alignment);
    return new_ptr;
}

void *roc_alloc(size_t length, size_t alignment) {
    return contract_alloc(length, alignment);
}

void roc_dealloc(void *ptr, size_t alignment) {
    contract_dealloc(ptr, alignment);
}

void *roc_realloc(void *ptr, size_t new_length, size_t alignment) {
    return contract_realloc(ptr, new_length, alignment);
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

static RocStr roc_str_small(const char *bytes) {
    const size_t len = strlen(bytes);
    RocStr result;
    memset(&result, 0, sizeof(result));
    if (len >= sizeof(RocStr)) {
        record_failure("test string is too large for small RocStr");
        return result;
    }
    memcpy(&result, bytes, len);
    ((uint8_t *)&result)[sizeof(RocStr) - 1u] = (uint8_t)(len | 0x80u);
    return result;
}

/* A string of any length: small when it fits in a RocStr (23 bytes on 64-bit
 * targets, 11 on 32-bit ones), otherwise one refcounted allocation. */
static RocStr roc_str_from(const char *bytes) {
    const size_t len = strlen(bytes);
    if (len < sizeof(RocStr)) {
        return roc_str_small(bytes);
    }
    uint8_t *base = roc_alloc(sizeof(size_t) + len, ROC_ALIGNOF(size_t));
    uint8_t *data = base + sizeof(size_t);
    ((intptr_t *)data)[-1] = 1;
    memcpy(data, bytes, len);
    return (RocStr){
        .bytes = data,
        .capacity_or_alloc_ptr = len << 1,
        .length = len,
    };
}

static int roc_str_is_small(RocStr str) {
    return (intptr_t)str.length < 0;
}

static size_t roc_str_len(const RocStr *str) {
    if (roc_str_is_small(*str)) {
        return ((const uint8_t *)str)[sizeof(RocStr) - 1u] ^ 0x80u;
    }
    return str->length;
}

static const uint8_t *roc_str_bytes(const RocStr *str) {
    if (roc_str_is_small(*str)) {
        return (const uint8_t *)str;
    }
    return str->bytes;
}

static uint8_t *roc_str_allocation_ptr(RocStr str) {
    if (roc_str_is_small(str)) {
        return NULL;
    }
    if ((str.capacity_or_alloc_ptr & 1u) != 0) {
        return (uint8_t *)(str.capacity_or_alloc_ptr & ~(uintptr_t)1u);
    }
    return str.bytes;
}

static void roc_str_decref(RocStr str) {
    uint8_t *alloc_ptr = roc_str_allocation_ptr(str);
    if (alloc_ptr == NULL) {
        return;
    }
    intptr_t *rc = (intptr_t *)(alloc_ptr - sizeof(intptr_t));
    if (*rc == 0) {
        return;
    }
    *rc -= 1;
    if (*rc == 0) {
        roc_dealloc(alloc_ptr - sizeof(size_t), ROC_ALIGNOF(size_t));
    }
}

static uint8_t *roc_list_allocation_ptr(RocList list) {
    if (list.elements == NULL) {
        return NULL;
    }
    if ((list.capacity_or_alloc_ptr & 1u) != 0) {
        return (uint8_t *)(list.capacity_or_alloc_ptr & ~(uintptr_t)1u);
    }
    return (uint8_t *)list.elements;
}

/* Release one owned reference to a List(Str). The element strings are released
 * only when this reference is the last one, which is what compiled Roc code
 * does when it drops a list it owns. Releasing them unconditionally frees them
 * twice whenever Roc still holds the list. */
static void roc_list_of_str_decref(RocList list) {
    uint8_t *alloc_ptr = roc_list_allocation_ptr(list);
    if (alloc_ptr == NULL) {
        return;
    }
    intptr_t *rc = (intptr_t *)(alloc_ptr - sizeof(intptr_t));
    if (*rc == 0) {
        return;
    }
    if (*rc == 1) {
        /* A seamless slice keeps the whole-allocation element count one word
         * below the refcount, so teardown covers elements outside the visible
         * window too; every other list carries its own length. */
        const size_t count = ((list.capacity_or_alloc_ptr & 1u) != 0)
            ? ((const size_t *)alloc_ptr)[-2]
            : list.length;
        const RocStr *items = (const RocStr *)alloc_ptr;
        for (size_t index = 0; index < count; index++) {
            roc_str_decref(items[index]);
        }
    }
    *rc -= 1;
    if (*rc == 0) {
        roc_dealloc(alloc_ptr - 2 * sizeof(size_t), ROC_ALIGNOF(size_t));
    }
}

static RocList make_args(void) {
    const size_t length = 2;
    const size_t header_bytes = 2 * sizeof(size_t);
    const size_t total = header_bytes + length * sizeof(RocStr);
    uint8_t *base = roc_alloc(total, ROC_ALIGNOF(size_t));
    RocStr *items = (RocStr *)(base + header_bytes);
    ((size_t *)items)[-2] = length;
    ((intptr_t *)items)[-1] = 1;
    items[0] = roc_str_small("alpha");
    items[1] = roc_str_small("beta");
    return (RocList){
        .elements = items,
        .length = length,
        .capacity_or_alloc_ptr = length << 1,
    };
}

RocStr roc_cli_read(void) {
    return roc_str_from("contract-input");
}

void roc_cli_log(RocStr arg0) {
    const char *expected = "roc saw contract-input argc=2 first=alpha";
    const size_t expected_len = strlen(expected);
    const size_t actual_len = roc_str_len(&arg0);
    const uint8_t *actual = roc_str_bytes(&arg0);
    if (actual_len != expected_len || memcmp(actual, expected, expected_len) != 0) {
        record_failure("unexpected log payload");
    }
    log_count += 1;
    roc_str_decref(arg0);
}

uint64_t roc_cli_checksum(RocList arg0) {
    uint64_t sum = 0;
    const RocStr *items = (const RocStr *)arg0.elements;
    for (size_t index = 0; index < arg0.length; index++) {
        RocStr item = items[index];
        const uint8_t *bytes = roc_str_bytes(&item);
        const size_t len = roc_str_len(&item);
        for (size_t offset = 0; offset < len; offset++) {
            sum += (uint64_t)bytes[offset];
        }
    }
    checksum_count += 1;
    roc_list_of_str_decref(arg0);
    return sum;
}

CliHostManyResult roc_cli_many(
    uint8_t arg0,
    uint16_t arg1,
    uint32_t arg2,
    uint64_t arg3,
    RocU128 arg4,
    int8_t arg5,
    int16_t arg6,
    int32_t arg7,
    int64_t arg8,
    RocI128 arg9,
    float arg10,
    double arg11,
    RocDec arg12,
    bool arg13,
    RocStr arg14
) {
    (void)arg0;
    (void)arg1;
    (void)arg2;
    (void)arg3;
    (void)arg4;
    (void)arg5;
    (void)arg6;
    (void)arg7;
    (void)arg8;
    (void)arg9;
    (void)arg10;
    (void)arg11;
    (void)arg12;
    (void)arg13;
    roc_str_decref(arg14);
    record_failure("roc_cli_many was called");
    CliHostManyResult result = {0};
    return result;
}

CliHostNamedRecord roc_cli_shape(CircleOrEmptyOrRect arg0, CliHostShapeArg1 arg1) {
    (void)arg0;
    (void)arg1;
    record_failure("roc_cli_shape was called");
    CliHostNamedRecord result = {0};
    return result;
}

CliHostWide roc_cli_wide(RocDec arg0, RocI128 arg1, RocU128 arg2) {
    (void)arg0;
    (void)arg1;
    (void)arg2;
    record_failure("roc_cli_wide was called");
    CliHostWide result = {0};
    return result;
}

int main(void) {
    RocList args = make_args();
    MainForHostResult result = roc_main(args);

    const uint8_t tag = result.tag;
    if (tag != MainForHostResultTag_Ok) {
        record_failure("roc_main returned Err tag=%u", (unsigned)tag);
    }
    if (log_count != 1) {
        record_failure("expected one log call, saw %zu", log_count);
    }
    if (checksum_count != 3) {
        record_failure("expected three checksum calls, saw %zu", checksum_count);
    }
    if (allocator_error_count != 0) {
        record_failure("allocator recorded %zu errors", allocator_error_count);
    }
    if (live_alloc_count != 0) {
        record_failure("live allocations after scenario: %zu", live_alloc_count);
    }

    if (failure_count != 0) {
        fprintf(stderr, "%s\n", report[0] == '\0' ? "FAIL cli-main: unknown failure" : report);
        fprintf(stderr, "alloc_count=%zu dealloc_count=%zu live=%zu allocator_errors=%zu\n", alloc_count, dealloc_count, live_alloc_count, allocator_error_count);
        return 1;
    }

    fprintf(stderr, "PASS glue-runtime cli-main CGlue native alloc=%zu dealloc=%zu\n", alloc_count, dealloc_count);
    return 0;
}
