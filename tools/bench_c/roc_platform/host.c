#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#if defined(__APPLE__)
#include <malloc/malloc.h>
#endif

typedef struct {
    uint8_t *bytes;
    size_t capacity_or_alloc_ptr;
    size_t length;
} RocStr;

extern RocStr roc_run(RocStr input);

__attribute__((visibility("hidden")))
void *roc_alloc(size_t length, size_t alignment) {
    if (length == 0) length = 1;
    if (alignment <= 16) {
        void *p = malloc(length);
        if (!p) abort();
        return p;
    }
    void *p = NULL;
    if (posix_memalign(&p, alignment, length) != 0 || !p) abort();
    return p;
}

__attribute__((visibility("hidden")))
void roc_dealloc(void *ptr, size_t alignment) {
    (void)alignment;
    free(ptr);
}

__attribute__((visibility("hidden")))
void *roc_realloc(void *ptr, size_t new_length, size_t alignment) {
    if (new_length == 0) new_length = 1;
    if (alignment <= 16) {
        void *p = realloc(ptr, new_length);
        if (!p) abort();
        return p;
    }
    void *p = NULL;
    if (posix_memalign(&p, alignment, new_length) != 0 || !p) abort();
    if (ptr) {
#if defined(__APPLE__)
        size_t old_sz = malloc_size(ptr);
        size_t copy_sz = old_sz < new_length ? old_sz : new_length;
        memcpy(p, ptr, copy_sz);
#endif
        free(ptr);
    }
    return p;
}

__attribute__((visibility("hidden")))
void roc_dbg(const uint8_t *bytes, size_t len) {
    fwrite(bytes, 1, len, stderr);
    fputc('\n', stderr);
}

__attribute__((visibility("hidden")))
void roc_expect_failed(const uint8_t *bytes, size_t len) {
    fwrite(bytes, 1, len, stderr);
    fputc('\n', stderr);
    abort();
}

__attribute__((visibility("hidden")))
void roc_crashed(const uint8_t *bytes, size_t len) {
    fputs("ROC CRASHED: ", stderr);
    fwrite(bytes, 1, len, stderr);
    fputc('\n', stderr);
    abort();
}

int main(int argc, char **argv) {
    (void)argv;
    RocStr input;
    memset(&input, 0, sizeof(input));
    /* Small string of length (argc - 1), capped to small-string capacity (23). */
    size_t extra = argc > 1 ? (size_t)(argc - 1) : 0;
    if (extra > 23) extra = 23;
    uint8_t *in_raw = (uint8_t *)&input;
    for (size_t i = 0; i < extra; i++) in_raw[i] = 'a';
    in_raw[sizeof(RocStr) - 1] = (uint8_t)(0x80u | extra);

    RocStr out = roc_run(input);
    const uint8_t *out_raw = (const uint8_t *)&out;
    uint8_t flag = out_raw[sizeof(RocStr) - 1];
    if ((flag & 0x80u) != 0) {
        size_t len = (size_t)(flag & 0x7fu);
        fwrite(out_raw, 1, len, stdout);
    } else if (out.bytes && out.length > 0) {
        fwrite(out.bytes, 1, out.length, stdout);
    }
    fputc('\n', stdout);
    return 0;
}
