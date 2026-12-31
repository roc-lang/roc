/* Host.get_greeting!, the fx platform's one hosted function whose argument is
 * a struct holding a struct that starts at an odd core register (r1, after
 * the result pointer): `Host := { name : Str }`, passed by value.
 *
 * Zig 0.17 passes such an argument off the C ABI on arm32: it starts the
 * struct at an even core register, as if it were 8-byte aligned, where
 * AAPCS32 starts it at the next free register (Zig issue 37018). C compilers
 * follow the ABI, so this file receives the argument and hands the flat `Str`
 * inside it to the Zig host, whose plain three-word struct parameter Zig
 * places correctly on every target. Once the pinned Zig passes nested structs
 * per AAPCS32, this function can move back into host.zig. */

#include <stddef.h>

typedef struct {
    void *bytes;
    size_t length;
    size_t capacity_or_alloc_ptr;
} RocStr;

typedef struct {
    RocStr name;
} HostRecord;

__attribute__((visibility("hidden"))) RocStr roc_fx_host_greeting(RocStr name);

__attribute__((visibility("hidden"))) RocStr roc_host_get_greeting(HostRecord host) {
    return roc_fx_host_greeting(host.name);
}
