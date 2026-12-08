#include <stdint.h>
#include <stdio.h>

__attribute__((noinline))
static int64_t run_vm(const int64_t * restrict code, int64_t n_arg) {
    int64_t stack[64] = {0};
    int64_t locals[8] = {0};
    locals[0] = n_arg;
    size_t sp = 0;
    size_t pc = 0;

    static const void *dispatch[] = {
        &&op_0, &&op_1, &&op_2, &&op_3, &&op_4, &&op_5, &&op_6,
        &&op_7, &&op_8, &&op_9, &&op_10, &&op_11, &&op_12, &&op_13
    };

#define DISPATCH() do { int64_t _op = code[pc++]; if ((uint64_t)_op > 13) goto op_0; goto *dispatch[_op]; } while (0)

    DISPATCH();
op_0:
    return sp > 0 ? stack[sp - 1] : 0;
op_1:
    stack[sp++] = code[pc++];
    DISPATCH();
op_2:
    stack[sp++] = locals[(size_t)code[pc++]];
    DISPATCH();
op_3:
    locals[(size_t)code[pc++]] = stack[--sp];
    DISPATCH();
op_4: {
    int64_t b = stack[sp - 1], a = stack[sp - 2];
    sp--;
    stack[sp - 1] = a + b;
    DISPATCH();
}
op_5: {
    int64_t b = stack[sp - 1], a = stack[sp - 2];
    sp--;
    stack[sp - 1] = a - b;
    DISPATCH();
}
op_6: {
    int64_t b = stack[sp - 1], a = stack[sp - 2];
    sp--;
    stack[sp - 1] = a * b;
    DISPATCH();
}
op_7: {
    int64_t b = stack[sp - 1], a = stack[sp - 2];
    sp--;
    stack[sp - 1] = a % b;
    DISPATCH();
}
op_8: {
    int64_t b = stack[sp - 1], a = stack[sp - 2];
    sp--;
    stack[sp - 1] = (a < b) ? 1 : 0;
    DISPATCH();
}
op_9: {
    int64_t b = stack[sp - 1], a = stack[sp - 2];
    sp--;
    stack[sp - 1] = (a == b) ? 1 : 0;
    DISPATCH();
}
op_10:
    pc = (size_t)code[pc];
    DISPATCH();
op_11: {
    size_t target = (size_t)code[pc++];
    if (stack[--sp] == 0) pc = target;
    DISPATCH();
}
op_12:
    stack[sp] = stack[sp - 1];
    sp++;
    DISPATCH();
op_13:
    sp--;
    DISPATCH();
}

int main(int argc, char **argv) {
    (void)argv;
    static const int64_t prog[] = {
        1, 1, 3, 1,
        1, 0, 3, 2,
        2, 0, 2, 1, 8,
        11, 17,
        10, 44,
        2, 1, 12, 6,
        2, 1, 1, 3, 6, 4,
        1, 997, 7,
        2, 2, 4, 3, 2,
        2, 1, 1, 1, 4, 3, 1,
        10, 8,
        2, 2, 0,
    };
    int64_t n_iters = 2000000LL + (int64_t)(argc - 1);
    int64_t res = run_vm(prog, n_iters);
    printf("vm=%lld\n", (long long)res);
    return 0;
}
