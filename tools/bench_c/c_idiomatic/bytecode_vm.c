#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

static int64_t run_vm(const int64_t *code, int64_t n_arg) {
    int64_t *stack = (int64_t *)calloc(64, sizeof(int64_t));
    int64_t *locals = (int64_t *)calloc(8, sizeof(int64_t));
    if (!stack || !locals) exit(1);
    locals[0] = n_arg;
    size_t sp = 0;
    size_t pc = 0;
    bool running = true;

    while (running) {
        int64_t op = code[pc++];
        switch (op) {
            case 0: running = false; break;
            case 1: stack[sp++] = code[pc++]; break;
            case 2: stack[sp++] = locals[(size_t)code[pc++]]; break;
            case 3: locals[(size_t)code[pc++]] = stack[--sp]; break;
            case 4: { int64_t b = stack[sp - 1], a = stack[sp - 2]; sp--; stack[sp - 1] = a + b; break; }
            case 5: { int64_t b = stack[sp - 1], a = stack[sp - 2]; sp--; stack[sp - 1] = a - b; break; }
            case 6: { int64_t b = stack[sp - 1], a = stack[sp - 2]; sp--; stack[sp - 1] = a * b; break; }
            case 7: { int64_t b = stack[sp - 1], a = stack[sp - 2]; sp--; stack[sp - 1] = a % b; break; }
            case 8: { int64_t b = stack[sp - 1], a = stack[sp - 2]; sp--; stack[sp - 1] = (a < b) ? 1 : 0; break; }
            case 9: { int64_t b = stack[sp - 1], a = stack[sp - 2]; sp--; stack[sp - 1] = (a == b) ? 1 : 0; break; }
            case 10: pc = (size_t)code[pc]; break;
            case 11: {
                size_t target = (size_t)code[pc++];
                if (stack[--sp] == 0) pc = target;
                break;
            }
            case 12: stack[sp] = stack[sp - 1]; sp++; break;
            case 13: sp--; break;
            default: running = false; break;
        }
    }
    int64_t res = sp > 0 ? stack[sp - 1] : 0;
    free(stack);
    free(locals);
    return res;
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
