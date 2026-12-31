/* Fixed assembly trampoline for calling a hosted function with the platform C ABI without
 * generating code at runtime (see host_trampoline.zig for the full rationale).
 *
 * It is shipped as an assembly source so the real assembler emits it ahead of time: inline
 * assembly cannot encode SSE memory operands, and Zig drops a non-root module's file-scope
 * global assembly from the object. The control block arrives in the C-ABI first integer
 * argument register (x0 / rdi / r0). `Call`'s extern layout fixes the byte offsets: on the
 * 64-bit hosts each field takes 8 bytes (target@0 gp@8 sse@16 stack@24 stack_size@32
 * sret@40 res_gp@48 res_sse@56), and on 32-bit Arm 4 bytes (target@0 gp@4 sse@8 stack@12
 * stack_size@16 sret@20 res_gp@24 res_sse@28).
 *
 * The symbol is the C name of the Zig `extern`: underscore-prefixed on Mach-O and bare
 * elsewhere, so an archive defines exactly the one name its object format's C code reaches.
 *
 * Unwinders walk through the 64-bit trampolines by their unwind entry: DWARF call frame
 * information (`.cfi_*`) on ELF and Mach-O, and Windows unwind codes (`.seh_*`) on Windows.
 * After its prologue the frame register holds the canonical frame address's base, so the
 * stack pointer may move freely below it. The 32-bit Arm trampoline has no unwind entry. */

#if defined(__APPLE__)
#define TRAMPOLINE _rocCallTrampoline
#else
#define TRAMPOLINE rocCallTrampoline
#endif

#if defined(_WIN32)
#define CFI(...)
#define SEH(...) __VA_ARGS__
#else
#define CFI(...) __VA_ARGS__
#define SEH(...)
#endif

#if defined(__aarch64__)

.global TRAMPOLINE
TRAMPOLINE:
	CFI(.cfi_startproc)
	SEH(.seh_proc TRAMPOLINE)
	stp x29, x30, [sp, #-32]!
	CFI(.cfi_def_cfa_offset 32)
	CFI(.cfi_offset x29, -32)
	CFI(.cfi_offset x30, -24)
	SEH(.seh_save_fplr_x 32)
	stp x19, x20, [sp, #16]
	CFI(.cfi_offset x19, -16)
	CFI(.cfi_offset x20, -8)
	SEH(.seh_save_regp x19, 16)
	mov x29, sp
	CFI(.cfi_def_cfa x29, 32)
	SEH(.seh_set_fp)
	SEH(.seh_endprologue)
	mov x19, x0
	ldr x20, [x19, #32]
	cbz x20, 2f
	sub sp, sp, x20
	ldr x9, [x19, #24]
	mov x10, #0
1:
	ldr x11, [x9, x10]
	str x11, [sp, x10]
	add x10, x10, #8
	cmp x10, x20
	b.lo 1b
2:
	ldr x9, [x19, #16]
	ldp q0, q1, [x9, #0]
	ldp q2, q3, [x9, #32]
	ldp q4, q5, [x9, #64]
	ldp q6, q7, [x9, #96]
	ldr x8, [x19, #40]
	ldr x9, [x19, #8]
	ldp x0, x1, [x9, #0]
	ldp x2, x3, [x9, #16]
	ldp x4, x5, [x9, #32]
	ldp x6, x7, [x9, #48]
	ldr x9, [x19, #0]
	blr x9
	ldr x9, [x19, #48]
	stp x0, x1, [x9]
	ldr x9, [x19, #56]
	stp q0, q1, [x9, #0]
	stp q2, q3, [x9, #32]
	SEH(.seh_startepilogue)
	mov sp, x29
	SEH(.seh_set_fp)
	ldp x19, x20, [sp, #16]
	CFI(.cfi_restore x19)
	CFI(.cfi_restore x20)
	SEH(.seh_save_regp x19, 16)
	ldp x29, x30, [sp], #32
	CFI(.cfi_def_cfa sp, 0)
	CFI(.cfi_restore x29)
	CFI(.cfi_restore x30)
	SEH(.seh_save_fplr_x 32)
	SEH(.seh_endepilogue)
	ret
	CFI(.cfi_endproc)
	SEH(.seh_endproc)

#if defined(__ARM_FEATURE_BTI_DEFAULT) && defined(__ELF__)
/* Compiled for Branch Target Identification (design.md "Branch Target Identification"):
 * only direct calls reach the trampoline, so it needs no landing pad, and the object
 * claims the property so a program that links it can still enforce BTI. */
	.pushsection .note.gnu.property, "a"
	.p2align 3
	.word 4
	.word 16
	.word 5
	.asciz "GNU"
	.word 0xc0000000
	.word 4
	.word 1
	.word 0
	.popsection
#endif

#elif defined(__x86_64__)

.global TRAMPOLINE
TRAMPOLINE:
#if defined(_WIN64)
	.seh_proc TRAMPOLINE
	push %rbp
	.seh_pushreg %rbp
	push %rbx
	.seh_pushreg %rbx
	push %rsi
	.seh_pushreg %rsi
	push %rdi
	.seh_pushreg %rdi
	push %r12
	.seh_pushreg %r12
	mov %rsp, %rbp
	.seh_setframe %rbp, 0
	.seh_endprologue
	mov %rcx, %rbx
	mov 32(%rbx), %r12
	add $32, %r12
	sub %r12, %rsp
	mov 32(%rbx), %r12
	test %r12, %r12
	jz 2f
	mov 24(%rbx), %rsi
	xor %rdi, %rdi
1:
	mov (%rsi,%rdi,1), %rax
	mov %rax, 32(%rsp,%rdi,1)
	add $8, %rdi
	cmp %r12, %rdi
	jb 1b
2:
	mov 16(%rbx), %rax
	movups 0(%rax), %xmm0
	movups 16(%rax), %xmm1
	movups 32(%rax), %xmm2
	movups 48(%rax), %xmm3
	mov 8(%rbx), %rax
	mov 0(%rax), %rcx
	mov 8(%rax), %rdx
	mov 16(%rax), %r8
	mov 24(%rax), %r9
	call *0(%rbx)
	mov 48(%rbx), %rcx
	mov %rax, 0(%rcx)
	mov %rdx, 8(%rcx)
	mov 56(%rbx), %rcx
	movups %xmm0, 0(%rcx)
	movups %xmm1, 16(%rcx)
	lea 0(%rbp), %rsp
	pop %r12
	pop %rdi
	pop %rsi
	pop %rbx
	pop %rbp
	ret
	.seh_endproc
#else
	.cfi_startproc
	push %rbp
	.cfi_def_cfa_offset 16
	.cfi_offset %rbp, -16
	mov %rsp, %rbp
	.cfi_def_cfa_register %rbp
	push %rbx
	.cfi_offset %rbx, -24
	push %r12
	.cfi_offset %r12, -32
	mov %rdi, %rbx
	mov 32(%rbx), %r12
	test %r12, %r12
	jz 2f
	sub %r12, %rsp
	mov 24(%rbx), %rsi
	xor %rcx, %rcx
1:
	mov (%rsi,%rcx,1), %rax
	mov %rax, (%rsp,%rcx,1)
	add $8, %rcx
	cmp %r12, %rcx
	jb 1b
2:
	mov 16(%rbx), %rax
	movups 0(%rax), %xmm0
	movups 16(%rax), %xmm1
	movups 32(%rax), %xmm2
	movups 48(%rax), %xmm3
	movups 64(%rax), %xmm4
	movups 80(%rax), %xmm5
	movups 96(%rax), %xmm6
	movups 112(%rax), %xmm7
	mov 8(%rbx), %rax
	mov 0(%rax), %rdi
	mov 8(%rax), %rsi
	mov 16(%rax), %rdx
	mov 24(%rax), %rcx
	mov 32(%rax), %r8
	mov 40(%rax), %r9
	mov $8, %al
	call *0(%rbx)
	mov 48(%rbx), %rcx
	mov %rax, 0(%rcx)
	mov %rdx, 8(%rcx)
	mov 56(%rbx), %rcx
	movups %xmm0, 0(%rcx)
	movups %xmm1, 16(%rcx)
	lea -16(%rbp), %rsp
	pop %r12
	.cfi_restore %r12
	pop %rbx
	.cfi_restore %rbx
	pop %rbp
	.cfi_def_cfa %rsp, 8
	.cfi_restore %rbp
	ret
	.cfi_endproc
#endif

#elif defined(__arm__)

/* AAPCS32, hard float. The integer image holds one 8-byte entry per register; r0-r3 take
 * the low word of entries 0-3. The float image is s0-s15 in order (d0-d7), as the
 * classifier numbers float pieces by their first S register. An indirect result's pointer
 * is already in the integer image's first entry, so the sret field is unused here. The
 * result image receives r0 and r1 in the low words of its first two entries, and d0-d3. */

	.syntax unified
	.arm
	.global rocCallTrampoline
	.type rocCallTrampoline, %function
	.p2align 2
rocCallTrampoline:
	/* r4 and r5 are callee-saved scratch (r5 holds the stack size); r11 points at the saved
	 * r11 and lr. */
	push {r4, r5, r11, lr}
	add r11, sp, #8
	mov r4, r0
	ldr r5, [r4, #16]
	cmp r5, #0
	beq 2f
	/* The stack image's size is a multiple of 16, so sp stays 8-byte aligned. */
	sub sp, sp, r5
	ldr r1, [r4, #12]
	mov r2, #0
1:
	ldr r3, [r1, r2]
	str r3, [sp, r2]
	add r2, r2, #4
	cmp r2, r5
	blo 1b
2:
	ldr r1, [r4, #8]
	vldmia r1, {d0-d7}
	ldr r1, [r4, #4]
	ldr r0, [r1, #0]
	ldr r2, [r1, #16]
	ldr r3, [r1, #24]
	ldr r1, [r1, #8]
	ldr r12, [r4, #0]
	blx r12
	ldr r2, [r4, #24]
	str r0, [r2, #0]
	str r1, [r2, #8]
	ldr r2, [r4, #28]
	vstmia r2, {d0-d3}
	sub sp, r11, #8
	pop {r4, r5, r11, pc}
	.size rocCallTrampoline, . - rocCallTrampoline

#endif
