platform ""
    requires {
        [Model : model] for main : {
            init : {} -> model,
            update : model, I64 -> model,
            read : model -> I64,
            render : model -> Simple(model)
        }
    }
    exposes [Simple]
    packages {}
    provides { "roc_init": init_for_host, "roc_update": update_for_host, "roc_render": render_for_host, "roc_test_mixed_args": test_mixed_args_for_host, "roc_test_struct_arg": test_struct_arg_for_host, "roc_test_effectful_struct_arg": test_effectful_struct_arg_for_host!, "roc_test_simple_pure": test_simple_pure_for_host, "roc_test_simple_effectful": test_simple_effectful_for_host!, "roc_test_three_floats_pure": test_three_floats_pure_for_host, "roc_test_three_floats_effectful": test_three_floats_effectful_for_host!, "roc_test_f64_three_floats": test_f64_three_floats_for_host, "roc_test_two_u32_args": test_two_u32_args_for_host, "roc_counter_init": counter_init_for_host, "roc_counter_step": counter_step_for_host, "roc_counter_total": counter_total_for_host }
    targets: {
        inputs_dir: "targets/",
        x64mac: { inputs: ["libhost.a", app] },
        arm64mac: { inputs: ["libhost.a", app] },
        x64musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"] },
        x64v1musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"] },
        arm64musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"] },
        arm64v1musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"] },
        arm32musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a", "libzigc.a"] },
        x64glibc: { inputs: ["Scrt1.o", "crti.o", "libhost.a", app, "crtn.o", "libc.so"] },
        arm64glibc: { inputs: ["Scrt1.o", "crti.o", "libhost.a", app, "crtn.o", "libc.so"] },
        arm32linux: { inputs: ["Scrt1.o", "crti.o", "libhost.a", app, "crtn.o", "libc.so"] },
        x64win: { inputs: ["host.lib", app, "msvc_runtime.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib", "ws2_32.lib"] },
        arm64win: { inputs: ["host.lib", app, "msvc_runtime.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib", "ws2_32.lib"] },
        x64mingw: { inputs: ["crt2.obj", "host.lib", app, "libmingw32.lib", "zigc.lib", "compiler_rt.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib"] },
        arm64mingw: { inputs: ["crt2.obj", "host.lib", app, "libmingw32.lib", "zigc.lib", "compiler_rt.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib"] },
    }

import Simple
import Counter

# Explicit type annotations for host-facing functions
# Note: Use uppercase Model here - it's a type alias introduced by the for-clause [Model : model]
# that gets unified with the app's concrete type during type checking.
init_for_host : {} -> Box(Model)
init_for_host = |{}| {
    init_fn = main.init
    record = init_fn({})
    Box.box(record)
}

update_for_host : Box(Model), I64 -> Box(Model)
update_for_host = |boxed_model, value| {
    m = Box.unbox(boxed_model)
    update_fn = main.update
    Box.box(update_fn(m, value))
}

# This now returns Simple(Model) - an opaque type from an imported module
render_for_host : Box(Model) -> Simple(Model)
render_for_host = |boxed_model| {
    m = Box.unbox(boxed_model)
    render_fn = main.render
    render_fn(m)
}

# Issue 12953: the host holds a Box of platform state whose fields are
# functions, including the app's own `update` and `read`, without each of them
# being boxed. The host only stores the box and hands it back.
counter_init_for_host : I64 -> Box(Counter(Model))
counter_init_for_host = |factor| {
    label = "a label long enough to need its own heap allocation"
    scale = |event| event * factor + Str.count_utf8_bytes(label).to_i64_wrap()
    Box.box(Counter.new((main.init)({}), main.update, main.read, scale))
}

counter_step_for_host : Box(Counter(Model)), I64 -> Box(Counter(Model))
counter_step_for_host = |boxed, event| Box.box(Counter.step(Box.unbox(boxed), event))

counter_total_for_host : Box(Counter(Model)) -> I64
counter_total_for_host = |boxed| Counter.total(Box.unbox(boxed))

# Test function for issue 8991: verify mixed-alignment arguments are received correctly
# Takes Bool (1-byte alignment) and I64 (8-byte alignment) - these have different alignments
# and must be laid out correctly when passed from the host.
# Returns a tuple of both values so the host can verify they were received correctly.
test_mixed_args_for_host : Bool, I64 -> (Bool, I64)
test_mixed_args_for_host = |flag, value| (flag, value)

# Test struct similar to bug report: mixed alignments with multiple fields
# Expected memory layout sorted by alignment descending, then field name alphabetically:
# - frame_count: U64 (8 bytes, offset 0)
# - mouse_wheel: F32 (4 bytes, offset 8)
# - mouse_x: F32 (4 bytes, offset 12)
# - mouse_y: F32 (4 bytes, offset 16)
# - mouse_left: Bool (1 byte, offset 20)
# - mouse_middle: Bool (1 byte, offset 21)
# - mouse_right: Bool (1 byte, offset 22)
# Total size: 24 bytes (with padding to 8-byte alignment)
FrameInput : {
    frame_count : U64,
    mouse_x : F32,
    mouse_y : F32,
    mouse_left : Bool,
    mouse_middle : Bool,
    mouse_right : Bool,
    mouse_wheel : F32,
}

# Entry point that takes FrameInput struct and returns it
# This tests that a single struct argument with mixed alignments is handled correctly
test_struct_arg_for_host : FrameInput -> FrameInput
test_struct_arg_for_host = |input| input

# EFFECTFUL version of the same test - tests issue 8991 with effectful entry points
# The bug report indicates that effectful entry points have a layout mismatch while
# pure entry points work correctly. This effectful test should reveal the bug.
# We explicitly access each field to ensure they're read from memory correctly.
test_effectful_struct_arg_for_host! : FrameInput => FrameInput
test_effectful_struct_arg_for_host! = |input| {
    # Explicitly read and write each field to force proper access
    frame_count: input.frame_count,
    mouse_x: input.mouse_x,
    mouse_y: input.mouse_y,
    mouse_left: input.mouse_left,
    mouse_middle: input.mouse_middle,
    mouse_right: input.mouse_right,
    mouse_wheel: input.mouse_wheel,
}

# Simpler test with just 2 fields to isolate the issue
# Layout: number (U64) at offset 0, flag (Bool) at offset 8
SimpleInput : {
    flag : Bool,
    number : U64,
}

test_simple_pure_for_host : SimpleInput -> SimpleInput
test_simple_pure_for_host = |input| {
    flag: input.flag,
    number: input.number,
}

test_simple_effectful_for_host! : SimpleInput => SimpleInput
test_simple_effectful_for_host! = |input| {
    flag: input.flag,
    number: input.number,
}

# Test with 3 fields of same alignment to isolate alphabetical sorting issue
# Layout: aaa (F32) at offset 0, bbb (F32) at offset 4, ccc (F32) at offset 8
ThreeFloats : {
    aaa : F32,
    bbb : F32,
    ccc : F32,
}

test_three_floats_pure_for_host : ThreeFloats -> ThreeFloats
test_three_floats_pure_for_host = |input| {
    aaa: input.aaa,
    bbb: input.bbb,
    ccc: input.ccc,
}

test_three_floats_effectful_for_host! : ThreeFloats => ThreeFloats
test_three_floats_effectful_for_host! = |input| {
    aaa: input.aaa,
    bbb: input.bbb,
    ccc: input.ccc,
}

# An F64, then ThreeFloats: on arm32 the F64 takes d0, which is s0 and s1,
# so the record's three F32s take s2, s3 and s4. The weights make each value
# read from the wrong register change the result.
test_f64_three_floats_for_host : F64, ThreeFloats -> F64
test_f64_three_floats_for_host = |first, floats|
    first + floats.aaa.to_f64() * 10 + floats.bbb.to_f64() * 100 + floats.ccc.to_f64() * 1000

# Two 4-byte arguments: each takes its own slot in the entrypoint argument
# buffer, so the second must not be read from the first one's padding.
test_two_u32_args_for_host : U32, U32 -> (U32, U32)
test_two_u32_args_for_host = |first, second| (first, second)
