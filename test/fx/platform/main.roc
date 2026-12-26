platform ""
    requires {
        main! : () => {}
    }
    exposes [Stdout, Stderr, Stdin, Builder, Host, NodeA, NodeB, Element, Padded, Proc, Rb, Abi]
    packages {}
    provides { "roc_main": main_for_host! }
    hosted {
        "roc_abi_f32_f64_f32": Abi.f32_f64_f32!,
        "roc_abi_f64_bits": Abi.f64_bits!,
        "roc_abi_f64_f32_f64": Abi.f64_f32_f64!,
        "roc_abi_f64_from_bits": Abi.f64_from_bits!,
        "roc_abi_i32_i64": Abi.i32_i64!,
        "roc_abi_nine_f64": Abi.nine_f64!,
        "roc_abi_quad_from": Abi.quad_from!,
        "roc_abi_three_i32_i64": Abi.three_i32_i64!,
        "roc_abi_triple_from": Abi.triple_from!,
        "roc_abi_two_i32_triple": Abi.two_i32_triple!,
        "roc_abi_wide_slot": Abi.wide_slot!,
        "roc_builder_print_value": Builder.print_value!,
        "roc_host_boxed_add": Host.boxed_add!,
        "roc_host_boxed_drop_report": Host.boxed_drop_report!,
        "roc_host_boxed_nested_record": Host.boxed_nested_record!,
        "roc_host_boxed_recursive_tree": Host.boxed_recursive_tree!,
        "roc_host_boxed_with_boxed_capture": Host.boxed_with_boxed_capture!,
        "roc_host_call_boxed": Host.call_boxed!,
        "roc_host_call_boxed_transition": Host.call_boxed_transition!,
        "roc_host_get_greeting": Host.get_greeting!,
        "roc_host_release_stored_boxed": Host.release_stored_boxed!,
        "roc_host_reset_boxed_drop_report": Host.reset_boxed_drop_report!,
        "roc_host_roundtrip_boxed": Host.roundtrip_boxed!,
        "roc_host_boxed_transition": Host.boxed_transition!,
        "roc_host_store_boxed": Host.store_boxed!,
        "roc_host_store_seed": Host.store_seed!,
        "roc_host_take_seed": Host.take_seed!,
        "roc_host_stored_boxed_call": Host.stored_boxed_call!,
        "roc_host_sum_str_bytes": Host.sum_str_bytes!,
        "roc_proc_handle_new": Proc.handle_new!,
        "roc_proc_handle_poll": Proc.handle_poll!,
        "roc_proc_handle_close": Proc.handle_close!,
        "roc_proc_handle_read_exactly": Proc.handle_read_exactly!,
        "roc_padded_check": Padded.check!,
        "roc_padded_check_held": Padded.check_held!,
        "roc_padded_check_mixed": Padded.check_mixed!,
        "roc_padded_check_slot": Padded.check_slot!,
        "roc_padded_check_spaced": Padded.check_spaced!,
        "roc_stderr_line": Stderr.line!,
        "roc_stdin_line": Stdin.line!,
        "roc_stdout_line": Stdout.line!,
        "roc_host_release_boxed_iter": Host.release_boxed_iter!,
        "roc_host_release_boxed_stream": Host.release_boxed_stream!,
        "roc_host_unwind_check": Host.unwind_check!,
    }
    targets: {
        inputs_dir: "targets/",
        x64mac: { inputs: ["libhost.a", app] },
        arm64mac: { inputs: ["libhost.a", app] },
        x64musl: { inputs: ["rcrt1.o", "libhost.a", app, "libunwind.a", "libc.a"] },
        x64v1musl: { inputs: ["rcrt1.o", "libhost.a", app, "libunwind.a", "libc.a"] },
        arm64musl: { inputs: ["rcrt1.o", "libhost.a", app, "libunwind.a", "libc.a"] },
        arm64v1musl: { inputs: ["rcrt1.o", "libhost.a", app, "libunwind.a", "libc.a"] },
        arm32musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a", "libzigc.a"] },
        arm32linux: { inputs: ["Scrt1.o", "crti.o", "libhost.a", app, "crtn.o", "libc.so"] },
        x64win: { inputs: ["host.lib", app, "msvc_runtime.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib", "ws2_32.lib"] },
        arm64win: { inputs: ["host.lib", app, "msvc_runtime.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib", "ws2_32.lib"] },
        x64mingw: { inputs: ["crt2.obj", "host.lib", app, "libmingw32.lib", "zigc.lib", "compiler_rt.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib"] },
        arm64mingw: { inputs: ["crt2.obj", "host.lib", app, "libmingw32.lib", "zigc.lib", "compiler_rt.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib"] },
    }

import Stdout
import Stderr
import Stdin
import Builder
import Host
import NodeA
import NodeB
import Element
import Padded
import Proc
import Rb
import Abi

main_for_host! : () => {}
main_for_host! = main!
