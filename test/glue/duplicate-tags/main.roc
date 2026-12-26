platform ""
    requires {
        main! : () => {}
    }
    exposes [IOErr, Host, A, B, C, D]
    packages {}
    provides { "roc_main": main_for_host! }
    hosted {
        "roc_fallible_unit": Host.fallible_unit!,
        "roc_fallible_str": Host.fallible_str!,
        "roc_fallible_bytes": Host.fallible_bytes!,
        "roc_fallible_record": Host.fallible_record!,
        "roc_fallible_nested": Host.fallible_nested!,
        "roc_a_unit": A.unit!,
        "roc_a_str": A.str!,
        "roc_a_bytes": A.bytes!,
        "roc_a_record": A.record!,
        "roc_a_nested": A.nested!,
        "roc_b_unit": B.unit!,
        "roc_b_str": B.str!,
        "roc_b_bytes": B.bytes!,
        "roc_b_record": B.record!,
        "roc_b_nested": B.nested!,
        "roc_c_unit": C.unit!,
        "roc_c_str": C.str!,
        "roc_c_bytes": C.bytes!,
        "roc_c_record": C.record!,
        "roc_c_nested": C.nested!,
        "roc_d_unit": D.unit!,
        "roc_d_str": D.str!,
        "roc_d_bytes": D.bytes!,
        "roc_d_record": D.record!,
        "roc_d_nested": D.nested!,
    }
    targets: {
        inputs_dir: "targets/",
        x64musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"], output: Exe },
        x64v1musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"], output: Exe },
        arm64musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"], output: Exe },
        arm64v1musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"], output: Exe },
        arm32musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a", "libzigc.a"], output: Exe },
        wasm32: {
            inputs: ["host.wasm", app],
            output: Shared,
            exports: ["wasm_main", "wasm_result_len", "wasm_alloc_count", "wasm_dealloc_count"],
        },
    }

import IOErr
import Host
import A
import B
import C
import D

main_for_host! : () => {}
main_for_host! = main!
