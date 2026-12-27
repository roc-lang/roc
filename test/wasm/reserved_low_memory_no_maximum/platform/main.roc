# A platform that reserves the addresses below global_base for the host and
# sets no memory sizes, so the link sizes memory to fit the program.
platform "reserved-low-memory-no-maximum"
    requires {} { main! : () => Str }
    exposes []
    packages {}
    provides { "roc_main": main_for_host! }
    hosted {}
    targets: {
        inputs_dir: "targets/",
        wasm32: {
            inputs: ["host.wasm", app],
            global_base: 1024,
            exports: ["wasm_main", "wasm_result_len", "wasm_reset_alloc_counts", "wasm_alloc_count", "wasm_dealloc_count"],
        },
    }

main_for_host! : () => Str
main_for_host! = main!
