platform ""
	requires {
		main! : () => {},
		provide_align_i128 : I64, I128 -> I128,
		provide_compact_stack : I64, I64, I64, I64, I64, I64, I64, I64, U8, U16, U32 -> U64,
		provide_spill_float_hfa : F64, F64, F64, F64, F64, F64, F64, Probe.NestedFloatHfa -> Probe.NestedFloatHfa,
		provide_spill_i128 : I64, I64, I64, I64, I64, I128 -> I128,
		provide_spill_integer_pair : I64, I64, I64, I64, I64, I64, I64, Probe.IntegerPair -> Probe.IntegerPair,
		provide_zero_sized_wrapper : [Marker], Probe.ZeroSizedWrapper -> Probe.ZeroSizedWrapper
	}
	exposes [Probe]
	packages {}
	provides {
		"roc_main": main_for_host!,
		"roc_provide_align_i128": provide_align_i128_for_host,
		"roc_provide_compact_stack": provide_compact_stack_for_host,
		"roc_provide_spill_float_hfa": provide_spill_float_hfa_for_host,
		"roc_provide_spill_i128": provide_spill_i128_for_host,
		"roc_provide_spill_integer_pair": provide_spill_integer_pair_for_host,
		"roc_provide_zero_sized_wrapper": provide_zero_sized_wrapper_for_host,
	}
	hosted {
		"roc_probe_align_i128": Probe.align_i128!,
		"roc_probe_compact_stack": Probe.compact_stack!,
		"roc_probe_roundtrip": Probe.roundtrip!,
		"roc_probe_roundtrip_zero_sized_wrapper": Probe.roundtrip_zero_sized_wrapper!,
		"roc_probe_spill_float_hfa": Probe.spill_float_hfa!,
		"roc_probe_spill_i128": Probe.spill_i128!,
		"roc_probe_spill_integer_pair": Probe.spill_integer_pair!,
	}
	targets: {
		inputs_dir: "targets/",
		x64musl: {
			inputs: ["rcrt1.o", "libhost.a", app, "libc.a"],
			output: Exe,
		},
		x64v1musl: {
			inputs: ["rcrt1.o", "libhost.a", app, "libc.a"],
			output: Exe,
		},
		arm64musl: {
			inputs: ["rcrt1.o", "libhost.a", app, "libc.a"],
			output: Exe,
		},
		arm64v1musl: {
			inputs: ["rcrt1.o", "libhost.a", app, "libc.a"],
			output: Exe,
		},
		x64mac: {
			inputs: ["libhost.a", app],
			output: Exe,
		},
		arm64mac: {
			inputs: ["libhost.a", app],
			output: Exe,
		},
		x64win: {
			inputs: ["host.lib", app, "msvc_runtime.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib", "ws2_32.lib"],
			output: Exe,
		},
		arm64win: {
			inputs: ["host.lib", app, "msvc_runtime.lib", "api-ms-win-crt-conio-l1-1-0.lib", "api-ms-win-crt-convert-l1-1-0.lib", "api-ms-win-crt-environment-l1-1-0.lib", "api-ms-win-crt-filesystem-l1-1-0.lib", "api-ms-win-crt-heap-l1-1-0.lib", "api-ms-win-crt-locale-l1-1-0.lib", "api-ms-win-crt-math-l1-1-0.lib", "api-ms-win-crt-multibyte-l1-1-0.lib", "api-ms-win-crt-private-l1-1-0.lib", "api-ms-win-crt-process-l1-1-0.lib", "api-ms-win-crt-runtime-l1-1-0.lib", "api-ms-win-crt-stdio-l1-1-0.lib", "api-ms-win-crt-string-l1-1-0.lib", "api-ms-win-crt-time-l1-1-0.lib", "api-ms-win-crt-utility-l1-1-0.lib", "advapi32.lib", "kernel32.lib", "ntdll.lib", "shell32.lib", "user32.lib", "ws2_32.lib"],
			output: Exe,
		},
		wasm32: {
			inputs: ["host.wasm", app],
			output: Shared,
			exports: ["wasm_main", "wasm_result_len", "wasm_alloc_count", "wasm_dealloc_count"],
		},
	}

import Probe

main_for_host! : () => {}
main_for_host! = main!

provide_zero_sized_wrapper_for_host = provide_zero_sized_wrapper

provide_spill_float_hfa_for_host = provide_spill_float_hfa

provide_spill_integer_pair_for_host = provide_spill_integer_pair

provide_align_i128_for_host = provide_align_i128

provide_spill_i128_for_host = provide_spill_i128

provide_compact_stack_for_host = provide_compact_stack
