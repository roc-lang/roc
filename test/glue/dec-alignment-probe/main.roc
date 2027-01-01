platform ""
	requires {
		main! : () => {},
		provide_spill_dec : I64, I64, I64, I64, I64, Dec -> Dec
	}
	exposes [Probe]
	packages {}
	provides {
		"roc_main": main_for_host!,
		"roc_provide_spill_dec": provide_spill_dec_for_host,
	}
	hosted {
		"roc_probe_spill_dec": Probe.spill_dec!,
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

provide_spill_dec_for_host = provide_spill_dec
