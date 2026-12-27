platform ""
	requires {
		main! : () => {},
		provide_u8x16 : U8x16 -> U8x16,
		provide_i8x16 : I8x16 -> I8x16,
		provide_u16x8 : U16x8 -> U16x8,
		provide_i16x8 : I16x8 -> I16x8,
		provide_u32x4 : U32x4 -> U32x4,
		provide_i32x4 : I32x4 -> I32x4,
		provide_u64x2 : U64x2 -> U64x2,
		provide_i64x2 : I64x2 -> I64x2,
		provide_exhaust_registers : I64, I64, I64, I64, I64, I64, F64, F64, F64, F64, F64, F64, F64, F64, U8x16 -> U8x16
	}
	exposes [Probe]
	packages {}
	provides {
		"roc_main": main_for_host!,
		"roc_provide_u8x16": provide_u8x16_for_host,
		"roc_provide_i8x16": provide_i8x16_for_host,
		"roc_provide_u16x8": provide_u16x8_for_host,
		"roc_provide_i16x8": provide_i16x8_for_host,
		"roc_provide_u32x4": provide_u32x4_for_host,
		"roc_provide_i32x4": provide_i32x4_for_host,
		"roc_provide_u64x2": provide_u64x2_for_host,
		"roc_provide_i64x2": provide_i64x2_for_host,
		"roc_provide_exhaust_registers": provide_exhaust_registers_for_host,
	}
	hosted {
		"roc_probe_roundtrip_u8x16": Probe.roundtrip_u8x16!,
		"roc_probe_roundtrip_i8x16": Probe.roundtrip_i8x16!,
		"roc_probe_roundtrip_u16x8": Probe.roundtrip_u16x8!,
		"roc_probe_roundtrip_i16x8": Probe.roundtrip_i16x8!,
		"roc_probe_roundtrip_u32x4": Probe.roundtrip_u32x4!,
		"roc_probe_roundtrip_i32x4": Probe.roundtrip_i32x4!,
		"roc_probe_roundtrip_u64x2": Probe.roundtrip_u64x2!,
		"roc_probe_roundtrip_i64x2": Probe.roundtrip_i64x2!,
		"roc_probe_exhaust_registers": Probe.exhaust_registers!,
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

provide_u8x16_for_host = provide_u8x16

provide_i8x16_for_host = provide_i8x16

provide_u16x8_for_host = provide_u16x8

provide_i16x8_for_host = provide_i16x8

provide_u32x4_for_host = provide_u32x4

provide_i32x4_for_host = provide_i32x4

provide_u64x2_for_host = provide_u64x2

provide_i64x2_for_host = provide_i64x2

provide_exhaust_registers_for_host = provide_exhaust_registers
