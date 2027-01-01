platform ""
	requires {
		main! : () => {},
		provide_vector_record : Probe.VectorRecord -> Probe.VectorRecord,
		provide_vector_quad : Probe.VectorQuad -> Probe.VectorQuad,
		provide_vector_hva : Probe.VectorHva -> Probe.VectorHva,
		provide_vector_wrapper : Probe.VectorWrapper -> Probe.VectorWrapper,
		provide_vector_tuple : (U64, U8x16, I16x8) -> (U64, U8x16, I16x8),
		provide_vector_tag : Probe.VectorTag -> Probe.VectorTag,
		make_vector_tag : {} -> Probe.VectorTag,
		provide_spill_vector_hva : U8x16, U8x16, U8x16, U8x16, U8x16, U8x16, U8x16, Probe.NestedVectorHva -> Probe.NestedVectorHva
	}
	exposes [Probe]
	packages {}
	provides {
		"roc_main": main_for_host!,
		"roc_provide_vector_record": provide_vector_record_for_host,
		"roc_provide_vector_quad": provide_vector_quad_for_host,
		"roc_provide_vector_hva": provide_vector_hva_for_host,
		"roc_provide_vector_wrapper": provide_vector_wrapper_for_host,
		"roc_provide_vector_tuple": provide_vector_tuple_for_host,
		"roc_provide_vector_tag": provide_vector_tag_for_host,
		"roc_make_vector_tag": make_vector_tag_for_host,
		"roc_provide_spill_vector_hva": provide_spill_vector_hva_for_host,
	}
	hosted {
		"roc_probe_roundtrip_vector_record": Probe.roundtrip_vector_record!,
		"roc_probe_roundtrip_vector_quad": Probe.roundtrip_vector_quad!,
		"roc_probe_roundtrip_vector_hva": Probe.roundtrip_vector_hva!,
		"roc_probe_roundtrip_vector_wrapper": Probe.roundtrip_vector_wrapper!,
		"roc_probe_roundtrip_vector_tuple": Probe.roundtrip_vector_tuple!,
		"roc_probe_roundtrip_vector_tag": Probe.roundtrip_vector_tag!,
		"roc_probe_spill_vector_hva": Probe.spill_vector_hva!,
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

provide_vector_record_for_host = provide_vector_record

provide_vector_quad_for_host = provide_vector_quad

provide_vector_hva_for_host = provide_vector_hva

provide_vector_wrapper_for_host = provide_vector_wrapper

provide_vector_tuple_for_host = provide_vector_tuple

provide_vector_tag_for_host = provide_vector_tag

make_vector_tag_for_host = make_vector_tag

provide_spill_vector_hva_for_host = provide_spill_vector_hva
