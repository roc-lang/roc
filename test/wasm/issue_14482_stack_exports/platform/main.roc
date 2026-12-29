platform ""
	requires {
		main! : U64 => Str
	}
	exposes [Runtime]
	packages {}
	provides { "roc_main": main_for_host! }
	hosted { "roc_runtime_seed": Runtime.seed! }
	targets: {
		inputs_dir: "targets/",
		wasm32: {
			inputs: ["host.wasm", app],
			exports: ["wasm_main", "wasm_result_len"],
			export_stack: No,
			global_base: 1024,
		},
		wasm32v1: {
			inputs: ["host.wasm", app],
			exports: ["wasm_main", "wasm_result_len"],
			export_stack,
		},
	}

import Runtime

export_stack = No

main_for_host! : () => Str
main_for_host! = || main!(Runtime.seed!())
