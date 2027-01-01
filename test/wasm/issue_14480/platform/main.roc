platform ""
	requires {
		main : U64 -> U64
	}
	exposes []
	packages {}
	provides { "roc_main": run }
	targets: {
		inputs_dir: "targets/",
		wasm32: {
			inputs: ["host.wasm", app],
			exports: ["run"],
		},
	}

run : U64 -> U64
run = main
