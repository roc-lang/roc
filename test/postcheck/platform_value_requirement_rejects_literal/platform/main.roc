platform ""
	requires {
		[State : state] for main : Program(state)
	}
	exposes [Program, Label]
	packages {}
	provides { "roc_main": main_for_host! }
	hosted {}
	targets: {
		inputs_dir: "targets/",
		x64mac: { inputs: [app], output: Archive },
		arm64mac: { inputs: [app], output: Archive },
		x64musl: { inputs: [app], output: Archive },
		x64v1musl: { inputs: [app], output: Archive },
		arm64musl: { inputs: [app], output: Archive },
		arm64v1musl: { inputs: [app], output: Archive },
		x64glibc: { inputs: [app], output: Archive },
		arm64glibc: { inputs: [app], output: Archive },
		x64win: { inputs: [app], output: Archive },
		arm64win: { inputs: [app], output: Archive },
	}

import Program
import Label

main_for_host! : () => U64
main_for_host! = || Program.run(main)
