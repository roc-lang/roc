app [main!] { pf: platform "./platform/main.roc" }

import pf.FallibleHost
import Issue13937MutualRecTuple

# repro for https://github.com/roc-lang/roc/issues/13937
# Cross-module call to mutually recursive functions returning `(Model, List(Str))`
# under `--target=wasm32 --opt=dev`. The host's input is 21 bytes at run time.
main! = || {
	bytes = Str.count_utf8_bytes(FallibleHost.json_input!({}))
	input = if bytes == 21 "ok" else "no"
	(m1, effs) = Issue13937MutualRecTuple.update_model({ id: "r1", log: "" }, Raw(input))
	"id=${m1.id} len=${U64.to_str(List.len(effs))} items=${Str.join_with(effs, ",")}"
}
