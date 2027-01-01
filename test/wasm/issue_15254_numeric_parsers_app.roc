app [main!] { pf: platform "./platform/main.roc" }

import pf.FallibleHost

# Keep two integer widths and just one float width live at runtime.
main! : () => Str
main! = || {
	text = FallibleHost.json_input!({}).count_utf8_bytes().to_str()
	a = U32.from_str(text) ?? 0
	b = I64.from_str(text) ?? 0
	c = F64.from_str(text) ?? 0
	prefix = U32.from_str_prefix("${text}!") == Ok({ value: a, rest: "!" })
	bytes = F64.from_utf8_prefix("${text}!".to_utf8()) == Ok({ value: c, rest: [33] })
	if (prefix and bytes and c == 21.0) (a.to_i64() + b).to_str() else "wrong parse"
}
