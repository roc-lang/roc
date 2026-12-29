app [main!] { pf: platform "./platform/main.roc" }

main! = |seed| {
	bytes = List.repeat(seed.to_u8_wrap(), 4096)
	bytes.concat(bytes).len().to_str()
}
