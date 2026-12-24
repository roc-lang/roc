# repro for https://github.com/roc-lang/roc/issues/14132
# Parsing a recursive record of many fields keeps thousands of bytes waiting at
# each level, more than one ARM instruction can offset an address by.
Wide := {
	kids : List(Wide),
	f0 : Try(Str, [Missing]),
	f1 : Try(Str, [Missing]),
	f2 : Try(Str, [Missing]),
	f3 : Try(Str, [Missing]),
	f4 : Try(Str, [Missing]),
	f5 : Try(Str, [Missing]),
	f6 : Try(Str, [Missing]),
	f7 : Try(Str, [Missing]),
	f8 : Try(Str, [Missing]),
	f9 : Try(Str, [Missing]),
	f10 : Try(Str, [Missing]),
	f11 : Try(Str, [Missing]),
	f12 : Try(Str, [Missing]),
	f13 : Try(Str, [Missing]),
	f14 : Try(Str, [Missing]),
	f15 : Try(Str, [Missing]),
	f16 : Try(Str, [Missing]),
	f17 : Try(Str, [Missing]),
	f18 : Try(Str, [Missing]),
	f19 : Try(Str, [Missing]),
	f20 : Try(Str, [Missing]),
	f21 : Try(Str, [Missing]),
	f22 : Try(Str, [Missing]),
	f23 : Try(Str, [Missing]),
	f24 : Try(Str, [Missing]),
	f25 : Try(Str, [Missing]),
	f26 : Try(Str, [Missing]),
	f27 : Try(Str, [Missing]),
	f28 : Try(Str, [Missing]),
	f29 : Try(Str, [Missing]),
	f30 : Try(Str, [Missing]),
	f31 : Try(Str, [Missing]),
	f32 : Try(Str, [Missing]),
	f33 : Try(Str, [Missing]),
	f34 : Try(Str, [Missing]),
	f35 : Try(Str, [Missing]),
	f36 : Try(Str, [Missing]),
	f37 : Try(Str, [Missing]),
	f38 : Try(Str, [Missing]),
	f39 : Try(Str, [Missing]),
	f40 : Try(Str, [Missing]),
	f41 : Try(Str, [Missing]),
	f42 : Try(Str, [Missing]),
	f43 : Try(Str, [Missing]),
	f44 : Try(Str, [Missing]),
	f45 : Try(Str, [Missing]),
	f46 : Try(Str, [Missing]),
	f47 : Try(Str, [Missing]),
	f48 : Try(Str, [Missing]),
	f49 : Try(Str, [Missing]),
	f50 : Try(Str, [Missing]),
	f51 : Try(Str, [Missing]),
	f52 : Try(Str, [Missing]),
	f53 : Try(Str, [Missing]),
	f54 : Try(Str, [Missing]),
	f55 : Try(Str, [Missing]),
	f56 : Try(Str, [Missing]),
	f57 : Try(Str, [Missing]),
	f58 : Try(Str, [Missing]),
	f59 : Try(Str, [Missing]),
	f60 : Try(Str, [Missing]),
	f61 : Try(Str, [Missing]),
	f62 : Try(Str, [Missing]),
	f63 : Try(Str, [Missing]),
	f64 : Try(Str, [Missing]),
	f65 : Try(Str, [Missing]),
	f66 : Try(Str, [Missing]),
	f67 : Try(Str, [Missing]),
	f68 : Try(Str, [Missing]),
	f69 : Try(Str, [Missing]),
	f70 : Try(Str, [Missing]),
	f71 : Try(Str, [Missing]),
	f72 : Try(Str, [Missing]),
	f73 : Try(Str, [Missing]),
	f74 : Try(Str, [Missing]),
	f75 : Try(Str, [Missing]),
	f76 : Try(Str, [Missing]),
	f77 : Try(Str, [Missing]),
	f78 : Try(Str, [Missing]),
	f79 : Try(Str, [Missing]),
	f80 : Try(Str, [Missing]),
	f81 : Try(Str, [Missing]),
	f82 : Try(Str, [Missing]),
	f83 : Try(Str, [Missing]),
	f84 : Try(Str, [Missing]),
	f85 : Try(Str, [Missing]),
	f86 : Try(Str, [Missing]),
	f87 : Try(Str, [Missing]),
	f88 : Try(Str, [Missing]),
	f89 : Try(Str, [Missing]),
	f90 : Try(Str, [Missing]),
	f91 : Try(Str, [Missing]),
	f92 : Try(Str, [Missing]),
	f93 : Try(Str, [Missing]),
	f94 : Try(Str, [Missing]),
	f95 : Try(Str, [Missing]),
	f96 : Try(Str, [Missing]),
	f97 : Try(Str, [Missing]),
	f98 : Try(Str, [Missing]),
	f99 : Try(Str, [Missing]),
	f100 : Try(Str, [Missing]),
	f101 : Try(Str, [Missing]),
	f102 : Try(Str, [Missing]),
	f103 : Try(Str, [Missing]),
	f104 : Try(Str, [Missing]),
	f105 : Try(Str, [Missing]),
	f106 : Try(Str, [Missing]),
	f107 : Try(Str, [Missing]),
	f108 : Try(Str, [Missing]),
	f109 : Try(Str, [Missing]),
	f110 : Try(Str, [Missing]),
	f111 : Try(Str, [Missing]),
	f112 : Try(Str, [Missing]),
	f113 : Try(Str, [Missing]),
	f114 : Try(Str, [Missing]),
	f115 : Try(Str, [Missing]),
	f116 : Try(Str, [Missing]),
	f117 : Try(Str, [Missing]),
	f118 : Try(Str, [Missing]),
	f119 : Try(Str, [Missing]),
	f120 : Try(Str, [Missing]),
	f121 : Try(Str, [Missing]),
	f122 : Try(Str, [Missing]),
	f123 : Try(Str, [Missing]),
	f124 : Try(Str, [Missing]),
	f125 : Try(Str, [Missing]),
	f126 : Try(Str, [Missing]),
	f127 : Try(Str, [Missing]),
	f128 : Try(Str, [Missing]),
	f129 : Try(Str, [Missing]),
	f130 : Try(Str, [Missing]),
	f131 : Try(Str, [Missing]),
	f132 : Try(Str, [Missing]),
	f133 : Try(Str, [Missing]),
	f134 : Try(Str, [Missing]),
	f135 : Try(Str, [Missing]),
	f136 : Try(Str, [Missing]),
	f137 : Try(Str, [Missing]),
	f138 : Try(Str, [Missing]),
	f139 : Try(Str, [Missing]),
	f140 : Try(Str, [Missing]),
	f141 : Try(Str, [Missing]),
	f142 : Try(Str, [Missing]),
	f143 : Try(Str, [Missing]),
	f144 : Try(Str, [Missing]),
	f145 : Try(Str, [Missing]),
	f146 : Try(Str, [Missing]),
	f147 : Try(Str, [Missing]),
	f148 : Try(Str, [Missing]),
	f149 : Try(Str, [Missing]),
}.{
	parser_for : _
}

wide_json : U64 -> Str
wide_json = |n| "${Str.repeat("{\"f0\":\"first\",\"kids\":[", n)}{\"kids\":[]}${Str.repeat("],\"f149\":\"last\"}", n)}"

# How many nested records there are, counting only those that kept both the
# field read before the nested value and the one read after it.
kept : Wide -> U64
kept = |wide| {
	var $wide = wide
	var $count = 0
	while $wide.f0 == Ok("first") and $wide.f149 == Ok("last") {
		$count = $count + 1
		match $wide.kids {
			[kid, ..] => {
				$wide = kid
			}
			[] => return $count
		}
	}
	$count
}

main! = |args| {
	n = U64.from_str(args.first() ?? "0") ?? 0
	parsed : Try(Wide, [InvalidJson(Str)])
	parsed = Json.parse(wide_json(n))
	match parsed {
		Ok(wide) => echo!("kept ${kept(wide).to_str()}\n")
		Err(InvalidJson(message)) => echo!("${message}\n")
	}
	Ok({})
}
