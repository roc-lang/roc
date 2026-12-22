import RecursiveGroupLib

main! = |_| {
	echo!("${RecursiveGroupLib.count(1.U64)}\n")
	echo!("${RecursiveGroupLib.show(1.U64, 1.U8)}\n")
	echo!("${RecursiveGroupLib.relay(1.U64)}\n")
	echo!("${RecursiveGroupLib.to_json(1.U64, 1.U8, "y")}\n")
	echo!("${RecursiveGroupLib.to_json(0.U64, "z", [1.U8])}\n")
	Ok({})
}
