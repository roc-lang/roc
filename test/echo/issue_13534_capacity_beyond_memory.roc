# A string capacity of 2^62 bytes is within the largest string Roc allows but
# beyond any machine's address space, so the host cannot satisfy the
# allocation and the program stops there as out of memory. The capacity
# depends on the arguments so it is only known at runtime.
main! = |raw_args| {
	echo!("before")
	capacity = 4611686018427387904 + raw_args.len()
	text = Str.with_capacity(capacity)
	echo!("after${text}")
	Ok({})
}
