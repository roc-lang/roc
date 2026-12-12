# Dec multiplication by literals at the largest operand the scaled product
# handles and just past it, where the general multiplication takes over. Both
# sides give the general multiplication's results.
main! = |args| {
	hidden = I128.from_str(args.get(0) ?? "0") ?? 0
	echo!("1.08 ${(Dec.from_attos(3150762656675356143179394513257113069.I128 + hidden) * 1.08).to_attos().to_str()}\n")
	echo!("1.08 ${(Dec.from_attos(-3150762656675356143179394513257113069.I128 + hidden) * 1.08).to_attos().to_str()}\n")
	echo!("1.08 ${(Dec.from_attos(3150762656675356143179394513257113070.I128 + hidden) * 1.08).to_attos().to_str()}\n")
	echo!("1.08 ${(Dec.from_attos(-3150762656675356143179394513257113070.I128 + hidden) * 1.08).to_attos().to_str()}\n")
	echo!("-2.5 ${(Dec.from_attos(13611294676837538538534984297270728458.I128 + hidden) * -2.5).to_attos().to_str()}\n")
	echo!("-2.5 ${(Dec.from_attos(-13611294676837538538534984297270728458.I128 + hidden) * -2.5).to_attos().to_str()}\n")
	echo!("-2.5 ${(Dec.from_attos(13611294676837538538534984297270728459.I128 + hidden) * -2.5).to_attos().to_str()}\n")
	echo!("-2.5 ${(Dec.from_attos(-13611294676837538538534984297270728459.I128 + hidden) * -2.5).to_attos().to_str()}\n")
	echo!("0.000001 ${(Dec.from_attos(170141183460469231731687303715884105727.I128 + hidden) * 0.000001).to_attos().to_str()}\n")
	echo!("0.000001 ${(Dec.from_attos(-170141183460469231731687303715884105728.I128 + hidden) * 0.000001).to_attos().to_str()}\n")
	echo!("0.000001 ${(Dec.from_attos(999999.I128 + hidden) * 0.000001).to_attos().to_str()}\n")
	echo!("0.000001 ${(Dec.from_attos(-999999.I128 + hidden) * 0.000001).to_attos().to_str()}\n")
	echo!("0.000001 ${(Dec.from_attos(1000000.I128 + hidden) * 0.000001).to_attos().to_str()}\n")
	echo!("3.0 ${(Dec.from_attos(56713727820156410577229101238628035242.I128 + hidden) * 3.0).to_attos().to_str()}\n")
	echo!("3.0 ${(Dec.from_attos(-56713727820156410577229101238628035242.I128 + hidden) * 3.0).to_attos().to_str()}\n")
	echo!("123456.789 ${(Dec.from_attos(2756287197141815048043851257396.I128 + hidden) * 123456.789).to_attos().to_str()}\n")
	echo!("123456.789 ${(Dec.from_attos(-2756287197141815048043851257396.I128 + hidden) * 123456.789).to_attos().to_str()}\n")
	echo!("123456.789 ${(Dec.from_attos(2756287197141815048043851257397.I128 + hidden) * 123456.789).to_attos().to_str()}\n")
	echo!("123456.789 ${(Dec.from_attos(-2756287197141815048043851257397.I128 + hidden) * 123456.789).to_attos().to_str()}\n")
	Ok({})
}
