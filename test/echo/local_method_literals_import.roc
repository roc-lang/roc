## A method of a type declared in another module's function converts its
## literals at the types each encoder built in this module gives it.
import LocalMethodLiteralsLib

# This module's own local functions have literals of their own.
own = |a, b| {
	first = |x| x + 10
	second = |x, y| (x + 20, y + 30)
	(first(a), first(b), second(a, b))
}

# The state's type is this function's own, which each use fixes.
size = |record, start| LocalMethodLiteralsLib.size_with("x")(record, start)

main! = |_| {
	record = { count: 7, name: "abc" }
	echo!("${Str.inspect(LocalMethodLiteralsLib.size_with(1.U8)(record, 1.U64))}\n")
	echo!("${Str.inspect(LocalMethodLiteralsLib.size_with("x")(record, 0.5.Dec))}\n")
	echo!("${Str.inspect(size(record, 2.U8))} ${Str.inspect(size({ count: 0, name: "" }, -2.I32))}\n")
	echo!("${Str.inspect(own(1.U8, 2.I16))}\n")
	Ok({})
}
