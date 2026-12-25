# The derived encoder of a type declared in a function body calls a method the
# function's `where` clause requires. A call at a type without the method is
# reported once, at the call.

import DeadLocalCodecRequirementLib as Lib

main! = |_args| {
	_wrapped = Lib.encode_wrapped({ q: 1.U64 })
	Ok({})
}
