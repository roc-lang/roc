app [main!] { pf: platform "./platform/main.roc" }

import pf.Host
import pf.Stdout

# A value both arms of a conditional produce reaches the code after the
# conditional through a join parameter. Once that code has read it for the
# last time it is released right there, not at the next branch or when the
# enclosing function returns. Calling `is_ok` twice keeps it out of line,
# so the join's body reads the value only through that borrowing call.
# The host counts how many boxes from `Host.boxed_add!` have been dropped.

dropped! : Str => Str
dropped! = |count| if Host.boxed_drop_report!().starts_with("drops primitive=${count} ") { "released" } else { "STILL ALIVE" }

make! : I64 => Try(Box(I64 -> I64), [TooSmall])
make! = |n| if (n < 4) Err(TooSmall) else Ok(Host.boxed_add!(n))

is_ok : Try(Box(I64 -> I64), [TooSmall]) -> I64
is_ok = |result| match result {
	Ok(_) => 1
	Err(_) => 0
}

main! = || {
	Host.reset_boxed_drop_report!()
	first = is_ok(make!(40))
	Stdout.line!("first ${first.to_str()}: ${dropped!("1")}")
	second = is_ok(make!(41))
	Stdout.line!("second ${second.to_str()}: ${dropped!("2")}")
}
