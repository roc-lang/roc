# Each function here declares a function whose own type's methods refer back to
# it. A method can be selected where no use of that function encloses it, so it
# states what it needs itself.

equality_group = |_| {
	local = |n, v| {
		Local := [L(U8)].{
			is_eq = |Local.L(_), Local.L(_)| local(0, 7) == "{\"v\":7.0}"
		}
		if (n == 0) Json.to_str({ v: v }) else if ({ a: Local.L(1), b: n } == { a: Local.L(2), b: n }) "same" else "differs"
	}
	"${local(1, 3.U8)}"
}

inspected_with_equality_group = |_| {
	compared = |n, v| {
		Local := [L(U8)].{
			to_inspect = |_local| compared(0, 7)
		}
		if (n == 0) (if (v == 7) "seven" else "other") else Str.inspect({ local: Local.L(1), n: 1.U8 })
	}
	"${compared(0, 3.U8)} ${compared(1, 3.U8)}"
}

inspected_group = |_| {
	inspected = |n, v| {
		Local := [L(U8)].{
			to_inspect = |_local| inspected(0, 7)
		}
		if (n == 0) Json.to_str({ v: v }) else "${Str.inspect([Local.L(1)])} ${Json.to_str({ v: v })}"
	}
	"${inspected(0, 3.U8)} ${inspected(1, 3.U8)}"
}

paired_group = |_| {
	paired = |n, v| {
		Inner := [I].{
			encoder_for = |encoding| |_inner, state| Str.encoder_for(encoding)(paired(0, 7), state)
		}
		Outer := [O(Inner)].{
			encoder_for = |encoding| |Outer.O(inner), state| Str.encoder_for(encoding)(Json.to_str([inner]), state)
		}
		if (n == 0) Json.to_str({ v: v }) else "${Json.to_str({ o: Outer.O(Inner.I) })} ${Json.to_str({ v: v })}"
	}
	"${paired(0, 3.U8)} ${paired(1, 3.U8)}"
}

parsing_group = |_| {
	parsing = |n, v, input| {
		Local := [L(Str)].{
			parser_for = |encoding| |state| {
				text = Str.parser_for(encoding)(state)?
				Ok({ value: Local.L("${text.value} ${parsing(0, 7, "")}"), rest: text.rest })
			}
		}
		if n == 0 {
			Json.to_str({ v: v })
		} else {
			match Json.parse(input) {
				Ok({ inner: Local.L(text) }) => "${text} ${Json.to_str({ v: v })}"
				Err(_) => "bad"
			}
		}
	}
	"${parsing(1, 3.U8, "{\"inner\":\"p\"}")}"
}

settled_group = |_| {
	settled = |n, v| {
		Local := [L].{
			encoder_for = |encoding| |_local, state| Str.encoder_for(encoding)(settled(0, 7), state)
		}
		if (n == 0) Json.to_str({ v: v }) else "${Json.to_str({ inner: Local.L })} ${Json.to_str({ v: v })}"
	}
	"${settled(0, 3.U8)} ${settled(1, 3.U8)}"
}

through_group = |_| {
	through = |n, v| {
		inner = |w| through(0, w)
		Local := [L].{
			encoder_for = |encoding| |_local, state| Str.encoder_for(encoding)(inner(7), state)
		}
		if (n == 0) Json.to_str({ v: v }) else "${Json.to_str({ l: Local.L })} ${Json.to_str({ v: v })}"
	}
	"${through(0, 3.U8)} ${through(1, 3.U8)}"
}

lists_group = |_| {
	f = |x, k| {
		T := [T(U8)].{
			is_eq = |T.T(_), T.T(_)| f(x_of(1), 0) == []
			x_of = |n| n
		}
		if k == 0 {
			[x]
		} else if { a: T.T(1) } == { a: T.T(2) } {
			[]
		} else {
			[x, x]
		}
	}
	f(3.U8, 1.U64)
}

literals_group = |_| {
	f = |x, k| {
		T := [T].{
			g = |y| f(y, 0)
			h = |_, y| f(y, 0)
			run = |t, y| t.h(y)
		}
		if k == 0 {
			[x]
		} else if k == 1 {
			T.g(x)
		} else if k == 2 {
			T.T.h(x)
		} else {
			T.T.run(x)
		}
	}
	(f("a", 1.U8), f(2.U8, 2.U64), f(3.U8, 3.I8))
}

codec_group = |_| {
	show = |n, v| {
		Local := [L].{
			encoder_for = |encoding| |_local, state| Str.encoder_for(encoding)(show(0, 7), state)
		}
		if (n == 0) Json.to_str(v) else Json.to_str(Local.L)
	}
	show(1, 3.U8)
}

through_names_group = |_| {
	inner = |n, v| {
		again = inner
		helper = |k| inner(k, 9)
		Local := [L(U8)].{
			to_inspect = |_local| helper(0)
		}
		if (n == 0) Json.to_str({ v: v }) else "${Str.inspect({ local: Local.L(1), n: 1.U8 })} ${again(0, v)}"
	}
	"${inner(1, 3.U8)} ${inner(0, 4.I64)}"
}

nested_types_group = |_| {
	inner = |n, v| {
		Local := [L(U8)].{
			to_inspect = |_local| {
				Deep := [D].{
					text = |_| inner(0, 9)
				}
				"<${Deep.D.text()}>"
			}
		}
		if (n == 0) Json.to_str({ v: v }) else Str.inspect({ local: Local.L(1), n: 1.U8 })
	}
	"${inner(1, 3.U8)} ${inner(0, 4.I64)}"
}

nested_functions_group = |_| {
	middle = |m, w| {
		inner = |n, v| {
			Local := [L(U8)].{
				to_inspect = |_local| "${inner(0, 7)} ${middle(0, 8)}"
			}
			if (n == 0) Json.to_str({ v: v }) else Str.inspect({ local: Local.L(1), n: 1.U8 })
		}
		if (m == 0) Json.to_str({ w: w }) else "${inner(1, 4.I64)} ${inner(0, 2.U8)}"
	}
	"${middle(1, 3.U8)} ${middle(0, 5.I64)}"
}

annotated_group = |_| {
	compared : U64, a -> Str where [a.is_eq : a, a -> Bool, a.Json.Encodable([])]
	compared = |n, v| {
		Local := [L(U8)].{
			to_inspect = |_local| compared(0, "seven")
		}
		if (n == 0) (if (v == v) Json.to_str({ v: v, w: 7 }) else "other") else Str.inspect({ local: Local.L(1), n: n })
	}
	"${compared(0, 3.U8)} ${compared(1, 3.U8)}"
}

helper_group = |x| {
	inner = |n, v| {
		relay = |k| inner(k, 9)
		if (n == 0) Json.to_str({ v: v, x: x }) else relay(n - 1)
	}
	"${inner(1, 3.U8)} ${inner(0, 4.I64)}"
}

escaping_group = |_| {
	made = make_local(1, 2.U8)
	"${Str.inspect({ made: made })}"
}

make_local = |k, s| {
	build = |n, v| {
		Local := [L(U8)].{
			to_inspect = |_local| match build(0, 7) {
				Ok(_) => "ok"
				Err(text) => text
			}
		}
		if (n == 0) Err(Json.to_str({ v: v })) else Ok(Local.L(1))
	}
	build(k, s)
}

both_group = |_| both(1, 3.U8)

both = |m, w| {
	inner = |n, v| {
		Local := [L(U8)].{
			to_inspect = |_local| "${inner(0, 7)} ${both(0, 8)}"
		}
		if (n == 0) Json.to_str({ v: v }) else Str.inspect({ local: Local.L(1), n: 1.U8 })
	}
	if (m == 0) Json.to_str({ w: w }) else "${inner(1, 4.I64)} ${inner(0, 2.U8)}"
}

open_variable_group = |m, w| {
	f = |n, v| {
		T := [L].{
			text = |_| f(0, 7)
		}
		if (n == 0) Json.to_str({ x: open_variable_group(0, 5).0, v: v }) else T.L.text()
	}
	if (m == 0) (w, "") else (w, f(1, 2.U8))
}

open_argument_group = |m, w| {
	f = |n, v| {
		T := [L].{
			text = |_, a| f(0, a)
		}
		if (n == 0) Json.to_str({ x: open_argument_group(0, 5).0, v: v }) else T.L.text(v)
	}
	if (m == 0) (w, "") else (w, f(1, 2.I32))
}

open_derived_group = |m, w| {
	f = |n, v| {
		T := [L].{
			to_inspect = |_| f(0, 7)
		}
		if (n == 0) Json.to_str({ x: open_derived_group(0, 5).0, v: v }) else Str.inspect({ t: T.L, n: 1.U8 })
	}
	if (m == 0) (w, "") else (w, f(1, 2.U8))
}

main! = |_| {
	echo!("equality: ${equality_group({})}\n")
	echo!("inspected_with_equality: ${inspected_with_equality_group({})}\n")
	echo!("inspected: ${inspected_group({})}\n")
	echo!("paired: ${paired_group({})}\n")
	echo!("parsing: ${parsing_group({})}\n")
	echo!("settled: ${settled_group({})}\n")
	echo!("through: ${through_group({})}\n")
	echo!("lists: ${Str.inspect(lists_group({}))}\n")
	echo!("literals: ${Str.inspect(literals_group({}))}\n")
	echo!("codec: ${codec_group({})}\n")
	echo!("through_names: ${through_names_group({})}\n")
	echo!("nested_types: ${nested_types_group({})}\n")
	echo!("nested_functions: ${nested_functions_group({})}\n")
	echo!("annotated: ${annotated_group({})}\n")
	echo!("helper: ${helper_group({})}\n")
	echo!("escaping: ${escaping_group({})}\n")
	echo!("both: ${both_group({})}\n")
	echo!("open_variable: ${open_variable_group(1, 4.I64).1}\n")
	echo!("open_argument: ${open_argument_group(1, 4.I64).1}\n")
	echo!("open_derived: ${open_derived_group(1, 4.I64).1}\n")
	Ok({})
}
