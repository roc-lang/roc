LocalTypeNestedScopesLib :: [].{
	# Each function here declares a type inside a generic local function. The
	# type's methods read the type variables of some of the functions around it,
	# and each caller supplies the types those variables stand for.

	# The format reads only the outer function's variable.
	reads_outer : a, b -> (Str -> Try(Str, [])) where [a.label : () -> Str, b.label : () -> Str]
	reads_outer = |_a, other| {
		inner : c -> (Str -> Try(Str, [])) where [c.label : () -> Str]
		inner = |_b| {
			Local := [Default].{
				rename_field : Local, Str -> Str
				rename_field = |_, name| name

				encode_record_start = |state, _| Ok({ container: {}, rest: state })

				encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

				encode_record_end = |_, state| Ok(state)

				encode_str = |value, state| {
					AType : a
					Ok(Str.concat(Str.concat(state, value), AType.label()))
				}
			}

			encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
			encode = |v, st| {
				V : v
				V.encoder_for(Local.Default)(v, st)
			}

			|st| encode({ name: "hi" }, st)
		}
		inner(other)
	}

	# The same, with a local function that requires nothing of its own variable.
	reads_outer_plain : a, b -> (Str -> Try(Str, [])) where [a.label : () -> Str, b.label : () -> Str]
	reads_outer_plain = |_a, other| {
		inner : c -> (Str -> Try(Str, []))
		inner = |_b| {
			Local := [Default].{
				rename_field : Local, Str -> Str
				rename_field = |_, name| name

				encode_record_start = |state, _| Ok({ container: {}, rest: state })

				encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

				encode_record_end = |_, state| Ok(state)

				encode_str = |value, state| {
					AType : a
					Ok(Str.concat(Str.concat(state, value), AType.label()))
				}
			}

			encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
			encode = |v, st| {
				V : v
				V.encoder_for(Local.Default)(v, st)
			}

			|st| encode({ name: "hi" }, st)
		}
		inner(other)
	}

	# The format reads both functions' variables.
	reads_both : a, b -> (Str -> Try(Str, [])) where [a.label : () -> Str, b.label : () -> Str]
	reads_both = |_a, other| {
		inner : c -> (Str -> Try(Str, [])) where [c.label : () -> Str]
		inner = |_b| {
			Local := [Default].{
				rename_field : Local, Str -> Str
				rename_field = |_, name| name

				encode_record_start = |state, _| Ok({ container: {}, rest: state })

				encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

				encode_record_end = |_, state| Ok(state)

				encode_str = |value, state| {
					AType : a
					CType : c
					Ok(Str.concat(Str.concat(state, value), Str.concat(AType.label(), CType.label())))
				}
			}

			encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
			encode = |v, st| {
				V : v
				V.encoder_for(Local.Default)(v, st)
			}

			|st| encode({ name: "hi" }, st)
		}
		inner(other)
	}

	# Three functions deep, reading each choice of variables.
	reads_first : a, x, y -> (Str -> Try(Str, [])) where [a.label : () -> Str, x.label : () -> Str, y.label : () -> Str]
	reads_first = |_a, for_middle, for_inner| {
		middle : b, m -> (Str -> Try(Str, [])) where [b.label : () -> Str, m.label : () -> Str]
		middle = |_b, handed| {
			inner : c -> (Str -> Try(Str, [])) where [c.label : () -> Str]
			inner = |_c| {
				Local := [Default].{
					rename_field : Local, Str -> Str
					rename_field = |_, name| name

					encode_record_start = |state, _| Ok({ container: {}, rest: state })

					encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

					encode_record_end = |_, state| Ok(state)

					encode_str = |value, state| {
						AType : a
						Ok(Str.concat(Str.concat(state, value), AType.label()))
					}
				}

				encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
				encode = |v, st| {
					V : v
					V.encoder_for(Local.Default)(v, st)
				}

				|st| encode({ name: "hi" }, st)
			}
			inner(handed)
		}
		middle(for_middle, for_inner)
	}

	reads_second : a, x, y -> (Str -> Try(Str, [])) where [a.label : () -> Str, x.label : () -> Str, y.label : () -> Str]
	reads_second = |_a, for_middle, for_inner| {
		middle : b, m -> (Str -> Try(Str, [])) where [b.label : () -> Str, m.label : () -> Str]
		middle = |_b, handed| {
			inner : c -> (Str -> Try(Str, [])) where [c.label : () -> Str]
			inner = |_c| {
				Local := [Default].{
					rename_field : Local, Str -> Str
					rename_field = |_, name| name

					encode_record_start = |state, _| Ok({ container: {}, rest: state })

					encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

					encode_record_end = |_, state| Ok(state)

					encode_str = |value, state| {
						BType : b
						Ok(Str.concat(Str.concat(state, value), BType.label()))
					}
				}

				encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
				encode = |v, st| {
					V : v
					V.encoder_for(Local.Default)(v, st)
				}

				|st| encode({ name: "hi" }, st)
			}
			inner(handed)
		}
		middle(for_middle, for_inner)
	}

	reads_first_second : a, x, y -> (Str -> Try(Str, [])) where [a.label : () -> Str, x.label : () -> Str, y.label : () -> Str]
	reads_first_second = |_a, for_middle, for_inner| {
		middle : b, m -> (Str -> Try(Str, [])) where [b.label : () -> Str, m.label : () -> Str]
		middle = |_b, handed| {
			inner : c -> (Str -> Try(Str, [])) where [c.label : () -> Str]
			inner = |_c| {
				Local := [Default].{
					rename_field : Local, Str -> Str
					rename_field = |_, name| name

					encode_record_start = |state, _| Ok({ container: {}, rest: state })

					encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

					encode_record_end = |_, state| Ok(state)

					encode_str = |value, state| {
						AType : a
						BType : b
						Ok(Str.concat(Str.concat(state, value), Str.concat(AType.label(), BType.label())))
					}
				}

				encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
				encode = |v, st| {
					V : v
					V.encoder_for(Local.Default)(v, st)
				}

				|st| encode({ name: "hi" }, st)
			}
			inner(handed)
		}
		middle(for_middle, for_inner)
	}

	reads_first_third : a, x, y -> (Str -> Try(Str, [])) where [a.label : () -> Str, x.label : () -> Str, y.label : () -> Str]
	reads_first_third = |_a, for_middle, for_inner| {
		middle : b, m -> (Str -> Try(Str, [])) where [b.label : () -> Str, m.label : () -> Str]
		middle = |_b, handed| {
			inner : c -> (Str -> Try(Str, [])) where [c.label : () -> Str]
			inner = |_c| {
				Local := [Default].{
					rename_field : Local, Str -> Str
					rename_field = |_, name| name

					encode_record_start = |state, _| Ok({ container: {}, rest: state })

					encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

					encode_record_end = |_, state| Ok(state)

					encode_str = |value, state| {
						AType : a
						CType : c
						Ok(Str.concat(Str.concat(state, value), Str.concat(AType.label(), CType.label())))
					}
				}

				encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
				encode = |v, st| {
					V : v
					V.encoder_for(Local.Default)(v, st)
				}

				|st| encode({ name: "hi" }, st)
			}
			inner(handed)
		}
		middle(for_middle, for_inner)
	}

	reads_all : a, x, y -> (Str -> Try(Str, [])) where [a.label : () -> Str, x.label : () -> Str, y.label : () -> Str]
	reads_all = |_a, for_middle, for_inner| {
		middle : b, m -> (Str -> Try(Str, [])) where [b.label : () -> Str, m.label : () -> Str]
		middle = |_b, handed| {
			inner : c -> (Str -> Try(Str, [])) where [c.label : () -> Str]
			inner = |_c| {
				Local := [Default].{
					rename_field : Local, Str -> Str
					rename_field = |_, name| name

					encode_record_start = |state, _| Ok({ container: {}, rest: state })

					encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

					encode_record_end = |_, state| Ok(state)

					encode_str = |value, state| {
						AType : a
						BType : b
						CType : c
						Ok(Str.concat(Str.concat(state, value), Str.concat(Str.concat(AType.label(), BType.label()), CType.label())))
					}
				}

				encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
				encode = |v, st| {
					V : v
					V.encoder_for(Local.Default)(v, st)
				}

				|st| encode({ name: "hi" }, st)
			}
			inner(handed)
		}
		middle(for_middle, for_inner)
	}

	# One instance of the outer function uses the local function at two types.
	reads_both_twice : a, b, c -> Str where [a.label : () -> Str, b.label : () -> Str, c.label : () -> Str]
	reads_both_twice = |_a, first, second| {
		inner : d -> (Str -> Try(Str, [])) where [d.label : () -> Str]
		inner = |_d| {
			Local := [Default].{
				rename_field : Local, Str -> Str
				rename_field = |_, name| name

				encode_record_start = |state, _| Ok({ container: {}, rest: state })

				encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

				encode_record_end = |_, state| Ok(state)

				encode_str = |value, state| {
					AType : a
					DType : d
					Ok(Str.concat(Str.concat(state, value), Str.concat(AType.label(), DType.label())))
				}
			}

			encode : v, Str -> Try(Str, []) where [v.encoder_for : Local -> (v, Str -> Try(Str, []))]
			encode = |v, st| {
				V : v
				V.encoder_for(Local.Default)(v, st)
			}

			|st| encode({ name: "hi" }, st)
		}
		Str.concat(inner(first)("1") ?? "none", inner(second)("2") ?? "none")
	}

	# A generic caller hands its own variable on.
	through_caller : a, b -> (Str -> Try(Str, [])) where [a.label : () -> Str, b.label : () -> Str]
	through_caller = |a, b| LocalTypeNestedScopesLib.reads_both(a, b)

	through_caller_swapped : a, b -> (Str -> Try(Str, [])) where [a.label : () -> Str, b.label : () -> Str]
	through_caller_swapped = |a, b| LocalTypeNestedScopesLib.reads_both(b, a)

	# The local type's value leaves the generic function declaring it, and the
	# outer function calls the type's methods.
	leaves_declarer : a -> Str where [a.label : () -> Str]
	leaves_declarer = |_a| {
		inner = |_b| {
			Local := [Default].{
				show : Local -> Str
				show = |_| {
					Outer : a
					Outer.label()
				}
			}
			l : Local
			l = Local.Default
			l
		}
		inner(1.U64).show()
	}

	# The same, with methods that call a recursive local function and each other.
	leaves_with_helper : a -> Str where [a.label : () -> Str]
	leaves_with_helper = |_a| {
		inner = |_b| {
			helper = |n| {
				A : a
				if (n == 0.U64) "" else Str.concat(A.label(), helper(n - 1))
			}
			Local := [Default].{
				show : Local -> Str
				show = |_| helper(2)

				twice : Local -> Str
				twice = |l| Str.concat(l.show(), l.show())
			}
			l : Local
			l = Local.Default
			l
		}
		Str.concat(inner(1.U64).twice(), inner("x").show())
	}

	# The same, through the local type's own equality.
	leaves_with_equality : a -> Bool where [a.label : () -> Str]
	leaves_with_equality = |_a| {
		inner = |b| {
			Local := [One(U64), Two].{
				is_eq : Local, Local -> Bool
				is_eq = |_, _| {
					A : a
					A.label() == "apple"
				}
			}
			l : Local
			l = if (b) Local.One(1) else Local.Two
			l
		}
		inner(True) == inner(False)
	}

	# The same, through a local function that names the outer function's
	# variable only as a type.
	leaves_with_type : a -> Str where [a.label : () -> Str]
	leaves_with_type = |_a| {
		inner = |_b| {
			helper = |text| {
				failed : Try(a, Str)
				failed = Err(text)
				match failed {
					Ok(_) => "ok"
					Err(message) => message
				}
			}
			Local := [Default].{
				show : Local -> Str
				show = |_| {
					A : a
					helper(A.label())
				}
			}
			l : Local
			l = Local.Default
			l
		}
		inner(1.U64).show()
	}

	# The same, through a local function that converts a literal to the outer
	# function's variable.
	leaves_with_literal : a -> Str where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a, a.to_str : a -> Str]
	leaves_with_literal = |_a| {
		inner = |_b| {
			helper = |n| {
				seven : a
				seven = 7
				if (n == 0.U64) "" else (seven + seven).to_str()
			}
			Local := [Default].{
				show : Local -> Str
				show = |_| {
					A : a
					shown : Str
					shown = helper(1)
					one : a
					one = 1
					Str.concat(shown, one.to_str())
				}
			}
			l : Local
			l = Local.Default
			l
		}
		inner("x").show()
	}

	# A local function that converts a literal at the enclosing function's
	# variable is called from another generic local function.
	converts_in_sibling : a -> Str where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a, a.to_str : a -> Str]
	converts_in_sibling = |_a| {
		helper = |n| {
			seven : a
			seven = 7
			_ = n
			(seven + seven).to_str()
		}
		inner = |b| helper(b)
		Str.concat(inner("x"), inner([1.U8]))
	}

	# A local function that converts literals at its own variable and at the
	# enclosing function's calls itself at another type.
	converts_recursively : a -> Str where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a, a.to_str : a -> Str]
	converts_recursively = |x| {
		step : b, Bool -> Str where [b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]), b.plus : b, b -> b, b.to_str : b -> Str]
		step = |n, again| {
			seven : a
			seven = 7
			one : b
			one = 1
			here = Str.concat((n + one).to_str(), (x + seven).to_str())
			if (again) Str.concat(here, step(7.U8, Bool.False)) else here
		}
		Str.concat(step(3.I64, Bool.True), step(x, Bool.False))
	}

	log : Str -> Log
	log = |s| Log.new(s)

	# An annotated local function encodes a record of its own variable with
	# the state its enclosing unannotated function takes.
	encodes_with_outer_state = |start, h| {
		middle : b -> Str where [b.encoder_for : Fmt -> (b, Log -> Try(Log, []))]
		middle = |y| {
			inner = |_c| encode_fields({ y, z: "k" }, start)
			match inner(1.U64) {
				Ok(written) => written.text()
			}
		}
		middle(h)
	}

	# A method, and a local function it calls, convert literals at the
	# enclosing function's variable.
	converts_literals : a -> Str where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a, a.to_str : a -> Str]
	converts_literals = |_a| {
		helper = |n| {
			seven : a
			seven = 7
			if (n == 0.U64) "" else (seven + seven).to_str()
		}
		Local := [Default].{
			show : Local -> Str
			show = |_| {
				one : a
				one = 1
				Str.concat(helper(1), one.to_str())
			}
		}
		l : Local
		l = Local.Default
		l.show()
	}

	# The local type's value leaves two generic functions, and its method calls
	# a local function of each.
	leaves_two : a, b -> Str where [a.label : () -> Str, b.label : () -> Str]
	leaves_two = |_a, _b| {
		outer = |_c| {
			first = |n| {
				A : a
				if (n == 0.U64) "" else A.label()
			}
			inner = |_d| {
				second = |n| {
					B : b
					if (n == 0.U64) "" else Str.concat(first(n), B.label())
				}
				Local := [Default].{
					show : Local -> Str
					show = |_| second(1)
				}
				l : Local
				l = Local.Default
				l
			}
			inner([1.U8])
		}
		outer("x").show()
	}
}

Fmt := [Default].{
	rename_field : Fmt, Str -> Str
	rename_field = |_, name| name

	encode_record_start = |state, _| Ok({ container: {}, rest: state })

	encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

	encode_record_end = |_, state| Ok(state)

	encode_str : Str, s -> Try(s, []) where [s.add : s, Str -> s]
	encode_str = |value, state| Ok(state.add(value))
}

Log := [Log(Str)].{
	add : Log, Str -> Log
	add = |Log.Log(s), t| Log.Log(Str.concat(s, t))

	text : Log -> Str
	text = |Log.Log(s)| s

	new : Str -> Log
	new = |s| Log.Log(s)
}

encode_fields : v, s -> Try(s, []) where [v.encoder_for : Fmt -> (v, s -> Try(s, []))]
encode_fields = |v, st| {
	V : v
	V.encoder_for(Fmt.Default)(v, st)
}

Apple := [Apple(Str)].{
	label : () -> Str
	label = || "apple"
}

Pear := [Pear].{
	label : () -> Str
	label = || "pear"
}

Fig := [Fig(U64)].{
	label : () -> Str
	label = || "fig"
}

apple : Apple
apple = Apple.Apple("a")

fig : Fig
fig = Fig.Fig(1)

expect LocalTypeNestedScopesLib.reads_outer(apple, Pear.Pear)("s") == Ok("shiapple")
expect LocalTypeNestedScopesLib.reads_outer(Pear.Pear, apple)("s") == Ok("shipear")
expect LocalTypeNestedScopesLib.reads_outer_plain(apple, Pear.Pear)("s") == Ok("shiapple")
expect LocalTypeNestedScopesLib.reads_both(apple, Pear.Pear)("s") == Ok("shiapplepear")
expect LocalTypeNestedScopesLib.reads_both(Pear.Pear, apple)("s") == Ok("shipearapple")
expect LocalTypeNestedScopesLib.reads_first(apple, Pear.Pear, fig)("s") == Ok("shiapple")
expect LocalTypeNestedScopesLib.reads_second(apple, Pear.Pear, fig)("s") == Ok("shipear")
expect LocalTypeNestedScopesLib.reads_first_second(apple, Pear.Pear, fig)("s") == Ok("shiapplepear")
expect LocalTypeNestedScopesLib.reads_first_third(apple, Pear.Pear, fig)("s") == Ok("shiapplefig")
expect LocalTypeNestedScopesLib.reads_all(apple, Pear.Pear, fig)("s") == Ok("shiapplepearfig")
expect LocalTypeNestedScopesLib.reads_both_twice(apple, Pear.Pear, fig) == "1hiapplepear2hiapplefig"
expect LocalTypeNestedScopesLib.through_caller(apple, fig)("s") == Ok("shiapplefig")
expect LocalTypeNestedScopesLib.through_caller_swapped(apple, fig)("s") == Ok("shifigapple")
expect LocalTypeNestedScopesLib.leaves_declarer(apple) == "apple"
expect LocalTypeNestedScopesLib.leaves_declarer(Pear.Pear) == "pear"
expect LocalTypeNestedScopesLib.leaves_with_helper(Pear.Pear) == "pearpearpearpearpearpear"
expect LocalTypeNestedScopesLib.leaves_with_equality(apple)
expect LocalTypeNestedScopesLib.leaves_with_equality(Pear.Pear) == False
expect LocalTypeNestedScopesLib.leaves_with_type(apple) == "apple"
expect LocalTypeNestedScopesLib.leaves_with_literal(1.U64) == "141"
expect LocalTypeNestedScopesLib.leaves_with_literal(1.Dec) == "14.01.0"
expect LocalTypeNestedScopesLib.converts_literals(1.U64) == "141"
expect LocalTypeNestedScopesLib.converts_in_sibling(1.U64) == "1414"
expect LocalTypeNestedScopesLib.converts_recursively(1.U64) == "488828"
expect LocalTypeNestedScopesLib.encodes_with_outer_state(LocalTypeNestedScopesLib.log("s"), "hi") == "shik"
expect LocalTypeNestedScopesLib.leaves_two(apple, Pear.Pear) == "applepear"
expect LocalTypeNestedScopesLib.leaves_two(Pear.Pear, fig) == "pearfig"
