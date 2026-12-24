# Polymorphic constants and stored functions read at a nominal type their own
# type only lifts to: opaque records and tag unions, methods an expression
# yields, and lifts inside lists, tuples and tag payloads.

Show(a) :: { run : a -> Str }.{
	new = { f: |g| { run: g } }.f

	go = { f: |s, x| (s.run)(x) }.f
}

num : Show(U64)
num = Show.new(|n| n.to_str())

bang : Show(Str)
bang = Show.new(|s| Str.concat(s, "!"))

make_num : {} -> Show(U64)
make_num = |_| Show.new(|n| n.to_str())

go : s, a -> Str where [s.go : s, a -> Str]
go = |s, x| s.go(x)

Step :: [Run(U64 -> Str), Stop].{
	make = { f: |g| Run(g) }.f

	step = {
		f: |t, x| match t {
			Run(h) => h(x)
			Stop => "stop"
		},
	}.f
}

run_step : Step
run_step = Step.make(|n| n.to_str())

Item := { n : U64, name : Str }.{
	id = { f: |x| x.n }.f

	both = { f: |x| (x.name, x.n) }.f
}

top : Item
top = { n: 1, name: "top" }

id_of : a -> b where [a.id : a -> b]
id_of = |x| x.id()

Fn :: { call : U64 -> Str }

bare = { call: |_| "bare" }

lifted : Fn
lifted = bare

bare_list = [{ call: |_| "first" }, { call: |_| "second" }]

in_list : List(Fn)
in_list = bare_list

bare_tuple = ({ call: |_| "tuple" }, 1.U64)

in_tuple : (Fn, U64)
in_tuple = bare_tuple

bare_tag = Found({ call: |_| "payload" })

in_tag : [Found(Fn), Lost]
in_tag = bare_tag

main! = |_args| {
	echo!(Str.inspect((num.go(5), Show.go(num, 6), go(num, 7), go(bang, "x"), (make_num({}).run)(8))))
	echo!(Str.inspect((run_step.step(5), Step.step(Stop, 1))))

	local : Item
	local = { n: 2, name: "local" }
	echo!(Str.inspect((top.id(), local.id(), top.both(), local.both(), id_of(top), Item.id(local))))

	from_list = match List.last(in_list) {
		Ok(x) => (x.call)(1)
		Err(_) => "none"
	}
	from_tag = match in_tag {
		Found(x) => (x.call)(1)
		Lost => "lost"
	}
	echo!(Str.inspect(((lifted.call)(1), from_list, (in_tuple.0.call)(1), from_tag)))
	Ok({})
}
