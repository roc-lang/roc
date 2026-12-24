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

call_go : s, a -> Str where [s.go : s, a -> Str]
call_go = |s, x| s.go(x)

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

call_last : List(Fn) -> Str
call_last = |fns| match List.last(fns) {
	Ok(x) => (x.call)(1)
	Err(_) => "none"
}

call_found : [Found(Fn), Lost] -> Str
call_found = |tag| match tag {
	Found(x) => (x.call)(1)
	Lost => "lost"
}

# A constant's bare `Ok` is lifted into the `Try` a wider use has.
stopped = Stop(Ok(1.U64))

wide_stopped : [Send, Stop(Try(U64, U64))]
wide_stopped = stopped

ask : ({} -> [Send([Text])]) -> [Send([Text])]
ask = |make| make({})

asks : Bool -> Bool
asks = |b| b

asked = if asks(False) {
	Stop(Ok(1.U64))
} else {
	ask(|_| Send(Text))
}

wide_asked : [Send([Text, Image]), Stop(Try(U64, U64))]
wide_asked = asked

main! = |_args| {
	echo!("${Str.inspect((num.go(5), Show.go(num, 6), call_go(num, 7), call_go(bang, "x"), (make_num({}).run)(8)))}\n")
	echo!("${Str.inspect((run_step.step(5), Step.step(Stop, 1)))}\n")

	local : Item
	local = { n: 2, name: "local" }
	echo!("${Str.inspect((top.id(), local.id(), top.both(), local.both(), id_of(top), Item.id(local)))}\n")

	echo!("${Str.inspect(((lifted.call)(1), call_last(in_list), (in_tuple.0.call)(1), call_found(in_tag)))}\n")
	echo!("${Str.inspect((wide_stopped, wide_asked))}\n")
	Ok({})
}
