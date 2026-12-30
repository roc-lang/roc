# One tag name used at several payload types by functions that all forward the
# same shared result, so their rows join: nominal types beside the tag unions
# they are declared over, payloads that differ only deep inside, and constants
# holding functions, read at their own type and at a nominal type they lift to.

One := [Blue, Red]

Two := [Blue, Red]

send : {} -> [Mid([Text])]
send = |_| Mid(Text)

ask : ({} -> [Mid([Text])]) -> [Mid([Text])]
ask = |make| make({})

asks : Bool -> Bool
asks = |b| b

one : Bool -> [Mid([Text]), Stop(One)]
one = |b| if b {
	Stop(One.Red)
} else {
	ask(send)
}

two : Bool -> [Mid([Text]), Stop(Two)]
two = |b| if b {
	Stop(Two.Red)
} else {
	ask(send)
}

bare : Bool -> [Mid([Text]), Stop([Blue, Green, Red])]
bare = |b| if b {
	Stop(Red)
} else {
	ask(send)
}

flag : Bool -> [Mid([Text]), Stop(Bool)]
flag = |b| if b {
	Stop(b)
} else {
	ask(send)
}

record_a : Bool -> [Mid([Text]), Stop({ a : U64 })]
record_a = |b| if b {
	Stop({ a: 1 })
} else {
	ask(send)
}

record_x : Bool -> [Mid([Text]), Stop({ b : U64, c : [X] })]
record_x = |b| if b {
	Stop({ b: 2, c: X })
} else {
	ask(send)
}

record_str : Bool -> [Mid([Text]), Stop({ b : U64, c : [W, X, Y(Str)] })]
record_str = |b| if b {
	Stop({ b: 3, c: Y("y") })
} else {
	ask(send)
}

record_bool : Bool -> [Mid([Text]), Stop({ b : U64, c : [W, X, Y(Bool)] })]
record_bool = |b| if b {
	Stop({ b: 4, c: Y(b) })
} else {
	ask(send)
}

num_fn : [Mid([Text]), Stop(U64 -> Str)]
num_fn = if asks(True) {
	Stop(|n| n.to_str())
} else {
	ask(send)
}

str_fn : [Mid([Text]), Stop(Str -> Str)]
str_fn = if asks(True) {
	Stop(|s| Str.concat(s, "!"))
} else {
	ask(send)
}

try_num : [Mid([Text]), Stop(Try(U64, U64))]
try_num = if asks(True) {
	Stop(Ok(2))
} else {
	ask(send)
}

try_str : [Mid([Text]), Stop(Try(Str, U64))]
try_str = if asks(True) {
	Stop(Ok("p"))
} else {
	ask(send)
}

plain_str : [Mid([Text]), Stop([Ok(Str)])]
plain_str = if asks(True) {
	Stop(Ok("a"))
} else {
	ask(send)
}

read_plain : [Mid([Text]), Stop([Ok(Str)])] -> Str
read_plain = |v| match v {
	Stop(Ok(s)) => s
	Mid(_) => "mid"
}

run_num : [Mid([Text]), Stop(U64 -> Str)], U64 -> Str
run_num = |v, n| match v {
	Stop(f) => f(n)
	Mid(_) => "mid"
}

run_str : [Mid([Text]), Stop(Str -> Str)], Str -> Str
run_str = |v, s| match v {
	Stop(f) => f(s)
	Mid(_) => "mid"
}

bare_ok = if asks(True) {
	Stop(Ok(|n| (n + 1.U64).to_str()))
} else {
	ask(send)
}

lifted_ok : [Mid([Text]), Stop(Try((U64 -> Str), Str))]
lifted_ok = bare_ok

made_ok : Bool -> [Mid([Text]), Stop(Try((U64 -> Str), Str))]
made_ok = |b| if b {
	Stop(Ok(|n| (n * 7).to_str()))
} else {
	ask(send)
}

run_try : [Mid([Text]), Stop(Try((U64 -> Str), Str))], U64 -> Str
run_try = |v, n| match v {
	Stop(Ok(f)) => f(n)
	Stop(Err(s)) => s
	Mid(_) => "mid"
}

plain_ok : Bool -> [Mid([Text]), Stop([Ok(U64 -> Str)])]
plain_ok = |b| if b {
	Stop(Ok(|n| (n * 10).to_str()))
} else {
	ask(send)
}

run_plain : [Mid([Text]), Stop([Ok(U64 -> Str)])], U64 -> Str
run_plain = |v, n| match v {
	Stop(Ok(f)) => f(n)
	Mid(_) => "mid"
}

main! = |args| {
	n = List.len(args) + 4
	b = n < 100
	echo!("${Str.inspect((one(b), two(b), bare(b), flag(b)))}\n")
	echo!("${Str.inspect((record_a(b), record_x(b), record_str(b), record_bool(b)))}\n")
	echo!("${run_num(num_fn, n)} ${run_str(str_fn, "s")}\n")
	echo!("${run_try(lifted_ok, 5)} ${run_try(made_ok(b), 6)} ${run_plain(plain_ok(b), 3)}\n")
	echo!("${read_plain(plain_str)} ${Str.inspect((try_str, try_num))}\n")
	echo!("${Str.inspect((one(!b), record_a(!b)))}\n")
	Ok({})
}
