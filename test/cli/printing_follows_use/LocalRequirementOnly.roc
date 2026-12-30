# A generalized local function, a local alias of one, and a function value
# built where it is used each print a record or tag union that only a method
# requirement mentions as the use has it, under both lowering strategies
# (design.md "Methods On Open Rows").

LocalRequirementOnly :: [].{}

Secret := { id : U64, key : Str }.{
	to_inspect : Secret -> Str
	to_inspect = |_| "<secret>"
}

Light := [Red, Blue].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

secret : Secret
secret = { id: 1, key: "hunter2" }

light : Light
light = Blue

show_light = |c| match c {
	Red => Str.inspect(c)
	Blue => Str.inspect(c)
}

apply = |f, x| f(x)

# A local function called at two types.
expect {
	secrets = |ss| ss.map(|s| "${s.id.to_str()} ${Str.inspect(s)}")
	(secrets([secret]), secrets([{ id: 5.U64 }])) == (["1 <secret>"], ["5 { id: 5 }"])
}

expect {
	lights = |cs| cs.map(show_light)
	(lights([light]), lights([Red])) == (["a light"], ["Red"])
}

# The function as a value.
expect {
	secrets = |ss| ss.map(|s| "${s.id.to_str()} ${Str.inspect(s)}")
	lights = |cs| cs.map(show_light)
	(apply(secrets, [secret]), apply(lights, [light]), apply(lights, [Red])) == (["1 <secret>"], ["a light"], ["Red"])
}

expect {
	lights = |cs| cs.map(show_light)
	[[light], [Red]].map(lights) == [["a light"], ["a light"]]
}

# Through a local alias.
expect {
	lights = |cs| cs.map(show_light)
	f = lights
	g = f
	(g([light]), g([Red]), apply(g, [light])) == (["a light"], ["Red"], ["a light"])
}

# In a generic function, whose own values stay apart from the local's.
both_in = |cs, prefix| {
	lights = |ds| ds.map(|d| Str.concat(prefix, show_light(d)))
	(lights(cs), lights([Blue]))
}

expect both_in([light], "- ") == (["- a light"], ["- Blue"])

expect both_in([Red], "- ") == (["- Red"], ["- Blue"])

# The enclosing function's value in a local function's requirement.
captured_in = |c, ns| {
	show_all = |ms| ms.map(|m| "${Str.inspect(m)} ${show_light(c)}")
	show_all(ns)
}

expect captured_in(light, [1.U8]) == ["1 a light"]

expect captured_in(Red, [secret]) == ["<secret> Red"]

# A local function that calls another.
expect {
	lights = |cs| cs.map(show_light)
	outer = |cs| lights(cs)
	(outer([light]), outer([Red])) == (["a light"], ["Red"])
}

# A function built where it is passed.
expect apply(|cs| cs.map(show_light), [light]) == ["a light"]

expect apply(|ss| ss.map(|s| "${s.id.to_str()} ${Str.inspect(s)}"), [secret]) == ["1 <secret>"]

# A record of functions.
expect {
	fns = { lights: |cs| cs.map(show_light), n: 1.U8 }
	((fns.lights)([light]), fns.n) == (["a light"], 1)
}

# The result of a method, called on the result of another.
Holder := { light : Light }.{
	same : Holder -> Holder
	same = |h| h

	get_light : Holder -> Light
	get_light = |h| h.light
}

expect {
	held = |h| show_light(h.same().get_light())
	holder : Holder
	holder = { light: light }
	(held(holder), apply(held, holder)) == ("a light", "a light")
}
