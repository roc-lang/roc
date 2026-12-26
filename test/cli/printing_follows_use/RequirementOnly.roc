import ShownMaker

# A record or tag union that a function's type leaves out and only a method
# requirement mentions, as `ss.map(show)` alone mentions the item of `ss`, is
# what each use supplies, under both lowering strategies (design.md "Methods
# On Open Rows").

RequirementOnly :: [].{}

Secret := { id : U64, key : Str }.{
	to_inspect : Secret -> Str
	to_inspect = |_| "<secret>"
}

Light := [Red, Blue].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

# A padded record is stored in its declared order.
Padded := { a : U64, _ : U64, b : U64 }

Holder := { light : Light, secret : Secret }.{
	same : Holder -> Holder
	same = |h| h

	get_light : Holder -> Light
	get_light = |h| h.light

	get_secret : Holder -> Secret
	get_secret = |h| h.secret
}

# Methods whose own schemes have the requirement.
Wrap(a) := { inner : a }.{
	show_secrets = |w| w.inner.map(show_secret)
	show_lights = |w| w.inner.map(show_light)
	visit = |w, f| f(w.inner)
}

secret : Secret
secret = { id: 1, key: "hunter2" }

light : Light
light = Blue

holder : Holder
holder = { light, secret }

show_secret = |s| "${s.id.to_str()} ${Str.inspect(s)}"

show_light = |c| match c {
	Red => Str.inspect(c)
	Blue => Str.inspect(c)
}

secrets = |ss| ss.map(show_secret)

lights = |cs| cs.map(show_light)

# A generic caller hands its own requirement on.
secrets_through = |ss| secrets(ss)

lights_through = |cs| lights(cs)

# The same through an alias in a generic body.
secrets_through_alias = |ss| {
	f = secrets
	f(ss)
}

lights_through_alias = |cs| {
	f = lights
	f(cs)
}

secrets_alias = secrets

lights_alias = lights

apply = |f, x| f(x)

expect secrets([secret]) == ["1 <secret>"]

expect secrets([{ id: 5.U64 }]) == ["5 { id: 5 }"]

expect lights([light]) == ["a light"]

expect lights([Red]) == ["Red"]

expect (secrets_through([secret]), lights_through([light])) == (["1 <secret>"], ["a light"])

expect (secrets_through_alias([secret]), lights_through_alias([light])) == (["1 <secret>"], ["a light"])

expect (secrets_alias([secret]), lights_alias([light])) == (["1 <secret>"], ["a light"])

expect (apply(secrets, [secret]), apply(lights, [light])) == (["1 <secret>"], ["a light"])

expect [[light], [Red]].map(lights) == [["a light"], ["a light"]]

expect {
	f = lights
	(f([light]), f([Red])) == (["a light"], ["Red"])
}

# The item of a `for` loop.
expect {
	all = |cs| {
		var $out = ""
		for c in cs {
			$out = Str.concat($out, show_light(c))
		}
		$out
	}
	all([light]) == "a light"
}

# The result of a method, called on the result of another.
held_light = |h| show_light(h.same().get_light())

held_secret = |h| show_secret(h.same().get_secret())

expect (held_light(holder), held_secret(holder)) == ("a light", "1 <secret>")

# Two requirements for one method of one variable.
both = |cs| (cs.map(show_light), cs.map(|c| (c, show_light(c)).1))

expect both([light]) == (["a light"], ["a light"])

# A tag union inside a record that is no nominal type.
inside = |rs| rs.map(|r| match r.light {
	Red => Str.inspect(r)
	Blue => Str.inspect(r)
})

expect inside([{ light, n: 1.U8 }]) == ["{ light: a light, n: 1 }"]

# Through a method with the requirement, called directly and by requirement.
wrapped_secrets = |w| w.show_secrets()

wrapped_lights = |w| w.show_lights()

wrap_secrets = |ss| Wrap.show_secrets(Wrap.{ inner: ss })

wrap_lights = |cs| Wrap.show_lights(Wrap.{ inner: cs })

expect {
	ss : Wrap(List(Secret))
	ss = { inner: [secret] }
	(ss.show_secrets(), wrapped_secrets(ss), wrap_secrets([secret])) == (["1 <secret>"], ["1 <secret>"], ["1 <secret>"])
}

expect {
	cs : Wrap(List(Light))
	cs = { inner: [light] }
	(cs.show_lights(), wrapped_lights(cs), wrap_lights([light])) == (["a light"], ["a light"], ["a light"])
}

# Through a method taking the function.
visit_secret = |w| w.visit(show_secret)

expect {
	w : Wrap(Secret)
	w = { inner: secret }
	visit_secret(w) == "1 <secret>"
}

# A recursive function.
repeat = |cs, n| if n == 0.U64 "" else Str.concat(Str.join_with(lights(cs), ","), repeat(cs, n - 1))

expect repeat([light], 2) == "a lighta light"

# A field of a padded record.
second_fields = |ps| ps.map(|p| p.b)

expect {
	p : Padded
	p = { a: 1, b: 2 }
	second_fields([p]) == [2]
}

# The same through functions of another module.
expect ShownMaker.secrets([secret]) == ["1 <secret>"]

expect ShownMaker.lights([light]) == ["a light"]
