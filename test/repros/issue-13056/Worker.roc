import Core
import Wire

## The typed layer over the worker catalogue.
Worker := [].{

	## The error of a preparation that cannot fail: a type with no values.
	Never := [].{
		encoder_for : Wire.Format -> (Never, Wire.Enc -> Try(Wire.Enc, []))
		encoder_for = |_| |_, _| crash "a Never value was encoded"

		parser_for : Wire.Format -> (List(U8) -> Try({ value : Never, rest : List(U8) }, Wire.Error))
		parser_for = |_| |_| Err(Malformed)
	}

	PreparationProps(init, state, error) := {
		name : Str,
		prepare! : init => Try(state, error),
	}

	PreparedTaskEntry(state) :: { name : Str, run! : (state, List(U8) => List(U8)) }

	Preparation(init, state, error) :: {
		name : Str,
		build! : (List(U8) => Try(state, error)),
		send : (init -> List(U8)),
		fail : (error -> List(U8)),
	}.{

		registration : Preparation(init, state, error), List(PreparedTaskEntry(state)) -> Core.Registration
		registration = |p, entries| {
			name = p.name
			build! = p.build!
			fail = p.fail
			Core.registration_prepared(
				name,
				entries.map(|e| e.name),
				|bytes| {
					built = build!(bytes)
					Core.kept(
						name,
						|asked, input| match entries.find_first(|e| e.name == asked) {
							Ok(e) =>
								match built {
									Ok(state) => {
										run! = e.run!
										run!(state, input)
									}
									Err(error) => fail(error)
								}
							Err(_) => crash "worker task \"${asked}\" is not a task of the preparation \"${name}\""
						},
					)
				},
			)
		}
	}

	preparation : PreparationProps(init, state, error) -> Preparation(init, state, error)
		where [init.Wire.Sendable, error.Wire.Sendable]
	preparation = |props| {
		{ name, prepare! } = props
		{
			name,
			build!: |bytes| prepare!(held_input(name, bytes)),
			send: |init| Wire.encode(init),
			fail: |error| Wire.encode(error).append(1),
		}
	}
}

held_input : Str, List(U8) -> input where [input.Wire.Sendable]
held_input = |name, bytes| match Wire.decode(bytes) {
	Ok(input) => input
	Err(_) => crash "worker task \"${name}\" was sent bytes that are not its input type"
}
