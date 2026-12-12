Program(state) :: { start : () -> state, view : state -> U64 }.{
	make : (() -> state), (state -> U64) -> Program(state)
	make = |start, view| { start, view }

	run : Program(state) -> U64
	run = |p| (p.view)((p.start)())
}
