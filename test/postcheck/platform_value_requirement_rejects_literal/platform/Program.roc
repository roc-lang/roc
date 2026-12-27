import Label

Program(state) :: { start : () -> state, view : state -> Label(state) }.{
	make : (() -> state), (state -> Label(state)) -> Program(state)
	make = |start, view| { start, view }

	run : Program(state) -> U64
	run = |p| {
		label = (p.view)((p.start)())
		label.text_len()
	}
}
