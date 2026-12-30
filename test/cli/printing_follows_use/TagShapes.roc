# Functions and methods without annotations whose arguments are tag unions
# that a match closed.
TagShapes := [TagShapes].{
	show = |c| match c {
		Red => Str.inspect(c)
		Blue => Str.inspect(c).concat("!")
	}

	show_both = |c, d| (show(c), show(d))

	shown_by = |_, c| match c {
		Red => Str.inspect(c)
		Blue => Str.inspect(c).concat("!")
	}

	both_shown_by = |_, c, d| match (c, d) {
		(Red, Red) => (Str.inspect(c), Str.inspect(d))
		(_, Blue) => ("", "")
		(Blue, _) => ("", "")
	}
}
