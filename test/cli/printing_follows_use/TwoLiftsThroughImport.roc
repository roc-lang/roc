# One use of an imported function or method gives equal tag unions two nominal
# types.
import TagShapes

Paint := [Red, Blue].{
	to_inspect = |_| "a paint"
}

Light := [Red, Blue].{
	to_inspect = |_| "a light"
}

paint : Paint
paint = Red

light : Light
light = Red

shapes : TagShapes
shapes = TagShapes.TagShapes

shown = |c, d| (shapes.shown_by(c), shapes.shown_by(d))

shown_in_local = |c, d| {
	f = |x| shapes.shown_by(x)
	(f(c), f(d))
}

expect TagShapes.show_both(paint, light) == ("a paint", "a light")

expect shapes.both_shown_by(paint, light) == ("a paint", "a light")

expect shown(paint, light) == ("a paint", "a light")

expect shown_in_local(paint, light) == ("a paint", "a light")
