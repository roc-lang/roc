BoxyBoundedRowInOpenRowDep := [].{

	## A payload an annotation bounds, inside a tag whose row stays open.
	shade = |n| {
		color : [Red, Blue]
		color = if n == 1.U64 {
			Red
		} else {
			Blue
		}
		Shade(color)
	}
}
