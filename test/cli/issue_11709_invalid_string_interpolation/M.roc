# Its string interpolates the reserved word `exposing`, which does not parse as
# an expression.
M := [].{
	s = "${exposing}"
}
