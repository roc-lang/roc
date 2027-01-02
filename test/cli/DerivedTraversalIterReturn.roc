DerivedTraversalIterReturn :: [].{}

Chain(a) := [End, Link(a, Chain(a))].{
	iter : Chain(a) -> List(a)
}
