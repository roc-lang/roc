DerivedTraversalAmbiguous :: [].{}

Both(a, b) := [Left(a), Right(b)].{
	fold : _
	map : _
	iter : _
}

NoParameter := [Wrapped(U64)].{
	fold : _
}

Callback(a) := [Callback(a -> Str)].{
	map : _
}
