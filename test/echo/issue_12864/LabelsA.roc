LabelsA :: {}.{
	describe : U64 -> Str
	describe = |n| if n < 1000 "issue 12864: this constant is carried by two modules" else "a"
}
