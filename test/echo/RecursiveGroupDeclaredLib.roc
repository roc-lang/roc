RecursiveGroupDeclaredLib := [].{
	count : U64 -> Str
	count = |n| show(n, 41)
}

show = |n, v| if (n == 0) Json.to_str({ v: v }) else RecursiveGroupDeclaredLib.count(n - 1)
