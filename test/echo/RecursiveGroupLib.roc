RecursiveGroupLib := [].{
	show = |n, a| if (n == 0) (a + 1).to_str() else RecursiveGroupLib.count(n - 1)

	count = |n| RecursiveGroupLib.show(n, 41)

	to_json = |n, a, b| if (n == 0) Json.to_str({ a, b }) else RecursiveGroupLib.relay(n - 1)

	relay = |n| RecursiveGroupLib.to_json(n, 7, "x")
}
