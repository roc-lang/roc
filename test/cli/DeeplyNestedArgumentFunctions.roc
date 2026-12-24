# Each argument function passes another function to `apply`, so lowering the
# outermost call has one evidence computation in progress per level.
apply = |value, f| f(value)

nested6 = |x| {
	y = apply(x, |v1| apply(v1, |v2| apply(v2, |v3| apply(v3, |v4| apply(v4, |v5| apply(v5, |v6| v6))))))
	y
}

expect nested6(1.I64) == 1

expect nested6("a") == "a"

nested7 = |x| {
	y = apply(x, |v1| apply(v1, |v2| apply(v2, |v3| apply(v3, |v4| apply(v4, |v5| apply(v5, |v6| apply(v6, |v7| v7)))))))
	y
}

expect nested7(1.I64) == 1

expect nested7("a") == "a"

nested14 = |x| {
	y = apply(x, |v1| apply(v1, |v2| apply(v2, |v3| apply(v3, |v4| apply(v4, |v5| apply(v5, |v6| apply(v6, |v7| apply(v7, |v8| apply(v8, |v9| apply(v9, |v10| apply(v10, |v11| apply(v11, |v12| apply(v12, |v13| apply(v13, |v14| v14))))))))))))))
	y
}

expect nested14(1.I64) == 1

expect nested14("a") == "a"
