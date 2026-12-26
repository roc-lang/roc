# META
~~~ini
description=Inside a function, an effectful expect! is only misplaced, and an effectful plain expect is reported for its effect
type=snippet
~~~
# SOURCE
~~~roc
Task := [Task].{
	run! : Task => Bool
	run! = |_| True
}

next! : U64 => U64
next! = |n| n + 1

misplaced! : U64 => U64
misplaced! = |n| {
	expect! next!(n) == 2
	n
}

misplaced_method! : U64 => U64
misplaced_method! = |n| {
	expect! {
		task = Task.Task
		task.run!()
	}
	n
}

effectful! : U64 => U64
effectful! = |n| {
	expect next!(n) == 2
	n
}

expect! next!(1) == 2
~~~
