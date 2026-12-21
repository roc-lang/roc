ExpectDiagram := {}

bump : List(I64) -> List(I64)
bump = |xs| xs.map(|x| x + 1)

find : List(I64), I64 -> Try(I64, [NotFound])
find = |xs, n| if xs.contains(n) Ok(n) else Err(NotFound)

nums : List(I64)
nums = [3, 1, 2]

count : I64
count = 2

user : { name : Str, age : I64 }
user = { name: "Sam", age: 30 }

# Nested calls: every intermediate value hangs under the name that made it.
expect bump(nums).len() == 4

# The right side of `and` never ran.
expect find(nums, 7).is_ok() and nums.len() > 5

# A failing `?` ends the diagram where it stopped.
expect find(nums, 3)? + find(nums, 9)? + count == 3

# Only the final expression of a block is diagrammed.
expect {
	doubled = nums.map(|x| x * 2)
	doubled.len() == 4
}

# Each line of a multi-line expression has its own diagram.
expect
	nums
	|> bump()
	|> List.len()
	== 9

# A multi-line record hangs under its closing brace.
expect {
	name: user.name.concat("!"),
	age: user.age + 1,
} == { name: "Sam", age: 30 }

# Only the branch that ran has values.
expect match find(nums, 3) {
	Ok(n) => n + count == 100
	Err(_) => count == 2
}

# The same name written twice is shown twice. A function is not shown, and
# nothing inside one is.
expect nums.map(|x| x + count).len() == nums.len() + nums.len()

# A line too long for the output is broken into pieces, and a value too long
# for its row is cut short.
expect nums.map(|x| x + 1000000000000).concat(nums.map(|x| x + 2000000000000)).concat(nums.map(|x| x + 3000000000000)).len() == 1

# A `?` ahead of the final expression has no diagram.
expect {
	found = find(nums, 9)?
	found == 9
}

# A `?` is marked even when the expect captures no value.
expect Err(NotFound)?

expect count == 2
