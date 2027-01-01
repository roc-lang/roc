# Loops

Loops let you run the same code multiple times, in...well, in a loop.

## `for` Loops

A `for` loop lets you run code on each item in an [iterator](iterators). For example:

```roc
var $sum = 0

for n in 1..<5 {
    $sum = $sum + n
}
```

Here, `1..<5` is a [range](numbers#ranges), which describes the numbers from 1 up to (but not including) 5. Writing `1..=5` instead would include the 5.

A loop body only includes statements; it does not have a final expression. The loop itself evaluates to `{}`.

That includes the last line of the body. If a line in a loop body produces a
value that nothing uses, like `f()` where `f` returns `Bool`, that's a compile-time
error, just as it would be anywhere else in a block. (If you don't need the value,
you can ignore it with `_ = f()`.)

### Iterating over types that have `iter`

`for` can also be used on types that have an
[`iter`](static-dispatch#iteration) method, as long as that method returns an
[`Iter`](../Iter). The loop then calls `next` on the returned iterator.
For example, [`List`](../List) has `List.iter`, so you can do a `for`
loop over a list:

```roc
var $sum = 0

for n in [1, 2, 3, 4] {
    $sum = $sum + n
}
```

This `[1, 2, 3, 4]` code snippet works the same way as the earlier `1..<5` one. The range stores its bounds and produces an iterator when the loop calls its `iter` method; the list's `iter` method also produces an iterator over the same values. The loop then repeatedly calls `next` on that `Iter`.

### Looping backwards

To visit a list's items from last to first, use `List.iter_rev` instead of
`iter`:

```roc
var $visited = []

for n in [1, 2, 3, 4].iter_rev() {
    $visited = $visited.append(n)
}

# $visited is now [4, 3, 2, 1]
```

This reads the list backwards in place. Unlike `List.rev`, it does not build a
reversed copy of the list first. Dictionaries and sets also provide `iter_rev`
to traverse their current iteration order backwards. To reverse values from
another iterator source, first collect them with `List.from_iter`, then call
`iter_rev` on that list.

### Pattern matching in `for`

Whatever you put between `for` and `in` is treated as a [pattern](pattern-matching), meaning (for example) that the item can be destructured inline:

```roc
var $total = 0
for (x, y) in [(1, 2), (3, 4), (5, 6)] {
    $total = $total + x + y
}
```

As usual, you can nest patterns as much as you like, and can use `_` if you don't want to name a pattern:

```roc
var $count = 0
for _ in items {
    $count = $count + 1
}
```

Just like with [assignments](statements#assignment), the pattern you use here must be [exhaustive](pattern-matching#exhaustiveness). For example, the following would give an exhaustiveness error because the loop body couldn't know what value to use for `amount_to_add` if the item was ever `Err` at runtime:

```roc
var $count = 0
for Ok(amount_to_add) in items {
    $count = $count + amount_to_add
}
```

If you can't write an exhaustive pattern-match, you can name the entire iterator item and then use [`match`](pattern-matching#match) on it inside the loop body.

## Looping over Streams with `for!`

A `for!` loop goes through a [`Stream`](iterators#effectful-iteration): a sequence whose items
come from running effects, like reading lines from a file. It works like a `for` loop,
except that it gets each item by calling the stream's effectful `next!` method:

```roc
print_lines! : Stream(Str) => {}
print_lines! = |lines| {
    for! line in lines {
        Stdout.line!(line)
    }
}
```

Getting each item runs an effect, so a `for!` loop can only be used in an
[effectful function](functions#effectful-functions), just like calling a function whose name ends in `!`.

`for!` calls the `stream` method on the value it loops over, so it works on any `Stream`, and also
on any `Iter` (through `Iter.stream`). Everything else about it is the same as a `for` loop:
the pattern between `for!` and `in` must be exhaustive, and `break`, `continue` and `return` work the same way.

A plain `for` loop can't go through a `Stream`, because a `for` loop only gets its items
from pure iterators. (A plain `for` loop can still call effectful functions in its body, though.)

## `while` Loops

A `while` loop repeatedly executes its body while a condition is true:

```roc
var $i = 0
var $sum = 0
while $i < 5 {
    $sum = $sum + $i
    $i = $i + 1
}
```

The condition must evaluate to a boolean value.

### Bounding a `while` Loop

When you don't know exactly how many steps a loop will take, you can give it a budget
using [`Fuel`](../Fuel). For example, this loop takes at most ten steps, even if
`finished` never becomes `True`:

```roc
var $fuel = Fuel.from_u64(10)
var $finished = False
while !$fuel.is_empty() and !$finished {
    $finished = step()
    $fuel = $fuel.decrement()
}
```

`decrement` spends one unit. `consume(n)` spends `n` units, and `consume_at_least_one(n)`
spends one if `n` is zero and `n` otherwise. None of these can go below zero.

With `--experimental-terminator`, Roc checks that the condition requires nonempty fuel
and that every path back to the condition spends at least one unit. `break`, `return`,
and `crash` don't have to spend anything because they leave the loop. A `continue`
goes back to the condition, so fuel has to be spent before reaching it. `consume` alone
isn't enough because it can spend zero.

The condition can't change the fuel. Inside the loop, each update must spend from the
current variable. For example, `$fuel = original.decrement()` could keep giving you
the same amount every time around, so it gives an error even if `original` is what
you initialized `$fuel` with.

### Bounding a `while` Loop by Growing a List

A loop that makes a list longer every time around doesn't need fuel. Lists have a
maximum length, and going past it (or running out of memory first) crashes the
program, so a loop like this one can't run forever:

```roc
var $out = []
while !done($out) {
    $out = $out.append(next_byte($out))
}
```

With `--experimental-terminator`, this is allowed when there's a list variable,
declared with `var` outside the loop, that every path back to the condition makes
longer. The condition doesn't have to mention the list. As with fuel, `break`,
`return`, and `crash` don't have to grow anything, a `continue` has to come after
the growth, and growth inside a nested loop
or a function doesn't count, because those might run zero times. Nothing extra
happens at runtime; the length limit the list already has is what bounds the loop.

These updates grow the list:

- `$out = $out.append(x)` (or `List.append($out, x)`)
- `$out = match $out.append_nonempty_range_within(start, count) { Ok(next) => next, Err(_) => ... }`, where every `Err` branch leaves the loop
- an `if` or `match` whose every branch is one of these or leaves the loop

`append_range_within` isn't on that list, because it gives back the same list when
`count` is zero. That's why `append_nonempty_range_within` exists: it returns
`Err(EmptyRange)` in that case instead, so its `Ok` result is always longer.

An assignment that could make the list shorter, like `$out = []` or
`$out = other_list`, is an error anywhere in the loop, even on a path that already
grew it. Otherwise the loop could empty the list every few iterations and never
reach the limit.

### Bounding a `while` Loop by Counting

A loop that moves an integer variable in one direction every time around doesn't
need fuel either. An integer has a largest and a smallest value, and going past
either with `+` or `-` crashes the program, so a loop like this one can't run
forever:

```roc
var $i = 0
while $i < n {
    total = total_so_far($i)
    $i = $i + 1
}
```

With `--experimental-terminator`, this is allowed when there's an integer variable,
declared with `var` outside the loop, that every path back to the condition either
adds a literal greater than zero to, or subtracts one from. The condition doesn't
have to mention the variable. `break`, `return`, and `crash` don't have to move it,
a `continue` has to come after the update, and updates inside a nested loop or a
function don't count.

Every update of the variable in the loop has to go the same way. A variable that
goes up on one path and down on another could move back and forth forever, and so
could one that's ever set to something else, like `$i = 0`.

Adding an amount that isn't a literal, like `$i = $i + step`, is allowed for unsigned
integers but doesn't count as progress, because `step` could be zero. The wrapping
operations, like `plus_wrap`, aren't allowed here: they don't crash at the
limit, so nothing stops them from going around again. They can bound a loop
another way, which [has its own rules](#bounding-a-while-loop-with-a-wrapping-counter).

### Leaving a `while` Loop Through Its Condition

Setting a variable that the condition tests is another way to leave a loop:

```roc
var $searching = True
var $i = 0
while $searching {
    if is_match($i) {
        $searching = False
    } else {
        $i = $i + 1
    }
}
```

With `--experimental-terminator`, a path that sets `$searching` to `False` here
counts as leaving the loop, the same as `break`, so it doesn't have to spend
fuel, grow a list, or move a counter. The rest of that trip through the body
still runs, and then the condition is false.

This applies to a `Bool` variable that the condition tests directly, as `$flag`
or `!$flag`, on its own or joined to other tests with `and`. Every assignment
to the variable inside the loop has to be the literal that makes its test fail:
`False` for `$flag`, and `True` for `!$flag`. A loop that also sets it back, or
sets it to a computed value like `$searching = is_match($i)`, doesn't qualify.
A variable tested with `or` doesn't qualify either, because the other test can
keep the loop going.

It also applies to a variable the condition compares with a literal, using `==`
or `!=` with the variable on the left and a `Bool` or whole-number literal on
the right:

```roc
var $state = 0
var $i = 0
while $state != 2 {
    if is_match($i) {
        $state = 2
    } else {
        $i = $i + 1
    }
}
```

Every assignment to the variable inside the loop has to be a literal that makes
the test fail. For `$state != 2` that is only `2`. For `$state == 1` it is any
other number.

Code that only runs once the variable has been set this way has left the loop
too. Here the second `if` skips the rest of the round after `$walking` is
cleared, and that skipped side needs no step of its own:

```roc
while $walking {
    if is_match($i) {
        $walking = False
    } else {
    }
    if $walking {
        $i = $i + 1
    } else {
    }
}
```

This applies to an `if` whose whole condition is a test of the variable, in one
of the forms the loop's condition can use. The test doesn't have to be the
same one as the loop's. It only has to settle the loop's: `if $state == 2`
settles `while $state != 2` on both sides, but `if $state != 3` leaves it open
on the side where `$state` isn't `3`.

A loop where every path through the body leaves it needs nothing else.

### Bounding a `while` Loop With More Than One Variable

Different paths through a loop can make progress on different variables:

```roc
var $at = 0
var $found = []
while $at < List.len(lengths) {
    length = List.get(lengths, $at) ?? 0
    if length == 0 {
        $at = $at + 1
    } else {
        $found = List.append($found, length)
        $at = $at + length
    }
}
```

With `--experimental-terminator`, this loop is accepted even though neither
variable makes progress on every path. One path moves `$at` by a literal. The
other appends to `$found`, and its `$at + length` might add zero. That is
enough, because neither variable can ever move back: `$at` only goes up and
`$found` only grows. Each of them can only change so many times, so a loop
that changes at least one of them on every path has to end.

A variable only counts here if every assignment to it in the loop follows the
rules for its kind: checked `+` only or checked `-` only for a counter, and
appends only for a list. One assignment that resets it or wraps it, anywhere in
the loop, takes it out.

### Bounding a `while` Loop With a Nested Loop

A `while True` loop nested inside another `while` loop can make the outer
loop's progress for it:

```roc
var $i = 0
var $runs = 0
while $i < List.len(items) {
    first = List.get(items, $i) ?? 0
    while True {
        $i = $i + 1
        match List.get(items, $i) {
            Ok(item) => if item != first {
                break
            }
            Err(_) => break
        }
    }
    $runs = $runs + 1
}
```

With `--experimental-terminator`, the outer loop here is accepted because of
the `$i = $i + 1` in the nested one. The only way to get past a `while True`
loop is one of its `break`s, and `$i` has gone up before either of them, so
`$i` has gone up by the time `$runs = $runs + 1` runs.

Every `break` of the nested loop has to come after the step. If one path
breaks first, the nested loop doesn't count.

A nested loop with a condition can finish without running its body at all, so
it only counts when its condition is certain to hold the first time:

```roc
var $same = True
while $same {
    $i = $i + 1
    if (List.get(items, $i) ?? first + 1) != first {
        $same = False
    } else {
    }
}
```

Here `$same` was declared `True` on the line before the loop, so the body runs
at least once. This applies when every test in the nested loop's condition
compares a variable with a literal, in the forms described in
[Leaving a `while` Loop Through Its Condition](#leaving-a-while-loop-through-its-condition),
and each of those variables is declared with a literal that passes, in the
`var` statements directly before the loop. Every trip through the nested
loop's body then has to make the step, before the end of the body and before
any `break` or `continue`, since the condition can end the loop after any one
of them.

A nested `for` never counts.

The nested loop still has to be bounded on its own, like every other loop.

### Bounding a `while` Loop With a Wrapping Counter

A counter that wraps can't bound a loop by running out, but it can by
arriving somewhere:

```roc
var $depth = max_depth
while True {
    node = next_node(node)
    $depth = $depth.minus_wrap(1)
    if is_leaf(node) or $depth == 0 {
        break
    }
}
```

Stepping by exactly one takes a variable through every value of its type
before it repeats, so `$depth` has to equal `0` at some point, and the test
right after the step ends the loop when it does. If `max_depth` is `0` the
first step wraps, and the loop runs until `$depth` has come all the way back
around.

With `--experimental-terminator`, this is allowed when:

- Every assignment to the variable in the loop is `plus_wrap(1)`, or every one
  is `minus_wrap(1)`.
- The statement right after each step is an `if` that tests the variable with
  `==`, alone or joined to other tests with `or`.
- The value it's compared with is a literal or a name defined outside the
  loop, so it can't change from one trip to the next.
- Every path through that `if`'s body leaves the loop, with `break`, `return`,
  `crash`, or by
  [setting a variable its condition tests](#leaving-a-while-loop-through-its-condition).

A step inside a nested loop or a function doesn't count.

## `break` Statement

`break` exits the innermost loop immediately:

```roc
var $sum = 0
for i in [1, 2, 3, 4, 5] {
    if i == 4 {
        break
    }
    $sum = $sum + i
}
# $sum is 6 (1 + 2 + 3, loop exits before 4)
```

In nested loops, `break` only exits the innermost loop:

```roc
var $result = 0
for i in [1, 2, 3] {
    for j in [10, 20, 30] {
        if j == 20 {
            break  # only exits inner loop
        }
        $result = $result + j
    }
}
```

## `continue` Statement

`continue` skips the rest of the current iteration and moves on to the next one:

```roc
var $sum = 0
for i in [1, 2, 3, 4, 5] {
    if i == 4 {
        continue
    }
    $sum = $sum + i
}
# $sum is 11 (1 + 2 + 3 + 5, skipping 4)
```

In a `for` loop, the next iteration starts with the next item. In a `while` loop, it starts by
checking the condition again:

```roc
var $n = 0
var $odds = 0
while $n < 10 {
    $n = $n + 1
    if $n % 2 == 0 {
        continue
    }
    $odds = $odds + 1
}
# $odds is 5
```

Like `break`, `continue` only affects the innermost loop, and using it outside a loop gives a
compile error.

Loops are typically used for [variable reassignment](statements#reassignment) or for calling [effectful functions](functions#effectful-functions).

## Infinite Loops

A `while` loop whose condition is `True` will keep running until something inside it
exits the loop, such as a [`break`](#break-statement) or a [`return`](statements#return):

```roc
var $n = 1

while True {
    $n = $n * 2

    if $n > 100 {
        break
    }
}

# $n is now 128
```

This is useful when the condition for exiting the loop is easiest to check in the middle of
the loop body, rather than at the beginning.

If nothing ever exits the loop, it will run forever. For example, a server might have a loop
that waits for a request, handles it, and then goes back to waiting for the next request.

⚠️ A loop that runs forever during [compile-time evaluation](compile-time) will currently hang the compiler, as
noted in [Pure Functions](functions#pure-functions). Improvements to this behavior are planned for after 0.1.0.

## Performance

A `for` loop over a list or a range compiles to the same kind of loop you'd write by hand in C:
a counter that goes up by one each time. No iterator gets allocated on the heap, and there's no
function call per item. This is also true when the loop goes over a chain of
[iterator](iterators) operations, like `for n in list.iter().map(double).keep_if(is_big)`. The
compiler combines the whole chain into one loop, which does the mapping and filtering for each
item as it goes, without building any intermediate lists.

`while` loops compile to ordinary loops too, and since [variables](naming#variables-with-var) are
just names for values, reassigning them in a loop doesn't allocate anything by itself.

Building up a list in a loop is fast when the list is unique, because each `append` can add to the
list in place:

```roc
squares = |count| {
    var $list = List.with_capacity(count)

    for n in 0..<count {
        $list = $list.append(n * n)
    }

    $list
}
```

Since `$list` holds the only reference to the list, each `append` just writes the new element
into the list's existing memory. When the list runs out of room, `append` gets more memory (with
room to spare, so this doesn't happen on every append). Starting with
[`List.with_capacity`](../List#with_capacity) means it never runs out of room in this loop, since
the loop knows how many elements it'll add.
