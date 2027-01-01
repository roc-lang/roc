# Statements

Statements are run as soon as they are encountered at runtime.
They do not [evaluate](expressions#evaluation) to a [value](expressions#values).

## `=` (assignment) {#assignment}

An _assignment statement_ gives a name to a [value](expressions#values) inside the current scope.

```roc
answer = 42
```

The name an assignment gives must be a valid Roc [lowercase name](naming#lowercase-names).

### Type Annotations {#type-annotations}

You can put a [type annotation](types#type-annotations) on the line before an assignment,
using the same name followed by `:` and a type:

```roc
answer : U64
answer = 42
```

This works the same way at the top level of a module and inside a function body. The
annotation is optional; without it, the compiler [infers](types) the type. With it, you get a
compile-time error if the value doesn't have that type, which is useful both as
documentation and for getting errors reported where you meant something to be a certain type,
rather than wherever the mismatch happens to show up later.

### Pattern matching in assignments {#assignment-patterns}

You can use [pattern matching](pattern-matching) in assignments to do things like destructuring:

```roc
(x, y) = (1.1, 2.2)
```

The pattern you use here must be [exhaustive](pattern-matching#exhaustiveness). For example, the following gives an exhaustiveness error because it doesn't specify what to do if `list.first()` returns an `Err` instead of `Ok`:

```roc
first_item : List(U64) -> U64
first_item = |list| {
    Ok(item) = list.first() # ERROR! list might be empty.
    item
}
```

If you can't write an exhaustive pattern-match, you can use [`match`](pattern-matching#match) instead of an assignment.

The exception is a value that's [computed at compile time](compile-time#patterns-on-compile-time-values). The compiler already knows that value, so the pattern only has to match it:

```roc
Ok(first_prime) = List.first([2, 3, 5, 7]) # Allowed, because the list isn't empty.
```

### Assignment Order {#assignment-order}

Assignments inside expressions can only reference names that were assigned earlier in scope.
For example, this would be an error:

```roc
foo({
    y = z + 1
    z = 5

    z + 1
})
```

However, at the top level of a module, assignments can reference each other
regardless of declaration order:

```roc
x = y + 1
y = 5
```

### Assignment Cycles {#assignment-cycles}

Top-level assignments can only mutually reference each other if they are all assigning to functions.
This gives an error at compile time:

```roc
x = y + 1
y = x + 1
```

(If it did not give an error at compile time, it would either crash or loop infinitely at runtime.)

In contrast, this gives no error because all the assignments in the cycle are assigning to functions:

```roc
x = |arg| if (arg >= 1) y(arg + 1) else 0

y = |arg| if (arg <= 9) x(arg + 1) else 0
```

### Reassignment with `var` {#reassignment}

Reassigning to an existing name is only allowed when the name was declared with
[`var`](naming#var-keyword). This is allowed:

```roc
var $foo = 0
$foo = 1
```

However, this gives a [shadowing](naming#shadowing) warning:

```roc
foo = 0
foo = 1
```

Calling a method on a `var` doesn't change it. A method like `List.append` returns
an updated copy, so to update the `var`, you reassign it to that copy:

```roc
var $names = []
$names = $names.append("Sam")
```

A [var update call](#var-update-calls), `$names->append("Sam")`, is a shorter way to
write that.

An [`expect`](#expect) cannot reassign a `var` declared outside of it. (See
[control flow and variables inside `expect`](#expect-control-flow).)

Only an assignment with `=`, or a [var update call](#var-update-calls), changes a
`var`. A [`match`](pattern-matching) branch
pattern or a [`for`](loops) pattern can't bind a `var` at all, so this gives an
error at compile time:

```roc
var $latest = ""

for $latest in names { # Error: a for pattern can't bind a var
    …
}
```

That's because a pattern there looks like it might change the `var` but doesn't
read like an assignment, so it's not obvious whether the `var` changes. Bind an
ordinary name in the pattern, and assign it to the `var` with `=` if you want the
`var` to change:

```roc
var $latest = ""

for name in names {
    $latest = name
}
```

### Var Update Calls (`->`) {#var-update-calls}

A _var update call_ is a shorter way to call a method on a `var` and store the
result back in it. `$names->append("Sam")` means the same thing as
`$names = $names.append("Sam")`:

```roc
var $names = []
$names->append("Sam")
$names->append("Lee") # $names is now ["Sam", "Lee"]
```

Calling the method with `.` instead of `->`, as in `$names.append("Sam")` on a line
by itself, gives a warning suggesting `$names->append("Sam")`, because the updated
copy is thrown away and `$names` stays the same.

Some methods return two things: a result, plus an updated copy of the value they
were called on. When you use a var update call as a value, rather than as a statement
on its own, the method has to return a pair like that. The call stores the pair's
second element in the `var` and evaluates to the first element:

```roc
Counter := { count : U64 }.{
    next : Counter -> (U64, Counter)
    next = |{ count }| (count, { count: count + 1 })
}

count_three = |counter| {
    var $counter = counter
    first = $counter->next()  # Same as `(first, $counter) = $counter.next()`
    second = $counter->next()
    third = $counter->next()

    [first, second, third]
}
```

The updated copy is always the pair's second element, so any method that follows
that convention works with `->`, and you can tell what a call stores without looking
up the method.

A var update call is a statement when it's an entire statement in a block or loop
body, including the last line of a block. (A block that ends in one has the value
`{}`, just like a block that ends in a reassignment.) Everywhere else—on the right
side of `=`, as a function argument, inside parentheses, and so on—it's a value.
Using the wrong form gives a type mismatch at compile time, which suggests the other
form:

```roc
skip_one : Counter -> Counter
skip_one = |counter| {
    var $counter = counter
    $counter->next() # Error: next returns a pair, which isn't a Counter

    $counter
}
```

#### `?` After a Var Update Call

A [`?`](operators#-unwrap-if-ok-early-return-if-err) written right after a var update
call applies to the method's result before anything is stored. If the method returns
`Err`, the `?` returns early and the `var` keeps its value:

```roc
var $stack = stack
$stack->checked_push(item)? # Same as `$stack = $stack.checked_push(item)?`
top = $stack->pop()?        # Same as `(top, $stack) = $stack.pop()?`
```

The same goes for `? handler`, as in `$stack->checked_push(item) ? |_| StackFull`.
To apply `?` to the call's value instead, wrap the call in parentheses:
`($stack->pop())?`.

Effectful methods work the same way: `$app->perform!()` calls `perform!` and stores
its result in `$app`.

#### What a Var Update Call Can't Do

The left side of `->` must be a `var`. A name that isn't one, or a record field,
gives an error at compile time:

```roc
names = []
names->append("Sam") # Error: names is not a var

var $config = { names: [] }
$config.names->append("Sam") # Error: can't update a record field with ->
$config = { ..$config, names: $config.names.append("Sam") } # Fine
```

The right side must be one method name followed by its arguments. A var update call
covers exactly one method call, plus an optional `?`, so nothing else can follow it:

```roc
total = $counter->next().to_str() # Error: name the result first
```

By design, there's no way to chain var update calls. In `$x->f()->g()`, it would be
unclear whether `g` is called on the updated `$x` or on what `f` returned, and either
reading would surprise someone. Giving the result a name first makes it clear:

```roc
first = $counter->next()
label = first.to_str()
```

`->` has no other meaning in an expression. To pass a value to a function, use the
[pipe operator `|>`](operators#-pipe).

A var update call is a reassignment, so every rule for reassigning a `var` applies to
it. A nested function can't update a [variable it didn't declare](naming#var-keyword),
and an `expect` can't update a variable declared outside of it (see [control flow
and variables inside `expect`](#expect-control-flow)).

## `import` {#import}

The `import` statement imports a [type](types) into scope from a [type module](modules#type-modules).

```roc
import Color
import json.Parser
```

See [`import` statements](modules#import-statements) for details on how imports work.

### `import` with `exposing` {#import-exposing}

Adding `exposing` and a list of names to an `import` brings those associated items of the
imported type into scope directly, so they can be used without the type's name in front:

```roc
import Color exposing [to_str, all]

red_str = to_str(Red) # instead of Color.to_str(Red)
```

The type itself is still imported as usual, so `Color.to_str` also continues to work.

### Renaming Imports with `as` {#renaming-imports}

Adding `as` and an [uppercase name](naming#uppercase-names) to an `import` makes the imported type
available under that name instead of its original name:

```roc
import json.Parser as JsonParser

parser : JsonParser
```

This is useful when two imported types would otherwise have the same name, or when a name is
long and used often.

### Importing non-Roc files {#importing-non-roc-files}

An `import` can also bring the contents of an arbitrary file into scope, by giving the file's path
as a string, then `as`, then a name and a type:

```roc
import "config.json" as config_text : Str
import "logo.png" as logo_bytes : List(U8)
```

The path is relative to the `.roc` file containing the `import`. The file is read at compile time,
and its contents are embedded in the compiled program as a constant, so the program doesn't need
to read the file at runtime (and the file doesn't need to exist when the program runs).

The type must be either `Str` or `List(U8)`:

- `Str` gives the file's contents as a string. It's a compile-time error if the file isn't valid UTF-8.
- `List(U8)` gives the file's raw bytes, which works for any file, including binary files such as images.

It's a compile-time error if the file can't be found.

## `dbg` {#dbg}

The `dbg` statement prints the value of an expression, for debugging purposes:

```roc
total = price * quantity
dbg total
```

When this runs, it prints something like `[dbg] 42` to the program's standard error. The value is
printed using [`Str.inspect`](../Str#inspect), so `dbg` works on values of any type which has an
inspect representation (including the `to_inspect` method described in
[static dispatch](static-dispatch#well-known-methods)).

`dbg` can be used anywhere statements can appear, including inside [pure functions](functions#pure-functions).
This is allowed because `dbg` output is only for the programmer, so program behavior never depends on it.

`dbg` statements that run during [compile-time evaluation](compile-time) print their output when
the program is compiled (for example, during `roc check` or `roc build`), rather than when the compiled
program runs. `dbg` statements that run at runtime print their output each time they run.

`dbg` is intended for temporary debugging, so building an optimized program (which is what `roc build`
does by default) gives a warning for each `dbg` statement it contains.

## `expect` {#expect}

The `expect` statement states that a [`Bool`](../Bool) expression should evaluate to `True`.
It can be used for tests, and for checking assumptions at runtime.

### Top-level `expect`

An `expect` at the top level of a module is a test:

```roc
double = |n| n * 2

expect double(21) == 42
```

Top-level `expect`s are run by the `roc test` command, which reports how many passed and failed.

`roc test` runs the top-level `expect`s in the given module and in every module it imports (including
modules in packages that are imported through a filesystem path, but not packages downloaded
from a URL, since those `expect`s are the responsibility of the package's author).

Inside a top-level `expect`, the [`?` operator](operators#-unwrap-if-ok-early-return-if-err) causes
the `expect` to fail if its expression evaluates to an `Err`, rather than returning early from a function.

If running a top-level `expect` reaches code that has a compilation error (such as a type
mismatch), `roc test` counts that `expect` as a compiler error rather than as passed or failed. This
applies even when the error is only reached indirectly, for example inside a function the `expect`
calls, or inside a method that `==` or a [parser](parsers) calls. An `expect` that calls a function
containing an error, but never reaches the part with the error, runs as usual. The error itself is
reported once. See [Code With Errors](compile-time#code-with-errors).

### Expect Failure Diagrams {#expect-failure-diagrams}

When a top-level `expect` fails, `roc test` prints the expect's source with a value drawn
under each part of the expression that produced one, so you can see which part came out wrong.
Given these definitions:

```roc
nums = [3, 1, 2]
count = 2
bump = |xs| xs.map(|x| x + 1)
find = |xs, n| if xs.contains(n) Ok(n) else Err(NotFound)
```

`expect bump(nums).len() == 4` fails with:

```text
expect bump(nums).len() == 4
       |    |     |     |
       |    |     3     False
       |    [3, 1, 2]
       [4, 2, 3]
```

Only the expression whose value decides the expect is diagrammed: the expect's body, or, when
the body is a block, the block's final expression (recursively). When that expression is an
`if` or `match`, its condition and every branch's final expression are diagrammed too.

Code that didn't run has no value to show, so it's marked `(not evaluated)` instead. That
happens to the right side of an `and` or `or` that short-circuited, and to the branches of an
`if` or `match` that weren't taken; only the branch that ran has values:

```text
expect find(nums, 7).is_ok() and nums.len() > 5
       |    |        |       |   ~~~~~~~~~~~~~~
       |    |        False   |   (not evaluated)
       |    [3, 1, 2]        False
       Err(NotFound)
```

When a [`?`](operators#-unwrap-if-ok-early-return-if-err) returns an `Err`, the diagram stops
there, marking the `?` and the rest of the expression:

```text
expect find(nums, 3)? + find(nums, 9)? + count == 3
       |    |           |    |       ^ ~~~~~~~~~~~~
       |    [3, 1, 2]   |    |       (returned Err here; rest not evaluated)
       Ok(3)            |    [3, 1, 2]
                        Err(NotFound)
```

Number, string and character literals, bare tags, and functions aren't drawn, because the
source already shows what they are. A value is shown on one line, and one too wide for the
output is cut short with `…`.

Only top-level `expect`s are diagrammed. An [inline `expect`](#inline-expect) reports that it
failed, but doesn't draw a diagram.

### `expect!` {#effectful-expect}

A top-level `expect` can't call [effectful functions](functions#effectful-functions). An
`expect!` can:

```roc
greet! = |name| {
    greeting = "Hello, ${name}!"
    echo!(greeting)
    greeting
}

expect! greet!("Sam") == "Hello, Sam!"

expect! {
    greeting = greet!("Ada")
    greeting.starts_with("Hello")
}
```

Other than being allowed to run effects, an `expect!` is a test like any other top-level `expect`.
It has to evaluate to a [`Bool`](../Bool), [`?`](operators#-unwrap-if-ok-early-return-if-err)
makes it fail when its expression is an `Err`, and a failure draws the same
[expect failure diagram](#expect-failure-diagrams) as an `expect`.

Only `roc test` runs an `expect!`. `roc check`, `roc build`, and `roc run` check that it compiles,
and then leave it out of the program. Nothing in it ever runs at compile time.

Each `expect!` runs in a separate [process](https://en.wikipedia.org/wiki/Process_(computing)) of
its own. That means one test can't see what another one did to memory the host manages, and a
test that crashes takes down only itself. It doesn't isolate anything outside the process: if two
tests write to the same file, they're both writing to the same file, and `roc test` runs several
tests at once (as many as its `--jobs` flag allows).

Whatever a passing `expect!` writes to stdout or stderr is discarded. When one fails, what it
wrote is shown right above its failure report, along with any [`dbg`](#dbg) output.

Since effects take time and tests of pure functions usually don't, `roc test` has a `--pure` flag
for choosing which tests to run:

- `--pure=included` runs both `expect` and `expect!`. This is the default.
- `--pure=only` runs only `expect`.
- `--pure=excluded` runs only `expect!`.

An `expect!` is only allowed at the top level. This gives an error at compile time:

```roc
main! = |_args| {
    expect! 1 == 1 # ERROR! An expect! can only be written at the top level of a module.
    echo!("Hello, World!")
    Ok({})
}
```

That's because the only thing that runs an `expect!` is `roc test`, and a function body runs
wherever the function gets called. A plain `expect` is the one that goes inside function bodies.

Running effects in a test needs the platform's cooperation, because the platform's host is what
implements those effects. A platform opts in by providing an
[isolated host](modules#isolated-hosts). If your app's platform hasn't done that, writing an
`expect!` gives a compile-time error from every command (rather than a test that silently never
runs). A module that's tested without any platform, like a [type module](modules#type-modules) in a
package, runs its `expect!`s using the same built-in host that provides `echo!`.

An isolated host is also what lets [`roc repl`](repl#running-effects) run a platform's effects at
its prompt.

### Inline `expect`

An `expect` inside a function body checks an assumption each time that code runs:

```roc
withdraw = |balance, amount| {
    expect amount <= balance

    balance - amount
}
```

If an inline `expect`'s condition evaluates to `False`, the failure is reported, and then
the program continues running as if the `expect` had not been there. (Unlike
[`crash`](#crash), a failed `expect` does not stop the program.) Exactly how the failure is
reported is up to the platform.

When an inline `expect` fails during [compile-time evaluation](compile-time), the report points
at the definition whose evaluation failed the `expect`. If the `expect` is in a function that
definition called, the report then shows the `expect` that failed:

```roc
checked_width = |w| {
    expect w < 100

    w
}

too_wide = checked_width(200)
```

Here the report points at `too_wide = checked_width(200)` first, and then at `expect w < 100`.

Inline `expect`s are for catching bugs during development, so they are omitted from optimized
builds (such as the default for `roc build`). As such, programs should never depend on
an `expect` running.

### Control flow and variables inside `expect` {#expect-control-flow}

Since programs should never depend on an `expect` running, an `expect` cannot change where
the program goes next. These give a compile error when used directly inside an `expect`:

- [`return`](#return), in both top-level and inline `expect`s
- [`break`](#break) or [`continue`](#continue) in a loop that's outside the `expect`, in both top-level and inline `expect`s
- the [`?` operator](operators#-unwrap-if-ok-early-return-if-err), in inline `expect`s
  (in top-level `expect`s, it makes the `expect` fail instead, as described above)

These rules don't apply inside a function defined within the `expect`, since leaving that
function doesn't leave the `expect`. Similarly, `break` and `continue` are allowed inside a loop that's
written within the `expect`:

```roc
expect {
    parse = |str| {
        n = U64.from_str(str)?  # Fine: returns early from `parse`, not from the `expect`
        Ok(n * 2)
    }

    parse("21") == Ok(42)
}
```

For the same reason, an `expect` cannot change a variable declared outside of it. Reassigning
one inside an `expect` gives a compile error, but variables declared inside the `expect` can be
reassigned freely:

```roc
withdraw = |balance, amount| {
    var $remaining = balance

    expect {
        $remaining = $remaining - amount  # Error: `$remaining` was declared outside this `expect`
        $remaining >= 0
    }

    expect {
        var $left = balance
        $left = $left - amount  # Fine: `$left` was declared inside this `expect`
        $left >= 0
    }

    $remaining - amount
}
```

## `return` {#return}

The `return` statement immediately exits a function, returning the given value.

```roc
my_func = |arg| {
    if arg == 0 {
        return 0

        # This line will never be reached.
    }

    arg - 1
}
```

Code written after a `return` in the same block can never run, so the compiler gives
a warning for it. The same goes for code after an `if` or `match` where every branch
returns, and code after a [`crash`](#crash), [`break`](#break) or [`continue`](#continue).

```roc
my_func = |arg| {
    return 0

    arg - 1 # This gives a warning.
}
```

## `break` {#break}

The `break` statement immediately exits the innermost `for` or `while` loop. See [loops](loops#break-statement) for details.

## `continue` {#continue}

The `continue` statement skips the rest of the current iteration of the innermost `for` or `while` loop. See [loops](loops#continue-statement) for details.

## `crash` {#crash}

A `crash` statement crashes the running application. All code following the `crash`
becomes unreachable and will not be executed. Code written after a `crash` in the same
block gives a warning, just like code after a [`return`](#return).

```roc
if some_condition {
    crash "There is no way this program could possibly continue."
}

# This line will never be reached if `some_condition` was `True`
```

What happens after a `crash` is determined by the platform. Some may gracefully recover
and have some way of continuing the process, but others may terminate the process immediately.

## Block Statements {#block-statements}

A _block statement_ is a group of statements which has its own scope, so
anything [assigned](#assignment) in it can't be accessed outside the block.

It's different from a [block expression](expressions#block-expressions) in that
a block statement does not have an expression at the end. A common block
statement is one that does an early `return` in a conditional branch:

```roc
if foo {
    …
} else {
    bar = …

    return bar
}
```

Having a single statement in a block statement is allowed:

```roc
if foo {
    …
} else {
    return bar
}
```
