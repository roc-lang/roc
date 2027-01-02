# Changelog

## 0.2.0

This release fixes hundreds of reported bugs.

### New

- **`expect!` for tests that run effects.** A top-level `expect!` is a test that can
  call effectful functions:

  ```roc
  greet! = |name| {
      greeting = "Hello, ${name}!"
      echo!(greeting)
      greeting
  }

  expect! greet!("Sam") == "Hello, Sam!"
  ```

  `roc test` runs each `expect!` in a process of its own, so a crash in one test
  can't take the others down. `roc test --pure=only` runs only plain `expect`s,
  `--pure=excluded` runs only `expect!`s, and the default runs both. A platform
  opts in by providing an isolated host, and code tested without a platform uses
  the same built-in host that provides `echo!`. See
  [`expect!`](docs/langref/statements.md#effectful-expect) and
  [Isolated Hosts](docs/langref/modules.md#isolated-hosts).

- **`roc repl` loads a root module and runs effects.** `roc repl path/to/file.roc`
  starts a session with that file loaded, and plain `roc repl` loads `main.roc` if
  the current directory has one. The file's definitions, its packages and its
  platform are available at the prompt, and effectful functions run when you call
  them:

  ```
  $ roc repl main.roc
  » import pf.Stdout
  imported `Stdout`
  » Stdout.line!("blah")
  blah
  ```

  Running a platform's effects needs the same isolated host as `expect!`. `echo!`
  is available in sessions that have no platform. See
  [The REPL](docs/langref/repl.md).

- **Var update calls.** `$x->f(args)` calls a method on a `var` and stores the
  result back in it. On a line by itself, it means `$x = $x.f(args)`:

  ```roc
  var $names = []
  $names->append("Sam")
  ```

  Used as a value, the method returns a pair, and the call stores the pair's
  second element in the `var` and evaluates to the first:

  ```roc
  byte = $seed->u8() # Same as `(byte, $seed) = $seed.u8()`
  ```

  A `?` right after the call applies before anything is stored, so the `var`
  keeps its value when the method returns `Err`. The warning for calling a method
  on a `var` and throwing away the updated copy now suggests the `->` form. See
  [Var Update Calls](docs/langref/statements.md#var-update-calls).

- **Non-exhaustive nominal tag unions.** A nominal tag union can end with `..` to
  say its author may add tags later. Every `match` on it then needs a branch for
  tags it doesn't list yet:

  ```roc
  Origin := [ListMap, IterMap, ..]

  describe : Origin -> Str
  describe = |origin| match origin {
      ListMap => "list map"
      IterMap => "iter map"
      _ => "something else" # Required, even though every tag has a branch.
  }
  ```

  See [Non-Exhaustive Tag Unions](docs/langref/tag-unions.md#non-exhaustive-tag-unions).

- **Failing tests show their intermediate values.** When a top-level `expect` fails,
  `roc test` now draws the values that went into it, and marks the parts that never
  ran:

  ```
  expect {
      prices = [3, 4]
      total(prices) == 8 and prices.len() == 2
      |     |       |    |   ~~~~~~~~~~~~~~~~~
      7.0   |       |    |   (not evaluated)
            |       |    False
            |       False
            [3.0, 4.0]
  }
  ```

  Passing tests pay nothing for this: only the tests that failed are compiled a
  second time with recording turned on, and rerun.

- **Interrupting a build or test run says what was still running.** When Ctrl+C
  (or SIGTERM, SIGHUP or SIGQUIT) stops a `roc` command while it compiles or runs
  tests, it first lists the work that was still in progress, longest-running
  first, so a compile-time constant that never finishes or a test that hangs is
  easy to find:

  ```
  roc received SIGINT while running this, longest-running first:

    38.2s  compile-time evaluation of `table` at src/Data.roc:41:1
           | table = build_table(0)
  ```

  Nothing is printed when nothing was in progress, and nothing once the program
  Roc built is running, since the signal is then the program's to handle. On
  macOS and the BSDs, Ctrl+T prints the same list and lets the command keep
  going.

- **New builtins.**
  - `List.tally` counts how many times each distinct item occurs:
    `["a", "b", "a"].tally()` is a `Dict` holding `("a", 2)` and `("b", 1)`.
  - `Try.join_map` and `Try.join_map!` chain a function that returns a `Try` onto an
    `Ok`, and `Try.join` flattens a `Try` nested inside another.
  - `Iter.join_map` turns each item into an iterator and yields all of their items
    in order. Unlike folding `Iter.concat` over a list, each item costs the same
    however many pieces there are.
  - `Iter.empty` is an iterator with no items, and `List.cycle` repeats a list's
    items forever.

- **Header words are ordinary names outside the header.** `app`, `exposes`, `hosted`,
  `module`, `package`, `packages`, `platform`, `provides`, `requires` and `targets`
  only mean something in a file's header. Everywhere else you can now use them as
  names, as in `targets = [1, 2, 3]` or `rec.package`.

- **`where` clauses on a rest variable** can now require a method of any shape. For
  example, `rest.encoder_for : fmt -> (rest, st -> Try(st, []))` requires the whole
  record ending in `..rest` to be encodable.

- **Cross-compiling to OpenBSD.** `roc build --target=x64openbsd` now works for apps on
  the built-in platform.

- **Unwind tables everywhere.** Every backend and every way of linking now emits
  unwind tables for Roc code, so profilers and debuggers can walk through Roc
  frames, and exceptions thrown by a C++ or Rust host can pass through them.

- **`roc bump` knows when the old release no longer compiles.** It now requires a major
  version bump in that case instead of failing.

- **`roc docs --serve --port=<N>`** now chooses the port the docs server listens on.

- **`roc glue` is documented** in the language reference. See
  [Glue](docs/langref/platforms.md#glue).

### Breaking Changes

- **`->` is no longer a pipe.** `->` in an expression now only means a var update
  call. Write `value |> f(arg)` where you used to write `value->f(arg)`.

- **Hosted functions need a source for result type variables.** If a type
  variable appears in what a hosted function returns, the host has to be able to
  get a value of that type from the function's arguments. So
  `take! : Str => Box(a)` is now an error at compile time, while
  `take! : Box(a) => Box(a)` is still allowed. This only affects platform
  authors. See [Hosted type modules](docs/langref/modules.md#hosted-type-modules).

- **Functions can't close over a `var`.** Using a `$variable` inside a nested function
  that didn't declare it is now an error. Assign its value to a constant first (such as
  `count = $count`), and use the constant inside the function. See
  [`var` keyword](docs/langref/naming.md#var-keyword).

### Better Error Messages

- A name that isn't in scope now suggests the closest one that is: "Did you mean `up`?"
- An effect error now shows what makes the function effectful, instead of only saying
  that it is.
- A type mismatch caused by a `match` that closed a tag union now shows that `match`.
- When a type can't derive `to_hash` or `is_eq`, the error now names the type inside it
  that's missing the method, instead of blaming the outer type.
- A missing imported file is now an ordinary "module not found" error at the `import`
  line. It used to abort the whole check and hide every other error in the project.
- A crash or failed `expect` during compile-time evaluation is now reported at
  the definition that was being evaluated, and then shows where it happened.
- A missing parser or encoder method is now reported at the call that needs it, not
  where the value was created.
- JSON parsing errors now say what was expected and what was found.
- An unused record field written in shorthand now suggests `x: _x`.
- Parse errors in a header now point at the token the parser couldn't accept, not at
  the header's first word.
- Syntax errors no longer end with a redundant "I found ___ here" note.

### Performance

The numbers below come from the measurements made for each change, on real
projects where it says so.

**The compiler**

- Unpacking a downloaded package is now about 10 times faster: `basic-cli` takes 0.3
  seconds instead of 3.
- Finished types are now shared between uses instead of copied. Cold dev builds of a
  GUI app got about 16% faster and a Postgres client about 7% faster, with peak
  memory 1-9% lower.
- The platform's host is now linked while the app is still being checked, which makes
  cold dev builds of small and medium apps roughly 9-18% faster.
- Peak memory is lower: once a module is checked, its type store is now compacted
  to keep only the types something can still reach. On real projects, 27-92% of them
  were unreachable.
- `--opt=speed` and `--opt=size` builds of large apps now do multithreaded code
  generation.
- Cached modules are smaller on disk, and have a faster consistency check.

**Programs Roc compiles**

- Many more list operations now happen in place instead of copying the list. Adding
  to a list or changing one of its items no longer copies it just because an item
  you read from it earlier is still in use, or because the list is a field of a
  record that some function borrowed. `List.keep_if`, `List.keep_oks`,
  `List.keep_errs`, `List.rev` and `List.insert` now work in place on a list
  nothing else is using, and `Dict.update` now hands its callback the stored value
  itself instead of a copy.
- List literals now build their items directly in the list's allocation.
- In optimized builds, a large value that a function builds and returns is now
  built directly in the caller's storage instead of being copied there.
- Division by a constant, `Dec` multiplication by a literal, and 128-bit
  multiplication of operands that fit in 64 bits are now all much cheaper (the last is
  about 6 times faster).
- Dev builds now keep numbers in registers instead of storing and reloading them.
- A loop over a constant list now compiles like the unrolled code.
