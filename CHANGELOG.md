# Changelog

## 0.1.1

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
  `roc test` draws the values that went into it, and marks the parts that never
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

- **`where` clauses on a rest variable** can require a method of any shape. For
  example, `rest.encoder_for : fmt -> (rest, st -> Try(st, []))` requires the whole
  record ending in `..rest` to be encodable.

- **Cross-compiling to OpenBSD.** `roc build --target=x64openbsd` works for apps on
  the built-in platform.

- **Unwind tables everywhere.** Every backend and every way of linking now emits
  unwind tables for Roc code, so profilers and debuggers can walk through Roc
  frames, and exceptions thrown by a C++ or Rust host can pass through them.

- **`roc bump` knows when the old release no longer compiles.** It requires a major
  version bump in that case instead of failing.

- **`roc docs --serve --port=<N>`** chooses the port the docs server listens on.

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

- **Digit separators need a digit on both sides.** `1__0`, `1_`, `0x_10` and `0_x10`
  are now errors. They used to compile as if the underscores weren't there, except
  `0_x10`, which evaluated to `0`.

- **A record pattern's `..rest` is always a record.** Using it as anything else, as
  in `rest + 1` or `rest == "x"`, is now a type error.

- **A single pattern in parentheses is that pattern.** `(x)` and `Ok((x))` used to be
  read as a tuple with one item, which nothing could match. `|(x)| x + 1` now takes
  a number.

- **`Dec.abs_diff` crashes on overflow** instead of returning a negative number, for
  example in `Dec.abs_diff(Dec.lowest, 0)`.

- **Stray words in a type's associated block are reported.** Something like
  `Hello :: {}.{ some stray words num = 3 }` used to pass `roc check` silently.

### Better Error Messages

- A name that isn't in scope suggests the closest one that is: "Did you mean `up`?"
- An effect error shows what makes the function effectful, instead of only saying
  that it is.
- A type mismatch caused by a `match` that closed a tag union shows that `match`.
- When a type can't derive `to_hash` or `is_eq`, the error names the type inside it
  that's missing the method, instead of blaming the outer type.
- A missing imported file is an ordinary "module not found" error at the `import`
  line. It used to abort the whole check and hide every other error in the project.
- A crash or failed `expect` during compile-time evaluation is reported at the
  definition that was being evaluated, and then shows where it happened.
- A missing parser or encoder method is reported at the call that needs it, not
  where the value was created.
- JSON parsing errors say what was expected and what was found.
- An unused record field written in shorthand suggests `x: _x`.
- Parse errors in a header point at the token the parser couldn't accept, not at
  the header's first word.
- Syntax errors no longer end with a redundant "I found ___ here" note.

### Notable Fixes

Hundreds of bugs were fixed in this release. These are the ones most likely to
have affected you:

- A false type mismatch on code like
  `Ok(ids) = str.split_on(",").map_try(U64.from_str)`.
- Record fields with defaults were dropped when a record literal got its type
  through an alias, a method wrapper, or a later use.
- Many compiler crashes on programs that contain a type error. Code whose types
  reach an error is now found in one place once checking finishes, so the error is
  reported and the build goes on.
- Type checking could hang on a type that is recursive without being named when it
  needed equality or hashing, for example as a dictionary key. Exhaustiveness
  checking could take exponential time on a `match` over many columns.
- A closure could stop the function around it from being generic.
- `roc test` crashed with an internal error on a platform's `main.roc` that
  contains an `expect`.
- The REPL crashed on every input after you defined a value named `main`.
- `roc fmt` dropped the space after `=` in some definitions, and `roc fmt --stdin`
  could overwrite the start of a file that stdout was appending to.
- Dev executables for FreeBSD and NetBSD segfaulted at startup.
- Windows builds of an app with no platform lost their `.exe` extension.
- `--opt=speed` crashed on a derived parser or encoder for a type with 256 or more
  tags or fields.
- Skipping a deeply nested field that a JSON parser ignores could overflow the
  stack.
- Several memory-safety bugs in compiled programs: a double free in recursive tail
  calls, a use-after-free when a loop writes a variable back to itself, and memory
  corruption when `dbg` reached a custom `to_inspect` with no annotation.
- `roc glue` could hang, or mix up types that share a name.
- The language server reported wrong positions in files with Windows line endings,
  offered completions from a stale build, and didn't treat the workspace folder as
  the package root.

### Security

- Downloaded packages are extracted into a staging directory and only moved into
  the cache once they're complete, and a download never follows a redirect from
  HTTPS to HTTP.
- `Crypto` digests are compared in constant time.
- Allocation sizes for collections are checked for overflow, in the builtins and in
  the code `roc glue` generates for hosts.
- The `roc docs --serve` server only listens on the loopback interface and checks
  the `Host` header of each request.
- A file path handed to the linker can no longer be read as a linker option or a
  response file.

### Performance

The numbers below come from the measurements made for each change, on real
projects where it says so.

**The compiler**

- Unpacking a downloaded package is about 10 times faster: `basic-cli` takes 0.3
  seconds instead of 3.
- Finished types are shared between uses instead of copied. Cold dev builds of a
  GUI app got about 16% faster and a Postgres client about 7% faster, with peak
  memory 1-9% lower.
- The platform's host is linked while the app is still being checked, which makes
  cold dev builds of small and medium apps roughly 9-18% faster.
- `--no-cache` dev builds compile each module once instead of twice.
- `roc check` no longer slows down quadratically on wide records and tag unions,
  on many reads of one record's fields, or on many uses of one value.
- Peak memory is lower: once a module is checked, its type store is compacted and
  keeps only the types something can still reach. On real projects, 27-92% of them
  were unreachable.
- `--opt=speed` and `--opt=size` builds of large apps generate code on several
  threads.
- Plain `expect`s are compiled as written, so `roc check` and passing `roc test`
  runs no longer pay for failure diagrams.
- Checked modules are smaller in the cache, and release compilers validate a cache
  entry by its length alone.
- Number literals are scanned once.

**Programs Roc compiles**

- Lists are updated in place in many more cases: after reading an item that's
  still in use, through `List.update` with a callback, when a `match` keeps the
  old list on `Err`, after `drop_last`, and when the list is a field of a record
  that was passed to a function that never reads that field. Several of these
  turned a quadratic loop into a linear one.
- `List.keep_if`, `List.keep_oks`, `List.keep_errs`, `List.rev` and `List.insert`
  work in place when the list is unique, and `Dict.update` moves a unique value
  into its callback instead of copying it.
- Reading a dictionary out of a record field no longer forces the next update to
  copy the whole dictionary.
- `Str.contains` takes linear time in every backend. It was quadratic on repeating
  needles under `--opt=speed` and in WebAssembly.
- List literals build their items directly in the list's allocation.
- In optimized builds, a large value that a function builds and returns is built
  directly in the caller's storage instead of being copied there.
- Division by a constant, `Dec` multiplication by a literal, and 128-bit
  multiplication of operands that fit in 64 bits are all much cheaper (the last is
  about 6 times faster).
- Dev builds keep numbers in registers instead of storing and reloading them.
- A loop over a constant list compiles like the unrolled code.
- Derived record parsers are about 690 bytes of WebAssembly smaller per field.
