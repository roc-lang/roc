# Changelog

## 0.1.1

### New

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

### Breaking Changes

- **`->` is no longer a pipe.** `->` in an expression now only means a var update
  call. Write `value |> f(arg)` where you used to write `value->f(arg)`.

- **Hosted functions need a source for result type variables.** If a type
  variable appears in what a hosted function returns, the host has to be able to
  get a value of that type from the function's arguments. So
  `take! : Str => Box(a)` is now an error at compile time, while
  `take! : Box(a) => Box(a)` is still allowed. This only affects platform
  authors. See [Hosted type modules](docs/langref/modules.md#hosted-type-modules).
