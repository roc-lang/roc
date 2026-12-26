# The REPL

`roc repl` starts a _REPL_ (short for "read, eval, print loop"): a prompt where you type Roc code one piece at a time and see what each piece evaluates to.

```
$ roc repl
» 1 + 1
2.0
» name = "Sam"
assigned `name`
» "Hello, ${name}!"
"Hello, Sam!"
```

An [expression](expressions) prints its value. A [definition](statements#assignment) or an [`import`](statements#import) prints a short confirmation, and stays in scope for everything you type afterwards.

Input that isn't finished yet continues on the next line. An open `{`, `[` or `(` keeps the input going until you close it, and a multiline string keeps going until you enter a blank line.

## Commands

A line that starts with `:` is a command to the REPL itself instead of Roc code.

| Command     | What it does                                  |
| ----------- | --------------------------------------------- |
| `:help`     | Lists these commands.                         |
| `:defs`     | Shows everything you've defined so far.       |
| `:t name`   | Shows the type of a name that's in scope.     |
| `:q`        | Leaves the REPL. `:quit` and `:exit` do too.  |

> Note that `:t` isn't available when the session's [root module](#root-modules) is an application, a package or a platform.

## Root Modules

`roc repl` takes an optional path to a `.roc` file, which becomes the session's _root module_:

```
$ roc repl path/to/Color.roc
```

If you leave the path off, the root module is `main.roc` in the current directory. If there's no `main.roc` there either, the session has no root module, and only the builtins are in scope.

What the root module brings into the session depends on what kind of [module](modules) it is:

- A **type module** is imported for you, so you can use its type and call its functions right away.
- A file with **no header** has each of its top-level definitions in scope, as if you'd typed them in.
- An **[application](modules#application-modules)** has its top-level definitions and its imports in scope. You can also import anything from its platform and its packages, using the same shorthands the app's header gives them.
- A **[package](modules#package-modules)** lets you import its own modules by name, and its dependencies' modules by their shorthands.
- A **[platform](modules#platform-modules)** lets you import its modules using the shorthand `pf`, and its dependencies' modules by their own shorthands.

For example, given this app:

```roc
app [main!] { pf: platform "./platform/main.roc", json: "../json/main.roc" }

import pf.Stdout

greeting = |name| "Hello, ${name}!"

main! = |_args| Stdout.line!(greeting("world"))
```

A session with it as the root module can use `greeting` and `Stdout` without importing anything, and can import more from `pf` and `json`:

```
» greeting("Sam")
"Hello, Sam!"
» import pf.Stderr
imported `Stderr`
```

The root module has to compile. If it has errors, `roc repl` reports them and exits instead of starting a session where some names silently don't work.

> Note that the root module is read once, when the session starts. To pick up changes you make to the file, restart the REPL.

## Running Effects

You can call [effectful functions](functions#effectful-functions) at the prompt, and the REPL runs them:

```
» import pf.Stdout
imported `Stdout`
» Stdout.line!("blah")
blah
```

When an effectful input evaluates to `{}`, the REPL doesn't print the `{}`. Almost every function that's called only for its effect returns `{}`, and printing it after each one would bury the output you care about. Any other value is printed as usual, after whatever the effects printed.

Effects come from the session's platform:

- If the root module is an application or a platform, its platform's effects are available. `echo!` isn't, because `echo!` only exists in programs that have no platform.
- Otherwise there's no platform, and `echo!` is the one effect available.

### Platforms That Can't Run Effects

Running one input's effects, without running a whole application, takes a part of the platform called an [isolated host](modules#isolated-hosts). It's the same thing [`expect!`](statements#effectful-expect) needs. A platform that doesn't provide one for your machine can't run effects in the REPL, and an effectful input gives an error that says so. Pure inputs still work in that session, including pure functions from the platform's modules.

### Each Effectful Input Is Its Own Process

An effectful input runs in a fresh process that exits when the input finishes. A crash can't take the REPL down with it, and nothing one input does to the process (such as changing the working directory) affects the next.

The tradeoff is that only Roc values carry over from one input to the next, and only through definitions. Definitions have to be pure, so this is an error:

```
» line = Stdin.line!()
```

Instead, define a function and call it, or do everything you need in one block:

```
» {
      line = Stdin.line!()
      Stdout.line!("You said: ${line}")
  }
```

## Tests in the REPL

An [`expect`](statements#expect) you type at the prompt runs right away. If it fails, the REPL shows you the `expect` that failed. If it passes, nothing is printed.

```
» expect [1, 2, 3].len() == 3
» expect 1 + 1 == 3
```

Here the first `expect` passes silently, and the second one is reported as a failure.
