# Roc LSP
The Roc compiler can now expose an experimental Language Server Protocol (LSP) endpoint
written in Zig as part of the Rust to Zig rewrite.

## Current state
The following requests are handled:
- `initialize`, `shutdown`
- `textDocument/hover`
- `textDocument/definition`
- `textDocument/completion`
- `textDocument/documentSymbol`
- `textDocument/documentHighlight`
- `textDocument/references`
- `textDocument/inlayHint`
- `textDocument/codeAction`
- `textDocument/formatting`
- `textDocument/foldingRange`
- `textDocument/selectionRange`
- `textDocument/semanticTokens/full`
- `textDocument/rename`, `textDocument/prepareRename`

The following notifications are handled:
- `initialized`, `exit`
- `didOpen` (stores the buffer into a `StringHashMap`)
- `didChange` (same as `didOpen`, and supports incremental changes)
- `didClose` (releases the document's independent buffer, checking ownership, and client URI)

Diagnostics are pushed as `textDocument/publishDiagnostics` when a document is
opened or changed, and when a saved compiler-recorded input changes. Live
updates work while the editor is idle and do not require editor file-watch
notifications.

The check behind them runs once the server has handled every message it has received, so a burst
of edits is checked once, against its final text, and an edit that arrives while its document is
being checked cancels that check. A request that needs checked types runs its document's pending
check first.
Diagnostics and locations for an open document always use the URI the client opened it under,
exactly as the client spelled it, since a URI rebuilt from the file's path can name the same file
differently (percent-encoding, drive-letter case, or a path through a symlink).

A `main.roc` at the top of the workspace folder is the package root for the module files in the
workspace. Without one, a module file belongs to the nearest `main.roc` in its own folder or a
parent folder. A module file in the workspace that no `main.roc` owns belongs to a package whose
root folder is the workspace folder, so its `../` and `/` imports can reach anything inside the
workspace.

### Saved dependency updates

The server watches exact mutable inputs recorded by checks of open documents:
imported Roc sources, `Str` and `List(U8)` file imports, and explicit local
package/platform inputs. Changes in bytes, existence, or readability refresh the
affected open documents. Missing inputs discovered by failed checks remain
watched, including when parent directories must first be created. Each check
replaces its dependency set. Unrelated files, metadata-only changes, and
identical-byte replacements do not cause checks. Immutable URL packages are
excluded; creating a previously absent candidate workspace owner alone does not
trigger ownership discovery.

A check uses its target's latest editor buffer and **saved dependencies**. Opening
a dependency and editing it without saving does not overlay those edits into
other documents' checks. Dependency refresh also invalidates checked-feature
results, such as hover and semantic tokens, even when the target text is unchanged.

An open document's own buffer diagnostics take precedence over saved-file reports
from importers, including when its own result is empty. An open document never
receives saved-file reports from importers. While an open document's check is
pending, the server publishes nothing for it. Neither disk reports nor a prior
buffer result replaces the pending result. For closed dependencies, diagnostics
are the stable, deduplicated union of reports from currently open roots. Removing
an import or closing a root removes only its reports; closing a dependency makes
remaining saved-file reports eligible again.

Closing a document releases independent checking and watch ownership, but its
saved file remains watched if another open document needs it. Reopening uses the
new supplied buffer. Shutdown stops watching before sending its response, ending
watch-driven checking and publication. When client input ends, the server
publishes pending checks without starting a watcher. Teardown releases watcher
resources. Bursts may coalesce; diagnostics converge
after inputs stabilize, with no fixed latency guarantee.

Watch establishment, replacement, and runtime failures are reported to the user,
even while editor input is idle. Failed coverage is not silently replaced by an
alternate watcher. Ordinary document checking remains available where the failure
permits it.
### Inlay hints

Roc infers most types, and an annotation can still leave parts to inference with `_`, so the
type a binding actually has is often written nowhere in the file. `textDocument/inlayHint`
renders it next to the name.

Only plain bindings get a hint—one name, one type. Skipped are bindings that already carry a
written annotation (their type is on screen), bindings marked unused with a leading `_`, and
any pattern whose source text is not exactly the name: a compiler-synthesized binding has no
name in the source, and `import "x" as name : Str` already spells its type.

Labels are cut at 56 bytes with a trailing `…`, because a hint is drawn inside the line it
annotates and an inferred Roc type can be far longer than the code it describes—a generic
function carries its whole `where` clause. Hovering the same name gives the type in full.

Each hint carries the edit that writes its type into the source, so a client that lets the
reader accept a hint inserts the annotation instead of leaving them to retype it. That matters
here more than elsewhere: a hint reads like an inline annotation, which is how several
languages spell one, and Roc has no `name : Type = value` form - inside a block that spelling
is already taken by record fields, so retyping what a hint shows changes what the braces mean.
The edit writes the two-line form, and is not cut where the label is. It writes an annotation
rather than the label's text, following the rules in "Written annotations" below, so it can
name a type differently than the label shows it and leave parts of the type as `_`. A hint
whose type could only be written as a bare `_` carries no edit.

A hint on a lambda parameter carries no edit. The type is still worth seeing, but a parameter
takes no annotation, and one written above it would land in the parameter list. The same
applies to any binding that does not open its line.

A document that does not build produces no hints, which leaves whatever the editor last drew
in place rather than blanking every hint on each keystroke.

### Code actions

Two actions are offered, both written from the checked types rather than from the text on
screen. Neither is offered unless what it writes compiles: a document that does not build has
no types to read, and handing the author source that does not compile is worse than offering
nothing.

**Annotate a binding with its inferred type** writes the type on its own line above the
binding, carrying the indentation of the line it opens. Roc has no inline `foo : U64 = 100`
form, so this two-line one is the only one there is. It is offered for any binding a
definition or a statement declares that does not already write its type - top level, or
several blocks deep inside a function.

Lambda parameters and destructured fields are left out. They are plain bindings like any
other, and a Roc lambda may spread its parameters over several lines, so a parameter can open
a line of its own: what declares a binding tells the two apart, the source around it does not.
The binding must still open its line, which rules out a block written on a single line, since
anything in front of the binding would be split across the inserted line break. A selection
covering several bindings is answered with one action per binding, each title naming its own:
the range does not say which was meant, and no comparison of names or positions recovers it.
A cursor, which is how the request usually arrives, touches one name and so produces one
action. A selection covering several functions is answered the same way.

**Generate an expect test for a function** writes an `expect` that calls the function,
directly after the definition it tests. Each argument and the expected result are placeholder
literals of the right type - `""`, `0`, `[]`, `Bool.True`, and records and tuples of those -
so the generated test compiles and fails loudly until the author replaces the values.

The action is left out rather than guessed at when a type has no such literal: a nominal type
the author declared, a tag union, a function argument, or a type variable. It is also left out
for effectful functions, because `expect` checks a value rather than running effects, for
functions taking no arguments, and for anything that is not a top-level definition - a
generated `expect` sits at the top level, where a name bound inside a block cannot be reached.

Both actions write their line breaks the way the open document writes its own, so applying one
to a CRLF file does not leave a lone LF behind. The compiler rewrites CRLF as it loads a file,
so this is read from the document the client holds rather than from the module's source.

The inserted annotation comes from the checked type, which is worth a read before it is kept:
an inferred type can be wider than the one the author would write.

### Written annotations

Inserting an annotation must leave the program compiling and meaning what it meant, which the
text of an inferred type alone does not promise. Accepting a hint's edit and annotating a
binding both write an annotation by these rules:

- A type goes by a name that means it where the annotation goes: an import's alias, an exposed
  name, or the path of a nested declaration. A type nothing in scope names is written `_`.
  `type_names.zig` answers this from the document's own declarations and imports.
- A part whose type is not settled by the binding alone is written `_`, which leaves it to
  inference. That covers a record or tag union that can still become a nominal type where the
  binding is used, such as the `Ok` a function returns, and a function whose effect is
  unresolved.
- A type variable is named only where the annotation introduces it, on a definition outside
  any block, or where an enclosing annotation already did. In the second case the variable's
  `where` clause stays on that enclosing annotation.

An annotation that would be nothing but `_` says nothing, so none is offered.

### References

`textDocument/references` reports every place a symbol is written in the requested document.
Occurrences come from the CIR, so a reference resolves to the binding it actually names rather
than to matching text, and a same-named binding in another scope is not reported.

`includeDeclaration` controls whether the binding site and the name on its type annotation are
included; both count as the declaration. A client that omits the field gets everything.

Only the requested document is searched, so a short result is not proof that a symbol is unused
across a project—see the cross-module note below.

### Positions

Positions are exchanged in UTF-16 code units, as the protocol specifies and as the server
advertises with `positionEncoding`. `src/lsp/position.zig` owns the conversion in both
directions, with an ASCII fast path, and the same helper backs the incremental edits in
`document_store.zig` in a strict mode: a query rounds a column that lands inside a character
to the nearest boundary, an edit refuses it.

### Rename

Rename edits only the document it was asked about. It rewrites the binding, the name on
its type annotation, and every reference, taking the occurrences from the CIR so shadowing
is respected. Type errors do not stop it: checking replaces rejected code with runtime errors,
and every query here reads through those replacements to the code as written, so occurrences
inside rejected code are renamed, listed, and highlighted like any other.

`source_symbols.zig` decides what counts as an occurrence, for rename, references and
highlights alike:
- A shorthand record field names both a field and a variable, in an expression and in a
  pattern. The field keeps its name: renaming `age` to `years` turns `{ age }` into
  `{ age: years }`.
- The alternatives of a `match` branch bind one variable between them, so `y` in
  `(0, y) | (y, 0) => y` is one binding written three times.
- The names a module's header exposes or provides are uses of its definitions.
- The default value of a record field is an expression like any other.

Associated functions keep their canonical qualified identity, but rename uses their
written member name. A lazy, LSP-owned source index joins the parser's exact name tokens
to checked bindings, so renaming `Validate.run` edits only `run` and includes both its
annotation and definition. No refactoring metadata is added to ordinary compiler output
or serialized caches.

Before offering any edits, rename checks the edited document with the compiler and compares it
with the original: every name must still refer to the same binding, including names that were
not edited, and there must be no new error or declaration conflict. Merely checking that the
edit compiles would miss capture. A problem the document already has does not stop a rename,
which may also fix it: renaming a binding that shadows another one is allowed. The speculative document never replaces
the open document or its diagnostics.

Generic method uses that cannot be attributed to one definition, and implicit uses with no
editable name token, prevent renaming that associated name. Inspection finds a type's
`to_inspect` by name wherever a value of the type is inspected, so a `to_inspect` method that
inspection can use is never renamed, and no other method is given that name.

It refuses rather than producing a partial rewrite, because editing every occurrence but one
silently breaks the program. It refuses when:
- the document could not be built, so there is no CIR to read occurrences from
- the position names something other than a local binding—a type, a tag, or a record field
- the platform requires the name, as it does an app's `main!`
- the new name is not a single Roc identifier
- the new name would change what the name *means*: case separates types from values, and the
  `!`, `_` and `$` markers carry meaning, so `foo` cannot be renamed to `foo!`
- another binding of the new name is live where the renamed one is, which would capture a
  reference or shadow a binding

### Cross-module limits

Neither references nor rename looks past the requested document. References will miss uses in
other modules, and rename edits only the one file, so renaming an exported name breaks its
importers. The editor cannot warn about either, so it is on the author to check.


## How to implement new LSP capabilities
The core functionalities of the LSP have been implemented in a way so that `transport.zig` and
`protocol.zig` shouldn't have to be modified as more capabilities are added. When handling a new
LSP method, like `textDocument/completion` for example, the handler should be added in the `handlers`
directory and its call should be added either in `request` (if it expects a response) or `notification`
(if it doesn't expect a response). `textDocument/completion` for example would go here :
```zig
const request_handlers = std.StaticStringMap(HandlerRegistration).initComptime(.{
    .{ "initialize", HandlerRegistration{ .call = &InitializeHandler.call, .requires_check = false } },
    .{ "shutdown", HandlerRegistration{ .call = &ShutdownHandler.call, .requires_check = false } },
    .{ "textDocument/completion", HandlerRegistration{ .call = &CompletionHandler.call, .requires_check = true } },
});
```
When adding a new capability, if the server is ready to support it, you need to add the capabilities to
the `capabilities.zig` file for the `initialize` response to tell the client the capabilities is available :
```zig
pub fn buildCapabilities() ServerCapabilities {
    return .{
        .textDocumentSync = .{
            .openClose = true,
            .change = @backingInt(ServerCapabilities.TextDocumentSyncKind.incremental),
        },
    };
    // ...
}
```
Here we tell the client that `textDocumentSync` is available in accordance to the LSP specifications data
structure. Handlers that need a full build declare `requires_check = true` so any
scheduled check of their document runs before the request.

The `Server` struct holds the state, meaning in has the knowledge of the project files, the
documentation, the type inference, the syntax, etc. Every handler has access to it. These points of knowledge
are ideally separated in different fields of the server. For example, the opened buffer and other desired files
are stored in a `DocumentStore` which is a struct containing a `StringHashMap`, accessible through the `Server`.

## Starting the server
Build the Roc toolchain and run:
```bash
roc experimental-lsp
```
Normally you would just let your editor handle this.

## Debugging
Because the LSP takes control of the standard input and output, an optional flag was added.
```bash
roc experimental-lsp --debug-transport
```

Passing the `--debug-transport` flag will create a fresh `lsp-debug-<random>.log` in your Roc cache directory
(`~/.cache/roc` on Linux, `~/Library/Caches/roc` on macOS, `%APPDATA%\Roc` on Windows; the server
prints the exact path to stderr on startup). A mirror of the raw JSON-RPC traffic will be appended
to the log file. Watching the file will allow a user to see incoming and outgoing message between
the server and the editor
```bash
tail -f /path/printed/by/the/server
---
[1763992681773] OUT (128 bytes)
{"jsonrpc":"2.0","id":1,"result":{"capabilities":{"positionEncoding":"utf-16"},"serverInfo":{"name":"roc-lsp","version":"0.1"}}}
---
[1763992681828] IN (52 bytes)
{"jsonrpc":"2.0","method":"initialized","params":{}}
---
```

Additional debug channels can be enabled with `--debug-build`, `--debug-syntax`, and `--debug-server`
which log build environment activity, syntax/type checking, and server lifecycle details respectively
to the same session log file. Logs are created exclusively with owner-only permissions
on Unix; existing files and symlinks are never reopened. Transport logs contain
full document contents.

## Editor examples

### Neovim (lua + nvim-lspconfig)
The plan is to eventually just add the lsp to the Mason package manager, but for the meantime a manual
setup is possible. Your config might vary, but it'll look something like this:
```lua
local lspconfig = require("lspconfig")
local configs = require("lspconfig.configs")

if not configs.roc_lsp then
  configs.roc_lsp = {
    default_config = {
      name = 'roc_lsp',
      cmd = { '/path/to/roc', 'experimental-lsp', '--debug-transport' },
      filetypes = { 'roc' },
      root_markers = { 'main.roc', 'app.roc' },
      single_file_support = true,
    },
  }
end

lspconfig.roc_lsp.setup({
  capabilities = require("cmp_nvim_lsp").default_capabilities(),
})

-- If using Mason, you might have to remove the ensure_installed check
ensure_installed = vim.tbl_filter(function(name)
  return name ~= 'roc_lsp'
end, ensure_installed)
```

### VS Code

TODO

### Zed

TODO
