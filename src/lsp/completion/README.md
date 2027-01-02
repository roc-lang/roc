# LSP Completion System

This document describes how code completion works in the Roc LSP, covering the
request flow, context detection, completion types, key data structures, and
testing.

## File Map

All paths are relative to `src/lsp/`.

| File | Role |
|---|---|
| `handlers/completion.zig` | LSP protocol handler. Parses the JSON-RPC `textDocument/completion` request, extracts URI/line/character, calls into `SyntaxChecker`, and serialises the response. Defines `CompletionItem`, `CompletionItemKind`, and `CompletionResult`. |
| `syntax.zig` | **Orchestrator.** `SyntaxChecker.getCompletionsAtPosition()` is the main entry point. Builds the file, obtains a `ModuleEnv`, detects the completion context, creates a `CompletionBuilder`, and dispatches to the context-specific branch. Also contains `resolveModuleAlias`. |
| `completion/context.zig` | `detectCompletionContext()` decides from the document's text and its parse which `CompletionContext` variant applies. Also provides `computeOffset()` for converting LSP line/character to a byte offset. |
| `completion/builder.zig` | `CompletionBuilder` struct. Accumulates `CompletionItem`s with deduplication (via `seen_labels` hash map). All the `add*` methods live here. |
| `completion/builtins.zig` | `BUILTIN_TYPES` list (21 entries: `Str`, `List`, `Dict`, …, `Num`) and `isBuiltinType()` helper. |
| `completion/mod.zig` | Re-exports `CompletionContext`, `detectCompletionContext`, `computeOffset`, and `CompletionBuilder`. |
| `scope_map.zig` | Reconstructs lexical scopes from CIR so the builder can answer "which local variables are visible at byte offset X?" |
| `cir_queries.zig` | Offset-based CIR queries. `findAccessReceiverTypeVar()` returns the checked type of the receiver whose access dot sits at a byte offset. `findTypeAtOffset()` returns the type at an arbitrary offset. |
| `build_env_handle.zig` | Reference-counted wrapper around `BuildEnv`. Keeps a `BuildEnv` alive while a request that read from it is still using its data. |
| `build_session.zig` | `BuildSession`—manages a single build invocation (used at the top of `getCompletionsAtPosition`). |

### Supporting compiler modules (outside `src/lsp/`)

| Module | Purpose in completions |
|---|---|
| `canonicalize/ModuleEnv.zig` | Per-module compilation state: CIR node store, type store, method idents, ident table, etc. |
| `compile/BuildEnv` | Root compilation environment. Its `Coordinator` owns per-package `ModuleState` lists. Also holds `builtin_modules`. |
| `types/` | Type inference results: `Var`, `Content`, `TypeStore`, records, aliases, nominals, functions, static dispatch constraints. |
| `can/` (CIR) | Canonical Intermediate Representation—`Statement`, `Def`, `Pattern`, `Expr`, `TypeAnno`. |

---

## Request Flow

```
Editor sends textDocument/completion
        │
        ▼
handlers/completion.zig  handler().call()
  ├─ parse JSON params → (uri, line, character)
  ├─ look up document text from doc_store
  └─ call syntax_checker.getCompletionsAtPosition(uri, text, line, character)
        │
        ▼
syntax.zig  SyntaxChecker.getCompletionsAtPosition()
  1. Lock mutex (completions are single-threaded)
  2. prepareDocumentBuild() → the build of the document's current text,
     reused when the retained build already matches it
  3. Obtain the document's ModuleEnv from that build (see "One build" below)
  4. computeOffset(source, line, character) → cursor_offset
  5. detectCompletionContext(allocator, source, cursor_offset) → CompletionContext
  6. Create CompletionBuilder
  7. switch (context) → call the appropriate builder methods
  8. Return CompletionResult { items, is_incomplete }
        │
        ▼
handlers/completion.zig
  └─ serialise CompletionResult as JSON-RPC response
```

### One build

Completion always answers from the build of the document's current text, and
so does every other request that reads checked data. The server retains that
one build and nothing older, so a type and the byte offset it was found at
always describe the same text.

A build that reported errors is used like any other. The parser, canonicalizer
and checker keep what is valid around an error: an access with nothing after
its dot (`value.`) is a syntax error whose node keeps its receiver, and that
receiver is checked. A receiver whose type is an error offers nothing.

---

## Completion Context Detection

`completion/context.zig :: detectCompletionContext(allocator, source, cursor_offset)`

The function skips back over any partial identifier the user is typing. A dot
right before that name decides the context from the text alone:

| Before the name | Result | Example |
|---|---|---|
| `.` preceded by one **uppercase** name | `after_module_dot` | `Str.` → module name `"Str"` |
| `.` preceded by a dotted path of **uppercase** names | `after_namespace_dot` | `MyType.Sub.` → path `"MyType.Sub"` |
| `.` or `.?` preceded by anything else | `after_value_dot` | `my_record.`, `rec.sub.`, `get_value().`, `Mod.make(x).`, `rec.?` |

The second dot of `..` is not an access.

Everywhere else, the function parses the document and takes the token the name
is, or the next token when no name has been typed yet:

| What the parser did at that token | Result | Example |
|---|---|---|
| Read or expected a type | `type_name` | `x : `, `x : List(`, `x : Str -> S` |
| The same, directly between a tag union's brackets | `tag_declaration` | `x : [Red, Gr` |
| Anything else | `expression` | `x = `, `{ title: n`, `{ ..p`, beginning of line |

So whether a colon belongs to an annotation or to a record field is the
parser's decision, including in source with syntax errors. Text that is still
ambiguous gets the parser's reading: `{ title : N }` on its own is a record.

Detection decides only which kind of name can follow. It never works out what
the receiver is: for `after_value_dot` it records where the dot is, and the
checked build answers the rest.

### CompletionContext union

```zig
pub const CompletionContext = union(enum) {
    after_module_dot: []const u8,              // the module name
    after_namespace_dot: []const u8,           // e.g. "MyType.Sub"
    after_value_dot: struct {
        dot_offset: u32,                       // byte offset of the '.'
        optional: bool,                        // whether the access is `.?`
    },
    type_name,
    tag_declaration,
    expression: struct {
        scope_offset: u32,                     // where to look names up
    },
};
```

`scope_offset` is the start of the token described above, not the cursor. The
cursor sits after the name being typed, and when that name ends a function
body or a `match` branch, that is already outside the scope of its bindings.

---

## Completion Types

Each completion context triggers a different set of builder methods. Here is
every kind of completion the system can produce, grouped by context.

### 1. Module Member Completions—`after_module_dot`

**Trigger:** `Str.`, `List.`, `Json.`, or `MyNominalType.`

**What happens:**
1. `resolveModuleAlias(module_env, name)`—if the module was imported with
   `import Json as J`, this maps `J` back to `Json`.
2. `builder.addModuleMemberCompletions(env, resolved_name, module_env_opt)`—
   walks all `exposed_items` from the target module's `ModuleEnv`. For builtin
   type names (recognised via `isBuiltinType`), it uses the special
   `builtin_module.env`. Lowercase items are `function`; an uppercase item is
   a type nested in the module and gets the kind of its declaration (see
   "Type declaration kinds" below).
   The type's tag constructors are added too (`Bool.True`, `Try.Ok`), unless
   the type is opaque.
3. `builder.addTagCompletionsForNominalType(module_env, name, .declaring_module)`—if
   the name is also a nominal type in the current module, adds its tag
   constructors (e.g., `Color.Red`, `Color.Green`).

**CompletionItemKind:** `function`, `struct`, `interface`, `enum_member`

### 2. Value-Dot Completions—`after_value_dot`

**Trigger:** `my_record.`, `rec.sub.`, `get_value().`, `Mod.make(x).`,
`person.na`, `person.?ni`

**What happens:**
1. `cir_queries.findAccessReceiverTypeVar(module_env, dot_offset)` finds the
   node whose access dot is at `dot_offset` and returns its receiver's checked
   type. The node is one of: the runtime error canonicalization writes for an
   access with nothing after its dot (its one operand is the receiver), a
   field access, a method call, or a tuple access whose name is partly typed.
2. With that `types.Var`:
   - `addFieldsFromTypeVar()`—unwraps aliases/nominals up to 8 levels, then
     iterates record fields. Each field gets a `detail` string showing its type.
   - `addTupleIndexCompletions()`—a tuple's item indexes.
   - `addMethodsFromTypeVar()`—independently looks up the type identity in
     `method_idents`. It does not inspect record fields.

   After `.?`, only the receiver's optional fields are offered, since `.?` can
   read nothing else.

When no such node exists, or the receiver's type is an error, nothing is
offered. There is no other way to find a receiver's type: nothing parses the
text before the dot or looks names up by spelling.

At `value.` the source is incomplete: selecting a field and stopping produces
`value.field`, while adding an argument list produces the distinct method syntax
`value.method(args)`. Offering both completion kinds at this unfinished prefix
does not merge their lookup or resolution.

**CompletionItemKind:** `field`, `method`

### 3. Namespace Member Completions—`after_namespace_dot`

**Trigger:** `MyType.Sub.`

`addNamespaceMemberCompletions(module_env, path)` adds the members declared
under that path of nested type names. Types nested directly under the path
come from their declarations, so a type with no members of its own is
offered too.

**CompletionItemKind:** `field`, `struct`, `interface`

### 4. Type Completions—`type_name`

**Trigger:** `x : `, `x : Str -> `, `x : List(`, `Name := `, or any other place
the parser reads a type

**What happens:**
1. `addTypeCompletions(module_env)`—iterates `all_statements` for
   type declarations (`s_alias_decl`, `s_nominal_decl`, `s_where_alias_decl`),
   adding each type name.
2. `addModuleNameCompletions(module_env)`—iterates `all_statements` for
   `s_import` and adds imported module names/aliases.
3. `addTypeCompletionsFromEnv(env)`—same as (1) but across all modules
   in the `BuildEnv`.
4. `addModuleNameCompletionsFromEnv(env)`—adds all module names from
   `BuildEnv` coordinator packages **and** calls `addBuiltinModuleNameCompletions()`
   which adds every entry in `BUILTIN_TYPES`.

This means typing `x : ` suggests: user-defined type aliases and nominals,
imported module names, all loaded module names, and all 21 builtin types
(`Str`, `List`, `Bool`, `U8`–`U128`, `I8`–`I128`, `F32`, `F64`, `Dec`, `Num`,
`Dict`, `Set`, `Box`, `Try`).

**CompletionItemKind:** `struct` and `interface` (types), `module` (module names)

### 5. Expression Completions—`expression`

**Trigger:** beginning of a line, after `=`, after `if`, any general expression
position.

**What happens:**
1. `addLocalCompletions(module_env, scope_offset)`—takes the module's `ScopeMap`
   (built from CIR), then adds every binding visible at `scope_offset`. Also adds top-level
   defs (from `all_defs`) and statement-level defs (from `all_statements`).
   Closures/lambdas get kind `function`; everything else gets `variable`.
2. `addModuleNameCompletions(module_env)`—imported module names.
3. `addAmbientTagCompletions(module_env)`—structural tags from the type
   store (e.g. `Ok`, `Err` if they appear in the module).
4. `addTypeCompletions(module_env)`—alias, nominal and where alias type names.
5. `addModuleNameCompletionsFromEnv(env)`—all module names + builtins.

**CompletionItemKind:** `variable`, `function`, `module`, `enum_member`, `struct`, `interface`

### 6. Tag Completions (nominal)

Added in the `after_module_dot` context when the dot-prefix is a nominal type.
`addTagCompletionsForNominalType()` finds the `s_nominal_decl` matching the
name, checks opaqueness, then extracts tags from the backing `tag_union` type
annotation. Each tag gets a formatted signature detail like `SubVal(Str)`.

**CompletionItemKind:** `enum_member`

### 7. Ambient/Structural Tag Completions

Added in the `expression` context, and the only completions in the
`tag_declaration` context. `addAmbientTagCompletions()` iterates
`module_env.types.tags` and adds every tag name. These are structural tags that
appear without a module prefix.

**CompletionItemKind:** `enum_member`

---

## Key Types

### CompletionItem

Defined in `handlers/completion.zig:175`:

```zig
pub const CompletionItem = struct {
    label: []const u8,                // Display text (e.g. "concat", "Str", "name")
    kind: ?u32 = null,                // CompletionItemKind as u32
    detail: ?[]const u8 = null,       // Type signature shown beside label
    documentation: ?[]const u8 = null,
    sortText: ?[]const u8 = null,     // Custom sort key
    insertText: ?[]const u8 = null,   // Text inserted on accept (if different from label)
};
```

### CompletionItemKind

Matches the LSP spec (subset actually used by the builder):

| Name | Value | Used for |
|---|---|---|
| `method` | 2 | Static dispatch methods |
| `function` | 3 | Top-level functions, closures/lambdas |
| `field` | 5 | Record fields |
| `variable` | 6 | Local bindings, non-function top-level defs |
| `interface` | 8 | Where aliases |
| `module` | 9 | Module names (imported and builtin) |
| `enum_member` | 20 | Tag constructors (nominal and structural) |
| `struct` | 22 | Type aliases, nominal types and opaque nominal types |

### Type declaration kinds

`module_lookup.getTypeDecl` gives the kind of type a statement declares, and
both completion and document symbols report a type's kind from it, so the two
always agree: a type alias, nominal type or opaque nominal type is a `Struct`,
and a where alias is an `Interface`. Roc has no classes, so nothing is
reported as a `Class`.

### CompletionBuilder

Defined in `completion/builder.zig:33`. Key fields:

```zig
pub const CompletionBuilder = struct {
    allocator: Allocator,
    strings: Allocator,                          // request arena: items and their strings
    items: *std.ArrayList(CompletionItem),
    seen_labels: std.StringHashMapUnmanaged(void), // deduplication
    builtin_module_env: ?*ModuleEnv,             // for Str.concat, List.map, etc.
    module_handle: *BuildEnvHandle,              // holds the document module's scope map
};
```

The items and every string in them live in one arena owned by the returned
`CompletionResult`; `CompletionResult.deinit` frees them together.

### ModuleEnv (abbreviated)

From `src/canonicalize/ModuleEnv.zig`. Fields used by completions:

| Field | Purpose |
|---|---|
| `store: NodeStore` | Access CIR nodes (defs, statements, patterns, exprs, type annos) |
| `types: TypeStore` | Resolve type variables, unwrap aliases/nominals, iterate record fields |
| `common: CommonEnv` | Ident table (`idents`), exposed items, node index lookup |
| `all_defs: CIR.Def.Span` | All top-level definitions |
| `all_statements: CIR.Statement.Span` | All top-level statements (including imports, type decls) |
| `module_name: []const u8` | This module's name |
| `method_idents: MethodIdents` | Maps `(type_ident, method_ident) → qualified_ident` |

### BuildEnv (abbreviated)

| Field | Purpose |
|---|---|
| `coordinator.packages` | Package map whose entries each have a `.modules` list of `ModuleState` |
| `builtin_modules.builtin_module.env` | The `ModuleEnv` for the Builtin module (Str, List, etc.) |

### ScopeMap and Binding

`scope_map.zig`. Reconstructs lexical scopes from CIR:

```zig
pub const Binding = struct {
    ident: Ident.Idx,
    pattern_idx: CIR.Pattern.Idx,
    visible_from: u32,
    visible_to: collections.OptionalU32, // .none for module-level bindings
    owner: Owner, // .def, .statement, .parameter, or .binder
};
```

`ScopeMap.build(module_env)` traverses all defs, statements, and nested
expressions to populate a list of `Binding`s sorted by `visible_from`.
`isVisibleAt(binding, offset)` checks if a binding is in scope at a cursor
position. A binding's `owner` names the declaration whose doc comment documents
it; parameters and `match`/`for` binders have none.
`BuildEnvHandle.scopeBindings(module_env)` builds a module's map on first use
and keeps it for as long as the handle's build env lives, so requests against
the same build share it.

---

## Builder Method Reference

Every public `add*` method on `CompletionBuilder`:

| Method | What it adds |
|---|---|
| `addItem(item)` | Core: appends one item with deduplication. Returns `true` if added. |
| `addModuleNameCompletionsFromEnv(env)` | All module names from `BuildEnv` coordinator state + `addBuiltinModuleNameCompletions()`. |
| `addModuleNameCompletions(module_env)` | Imported module aliases from `s_import` statements. |
| `addModuleMemberCompletions(env, name, opt)` | Exposed items from a named module (handles builtins and imports). |
| `addModuleMemberCompletionsFromModuleEnv(env, name)` | Exposed items from a specific `ModuleEnv`. |
| `addTypeCompletions(module_env)` | Alias and nominal type names from one module. |
| `addTypeCompletionsFromEnv(env)` | Type names from all modules in `BuildEnv`. |
| `addLocalCompletions(module_env, scope_offset)` | Local variables in scope + top-level defs + statement-level defs. |
| `addFieldsFromTypeVar(module_env, type_var, access)` | Record fields from a resolved type variable (unwraps aliases/nominals); only the optional ones after `.?`. |
| `addTupleIndexCompletions(module_env, type_var)` | Item indexes of a tuple type. |
| `addNamespaceMemberCompletions(module_env, path)` | Members declared under a dotted path of type names. |
| `addMethodsFromTypeVar(module_env, type_var)` | Methods from a resolved type variable (alias ident → `method_idents` lookup). |
| `addTagCompletionsForNominalType(env, name, requested_from)` | Tag constructors for a nominal type, with opaqueness checks. |
| `addAmbientTagCompletions(module_env)` | Structural tags from the type store. |

---

## BUILTIN_TYPES

Defined in `completion/builtins.zig`. These 21 names are added as module-kind
completions by `addBuiltinModuleNameCompletions()`:

```
Str  List  Dict  Set  Box
Bool Try
U8  U16  U32  U64  U128
I8  I16  I32  I64  I128
F32  F64
Dec  Num
```

`isBuiltinType(name)` does a case-sensitive linear scan of this list. It is
used to:
- Route method lookups through the builtin `ModuleEnv` instead of the user's.
- Add builtin module names to completion lists.
- Recognise when `addModuleMemberCompletions` should use `builtin_module.env`.

---

## Testing

### Test files

| File | Contents |
|---|---|
| `test/handler_integration_tests.zig` | Full end-to-end integration tests. Simulates an LSP session (initialize → didOpen → completion request → shutdown → exit) and parses the JSON-RPC response. |
| `test/handler_unit_tests.zig` | Handler response-shape tests that run through the test syntax driver instead of real compiler checking. |
| `test/completion_current_build_test.zig` | Completion while the document has errors: each case types an unfinished access into a real build and checks what is offered. |
| `test/syntax_test.zig` | Mid-level tests. Creates a `SyntaxChecker`, builds real Roc source, and calls `getCompletionsAtPosition()` directly. |
| `completion/context.zig` (inline) | Unit tests for `detectCompletionContext` and `computeOffset`. |
| `completion/builder.zig` (inline) | Unit tests for helper functions (`stripModulePrefix`, `firstSegment`, `lastSegment`). |
| `completion/builtins.zig` (inline) | Unit tests for `isBuiltinType` and `BUILTIN_TYPES.len`. |

### Handler test structure (handler_integration_tests.zig)

Each test follows this pattern:

1. Create a temp directory and a `.roc` file path + URI.
2. Build a sequence of framed JSON-RPC messages:
   - `initialize` (id: 1)
   - `initialized`
   - `textDocument/didOpen` with Roc source as the `text` field
   - `textDocument/completion` (id: 2) with a specific line/character
   - `shutdown` (id: 3)
   - `exit`
3. Feed all messages into a `fixedBufferStream` reader.
4. Create a `Server` and call `server.run()`.
5. Collect all JSON-RPC responses from the writer buffer.
6. Find the response with `id: 2`.
7. Assert `result.isIncomplete` and `result.items` exist.
8. Scan `items` for expected labels (e.g., `found_str`, `found_u64`).

### Existing handler test cases

| Test name | Source code | Position | Verifies |
|---|---|---|---|
| `returns local definitions` | `foo = 42\nbar = \|x\| x + 1` | 2:0 | items array exists |
| `returns module members after dot` | `app [...]\nimport Str\nresult = Str.` | 2:13 | Str member completions |
| `returns module names in expression context` | `app [...]\nimport Json\nresult = ` | 2:9 | `Json` appears |
| `returns types after colon` | `app [...]\nMyList:List(Str)\nx : ` | 2:4 | `Str`, `U64`, `Bool` appear |
| `returns List module members after List dot` | `app [...]\nresult = List.` | 1:14 | List member completions |
| `returns local variables in block scope` | block with `inner =` | inner scope | local vars visible |
| `returns lambda parameters` | `foo = \|x, y\| ...` | inside body | `x`, `y` visible |
| `returns top-level definitions` | `add = \|a, b\| ...\nresult = ` | after `=` | `add` appears |
| `returns record fields after dot` | `rec = { name: "hi" }\nresult = rec.` | after `rec.` | `name` field appears |

### Syntax test structure (syntax_test.zig)

These tests call `getCompletionsAtPosition()` directly on a `SyntaxChecker`:

1. Create a `SyntaxChecker` with a temp working directory.
2. Write a `.roc` file with specific source.
3. Call `syntax_checker.getCompletionsAtPosition(uri, source, line, char)`.
4. Assert on the returned `CompletionResult.items`—check specific labels,
   kinds, and detail strings.

### Running tests

```bash
# All completion-related LSP tests
zig build run-test-zig-module-lsp_integration -- --test-filter "completion"

# Just context detection unit tests
zig build run-test-zig -- --test-filter "detectCompletionContext"

# Just builder helper tests
zig build run-test-zig -- --test-filter "stripModulePrefix"

# Just builtin type tests
zig build run-test-zig -- --test-filter "isBuiltinType"

# Fast LSP unit tests
zig build run-test-zig-module-lsp_unit

# Compiler-backed LSP integration tests
zig build run-test-zig-module-lsp_integration
```

### Writing a new completion test

For a handler-level integration test, follow the pattern in
`handler_integration_tests.zig`:

```zig
test "completion handler returns X in Y context" {
    // 1. Setup: allocator, tmp dir, file path, URI
    // 2. Build JSON-RPC message sequence with your Roc source
    //    - The source goes in the didOpen "text" field
    //    - The completion position goes in the completion "position" field
    // 3. Run server
    // 4. Find response with your request id
    // 5. Scan items for expected labels
}
```

For a mid-level test in `syntax_test.zig`, call
`getCompletionsAtPosition(uri, source, line, character)` and inspect the
returned items directly.

For a unit test of context detection, add a test to `completion/context.zig`:

```zig
test "detectCompletionContext: your new case" {
    // `@` marks the cursor and is not part of the source.
    try expectContext(.your_expected_variant, "your source@ text here");
}
```

---

## Common Tasks

### Adding a new completion source to an existing context

Find the `switch (context)` in `SyntaxChecker.getCompletionsAtPosition` and add your
`builder.add*()` call in the appropriate branch. If no suitable builder method
exists, add one to `completion/builder.zig`.

### Adding a new completion context

1. Add a variant to `CompletionContext` in `completion/context.zig`.
2. Update `detectCompletionContext()` to recognise the new trigger.
3. Add a branch in the `switch (context)` in `syntax.zig`.
4. Add context detection unit tests and at least one handler integration test.

### Adding a new completion item kind

The `CompletionItemKind` enum in `handlers/completion.zig` already has all 25
LSP kinds. Pick the appropriate one when creating items in the builder.
