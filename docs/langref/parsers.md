# Parsers

Roc has a built-in system for parsing data (such as JSON) into Roc values, and for encoding Roc values
back into data. It's based on [static dispatch](static-dispatch), and it separates two concerns:

- The _format_ (such as JSON) knows how to read and write basic things like strings, numbers, lists, and records.
- The _type_ being parsed (such as `{ name : Str, age : U64 }`) knows which of those basic things it's made of.

This means any format can work with any type, without either one needing to know about the other in advance.

## Parsing JSON

The builtin `Json` module parses JSON into any type that supports it, which is determined by type inference:

```roc
parse_user : Str -> Try({ name : Str, age : U64 }, [InvalidJson(Str)])
parse_user = |json| Json.parse(json)

parse_user("{\"name\": \"Sam\", \"age\": 30}") # Ok({ name: "Sam", age: 30 })

parse_user("{\"name\": \"Sam\"}") # Err(InvalidJson("Missing field: age"))

parse_user("{\"name\": 5}") # Err(InvalidJson("Expected a string, but found a number"))

parse_user("{\"name\": \"Sam\",") # Err(InvalidJson("Invalid JSON"))
```

When the input is valid JSON but doesn't fit the type, the message says what the type expected and what the
input had in its place. A number the type can't hold names the type and the number, as in
`"Expected a U8, but found the number 300"`, and a tuple read from an array of the wrong length gives
both lengths, as in `"Expected a list of 2 items, but found a list of 3 items"`. Malformed JSON gets a
syntax error instead, such as `"Invalid JSON"` or `"unterminated string"`.

The parser is determined entirely by the type. Here, since `parse_user` returns a record with a `name : Str` field
and an `age : U64` field, `Json.parse` expects a JSON object with a string field named `"name"` and a numeric field
named `"age"`.

`Json.to_str` goes the other direction, encoding a value as JSON:

```roc
Json.to_str({ name: "Sam", age: 30.U64 }) # {"age":30,"name":"Sam"}
```

The `Json` module also has variations for different conventions. For example, `Json.parser_camel()` returns a
parser which expects JSON fields in `camelCase` and converts them to Roc's `snake_case` field names (so a Roc field
named `user_id` is read from a JSON field named `"userId"`), and `Json.parse_trailing_commas` allows trailing
commas in arrays and objects.

## Which Types Can Be Parsed

Parsing and encoding work on these types automatically, as long as all the types they contain can be parsed or encoded too:

- Strings, numbers, and `Bool`
- [Records](records)
- [Tuples](tuples)
- [Tag unions](tag-unions)
- Lists, [dictionaries, and sets](dictionaries-and-sets)

How each of these is represented depends on the format. For example, in JSON, a record is an object,
and a tag without a payload (like `Active`) is a string (like `"Active"`).

### Optional Fields

When a record field might be missing from the input, you can make it an [optional field](records#optional-fields),
or you can give it a `Try` type whose error is `[Missing]`:

```roc
parse_user : Str -> Try({ name : Str, nickname ?: Str, email : Try(Str, [Missing]) }, [InvalidJson(Str)])
parse_user = |json| Json.parse(json)

parse_user("{\"name\": \"Sam\"}") # Ok({ name: "Sam", nickname: <missing>, email: Err(Missing) })
```

Use one or the other: a field can't be both optional and a `Try` of `[Missing]` when it's parsed or encoded,
because leaving it out would have two different meanings.

Fields which are neither optional, defaulted, nor a `Try` of `[Missing]` are required.
If they're absent, JSON returns `InvalidJson` with a message naming the missing field.

### Null

JSON has a `null` value, and it's a different thing from leaving a field out. `{"email": null}` says
there's an `email` field whose value is `null`, whereas `{}` doesn't mention `email` at all. A `Try` whose
error is `[Null]` accepts `null`, and parses it as `Err(Null)`:

```roc
parse_user : Str -> Try({ email : Try(Str, [Null]) }, [InvalidJson(Str)])
parse_user = |json| Json.parse(json)

parse_user("{\"email\": \"sam@example.com\"}") # Ok({ email: Ok("sam@example.com") })
parse_user("{\"email\": null}") # Ok({ email: Err(Null) })
parse_user("{}") # Err(InvalidJson("Missing field: email"))
```

This works anywhere a value can appear, not just in record fields. For example, a `List(Try(I64, [Null]))`
parses `[1, null, 3]` as `[Ok(1), Err(Null), Ok(3)]`.

By design, `[Missing]` and `[Null]` are never treated as the same thing. A `Try(Str, [Null])` field
doesn't accept being left out, as the last example shows, and a `Try(Str, [Missing])` field doesn't
accept `null`:

```roc
parse_user : Str -> Try({ nickname : Try(Str, [Missing]) }, [InvalidJson(Str)])
parse_user = |json| Json.parse(json)

parse_user("{}") # Ok({ nickname: Err(Missing) })
parse_user("{\"nickname\": null}") # Err(InvalidJson("Expected a string, but found null"))
```

Optional and defaulted fields don't accept `null` either. For them too, `null` is a value, and leaving
the field out is what makes it absent.

Keeping the two apart means encoding gives back what parsing read: `Json.to_str` writes `Err(Null)` as
`null` and leaves out a field holding `Err(Missing)`. If `null` parsed as `Err(Missing)`, encoding that
value would silently drop the field. That matters to programs where "set to `null`" and "not mentioned"
mean different things, such as a request that updates only the fields it mentions.

When a field might be either absent or `null`, nest one `Try` inside the other:

```roc
parse_item : Str -> Try({ count : Try(Try(I64, [Null]), [Missing]) }, [InvalidJson(Str)])
parse_item = |json| Json.parse(json)

parse_item("{}") # Ok({ count: Err(Missing) })
parse_item("{\"count\": null}") # Ok({ count: Ok(Err(Null)) })
parse_item("{\"count\": 3}") # Ok({ count: Ok(Ok(3)) })
```

### Nominal Types

[Nominal types](types#nominal-types) aren't parseable or encodable automatically, because their authors may
not want them to be. (For example, an [opaque type](types#opaque-nominal-types) might have internal details
that shouldn't be exposed in encoded data, or invariants that parsing arbitrary data could violate.)

To opt into the compiler's derived parser and encoder, a nominal type declares `parser_for : _` and `encoder_for : _`:

```roc
Point := { x : I64, y : I64 }.{
    parser_for : _
    encoder_for : _
}
```

Now `Json.parse` and `Json.to_str` work with `Point`, using the same representation as its backing record.
Alternatively, a type can implement `parser_for` and `encoder_for` itself, to use a custom representation. See
[Parsing and Encoding](static-dispatch#parsing-and-encoding) for an example.

## Parsers at Compile Time

Building a parser for a type is done once per type, and when it happens in a
[top-level constant](naming#constants), it happens at [compile time](compile-time). For example:

```roc
parse_request : Str -> Try(Request, [InvalidJson(Str)])
parse_request = Json.parser_camel()
```

Here, all the work of assembling a parser specialized for the `Request` type, including converting its
field names to `camelCase`, happens during compilation. At runtime, the program just runs the finished parser.

## Writing Generic Parsing Functions

A function which works with any JSON-parseable type can express that requirement using the `Json.Parseable`
[where alias](static-dispatch#aliases). Similarly, `Json.Encodable` describes any type which can be encoded as JSON:

```roc
from_json : Str -> Try(a, [InvalidJson(Str)]) where [a.Json.Parseable([InvalidJson(Str)])]
from_json = |src| Json.parse(src)

to_json : a -> Str where [a.Json.Encodable([])]
to_json = |value| Json.to_str(value)
```

## Other Formats

JSON isn't special. Any format can work with any parseable type, as long as the format implements
the methods that the type's parser needs, such as `parse_str` for reading strings and `parse_record_start`
for reading records. A format only needs to implement methods for the shapes it supports; using a type
whose shape a format doesn't support (for example, a tuple, with a format that has no tuple syntax) is a
compile-time error rather than a runtime one.

For example, besides `Json`, Roc's builtins also include `Encoding.HttpHeader`, which parses HTTP headers
into records:

```roc
parse_headers : Str -> Try({ content_length : U64, x_auth_token : Try(Str, [Missing]) }, [BadHeader, MissingHeader(Str)])
parse_headers = Encoding.HttpHeader.parser_for()
```

Formats can be implemented in packages, too, without any changes to the types they parse.

Each format owns its error type. Every parsing operation—including a nested type's custom
`parser_for`—returns that same error type, so a format can handle or retry failures from any
part of the value. For JSON, that's `[InvalidJson(Str)]`; a custom parser that validates a
domain value translates its validation errors into `InvalidJson` explicitly. Returning an
incompatible error from a nested parser is a compile-time error.

A format that supports required record fields also defines
`missing_field : encoding, Str -> err`. It receives the missing field's name and constructs
the format's error. Optional and defaulted fields don't need this method.

When the input has a dictionary entry whose key is equal to one that was already read,
according to the key type's `is_eq`, the later entry replaces the earlier one. (That can happen
even when the two keys look different in the input: as `F64` keys, `0.0` and `-0.0` are equal.)
This is the same for every format, and a format can't change it.

For tag unions, the format receives an
`Encoding.ParseTagUnionSpec(shape, encoding, state, err)`. Its `parse` method uses
those same encoding, state, and error types for the payload callbacks. Passing a
different type is a compile-time error, even if the format converts the result afterward.

## Performance

A parser reads its input directly into the Roc value being parsed. It doesn't first build some
general-purpose representation of the input (like a tree of JSON values) and then convert that
into the type you asked for. Successfully parsing a JSON object into a record doesn't allocate
anything except what the record itself needs, such as its strings and lists.

Error messages may allocate. A missing-field message includes the complete field name;
it fits in an inline string when its UTF-8 bytes fit the string's small-string capacity.
The `"Missing field: "` prefix leaves room for short names on 64-bit targets, but already
exceeds the 11-byte inline capacity on 32-bit targets. Failed parsing isn't universally
allocation-free.

That works because each parser is built specifically for one type, using
[static dispatch](static-dispatch#performance). The parser for `{ name : Str, age : U64 }` knows at
compile time that it's looking for exactly those two fields, and it calls the format's methods for
reading a string and a number directly. When the parser is a top-level constant, all of that
assembly happens [at compile time](#parsers-at-compile-time).

Encoding works the same way: `Json.to_str` writes the JSON text directly from the value, without
building an intermediate representation first.
