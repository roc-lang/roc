# A `where` clause on a record's row variable can require an encoder for the
# whole record, although `encoder_for` takes the format first. Each caller
# supplies the record's encoder: a plain record of its own fields, or a
# nominal type's. The values come from the program's arguments, so the
# encoders run in the built program.

app [main!] {}

line! = |text| echo!("${text}\n")

Model := { id : Str, n : U64 }.{
    encoder_for : _
}

encode : { id : Str, ..rest } -> Str where [rest.Json.Encodable([])]
encode = |r| Json.to_str(r)

label : { id : Str, ..rest } -> Str where [rest.Json.Encodable([])]
label = |r| "${r.id}: ${encode(r)}"

main! = |args| {
    count = args.len()
    text = args.first() ?? "s"
    line!(encode({ id: text, n: count }))
    line!(encode({ id: text, tags: [text, text] }))
    line!(label({ id: text, flag: Bool.True }))
    model : Model
    model = { id: text, n: count }
    line!(label(model))
    Ok({})
}
