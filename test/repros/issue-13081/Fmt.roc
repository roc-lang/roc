import lib.W

## The opaque encoder carries a function-containing type beside its unique writer.
Fmt := [].{
    Held : { f : U64 -> U64 }
    Enc :: { writer : W.Writer, held : List(Held) }

    Format :: {}.{
        rename_field : Format, Str -> Str
        rename_field = |_, name| name

        encode_u64 : U64, Enc -> Try(Enc, [])
        encode_u64 = |value, { writer: output, held }| W.put_u64(value, output).map_ok(|writer| Enc.{ writer, held })

        encode_list_start : Enc, U64 -> Try({ container : W.Container, rest : Enc }, err)
        encode_list_start = |{ writer: output, held }, count| Ok(step(W.list_start({ writer: output, state: held }, count)))

        encode_list_item : W.Container, Enc -> Try({ container : W.Container, rest : Enc }, err)
        encode_list_item = |container, { writer: output, held }| Ok(step(W.list_item(container, { writer: output, state: held })))

        encode_list_end : W.Container, Enc -> Try(Enc, err)
        encode_list_end = |container, { writer: output, held }| Ok(finish(W.end(container, { writer: output, state: held })))

        encode_record_start : Enc, U64 -> Try({ container : W.Container, rest : Enc }, err)
        encode_record_start = |{ writer: output, held }, count| Ok(step(W.record_start({ writer: output, state: held }, count)))

        encode_record_field : W.Container, Enc, Str -> Try({ container : W.Container, rest : Enc }, err)
        encode_record_field = |container, { writer: output, held }, name| Ok(step(W.record_field(container, { writer: output, state: held }, name)))

        encode_record_end : W.Container, Enc -> Try(Enc, err)
        encode_record_end = |container, { writer: output, held }| Ok(finish(W.end(container, { writer: output, state: held })))
    }

    step : { container : W.Container, rest : W.WriterWith(List(Held)) } -> { container : W.Container, rest : Enc }
    step = |{ container, rest }| { container, rest: finish(rest) }

    finish : W.WriterWith(List(Held)) -> Enc
    finish = |{ writer, state }| Enc.{ writer, held: state }

    encode : a -> List(U8) where [a.encoder_for : Format -> (a, Enc -> Try(Enc, []))]
    encode = |value| {
        Shape : a
        match Shape.encoder_for(Format.{})(value, Enc.{ writer: W.new({}), held: [] }) {
            Ok({ writer, held: _ }) => W.bytes(writer)
        }
    }
}
