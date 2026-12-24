## A unique output buffer carried through container steps with caller state.
W := [].{
    Writer :: { out : List(U8), left : U64 }
    Container :: { outer_left : U64 }
    WriterWith(s) : { writer : W.Writer, state : s }

    new : {} -> W.Writer
    new = |_| { out: [], left: 1 }

    bytes : W.Writer -> List(U8)
    bytes = |w| {
        { out, left: _ } = w
        out
    }

    put_u64 : U64, W.Writer -> Try(W.Writer, err)
    put_u64 = |value, w| {
        { out, left } = w
        Ok({ out: out.append(value.to_u8_wrap()), left })
    }

    list_start : W.WriterWith(s), U64 -> { container : W.Container, rest : W.WriterWith(s) }
    list_start = |e, count| nest_start(e, 0x80, count)

    list_item : W.Container, W.WriterWith(s) -> { container : W.Container, rest : W.WriterWith(s) }
    list_item = |container, e| { container, rest: slot(e) }

    record_start : W.WriterWith(s), U64 -> { container : W.Container, rest : W.WriterWith(s) }
    record_start = |e, count| nest_start(e, 0xa0, count)

    record_field : W.Container, W.WriterWith(s), Str -> { container : W.Container, rest : W.WriterWith(s) }
    record_field = |container, { writer: { out, left }, state }, name|
        { container, rest: slot({ writer: { out: out.concat(name.to_utf8()), left }, state }) }

    end : W.Container, W.WriterWith(s) -> W.WriterWith(s)
    end = |{ outer_left }, { writer: { out, left: _ }, state }| { writer: { out, left: outer_left }, state }
}

nest_start : { writer : W.Writer, state : s }, U8, U64 -> { container : W.Container, rest : { writer : W.Writer, state : s } }
nest_start = |{ writer: { out, left }, state }, head, count|
    { container: { outer_left: left }, rest: { writer: { out: out.append(head), left: count }, state } }

slot : { writer : W.Writer, state : s } -> { writer : W.Writer, state : s }
slot = |{ writer: { out, left }, state }|
    { writer: { out, left: if (left == 0) 0 else left - 1 }, state }
