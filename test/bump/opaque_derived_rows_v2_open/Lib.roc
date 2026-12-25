Lib :: [].{
    Shout :: [Shout].{
        encode_str : Str, List(U8) -> Try(List(U8), [])
        encode_str = |_, state| Ok(state)
    }

    Loud :: { text : Str }.{
        encoder_for : Shout -> (Loud, List(U8) -> Try(List(U8), []))
        encoder_for = |_| |_, state| Ok(state)
    }

    Tags(others) :: [Known, ..others].{
        encoder_for : _
    }

    Fields(others) :: { known : Str, ..others }.{
        parser_for : _
    }

    Message(a) :: { body : a, note : Loud }.{
        encoder_for : _
    }
}
