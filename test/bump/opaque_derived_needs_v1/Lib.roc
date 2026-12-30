Lib :: [].{
    Shown(a) :: { value : a }.{
        encoder_for : encoding -> (Shown(a), state -> Try(state, err))
            where [encoding.encode_str : Str, state -> Try(state, err), a.show : a -> Str]
        encoder_for = |_encoding| {
            Encoding : encoding
            |shown, state| Encoding.encode_str(shown.value.show(), state)
        }
    }

    Event :: { name : Str }.{
        is_eq : _
    }

    Wrapped(a) :: { value : a }.{
        encoder_for : _
    }

    Headers :: { host : Str }.{
        parser_for : _
    }

    Unique(a) :: { items : List(a) }.{
        parser_for : _
    }

    Slot(a) :: [Full(a), Empty].{
        map : _
    }
}
