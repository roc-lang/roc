Lib :: [].{
    Shown(a) :: { value : a }.{
        encoder_for : encoding -> (Shown(a), state -> Try(state, err))
            where [encoding.encode_str : Str, state -> Try(state, err), a.show : a -> Str]
        encoder_for = |_encoding| {
            Encoding : encoding
            |shown, state| Encoding.encode_str(shown.value.show(), state)
        }
    }

    Event :: { name : Str, run : Str -> Str }.{
        is_eq : _
    }

    Wrapped(a) :: { value : a, shown : Shown(a) }.{
        encoder_for : _
    }

    Headers :: { host : Str, accept : List(Str) }.{
        parser_for : _
    }

    Unique(a) :: { items : Set(a) }.{
        parser_for : _
    }

    Slot(a) :: [Full(a), Named(Str), Empty].{
        map : _
    }
}
