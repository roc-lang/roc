Lib :: [].{
    Label(a) :: { text : Str }.{
        encoder_for : _
    }

    Tagged(a) :: { name : Str, extra : a }.{
        encoder_for : _
    }
}
