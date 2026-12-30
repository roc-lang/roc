Lib :: [].{
    Label(a) :: { text : Str }.{
        encoder_for : _
    }

    Tagged(a) :: { title : Label(a), extra : a, spare : a }.{
        encoder_for : _
    }
}
