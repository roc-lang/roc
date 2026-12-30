Lib :: [].{
    Tagged(a) :: { name : Str }.{
        encoder_for : _

        make : Str, a -> Tagged(a)
        make = |name, _| Tagged.{ name }
    }
}
