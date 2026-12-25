Lib :: [].{
    Tagged(a) :: { name : Str, extra : a }.{
        encoder_for : _

        make : Str, a -> Tagged(a)
        make = |name, extra| Tagged.{ name, extra }
    }
}
