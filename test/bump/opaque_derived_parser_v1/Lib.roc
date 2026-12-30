Lib :: [].{
    Tagged(a) :: { name : Str }.{
        parser_for : _

        make : Str, a -> Tagged(a)
        make = |name, _| Tagged.{ name }
    }
}
