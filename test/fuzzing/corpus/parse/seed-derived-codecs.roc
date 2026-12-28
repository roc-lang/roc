Item(a) := { key : Str, val : a }.{
    is_eq : _
    to_hash : _
    encoder_for : _
    parser_for : _
}

encode : a -> Str where [a.encoder_for : _]
encode = |x| Json.to_str(Item.{ key: "k", val: x })
