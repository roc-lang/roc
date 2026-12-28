Color := [Red, Green].{
    name : Color -> Str
    name = |c| match c {
        Red => "red"
        Green => "green"
    }
}
