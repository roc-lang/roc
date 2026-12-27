main! = |_args| {
    echo!("hi")
    Ok({})
}

expect 1 + 1 == 2

expect! {
    echo!("in test")
    1 == 1
}
