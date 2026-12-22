main! = |_args| {
    echo!("hi")
    Ok({})
}

double! = |n| {
    echo!("doubling ${n.to_str()}")
    n * 2
}

expect! double!(2) == 4

expect! {
    echo!("this one fails")
    double!(3) == 7
}

expect! {
    echo!("crashing")
    crash "default boom"
}
