main! = |_args| Ok({})

expect (0.U64..<U64.highest).iter().prepended(5).first() == Ok(5)
expect (0.U64..<U64.highest).iter().prepended(5).len_if_known() == Err(Unknown)
expect (0.U64..<(U64.highest - 1)).iter().prepended(5).len_if_known() == Ok(U64.highest)
