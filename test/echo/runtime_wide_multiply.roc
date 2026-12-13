# Checked 128-bit multiplies, driven by a runtime value so they reach the
# backends instead of being folded at compile time. The operands sit on both
# sides of the 64-bit boundary, where a backend may take a different path for
# operands that fit in 64 bits.
main! = |args| {
    k = args.len()
    i = |n| k.to_i128() + n
    u = |n| k.to_u128() + n

    show_i = |result| match result {
        Ok(value) => value.to_str()
        Err(_) => "overflow"
    }
    show_u = |result| match result {
        Ok(value) => value.to_str()
        Err(_) => "overflow"
    }

    i64_highest = i(I64.highest.to_i128())
    i64_lowest = i(I64.lowest.to_i128())
    two_64 = i(18446744073709551616)
    two_63 = i(9223372036854775808)


    u64_highest = u(U64.highest.to_u128())
    u_two_64 = u(18446744073709551616)

    results = [
        show_i(i64_highest.times_try(i64_highest)),
        show_i(i64_lowest.times_try(i64_lowest)),
        show_i(i64_lowest.times_try(i64_highest)),
        show_i(two_63.times_try(i64_lowest)),
        show_i(two_64.times_try(two_63)),
        show_i((0 - two_64).times_try(two_63)),
        show_i(i(I128.highest).times_try(i(2))),
        show_i(i(I128.lowest).times_try(i(-1))),
        show_i(i(I128.lowest).times_try(i(1))),
        (i64_lowest * i64_lowest).to_str(),
        (two_64 * i(-3)).to_str(),
        show_u(u64_highest.times_try(u64_highest)),
        show_u(u_two_64.times_try(u_two_64)),
        show_u(u(U128.highest).times_try(u(1))),
        show_u(u_two_64.times_try(u64_highest)),
        (u64_highest * u64_highest).to_str(),
    ]
    echo!(Str.join_with(results, " "))
    Ok({})
}
