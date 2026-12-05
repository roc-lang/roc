make_map : (a -> b) -> (I64 -> I64) where [a.decode : I64 -> a, b.encode : b -> I64]
make_map = |f| {
    wrapped : I64 -> I64
    wrapped = |input| {
        A : a
        value : a
        value = A.decode(input)

        output : b
        output = f(value)

        output.encode()
    }

    wrapped
}

use_it = {
    transform = make_map(|n| n + 1)
    transform(41)
}
