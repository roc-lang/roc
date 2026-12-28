app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Regression test for issue 13505: `step` is written directly as the record
# field, so it generalizes at its construction edge over its tag union's
# extension. Each mode steps the counter to the same total; the input fixes
# the length so compile-time evaluation cannot remove the loop.

Counter :: { step : () -> [Next(U64, Counter), Done] }.{
    count : U64, U64 -> Counter
    count = |i, n| Counter.{ step: || if i >= n Done else Next(i, Counter.count(i + 1, n)) }
}

sum_all : Counter, U64 -> U64
sum_all = |c, acc|
    match (c.step)() {
        Next(x, rest) => sum_all(rest, acc + x)
        Done => acc
    }

run! : Str => Str
run! = |input| {
    n = Str.count_utf8_bytes(input).to_u64() * 4000
    before = Host.alloc_count!()
    total = sum_all(Counter.count(0, n), 0)
    allocs = Host.alloc_count!() - before
    "total ${total.to_str()} allocs ${allocs.to_str()}"
}
