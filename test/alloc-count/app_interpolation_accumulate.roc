app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Interpolating a string nothing else holds into its own replacement must
# append to it, growing its capacity geometrically, so N steps perform
# O(log N) growth reallocations. A string something else still holds keeps its
# bytes.
run! : Str => Str
run! = |input| {
    n = Str.count_utf8_bytes(input).to_u64() * 64

    before = Host.alloc_count!()
    var $out = ""
    var $i = 0
    while $i < n {
        $out = "${$out}, ${input}!"
        $i = $i + 1
    }
    allocs = Host.alloc_count!() - before

    kept = $out
    longer = "${$out}."

    amortized = allocs <= 32
    expect amortized

    "bytes: ${Str.count_utf8_bytes(kept).to_str()} ${Str.count_utf8_bytes(longer).to_str()}, amortized: ${Str.inspect(amortized)}"
}
