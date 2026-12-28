app [run!] { pf: platform "./platform/main.roc" }

import pf.Host

# Regression test for issue 13505: a direct `for` loop
# over a list, or over `Str.iter_utf8`, allocates nothing, not even on loop
# entry, and an empty iterable allocates nothing either. The inputs depend on
# the hosted input so compile-time evaluation cannot remove the loops.
run! : Str => Str
run! = |input| {
    empty = Str.drop_prefix(input, input)
    items = List.repeat({ key: "u-ca", value: input, critical: False }, Str.count_utf8_bytes(input))
    no_items = List.repeat({ key: "u-ca", value: input, critical: False }, Str.count_utf8_bytes(empty))

    str_before = Host.alloc_count!()
    var $str_total = 0.U64
    for byte in input.iter_utf8() {
        $str_total = $str_total + byte.to_u64()
    }
    str_allocs = Host.alloc_count!() - str_before

    empty_str_before = Host.alloc_count!()
    var $empty_str_total = 0.U64
    for byte in empty.iter_utf8() {
        $empty_str_total = $empty_str_total + byte.to_u64()
    }
    empty_str_allocs = Host.alloc_count!() - empty_str_before

    list_before = Host.alloc_count!()
    var $list_total = 0.U64
    for item in items {
        $list_total = $list_total + item.value.count_utf8_bytes()
    }
    list_allocs = Host.alloc_count!() - list_before

    empty_list_before = Host.alloc_count!()
    var $empty_list_total = 0.U64
    for item in no_items {
        $empty_list_total = $empty_list_total + item.value.count_utf8_bytes()
    }
    empty_list_allocs = Host.alloc_count!() - empty_list_before

    "totals: ${$str_total.to_str()} ${$empty_str_total.to_str()} ${$list_total.to_str()} ${$empty_list_total.to_str()}, loop allocations: ${str_allocs.to_str()} ${empty_str_allocs.to_str()} ${list_allocs.to_str()} ${empty_list_allocs.to_str()}"
}
