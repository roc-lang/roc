app [run!] { pf: platform "./platform/main.roc" }

# A `for` loop over a recursive call of the generic function it is in, at that
# function's own type, compiles and runs. Such a call's iterator reads its type
# table from the table the function itself received.
walk : List(a), U64 -> Iter(a)
walk = |list, n| {
    if n == 0 {
        list.iter()
    } else {
        var $count = 0.U64
        for _x in walk(list, n - 1) {
            $count = $count + 1
        }
        list.iter()
    }
}

run! : Str => Str
run! = |input| {
    var $total = 0.U64
    for x in walk([1.U64, Str.count_utf8_bytes(input)], 3) {
        $total = $total + x
    }
    var $joined = ""
    for item in walk([input, "!"], 2) {
        $joined = Str.concat($joined, item)
    }
    "recursive iterable: ${Str.inspect($total)} ${$joined}"
}
