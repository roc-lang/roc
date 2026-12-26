# Each `for` loop below iterates over an iterator built in the loop itself, so
# under --specialize=no it runs as a counter or index loop. Every loop must
# yield exactly what `collect` yields from the same iterator through the
# iterator protocol, and must call the chain's functions on exactly the items
# the protocol would. The base comes from the arguments, so the loops run at
# run time.
check = |name, got, want|
    if got == want {
        "${name}: ${Str.inspect(got)}\n"
    } else {
        "${name}: loop ${Str.inspect(got)} differs from collect ${Str.inspect(want)}\n"
    }

main! = |args| {
    k = args.len() + 1
    small = (k - 1).to_u8_wrap()
    signed = (k - 1).to_i8_wrap()
    list = [k, k + 4, k + 1, k + 9, k + 2]

    var $exclusive = []
    for i in k..<(k + 5) {
        $exclusive = $exclusive.append(i)
    }
    echo!(check("exclusive range", $exclusive, (k..<(k + 5)).iter().collect()))

    var $inclusive = []
    for i in k..=(k + 3) {
        $inclusive = $inclusive.append(i)
    }
    echo!(check("inclusive range", $inclusive, (k..=(k + 3)).iter().collect()))

    var $empty = []
    for i in (k + 3)..<k {
        $empty = $empty.append(i)
    }
    for i in (k + 3)..=(k + 2) {
        $empty = $empty.append(i)
    }
    echo!(check("empty ranges", $empty, []))

    var $top = []
    for i in (250.U8 + small)..=255 {
        $top = $top.append(i)
    }
    echo!(check("inclusive range up to the largest U8", $top, ((250.U8 + small)..=255).iter().collect()))

    var $below_top = []
    for i in (250.U8 + small)..<255 {
        $below_top = $below_top.append(i)
    }
    echo!(check("exclusive range up to the largest U8", $below_top, ((250.U8 + small)..<255).iter().collect()))

    var $negative = []
    for i in (-3.I8 + signed)..<(2 + signed) {
        $negative = $negative.append(i)
    }
    echo!(check("negative range", $negative, ((-3.I8 + signed)..<(2 + signed)).iter().collect()))

    var $whole_signed = []
    for i in (-128.I8 + signed)..=127 {
        $whole_signed = $whole_signed.append(i)
    }
    echo!("every I8: ${$whole_signed.len().to_str()} items from ${Str.inspect($whole_signed.first())} to ${Str.inspect($whole_signed.last())}\n")

    var $items = []
    for x in list {
        $items = $items.append(x)
    }
    echo!(check("list", $items, list.iter().collect()))

    var $reversed = []
    for x in list.iter_rev() {
        $reversed = $reversed.append(x)
    }
    echo!(check("reversed list", $reversed, list.iter_rev().collect()))

    var $bytes = []
    for b in "héllo".iter_utf8() {
        $bytes = $bytes.append(b)
    }
    echo!(check("string bytes", $bytes, "héllo".iter_utf8().collect()))

    var $chained = []
    for pair in list.iter().map(|x| x * 2).keep_if(|x| x > 4).with_index().take_first(3) {
        $chained = $chained.append(pair)
    }
    echo!(check("map, keep_if, with_index, take_first", $chained, list.iter().map(|x| x * 2).keep_if(|x| x > 4).with_index().take_first(3).collect()))

    var $dropped = []
    for i in (k..<(k + 12)).iter().drop_if(|i| i % 3 == 0).drop_first(2).with_index() {
        $dropped = $dropped.append(i)
    }
    echo!(check("range, drop_if, drop_first, with_index", $dropped, (k..<(k + 12)).iter().drop_if(|i| i % 3 == 0).drop_first(2).with_index().collect()))

    var $indexed_then_kept = []
    for pair in list.iter_rev().with_index().keep_if(|(index, _)| index % 2 == 0).drop_first(1) {
        $indexed_then_kept = $indexed_then_kept.append(pair)
    }
    echo!(check("reversed list, with_index, keep_if, drop_first", $indexed_then_kept, list.iter_rev().with_index().keep_if(|(index, _)| index % 2 == 0).drop_first(1).collect()))

    var $none_taken = []
    for x in list.iter().take_first(0) {
        $none_taken = $none_taken.append(x)
    }
    var $all_dropped = []
    for x in list.iter().drop_first(9) {
        $all_dropped = $all_dropped.append(x)
    }
    echo!(check("take_first(0) and drop_first past the end", $none_taken.concat($all_dropped), []))

    var $nested_take = []
    for x in (k..<(k + 100)).iter().take_first(6).map(|x| x + 1).take_first(4).keep_if(|x| x % 2 == 0) {
        $nested_take = $nested_take.append(x)
    }
    echo!(check("take_first inside and outside other adapters", $nested_take, (k..<(k + 100)).iter().take_first(6).map(|x| x + 1).take_first(4).keep_if(|x| x % 2 == 0).collect()))

    # The protocol never steps past what take_first takes, so the transform
    # never sees the fourth item.
    var $lazy = []
    for x in (k..<(k + 10)).iter().map(|x| if x == k + 3 crash "stepped past take_first" else x).take_first(3) {
        $lazy = $lazy.append(x)
    }
    echo!(check("map stops where take_first stops", $lazy, [k, k + 1, k + 2]))

    var $label = ""
    for b in "abc".iter_utf8().map(|b| b + 1) {
        $label = $label.concat(Str.from_utf8_lossy([b]))
    }
    echo!("mapped bytes: ${$label}\n")

    var $sum = 0
    for i in k..<(k + 1000) {
        if $sum > 20 {
            break
        }
        $sum = $sum + i
    }
    echo!("sum until it passes 20: ${$sum.to_str()}\n")

    var $words = []
    for word in ["a", "bb", "ccc", "dddd"].iter().keep_if(|word| word.count_utf8_bytes() != 2).map(|word| word.concat("!")) {
        $words = $words.append(word)
    }
    echo!(check("strings through keep_if and map", $words, ["a", "bb", "ccc", "dddd"].iter().keep_if(|word| word.count_utf8_bytes() != 2).map(|word| word.concat("!")).collect()))

    Ok({})
}
