sum = |list| {
    var $total = 0
    for n in list {
        $total = $total + n
    }
    while $total > 10 {
        $total = $total - 1
    }
    $total
}
