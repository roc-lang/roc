app [main!] { pf: platform "./static-lib-platform/main.roc" }

# Joining these lists copies each one with the C memory routine linked into the
# module, which must not recurse however long the copy is. The input comes from
# the host so that the lists are not built at compile time.

main! = |seed| {
    list = List.repeat(seed.to_u8_wrap(), 4194304)
    list.concat(list).len().to_str()
}
