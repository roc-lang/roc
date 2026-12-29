app [main!] { pf: platform "./static-lib-platform/main.roc" }

append_two : List(a), a, a -> List(a)
append_two = |xs, a, b| xs.append(a).append(b)

# The host supplies the seed at runtime. A polymorphic append of plain
# items and a structural inspection need neither the other list operations
# nor binary float formatting.
main! = |seed| {
    items = append_two([seed], seed + 1, seed + 2)
    Str.inspect({ count: items.len(), tag: Some(seed) })
}
