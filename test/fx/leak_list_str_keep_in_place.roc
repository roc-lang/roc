app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdin
import pf.Stdout

# Leak coverage for List.keep_if, List.keep_oks, and List.keep_errs over a
# unique List(Str), which they compact in place: a rejected item, or the Err
# or Ok value a transform drops, is released as soon as it is rejected, the
# kept items move down, and the emptied slots past them are cut off without
# being released again. The strings come from stdin and are 32 bytes, so a
# missed or doubled release shows up in the fx host's tracking allocator.

heap_str : Str, Str -> Str
heap_str = |seed, tag| Str.repeat(Str.concat(seed, tag), 8)

# Each item's tag letter and last byte, which tell its source and whether the
# transform marked it.
summary : List(Str) -> Str
summary = |list| Str.join_with(
    list.map(
        |s| {
            bytes = s.to_utf8()
            Str.from_utf8_lossy([bytes.get(3) ?? 0, bytes.last() ?? 0])
        },
    ),
    ",",
)

words : Str -> List(Str)
words = |seed| [heap_str(seed, "-a"), heap_str(seed, "-b"), heap_str(seed, "-c"), heap_str(seed, "-d"), heap_str(seed, "-e")]

main! = || {
    seed = Stdin.line!()
    keep_b_d = |s| Str.contains(s, "-b") or Str.contains(s, "-d")
    pick = |s| if keep_b_d(s) { Ok(Str.concat(s, "!")) } else { Err(Str.concat(s, "?")) }

    kept = List.keep_if(words(seed), keep_b_d)
    dropped = List.drop_if(words(seed), keep_b_d)
    oks = List.keep_oks(words(seed), pick)
    errs = List.keep_errs(words(seed), pick)
    none = List.keep_oks(words(seed), |s| Err(s))
    all = List.keep_errs(words(seed), |s| Err(s))

    Stdout.line!("${summary(kept)} ${summary(dropped)} ${summary(oks)} ${summary(errs)} [${summary(none)}] ${summary(all)}")
}
