app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout
import pf.Stdin

# Tests string patterns with captures: a small source (its bytes are in its
# own slot), a source on the heap on every target (its captures are slices
# of it), a miss, and a heap capture of an earlier match matched again, that
# outlives its source (its captures are slices of a slice).

main! = || {
    tail = Stdin.line!()
    show!("fooLbazRetc")
    show!("foo-a-longer-left-part-baz-right-etc")
    show!("foo")

    # The source is built at run time from stdin, so it is a heap allocation.
    # It is dropped once `kept` is taken from it, and `other` is built in its
    # place, so `kept` must keep the source's allocation alive.
    kept = inner_left(Str.concat("ABCDEFGHfoo-a-much-longer-inner-left-part-baz-", tail))
    other = Str.concat("ZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZZ", tail)
    Stdout.line!(kept)
    Stdout.line!(other)
}

show! = |s| {
    message = match s {
        "foo${bar}baz${qux}etc" => "${bar}/${qux}"
        _ => "miss"
    }
    Stdout.line!(message)
}

# The left capture of the capture after the eight-byte prefix.
inner_left = |s|
    match s {
        "ABCDEFGH${inner}>" => left(inner)
        _ => "miss"
    }

left = |s|
    match s {
        "foo${bar}baz${_qux}etc" => bar
        _ => "miss"
    }
