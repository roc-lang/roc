app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout

# Tests string patterns with captures: a small source (its bytes are in its
# own slot), a source on the heap on every target (its captures are slices
# of it), and a miss.

main! = || {
    show!("fooLbazRetc")
    show!("foo-a-longer-left-part-baz-right-etc")
    show!("foo")
}

show! = |s| {
    message = match s {
        "foo${bar}baz${qux}etc" => "${bar}/${qux}"
        _ => "miss"
    }
    Stdout.line!(message)
}
