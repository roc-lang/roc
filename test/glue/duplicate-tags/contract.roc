app [main!] { pf: platform "./main.roc" }

import pf.Host
import pf.A
import pf.B
import pf.C
import pf.D

is_ok : Try(a, err) -> Bool
is_ok = |result|
    match result {
        Ok(_) => True
        Err(_) => False
    }

# An optimized build leaves out inline `expect`s, so a failed check crashes.
require! : Bool, Str => {}
require! = |ok, message| if (ok) {} else {
    crash message
}

main! = || {
    host_unit = Host.fallible_unit!("host-unit")
    host_str = Host.fallible_str!("host-str")
    host_bytes = Host.fallible_bytes!("host-bytes")
    host_record = Host.fallible_record!("host-record")
    host_nested = Host.fallible_nested!("host-nested")
    require!(is_ok(host_unit), "hosted host unit mismatch")
    require!(is_ok(host_str), "hosted host str mismatch")
    require!(is_ok(host_bytes), "hosted host bytes mismatch")
    require!(is_ok(host_record), "hosted host record mismatch")
    require!(is_ok(host_nested), "hosted host nested mismatch")

    a_unit = A.unit!("a-unit")
    a_str = A.str!("a-str")
    a_bytes = A.bytes!("a-bytes")
    a_record = A.record!("a-record")
    a_nested = A.nested!("a-nested")
    require!(is_ok(a_unit), "hosted a unit mismatch")
    require!(is_ok(a_str), "hosted a str mismatch")
    require!(is_ok(a_bytes), "hosted a bytes mismatch")
    require!(is_ok(a_record), "hosted a record mismatch")
    require!(is_ok(a_nested), "hosted a nested mismatch")

    b_unit = B.unit!("b-unit")
    b_str = B.str!("b-str")
    b_bytes = B.bytes!("b-bytes")
    b_record = B.record!("b-record")
    b_nested = B.nested!("b-nested")
    require!(is_ok(b_unit), "hosted b unit mismatch")
    require!(is_ok(b_str), "hosted b str mismatch")
    require!(is_ok(b_bytes), "hosted b bytes mismatch")
    require!(is_ok(b_record), "hosted b record mismatch")
    require!(is_ok(b_nested), "hosted b nested mismatch")

    c_unit = C.unit!("c-unit")
    c_str = C.str!("c-str")
    c_bytes = C.bytes!("c-bytes")
    c_record = C.record!("c-record")
    c_nested = C.nested!("c-nested")
    require!(is_ok(c_unit), "hosted c unit mismatch")
    require!(is_ok(c_str), "hosted c str mismatch")
    require!(is_ok(c_bytes), "hosted c bytes mismatch")
    require!(is_ok(c_record), "hosted c record mismatch")
    require!(is_ok(c_nested), "hosted c nested mismatch")

    d_unit = D.unit!("d-unit")
    d_str = D.str!("d-str")
    d_bytes = D.bytes!("d-bytes")
    d_record = D.record!("d-record")
    d_nested = D.nested!("d-nested")
    require!(is_ok(d_unit), "hosted d unit mismatch")
    require!(is_ok(d_str), "hosted d str mismatch")
    require!(is_ok(d_bytes), "hosted d bytes mismatch")
    require!(is_ok(d_record), "hosted d record mismatch")
    require!(is_ok(d_nested), "hosted d nested mismatch")

    {}
}
