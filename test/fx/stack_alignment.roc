app [main!] { pf: platform "./platform/main.roc" }

import pf.Stdout
import pf.Abi

## Roc lays out a record holding a Dec 16-aligned, and so must the frame slot
## a hidden result pointer names: code outside Roc may rely on it. AAPCS32
## promises only an 8-aligned stack, so the calls below come at several call
## depths, through two frame shapes: on a stack that is only 8-aligned, their
## frames would start at both 0 and 8 mod 16.
probe! : I32, U64 => Str
probe! = |n, depth| {
    if depth == 0 {
        slot = Abi.wide_slot!(n)
        "${Str.inspect(slot.value)} ${Str.inspect(slot.aligned)}"
    } else {
        # Not a tail call, so each depth keeps its own frame.
        "${probe!(n, depth - 1)}."
    }
}

probe_wide! : I32, U64, U64 => Str
probe_wide! = |n, depth, extra| {
    if depth == 0 {
        slot = Abi.wide_slot!(n)
        "${Str.inspect(slot.value)} ${Str.inspect(slot.aligned)} ${Str.inspect(extra)}"
    } else {
        "${probe_wide!(n, depth - 1, extra + 1)}!"
    }
}

main! = || {
    Stdout.line!(probe!(1, 0))
    Stdout.line!(probe!(2, 1))
    Stdout.line!(probe!(3, 2))
    Stdout.line!(probe!(4, 3))
    Stdout.line!(probe_wide!(5, 1, 0))
    Stdout.line!(probe_wide!(6, 2, 0))
}
