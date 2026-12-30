app [handlers] { pf: platform "./platform/main.roc" }

# Each handler is given a record holding an effect, and none calls it.
handlers : List((U64, { effect! : U64 => U64 } => U64))
handlers = [|n, _io| n + 1, |n, _io| n * 2]
