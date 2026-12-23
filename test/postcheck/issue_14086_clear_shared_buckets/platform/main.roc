platform ""
    requires {} { probe : { clear : U64, form : U64, key : U64 } -> U64 }
    exposes []
    packages {}
    provides { "roc_probe": probe_for_host }
    hosted {}
    targets: {}

probe_for_host : { clear : U64, form : U64, key : U64 } -> U64
probe_for_host = |input| probe(input)
