platform ""
    requires {} { probe : { count : U64, form : U64, limit : U64 } -> U64 }
    exposes []
    packages {}
    provides { "roc_probe": probe_for_host }
    hosted {}
    targets: {}

probe_for_host : { count : U64, form : U64, limit : U64 } -> U64
probe_for_host = |input| probe(input)
