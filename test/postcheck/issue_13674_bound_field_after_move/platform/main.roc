platform ""
    requires {} { probe : U64 -> U64 }
    exposes []
    packages {}
    provides { "roc_probe": probe_for_host }
    hosted {}
    targets: {}

probe_for_host : U64 -> U64
probe_for_host = |n| probe(n)
