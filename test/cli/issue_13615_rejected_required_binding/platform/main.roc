platform ""
    requires {} { handle : Str -> Str }
    exposes []
    packages {}
    provides { "roc_handle": handle_for_host }
    hosted {}

handle_for_host : Str -> Str
handle_for_host = handle
