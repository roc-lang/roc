platform "" requires { main! : Str => Try({}, [Exit(I32)]) } exposes [] packages {} provides { "main": main_for_host }

main_for_host = |_| Ok({})
