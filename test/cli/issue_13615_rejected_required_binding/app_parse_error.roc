app [handle] { pf: platform "./platform/main.roc" }

# `exposing` is a reserved word, so this local is a parse error and checking
# rejects `handle`. The platform's lookup of that rejected requirement must
# report the error, not crash post-check lowering.
pure = |f| |_json| Json.to_str(f({}))

handle = pure(|_| {
    exposing = |xs| xs
    exposing("a")
})
