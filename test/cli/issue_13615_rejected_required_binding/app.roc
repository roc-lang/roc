app [handle] { pf: platform "./platform/main.roc" }

# `Dict.empty()` leaves its key and value types unresolved, so the record has
# no `encoder_for` and checking rejects `handle`. The platform's lookup of that
# rejected requirement must report the error, not crash post-check lowering.
computation = |r| |_json| Json.to_str(r.queries)

handle = computation({ queries: Dict.empty(), plan: |s| s })
