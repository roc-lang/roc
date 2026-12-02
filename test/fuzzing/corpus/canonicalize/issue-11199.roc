# repro for https://github.com/roc-lang/roc/issues/10949
to_json = |a, b| Json.to_str({ a, b })

result = to_json("hi", {})
