# `all` has no annotation, so `xs.map_try(...)` is a `where` requirement whose
# result error row is a bare row variable, and `?` composes that variable as
# the tail of `all`'s own error row after the `Bad` its other branch builds.
# At a call on a `List`, `List.map_try` returns `Bad` in that variable, so the
# variable holds a tag its row already names (design.md "Row Union
# Normalization"), and the requirement's dictionary and `all`'s result must
# both read it at the type the checker recorded for it.
QuestionTailSharedWithRequirement :: [].{}

all = |xs| if xs.is_empty() Err(Bad("a")) else Ok(xs.map_try(|_| Err(Bad("b")))?)

describe : List(Str) -> Str
describe = |xs| {
    match all(xs) {
        Ok(_) => "ok"
        Err(Bad(s)) => s
    }
}

expect all([]) == Err(Bad("a"))
expect describe([]) == "a"
expect describe(["x"]) == "b"
