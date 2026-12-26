app [Model, update] { pf: platform "./platform/main.roc" }

Model : { n : U64 }

update : Model -> Model
update = |m| { n: m.n + 1 }
