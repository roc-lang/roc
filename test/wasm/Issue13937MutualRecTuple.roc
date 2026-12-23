# Mutually recursive functions returning a tuple `(Model, List(Str))` where a
# match arm returns the helper call directly in tail position (#13937).
Issue13937MutualRecTuple := [].{
	Model : { id : Str, log : Str }
	Msg : [Nav(Str), Cmd(Bool), Raw(Str)]

	handle : Model, Bool -> (Model, List(Str))
	handle = |model, ok|
		if (!ok) {
			(m2, effs) = update_model(model, Nav("x"))
			(m2, effs)
		} else {
			(model, ["one", "two"])
		}

	update_model : Model, Msg -> (Model, List(Str))
	update_model = |model, msg|
		match msg {
			Nav(p) => ({ ..model, log: p }, ["nav"])
			Cmd(ok) => handle(model, ok)
			Raw(s) => update_model(model, Cmd(s == "ok"))
		}
}
