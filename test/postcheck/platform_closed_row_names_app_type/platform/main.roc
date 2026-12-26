platform ""
	requires {
		[Model : model] for update : model -> model
	}
	exposes []
	packages {}
	provides { "roc_main": main_for_host }
	targets: {
		inputs_dir: "targets/",
		x64glibc: {
			inputs: [app],
			output: Archive,
		},
	}

pick = |r, m| {
	x = match r {
		Ok(v) => update(v)
		Err(_) => update(m)
	}
	shown = Str.inspect(r)
	(x, shown)
}

make = |m| {
	local = |r| match r {
		Ok(v) => (update(v), Str.inspect(r))
		Err(_) => (update(m), Str.inspect(r))
	}
	fns = { f: |r| pick(r, m), local }
	fns
}

main_for_host : Model -> (Model, Str, Str, Str)
main_for_host = |m| {
	res : Try(Model, [Gone])
	res = Ok(m)
	fns = make(m)
	(_, b) = (fns.f)(res)
	(_, c) = (fns.local)(res)
	(x, a) = pick(res, m)
	(x, a, b, c)
}
