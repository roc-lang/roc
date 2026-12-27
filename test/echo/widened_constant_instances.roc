# Closed constants read by method bodies that are specialized at a wider result
# row than the one checking instantiated the method at: the constant keeps its
# own row and is widened into the body's.

closed_value : [Ok(Str), Err(Str)]
closed_value = Ok("cv")

closed_list : List([Ok(Str), Err(Str)])
closed_list = [Err("first"), Ok("second and long enough to be on the heap")]

make_err : Str -> [Ok(Str), Err(Str)]
make_err = |s| Err(s)

last_or : List([Ok(Str), Err(Str)]), [Ok(Str), Err(Str)] -> [Ok(Str), Err(Str)]
last_or = |items, default| match List.last(items) {
	Ok(found) => found
	Err(_) => default
}

Job := [Pending, Listed, Called].{
	status : Job -> [Ok(Str), Err(Str)]
	status = |job| match job {
		Pending => closed_value
		Listed => last_or(closed_list, closed_value)
		Called => make_err("called")
	}

	forward : Job -> [Ok(Str), Err(Str)]
	forward = |job| job.status()
}

describe : a -> [Ok(Str), Err(Str), Extra] where [a.status : a -> [Ok(Str), Err(Str)]]
describe = |x| x.status()

describe_more : a -> [Before, Ok(Str), Err(Str), Zebra] where [a.forward : a -> [Ok(Str), Err(Str)]]
describe_more = |x| x.forward()

show : [Ok(Str), Err(Str), Extra] -> Str
show = |v| match v {
	Ok(s) => "Ok(${s})"
	Err(e) => "Err(${e})"
	Extra => "Extra"
}

show_more : [Before, Ok(Str), Err(Str), Zebra] -> Str
show_more = |v| match v {
	Before => "Before"
	Ok(s) => "Ok(${s})"
	Err(e) => "Err(${e})"
	Zebra => "Zebra"
}

describe_local : a -> Str where [a.status : a -> [Ok(Str), Err(Str)]]
describe_local = |x| {
	widen = |y| y.status()
	show(widen(x))
}

main! = |_args| {
	for job in [Job.Pending, Job.Listed, Job.Called] {
		echo!("${show(describe(job))} ${show_more(describe_more(job))} ${describe_local(job)}\n")
	}
	Ok({})
}
