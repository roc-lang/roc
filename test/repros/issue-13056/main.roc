import Core
import Worker

# https://github.com/roc-lang/roc/issues/13056
# `program` holds a closure whose body names the preparation's `fail` only
# where its error type, which has no values, leaves the code unreachable.
program : Core.Program
program = Core.program(|| crash "declaration fixture unexpectedly initialized").with_workers([owner.registration([])])

owner : Worker.Preparation(U8, {}, Worker.Never)
owner = Worker.preparation({ name: "empty-owner", prepare!: |_input| Ok({}) })

main! = |args| {
	echo!("registered ${Str.join_with(program.names(), ",")}")
	echo!("prepared ${Str.join_with(program.prepare_all!(if (args.len() > 100) [] else [0]), ",")}")
	Ok({})
}
