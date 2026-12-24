## The catalogue of worker tasks a program holds.
Core := [].{

	Prepared :: { prep : Str, ask! : (Str, List(U8) => List(U8)) }

	kept : Str, (Str, List(U8) => List(U8)) -> Prepared
	kept = |prep, ask!| { prep, ask! }

	Registration :: { name : Str, tasks : List(Str), prepare! : (List(U8) => Prepared) }

	registration_prepared : Str, List(Str), (List(U8) => Prepared) -> Registration
	registration_prepared = |name, tasks, prepare!| { name, tasks, prepare! }

	Program :: { view : () -> Str, workers : List(Registration) }.{

		with_workers : Program, List(Registration) -> Program
		with_workers = |p, registrations| { ..p, workers: p.workers.concat(registrations) }

		names : Program -> List(Str)
		names = |p| p.workers.map(|r| r.name)

		## Prepare every worker from `bytes`, and name what each prepared.
		prepare_all! : Program, List(U8) => List(Str)
		prepare_all! = |p, bytes| {
			var $names = []
			for r in p.workers {
				prepare! = r.prepare!
				prepared = prepare!(bytes)
				$names = $names.append(prepared.prep)
			}
			$names
		}
	}

	program : (() -> Str) -> Program
	program = |view| { view, workers: [] }
}
