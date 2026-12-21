# META
~~~ini
description=A where-clause from_numeral contract makes an unpinned instantiated result defaultable, exactly like the from_numeral constraint a literal creates, so annotating a def with its own inferred constrained type does not change whether callers check
type=file
~~~
# SOURCE
~~~roc
app [main!] { pf: platform "../basic-cli/main.roc" }

sum : a -> b where [
	a.iter : a -> Iter(b),
	b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]),
	b.plus : b, b -> b,
]
sum = |iter| {
	var $s = 0
	for value in iter {
		$s = $s + value
	}
	$s
}

total = (1..=10) |> sum()

main! = |_| {}
~~~
# EXPECTED
INVALID VAR UPDATE TARGET - where_clause_from_numeral_defaults.md:16:9:16:17
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Var Update Target")
		(region (start 16 9) (end 16 17))
		(headline
			(reflow "The left side of ")
			(annotated code "->")
			(reflow " must be a ")
			(annotated keyword "var")
			(reflow " binding."))
		(document
			(source-region (file "where_clause_from_numeral_defaults.md") (start 16 9) (end 16 17) (annotation error) (line-text "total = (1..=10) |> sum()"))
			(line-break)
			(reflow "A var update call, like ")
			(annotated code "$items->append(item)")
			(reflow ", calls a method on a ")
			(annotated keyword "var")
			(reflow " binding and stores the result back into that binding. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow "."))))
~~~
# TOKENS
~~~zig
KwApp,OpenSquare,LowerIdent,CloseSquare,OpenCurly,LowerIdent,OpColon,KwPlatform,StringStart,StringPart,StringEnd,CloseCurly,
LowerIdent,OpColon,LowerIdent,OpArrow,LowerIdent,KwWhere,OpenSquare,
LowerIdent,NoSpaceDotLowerIdent,OpColon,LowerIdent,OpArrow,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,Comma,
LowerIdent,NoSpaceDotLowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,LowerIdent,Comma,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseSquare,CloseRound,Comma,
LowerIdent,NoSpaceDotLowerIdent,OpColon,LowerIdent,Comma,LowerIdent,OpArrow,LowerIdent,Comma,
CloseSquare,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
KwFor,LowerIdent,KwIn,LowerIdent,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,LowerIdent,
CloseCurly,
LowerIdent,
CloseCurly,
LowerIdent,OpAssign,OpenRound,Int,OpDoubleDotEquals,Int,CloseRound,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,
LowerIdent,OpAssign,OpBar,Underscore,OpBar,OpenCurly,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(app
		(provides
			(exposed-lower-ident
				(text "main!")))
		(record-field (name "pf")
			(e-string
				(e-string-part (raw "../basic-cli/main.roc"))))
		(packages
			(record-field (name "pf")
				(e-string
					(e-string-part (raw "../basic-cli/main.roc"))))))
	(statements
		(s-type-anno (name "sum")
			(ty-fn
				(ty-var (raw "a"))
				(ty-var (raw "b")))
			(where
				(method (mod-of "a") (name "iter")
					(ty-fn
						(ty-var (raw "a"))
						(ty-apply
							(ty (name "Iter"))
							(ty-var (raw "b")))))
				(method (mod-of "b") (name "from_numeral")
					(ty-fn
						(ty (name "Numeral"))
						(ty-apply
							(ty (name "Try"))
							(ty-var (raw "b"))
							(ty-tag-union
								(tags
									(ty-apply
										(ty (name "InvalidNumeral"))
										(ty (name "Str"))))))))
				(method (mod-of "b") (name "plus")
					(ty-fn
						(ty-var (raw "b"))
						(ty-var (raw "b"))
						(ty-var (raw "b"))))))
		(s-decl
			(p-ident (raw "sum"))
			(e-lambda
				(args
					(p-ident (raw "iter")))
				(e-block
					(statements
						(s-var (name "$s")
							(e-int (raw "0")))
						(s-for
							(p-ident (raw "value"))
							(e-ident (raw "iter"))
							(e-block
								(statements
									(s-decl
										(p-ident (raw "$s"))
										(e-binop (op "+")
											(e-ident (raw "$s"))
											(e-ident (raw "value")))))))
						(e-ident (raw "$s"))))))
		(s-decl
			(p-ident (raw "total"))
			(e-var-update-call (method "sum")
				(target
					(e-tuple
						(e-binop (op "..=")
							(e-int (raw "1"))
							(e-int (raw "10")))))
				(args)))
		(s-decl
			(p-ident (raw "main!"))
			(e-lambda
				(args
					(p-underscore))
				(e-record)))))
~~~
# FORMATTED
~~~roc
app [main!] { pf: platform "../basic-cli/main.roc" }

sum : a -> b
	where [
		a.iter : a -> Iter(b),
		b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]),
		b.plus : b, b -> b,
	]
sum = |iter| {
	var $s = 0
	for value in iter {
		$s = $s + value
	}
	$s
}

total = (1..=10) |> sum()

main! = |_| {}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "sum"))
		(e-lambda
			(args
				(p-assign (ident "iter")))
			(e-block
				(s-var
					(p-var-assign (ident "$s"))
					(e-num (value "0")))
				(s-for
					(p-assign (ident "value"))
					(e-lookup-local
						(p-assign (ident "iter")))
					(e-block
						(s-reassign
							(p-var-assign (ident "$s"))
							(e-dispatch-call (method "plus") (constraint-fn-var 335)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$s"))))
								(args
									(e-lookup-local
										(p-assign (ident "value"))))))
						(e-empty_record)))
				(e-lookup-local
					(p-var-assign (ident "$s")))))
		(annotation
			(ty-fn (effectful false)
				(ty-rigid-var (name "a"))
				(ty-rigid-var (name "b")))
			(where
				(method (ty-rigid-var-lookup (ty-rigid-var (name "a"))) (name "iter")
					(ty-fn (effectful false)
						(ty-rigid-var-lookup (ty-rigid-var (name "a")))
						(ty-apply (name "Iter") (builtin)
							(ty-rigid-var-lookup (ty-rigid-var (name "b"))))))
				(method (ty-rigid-var-lookup (ty-rigid-var (name "b"))) (name "from_numeral")
					(ty-fn (effectful false)
						(ty-lookup (name "Numeral") (builtin))
						(ty-apply (name "Try") (builtin)
							(ty-rigid-var-lookup (ty-rigid-var (name "b")))
							(ty-tag-union
								(ty-tag-name (name "InvalidNumeral")
									(ty-lookup (name "Str") (builtin)))))))
				(method (ty-rigid-var-lookup (ty-rigid-var (name "b"))) (name "plus")
					(ty-fn (effectful false)
						(ty-rigid-var-lookup (ty-rigid-var (name "b")))
						(ty-rigid-var-lookup (ty-rigid-var (name "b")))
						(ty-rigid-var-lookup (ty-rigid-var (name "b"))))))))
	(d-let
		(p-assign (ident "total"))
		(e-runtime-error (tag "var_update_call_target_not_binding")))
	(d-let
		(p-assign (ident "main!"))
		(e-lambda
			(args
				(p-underscore))
			(e-empty_record))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "a -> b where [a.iter : a -> Iter(b), b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]), b.plus : b, b -> b]"))
		(patt (type "Error"))
		(patt (type "_arg -> {}")))
	(expressions
		(expr (type "a -> b where [a.iter : a -> Iter(b), b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)]), b.plus : b, b -> b]"))
		(expr (type "Error"))
		(expr (type "_arg -> {}"))))
~~~
