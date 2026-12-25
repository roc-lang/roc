# META
~~~ini
description=Canonicalize panic in static_dispatch_registry invariant
type=file
~~~
# SOURCE
~~~roc
topThunk=||echo!("")main!=|_|{thunk=||echo!("")thunk()topThunk()
({}1E483647)}
~~~
# EXPECTED
EXPECTED TUPLE SEPARATOR - fuzz_crash_103.md:2:4:2:12
EFFECTFUL FUNCTION NAME - fuzz_crash_103.md:1:1:1:9
EFFECTFUL FUNCTION NAME - fuzz_crash_103.md:1:31:1:36
INVALID NUMBER - fuzz_crash_103.md:2:4:2:12
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Expected Tuple Separator")
		(region (start 2 4) (end 2 12))
		(headline
			(reflow "I was parsing a parenthesized expression or tuple, and I expected `,` or `)`."))
		(document
			(reflow "Separate tuple elements with commas and close the tuple or parenthesized expression with ")
			(annotated code ")")
			(reflow ".")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "(x, y)")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "fuzz_crash_103.md") (start 2 4) (end 2 12) (annotation error) (line-text "({}1E483647)}"))))
	(report
		(severity warning)
		(title "Effectful Function Name")
		(region (start 1 1) (end 1 9))
		(headline
			(reflow "This function")
			(reflow " ")
			(reflow "calls an effectful function")
			(reflow ",")
			(reflow " so there must be a")
			(reflow " ")
			(annotated code "!")
			(reflow " ")
			(reflow "at the end of its name."))
		(document
			(source-region (file "fuzz_crash_103.md") (start 1 1) (end 1 9) (annotation warning) (line-text "topThunk=||echo!(\"\")main!=|_|{thunk=||echo!(\"\")thunk()topThunk()"))
			(line-break)
			(line-break)
			(reflow "It calls an effectful function here:")
			(line-break)
			(source-region (file "fuzz_crash_103.md") (start 1 12) (end 1 21) (annotation warning) (line-text "topThunk=||echo!(\"\")main!=|_|{thunk=||echo!(\"\")thunk()topThunk()"))
			(line-break)
			(line-break)
			(reflow "Add a trailing")
			(reflow " ")
			(annotated code "!")
			(reflow " ")
			(reflow "to this function name.")))
	(report
		(severity warning)
		(title "Effectful Function Name")
		(region (start 1 31) (end 1 36))
		(headline
			(reflow "This function")
			(reflow " ")
			(reflow "calls an effectful function")
			(reflow ",")
			(reflow " so there must be a")
			(reflow " ")
			(annotated code "!")
			(reflow " ")
			(reflow "at the end of its name."))
		(document
			(source-region (file "fuzz_crash_103.md") (start 1 31) (end 1 36) (annotation warning) (line-text "topThunk=||echo!(\"\")main!=|_|{thunk=||echo!(\"\")thunk()topThunk()"))
			(line-break)
			(line-break)
			(reflow "It calls an effectful function here:")
			(line-break)
			(source-region (file "fuzz_crash_103.md") (start 1 39) (end 1 48) (annotation warning) (line-text "topThunk=||echo!(\"\")main!=|_|{thunk=||echo!(\"\")thunk()topThunk()"))
			(line-break)
			(line-break)
			(reflow "Add a trailing")
			(reflow " ")
			(annotated code "!")
			(reflow " ")
			(reflow "to this function name.")))
	(report
		(severity runtime_error)
		(title "Invalid Number")
		(region (start 2 4) (end 2 12))
		(headline
			(reflow "This number literal does not fit in the inferred type."))
		(document
			(source-region (file "fuzz_crash_103.md") (start 2 4) (end 2 12) (annotation error) (line-text "({}1E483647)}"))
			(line-break)
			(reflow "The inferred type is:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]")
			(annotation-end))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,OpBar,LowerIdent,NoSpaceOpenRound,StringStart,StringPart,StringEnd,CloseRound,LowerIdent,OpAssign,OpBar,Underscore,OpBar,OpenCurly,LowerIdent,OpAssign,OpBar,OpBar,LowerIdent,NoSpaceOpenRound,StringStart,StringPart,StringEnd,CloseRound,LowerIdent,NoSpaceOpenRound,CloseRound,LowerIdent,NoSpaceOpenRound,CloseRound,
OpenRound,OpenCurly,CloseCurly,Float,CloseRound,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "topThunk"))
			(e-lambda
				(args)
				(e-apply
					(e-ident (raw "echo!"))
					(e-string
						(e-string-part (raw ""))))))
		(s-decl
			(p-ident (raw "main!"))
			(e-lambda
				(args
					(p-underscore))
				(e-block
					(statements
						(s-decl
							(p-ident (raw "thunk"))
							(e-lambda
								(args)
								(e-apply
									(e-ident (raw "echo!"))
									(e-string
										(e-string-part (raw ""))))))
						(e-apply
							(e-ident (raw "thunk")))
						(e-apply
							(e-ident (raw "topThunk")))
						(e-tuple
							(e-record)
							(e-frac (raw "1E483647")))))))))
~~~
# FORMATTED
~~~roc
topThunk = || echo!("")

main! = |_| {
	thunk = || echo!("")
	thunk()
	topThunk()
	({}, 1E483647)
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "echo!"))
		(e-hosted-lambda (symbol "roc_default_echo_line")
			(args
				(p-assign (ident "_echo_arg"))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "Str") (builtin))
				(ty-record))))
	(d-let
		(p-assign (ident "topThunk"))
		(e-lambda
			(args)
			(e-call (constraint-fn-var 237)
				(e-lookup-local
					(p-assign (ident "echo!")))
				(e-string
					(e-literal (string ""))))))
	(d-let
		(p-assign (ident "main!"))
		(e-lambda
			(args
				(p-underscore))
			(e-block
				(s-let
					(p-assign (ident "thunk"))
					(e-lambda
						(args)
						(e-call (constraint-fn-var 240)
							(e-lookup-local
								(p-assign (ident "echo!")))
							(e-string
								(e-literal (string ""))))))
				(s-expr
					(e-call (constraint-fn-var 241)
						(e-lookup-local
							(p-assign (ident "thunk")))))
				(s-expr
					(e-call (constraint-fn-var 245)
						(e-lookup-local
							(p-assign (ident "topThunk")))))
				(e-tuple
					(elems
						(e-empty_record)
						(e-runtime-error (tag "erroneous_value_expr"))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Str => {}"))
		(patt (type "() => {}"))
		(patt (type "_arg => ({}, a) where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]")))
	(expressions
		(expr (type "Str => {}"))
		(expr (type "() => {}"))
		(expr (type "_arg => ({}, a) where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]"))))
~~~
