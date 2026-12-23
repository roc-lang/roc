# META
~~~ini
description=A body-required contract whose receiver only a lambda parameter reaches is rejected, inside or outside the lambda; a method call on a value stays pinnable by the lambda's parameter
type=file
~~~
# SOURCE
~~~roc
parse_dropped : Str -> Try(List(U64), [InvalidJson(Str)])
parse_dropped = |text| Json.parse(text).map_ok(|l| l.drop_last(1))

parse_explicit : Str -> Try(List(U64), [InvalidJson(Str)])
parse_explicit = |text| Json.parse(text).map_ok(|l| List.drop_last(l, 1))

ignore = |_f| 0

never_called = ignore(|x| x.to_str())

never_called_contract = ignore(|v| Json.to_str(v))
~~~
# EXPECTED
MISSING METHOD - static_dispatch_unresolved_through_callback.md:2:24:2:34
MISSING METHOD - static_dispatch_unresolved_through_callback.md:11:36:11:47
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Missing Method")
		(region (start 2 24) (end 2 34))
		(headline
			(reflow "This")
			(reflow " ")
			(annotated code "parser_for")
			(reflow " ")
			(reflow "call is on")
			(reflow " ")
			(reflow "a value of type")
			(reflow " ")
			(annotated code "a")
			(reflow ",")
			(reflow " ")
			(reflow "which never resolved to a concrete type,")
			(reflow " ")
			(reflow "so it has no")
			(reflow " ")
			(annotated code "parser_for")
			(reflow " ")
			(reflow "method."))
		(document
			(source-region (file "static_dispatch_unresolved_through_callback.md") (start 2 24) (end 2 34) (annotation error) (line-text "parse_dropped = |text| Json.parse(text).map_ok(|l| l.drop_last(1))"))
			(line-break)
			(reflow "Using the value somewhere that requires a specific type, or annotating it, will give it one.")))
	(report
		(severity runtime_error)
		(title "Missing Method")
		(region (start 11 36) (end 11 47))
		(headline
			(reflow "This")
			(reflow " ")
			(annotated code "encoder_for")
			(reflow " ")
			(reflow "call is on")
			(reflow " ")
			(reflow "a value of type")
			(reflow " ")
			(annotated code "a")
			(reflow ",")
			(reflow " ")
			(reflow "which never resolved to a concrete type,")
			(reflow " ")
			(reflow "so it has no")
			(reflow " ")
			(annotated code "encoder_for")
			(reflow " ")
			(reflow "method."))
		(document
			(source-region (file "static_dispatch_unresolved_through_callback.md") (start 11 36) (end 11 47) (annotation error) (line-text "never_called_contract = ignore(|v| Json.to_str(v))"))
			(line-break)
			(reflow "Using the value somewhere that requires a specific type, or annotating it, will give it one."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,Comma,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseSquare,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,NoSpaceDotLowerIdent,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,Int,CloseRound,CloseRound,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,Comma,OpenSquare,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseSquare,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,NoSpaceDotLowerIdent,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,Comma,Int,CloseRound,CloseRound,
LowerIdent,OpAssign,OpBar,NamedUnderscore,OpBar,Int,
LowerIdent,OpAssign,LowerIdent,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,CloseRound,
LowerIdent,OpAssign,LowerIdent,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "parse_dropped")
			(ty-fn
				(ty (name "Str"))
				(ty-apply
					(ty (name "Try"))
					(ty-apply
						(ty (name "List"))
						(ty (name "U64")))
					(ty-tag-union
						(tags
							(ty-apply
								(ty (name "InvalidJson"))
								(ty (name "Str"))))))))
		(s-decl
			(p-ident (raw "parse_dropped"))
			(e-lambda
				(args
					(p-ident (raw "text")))
				(e-method-call (method ".map_ok")
					(receiver
						(e-apply
							(e-ident (raw "Json.parse"))
							(e-ident (raw "text"))))
					(args
						(e-lambda
							(args
								(p-ident (raw "l")))
							(e-method-call (method ".drop_last")
								(receiver
									(e-ident (raw "l")))
								(args
									(e-int (raw "1")))))))))
		(s-type-anno (name "parse_explicit")
			(ty-fn
				(ty (name "Str"))
				(ty-apply
					(ty (name "Try"))
					(ty-apply
						(ty (name "List"))
						(ty (name "U64")))
					(ty-tag-union
						(tags
							(ty-apply
								(ty (name "InvalidJson"))
								(ty (name "Str"))))))))
		(s-decl
			(p-ident (raw "parse_explicit"))
			(e-lambda
				(args
					(p-ident (raw "text")))
				(e-method-call (method ".map_ok")
					(receiver
						(e-apply
							(e-ident (raw "Json.parse"))
							(e-ident (raw "text"))))
					(args
						(e-lambda
							(args
								(p-ident (raw "l")))
							(e-apply
								(e-ident (raw "List.drop_last"))
								(e-ident (raw "l"))
								(e-int (raw "1"))))))))
		(s-decl
			(p-ident (raw "ignore"))
			(e-lambda
				(args
					(p-ident (raw "_f")))
				(e-int (raw "0"))))
		(s-decl
			(p-ident (raw "never_called"))
			(e-apply
				(e-ident (raw "ignore"))
				(e-lambda
					(args
						(p-ident (raw "x")))
					(e-method-call (method ".to_str")
						(receiver
							(e-ident (raw "x")))
						(args)))))
		(s-decl
			(p-ident (raw "never_called_contract"))
			(e-apply
				(e-ident (raw "ignore"))
				(e-lambda
					(args
						(p-ident (raw "v")))
					(e-apply
						(e-ident (raw "Json.to_str"))
						(e-ident (raw "v"))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "parse_dropped"))
		(e-lambda
			(args
				(p-assign (ident "text")))
			(e-dispatch-call (method "map_ok") (constraint-fn-var 327)
				(receiver
					(e-call (constraint-fn-var 325)
						(e-runtime-error (tag "erroneous_value_expr"))
						(e-lookup-local
							(p-assign (ident "text")))))
				(args
					(e-lambda
						(args
							(p-assign (ident "l")))
						(e-dispatch-call (method "drop_last") (constraint-fn-var 338)
							(receiver
								(e-lookup-local
									(p-assign (ident "l"))))
							(args
								(e-num (value "1"))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Str") (builtin))
				(ty-apply (name "Try") (builtin)
					(ty-apply (name "List") (builtin)
						(ty-lookup (name "U64") (builtin)))
					(ty-tag-union
						(ty-tag-name (name "InvalidJson")
							(ty-lookup (name "Str") (builtin))))))))
	(d-let
		(p-assign (ident "parse_explicit"))
		(e-lambda
			(args
				(p-assign (ident "text")))
			(e-dispatch-call (method "map_ok") (constraint-fn-var 356)
				(receiver
					(e-call (constraint-fn-var 354)
						(e-lookup-external
							(builtin))
						(e-lookup-local
							(p-assign (ident "text")))))
				(args
					(e-lambda
						(args
							(p-assign (ident "l")))
						(e-call (constraint-fn-var 374)
							(e-lookup-external
								(builtin))
							(e-lookup-local
								(p-assign (ident "l")))
							(e-num (value "1")))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Str") (builtin))
				(ty-apply (name "Try") (builtin)
					(ty-apply (name "List") (builtin)
						(ty-lookup (name "U64") (builtin)))
					(ty-tag-union
						(ty-tag-name (name "InvalidJson")
							(ty-lookup (name "Str") (builtin))))))))
	(d-let
		(p-assign (ident "ignore"))
		(e-lambda
			(args
				(p-assign (ident "_f")))
			(e-num (value "0"))))
	(d-let
		(p-assign (ident "never_called"))
		(e-call (constraint-fn-var 455)
			(e-lookup-local
				(p-assign (ident "ignore")))
			(e-lambda
				(args
					(p-assign (ident "x")))
				(e-dispatch-call (method "to_str") (constraint-fn-var 454)
					(receiver
						(e-lookup-local
							(p-assign (ident "x"))))
					(args)))))
	(d-let
		(p-assign (ident "never_called_contract"))
		(e-call (constraint-fn-var 482)
			(e-lookup-local
				(p-assign (ident "ignore")))
			(e-lambda
				(args
					(p-assign (ident "v")))
				(e-call (constraint-fn-var 481)
					(e-runtime-error (tag "erroneous_value_expr"))
					(e-lookup-local
						(p-assign (ident "v"))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Str -> Try(List(U64), [InvalidJson(Str)])"))
		(patt (type "Str -> Try(List(U64), [InvalidJson(Str)])"))
		(patt (type "_arg -> c where [c.from_numeral : Numeral -> Try(c, [InvalidNumeral(Str)])]"))
		(patt (type "Dec"))
		(patt (type "Dec")))
	(expressions
		(expr (type "Str -> Try(List(U64), [InvalidJson(Str)])"))
		(expr (type "Str -> Try(List(U64), [InvalidJson(Str)])"))
		(expr (type "_arg -> c where [c.from_numeral : Numeral -> Try(c, [InvalidNumeral(Str)])]"))
		(expr (type "Dec"))
		(expr (type "Dec"))))
~~~
