# META
~~~ini
description=A $-prefixed record field is a different field from the same name without the $, so the type checker rejects one where the other is expected
type=snippet
~~~
# SOURCE
~~~roc
needs_dollar : { $foo : U64 } -> U64
needs_dollar = |r| r.$foo

wrong = needs_dollar({ foo: 1 })

both : { $foo : U64, foo : Str } -> Str
both = |r| "${r.$foo.to_str()} ${r.foo}"

right = both({ foo: "a", $foo: 2 })
~~~
# EXPECTED
TYPE MISMATCH - dollar_prefix_field_distinct_from_plain.md:4:9:4:9
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 4 22) (end 4 32))
		(headline
			(reflow "The")
			(reflow " ")
			(reflow "first")
			(reflow " ")
			(reflow "argument being passed to this function has the wrong type."))
		(document
			(source-underlines
				(display (file "dollar_prefix_field_distinct_from_plain.md") (start 4 9) (end 4 33) (annotation dim) (line-text "wrong = needs_dollar({ foo: 1 })"))
				(underline (start 4 22) (end 4 32) (annotation error)))
			(line-break)
			(reflow "This argument has the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "{ foo: a } where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "But")
			(reflow " ")
			(annotated code "needs_dollar")
			(reflow " ")
			(reflow "needs the")
			(reflow " ")
			(reflow "first")
			(reflow " ")
			(reflow "argument to be:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "{ $foo: U64 }")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "Maybe")
			(reflow " ")
			(annotated code "foo")
			(reflow " ")
			(reflow "should be")
			(reflow " ")
			(annotated code "$foo")
			(reflow "?"))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,CloseCurly,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotLowerIdent,
LowerIdent,OpAssign,LowerIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,Int,CloseCurly,CloseRound,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,StringStart,StringPart,OpenStringInterpolation,LowerIdent,NoSpaceDotLowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,CloseStringInterpolation,StringPart,OpenStringInterpolation,LowerIdent,NoSpaceDotLowerIdent,CloseStringInterpolation,StringPart,StringEnd,
LowerIdent,OpAssign,LowerIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,StringStart,StringPart,StringEnd,Comma,LowerIdent,OpColon,Int,CloseCurly,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "needs_dollar")
			(ty-fn
				(ty-record
					(anno-record-field (name "$foo")
						(ty (name "U64"))))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "needs_dollar"))
			(e-lambda
				(args
					(p-ident (raw "r")))
				(e-field-access
					(receiver
						(e-ident (raw "r")))
					(segment (mode "required") (field "$foo")))))
		(s-decl
			(p-ident (raw "wrong"))
			(e-apply
				(e-ident (raw "needs_dollar"))
				(e-record
					(field (field "foo")
						(e-int (raw "1"))))))
		(s-type-anno (name "both")
			(ty-fn
				(ty-record
					(anno-record-field (name "$foo")
						(ty (name "U64")))
					(anno-record-field (name "foo")
						(ty (name "Str"))))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "both"))
			(e-lambda
				(args
					(p-ident (raw "r")))
				(e-string
					(e-string-part (raw ""))
					(e-method-call (method ".to_str")
						(receiver
							(e-field-access
								(receiver
									(e-ident (raw "r")))
								(segment (mode "required") (field "$foo"))))
						(args))
					(e-string-part (raw " "))
					(e-field-access
						(receiver
							(e-ident (raw "r")))
						(segment (mode "required") (field "foo")))
					(e-string-part (raw "")))))
		(s-decl
			(p-ident (raw "right"))
			(e-apply
				(e-ident (raw "both"))
				(e-record
					(field (field "foo")
						(e-string
							(e-string-part (raw "a"))))
					(field (field "$foo")
						(e-int (raw "2"))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "needs_dollar"))
		(e-lambda
			(args
				(p-assign (ident "r")))
			(e-field-access
				(receiver
					(e-lookup-local
						(p-assign (ident "r"))))
				(segments
					(segment (name "$foo") (mode "required")))))
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "$foo")
						(ty-lookup (name "U64") (builtin))))
				(ty-lookup (name "U64") (builtin)))))
	(d-let
		(p-assign (ident "wrong"))
		(e-runtime-error (tag "erroneous_value_expr")))
	(d-let
		(p-assign (ident "both"))
		(e-lambda
			(args
				(p-assign (ident "r")))
			(e-block
				(s-let
					(p-assign (ident "#interp_0"))
					(e-dispatch-call (method "to_str") (constraint-fn-var 277)
						(receiver
							(e-field-access
								(receiver
									(e-lookup-local
										(p-assign (ident "r"))))
								(segments
									(segment (name "$foo") (mode "required")))))
						(args)))
				(s-let
					(p-assign (ident "#interp_1"))
					(e-field-access
						(receiver
							(e-lookup-local
								(p-assign (ident "r"))))
						(segments
							(segment (name "foo") (mode "required")))))
				(e-interpolation
					(first
						(e-literal (string "")))
					(parts
						(e-lookup-local
							(p-assign (ident "#interp_0")))
						(e-literal (string " "))
						(e-lookup-local
							(p-assign (ident "#interp_1")))
						(e-literal (string ""))))))
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "$foo")
						(ty-lookup (name "U64") (builtin)))
					(field (field "foo")
						(ty-lookup (name "Str") (builtin))))
				(ty-lookup (name "Str") (builtin)))))
	(d-let
		(p-assign (ident "right"))
		(e-call (constraint-fn-var 284)
			(e-lookup-local
				(p-assign (ident "both")))
			(e-record
				(fields
					(field (name "foo")
						(e-string
							(e-literal (string "a"))))
					(field (name "$foo")
						(e-num (value "2"))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ $foo: U64 } -> U64"))
		(patt (type "Error"))
		(patt (type "{ $foo: U64, foo: Str } -> Str"))
		(patt (type "Str")))
	(expressions
		(expr (type "{ $foo: U64 } -> U64"))
		(expr (type "Error"))
		(expr (type "{ $foo: U64, foo: Str } -> Str"))
		(expr (type "Str"))))
~~~
