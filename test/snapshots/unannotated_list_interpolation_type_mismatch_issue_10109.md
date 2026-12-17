# META
~~~ini
description=Interpolating a mapped List in an unannotated function reports a type mismatch (issue 10109)
type=file
~~~
# SOURCE
~~~roc
f = |list| {
    inner = list.map(|x| "${x}")
    "<tr>${inner}</tr>"
}

expect f(["a"]) == "x"
~~~
# EXPECTED
TYPE MISMATCH - unannotated_list_interpolation_type_mismatch_issue_10109.md:3:12:3:17
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 3 12) (end 3 17))
		(headline
			(reflow "This expression is used in an unexpected way."))
		(document
			(source-region (file "unannotated_list_interpolation_type_mismatch_issue_10109.md") (start 3 12) (end 3 17) (annotation error) (line-text "    \"<tr>${inner}</tr>\""))
			(line-break)
			(reflow "It has the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "List(b)")
			(line-break)
			(indent 1)
			(text "  where [")
			(line-break)
			(indent 1)
			(text "    a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)]),")
			(line-break)
			(indent 1)
			(text "    b.from_interpolation : List(Str) -> Try(Iter(a) -> b, [InvalidInterpolation(Str)]),")
			(line-break)
			(indent 1)
			(text "  ]")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "But you are trying to use it as:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "Str")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "To get a representation of this value for debugging, use")
			(reflow " ")
			(annotated code "Str.inspect")
			(reflow "."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,StringStart,StringPart,OpenStringInterpolation,LowerIdent,CloseStringInterpolation,StringPart,StringEnd,CloseRound,
StringStart,StringPart,OpenStringInterpolation,LowerIdent,CloseStringInterpolation,StringPart,StringEnd,
CloseCurly,
KwExpect,LowerIdent,NoSpaceOpenRound,OpenSquare,StringStart,StringPart,StringEnd,CloseSquare,CloseRound,OpEquals,StringStart,StringPart,StringEnd,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-ident (raw "list")))
				(e-block
					(statements
						(s-decl
							(p-ident (raw "inner"))
							(e-method-call (method ".map")
								(receiver
									(e-ident (raw "list")))
								(args
									(e-lambda
										(args
											(p-ident (raw "x")))
										(e-string
											(e-string-part (raw ""))
											(e-ident (raw "x"))
											(e-string-part (raw "")))))))
						(e-string
							(e-string-part (raw "<tr>"))
							(e-ident (raw "inner"))
							(e-string-part (raw "</tr>")))))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "f"))
					(e-list
						(e-string
							(e-string-part (raw "a")))))
				(e-string
					(e-string-part (raw "x")))))))
~~~
# FORMATTED
~~~roc
f = |list| {
	inner = list.map(|x| "${x}")
	"<tr>${inner}</tr>"
}

expect f(["a"]) == "x"
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "f"))
		(e-lambda
			(args
				(p-assign (ident "list")))
			(e-block
				(s-let
					(p-assign (ident "inner"))
					(e-dispatch-call (method "map") (constraint-fn-var 308)
						(receiver
							(e-lookup-local
								(p-assign (ident "list"))))
						(args
							(e-lambda
								(args
									(p-assign (ident "x")))
								(e-block
									(s-let
										(p-assign (ident "#interp_0"))
										(e-lookup-local
											(p-assign (ident "x"))))
									(e-interpolation (constraint-fn-var 294) (dispatcher-var 14)
										(first
											(e-literal (string "")))
										(parts
											(e-lookup-local
												(p-assign (ident "#interp_0")))
											(e-literal (string "")))))))))
				(e-block
					(s-let
						(p-assign (ident "#interp_1"))
						(e-lookup-local
							(p-assign (ident "inner"))))
					(e-interpolation (constraint-fn-var 320) (dispatcher-var 24)
						(first
							(e-literal (string "<tr>")))
						(parts
							(e-lookup-local
								(p-assign (ident "#interp_1")))
							(e-literal (string "</tr>"))))))))
	(s-expect
		(e-block
			(s-var
				(p-var-assign (ident "#expect_slot_0"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_1"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(e-if
				(if-branches
					(if-branch
						(e-block
							(s-let
								(p-assign (ident "#expect_value_1"))
								(e-method-eq (negated "false")
									(lhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-call (constraint-fn-var 350)
													(e-runtime-error (tag "erroneous_value_expr"))
													(e-list
														(elems
															(e-string
																(e-literal (string "a")))))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_0"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))
									(rhs
										(e-string
											(e-literal (string "x"))))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_1"))
								(e-nominal-external
									(builtin)
									(e-tag (name "Ok")
										(args
											(e-lookup-local
												(p-assign (ident "#expect_value_1")))))))
							(e-lookup-local
								(p-assign (ident "#expect_value_1"))))
						(e-nominal-external
							(builtin)
							(e-tag (name "True")))))
				(if-else
					(e-expect-err (snippet "expect f(["a"]) == "x"")
						(e-list
							(elems
								(e-call (constraint-fn-var 379)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 383)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_1"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "c -> d where [c.map : c, (item -> e) -> g, d.from_interpolation : List(Str) -> Try(Iter(g) -> d, [InvalidInterpolation(Str)]), e.from_interpolation : List(Str) -> Try(Iter(item) -> e, [InvalidInterpolation(Str)])]")))
	(expressions
		(expr (type "c -> d where [c.map : c, (item -> e) -> g, d.from_interpolation : List(Str) -> Try(Iter(g) -> d, [InvalidInterpolation(Str)]), e.from_interpolation : List(Str) -> Try(Iter(item) -> e, [InvalidInterpolation(Str)])]"))))
~~~
