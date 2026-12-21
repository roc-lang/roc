# META
~~~ini
description=A var update call whose method's result does not fit its desugaring reports in terms of the call: a statement whose method returns a pair, and a value whose method does not return one
type=snippet
~~~
# SOURCE
~~~roc
Counter := { count : U64 }.{
	next : Counter -> (U64, Counter)
	next = |{ count }| (count, { count: count + 1 })

	bump : Counter -> Counter
	bump = |{ count }| { count: count + 1 }
}

statement_with_pair : Counter -> Counter
statement_with_pair = |counter| {
	var $counter = counter
	$counter->next()
	$counter
}

value_without_pair : Counter -> U64
value_without_pair = |counter| {
	var $counter = counter
	count = $counter->bump()
	count
}
~~~
# EXPECTED
TYPE MISMATCH - var_update_call_type_errors.md:12:2:12:18
TYPE MISMATCH - var_update_call_type_errors.md:19:10:19:26
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 12 2) (end 12 18))
		(headline
			(reflow "This var update call stores its method's result back in")
			(reflow " ")
			(annotated code "$counter")
			(reflow ", but the result does not have")
			(reflow " ")
			(annotated code "$counter")
			(reflow "'s type."))
		(document
			(source-region (file "var_update_call_type_errors.md") (start 12 2) (end 12 18) (annotation error) (line-text "\t$counter->next()"))
			(line-break)
			(reflow "The method returns:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "(U64, Counter)")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "But")
			(reflow " ")
			(annotated code "$counter")
			(reflow " ")
			(reflow "has the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "Counter")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "Written as a statement, the call means")
			(reflow " ")
			(annotated code "$counter = $counter.method(args)")
			(reflow ". If the method returns a pair of a result and the updated value, use the call as a value instead, as in")
			(reflow " ")
			(annotated code "result = $counter->method(args)")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 19 10) (end 19 26))
		(headline
			(reflow "This var update call is used as a value, so its method must return a pair of the call's value and the updated")
			(reflow " ")
			(annotated code "$counter")
			(reflow "."))
		(document
			(source-region (file "var_update_call_type_errors.md") (start 19 10) (end 19 26) (annotation error) (line-text "\tcount = $counter->bump()"))
			(line-break)
			(reflow "The method returns:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "Counter")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "But it needs to return a pair whose second element has")
			(reflow " ")
			(annotated code "$counter")
			(reflow "'s type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "(_field, Counter)")
			(annotation-end)
			(line-break)
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "Used as a value, the call means")
			(reflow " ")
			(annotated code "(result, $counter) = $counter.method(args)")
			(reflow ". To store the method's result in")
			(reflow " ")
			(annotated code "$counter")
			(reflow " ")
			(reflow "instead, write the call as a statement on its own line."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenCurly,LowerIdent,OpColon,UpperIdent,CloseCurly,Dot,OpenCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,OpenRound,UpperIdent,Comma,UpperIdent,CloseRound,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,CloseCurly,OpBar,OpenRound,LowerIdent,Comma,OpenCurly,LowerIdent,OpColon,LowerIdent,OpPlus,Int,CloseCurly,CloseRound,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,CloseCurly,OpBar,OpenCurly,LowerIdent,OpColon,LowerIdent,OpPlus,Int,CloseCurly,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,
LowerIdent,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
LowerIdent,OpAssign,LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,
LowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "Counter")
				(args))
			(ty-record
				(anno-record-field (name "count")
					(ty (name "U64"))))
			(associated
				(s-type-anno (name "next")
					(ty-fn
						(ty (name "Counter"))
						(ty-tuple
							(ty (name "U64"))
							(ty (name "Counter")))))
				(s-decl
					(p-ident (raw "next"))
					(e-lambda
						(args
							(p-record
								(field (name "count") (rest false))))
						(e-tuple
							(e-ident (raw "count"))
							(e-record
								(field (field "count")
									(e-binop (op "+")
										(e-ident (raw "count"))
										(e-int (raw "1"))))))))
				(s-type-anno (name "bump")
					(ty-fn
						(ty (name "Counter"))
						(ty (name "Counter"))))
				(s-decl
					(p-ident (raw "bump"))
					(e-lambda
						(args
							(p-record
								(field (name "count") (rest false))))
						(e-record
							(field (field "count")
								(e-binop (op "+")
									(e-ident (raw "count"))
									(e-int (raw "1")))))))))
		(s-type-anno (name "statement_with_pair")
			(ty-fn
				(ty (name "Counter"))
				(ty (name "Counter"))))
		(s-decl
			(p-ident (raw "statement_with_pair"))
			(e-lambda
				(args
					(p-ident (raw "counter")))
				(e-block
					(statements
						(s-var (name "$counter")
							(e-ident (raw "counter")))
						(e-var-update-call (method "next")
							(target
								(e-ident (raw "$counter")))
							(args))
						(e-ident (raw "$counter"))))))
		(s-type-anno (name "value_without_pair")
			(ty-fn
				(ty (name "Counter"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "value_without_pair"))
			(e-lambda
				(args
					(p-ident (raw "counter")))
				(e-block
					(statements
						(s-var (name "$counter")
							(e-ident (raw "counter")))
						(s-decl
							(p-ident (raw "count"))
							(e-var-update-call (method "bump")
								(target
									(e-ident (raw "$counter")))
								(args)))
						(e-ident (raw "count"))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "var_update_call_type_errors.Counter.next"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "count") (ident "count")
							(required
								(p-assign (ident "count")))))))
			(e-tuple
				(elems
					(e-lookup-local
						(p-assign (ident "count")))
					(e-record
						(fields
							(field (name "count")
								(e-dispatch-call (method "plus") (constraint-fn-var 308)
									(receiver
										(e-lookup-local
											(p-assign (ident "count"))))
									(args
										(e-num (value "1"))))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Counter") (local))
				(ty-tuple
					(ty-lookup (name "U64") (builtin))
					(ty-lookup (name "Counter") (local))))))
	(d-let
		(p-assign (ident "var_update_call_type_errors.Counter.bump"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "count") (ident "count")
							(required
								(p-assign (ident "count")))))))
			(e-record
				(fields
					(field (name "count")
						(e-dispatch-call (method "plus") (constraint-fn-var 319)
							(receiver
								(e-lookup-local
									(p-assign (ident "count"))))
							(args
								(e-num (value "1"))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Counter") (local))
				(ty-lookup (name "Counter") (local)))))
	(d-let
		(p-assign (ident "statement_with_pair"))
		(e-lambda
			(args
				(p-assign (ident "counter")))
			(e-block
				(s-var
					(p-var-assign (ident "$counter"))
					(e-lookup-local
						(p-assign (ident "counter"))))
				(s-runtime-error (tag "erroneous_value_expr"))
				(e-lookup-local
					(p-var-assign (ident "$counter")))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Counter") (local))
				(ty-lookup (name "Counter") (local)))))
	(d-let
		(p-assign (ident "value_without_pair"))
		(e-lambda
			(args
				(p-assign (ident "counter")))
			(e-block
				(s-var
					(p-var-assign (ident "$counter"))
					(e-lookup-local
						(p-assign (ident "counter"))))
				(s-let
					(p-assign (ident "count"))
					(e-block
						(s-runtime-error (tag "erroneous_value_expr"))
						(e-lookup-local
							(p-assign (ident "#var_update_0")))))
				(e-lookup-local
					(p-assign (ident "count")))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Counter") (local))
				(ty-lookup (name "U64") (builtin)))))
	(s-nominal-decl
		(ty-header (name "Counter"))
		(ty-record
			(field (field "count")
				(ty-lookup (name "U64") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Counter -> (U64, Counter)"))
		(patt (type "Counter -> Counter"))
		(patt (type "Counter -> Counter"))
		(patt (type "Counter -> U64")))
	(type_decls
		(nominal (type "Counter")
			(ty-header (name "Counter"))))
	(expressions
		(expr (type "Counter -> (U64, Counter)"))
		(expr (type "Counter -> Counter"))
		(expr (type "Counter -> Counter"))
		(expr (type "Counter -> U64"))))
~~~
