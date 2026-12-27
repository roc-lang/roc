# META
~~~ini
description=A function cannot read a var declared outside it, but can capture a constant holding its value
type=snippet
~~~
# SOURCE
~~~roc
reads_outer = |items| {
	var $total = 0
	for item in items {
		$total = $total + item
	}
	items.map(|item| item / $total)
}

reads_constant = |items| {
	var $total = 0
	for item in items {
		$total = $total + item
	}
	total = $total
	items.map(|item| item / total)
}

name_is_taken = |items| {
	var $items = items
	$items = $items.append(1)
	|item| $items.append(item)
}

reads_and_writes = || {
	var $count = 0
	add_one = || {
		$count = $count + 1
		$count
	}
	(add_one, $count)
}

reads_in_method = |n| {
	var $offset = n
	$offset = $offset + 1
	Counter := { count : U64 }.{
		value = |counter| counter.count + $offset
	}
	Counter.{ count: $offset }.value()
}
~~~
# EXPECTED
CLOSING OVER A VAR - var_captured_by_function.md:6:26:6:32
CLOSING OVER A VAR - var_captured_by_function.md:21:9:21:15
VAR REASSIGNMENT ERROR - var_captured_by_function.md:27:3:27:9
CLOSING OVER A VAR - var_captured_by_function.md:28:3:28:9
CLOSING OVER A VAR - var_captured_by_function.md:37:37:37:44
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Closing Over A Var")
		(region (start 6 26) (end 6 32))
		(headline
			(reflow "This function can't use ")
			(annotated symbol-unqualified "$total")
			(reflow ", because it is a ")
			(annotated keyword "var")
			(reflow " declared outside the function."))
		(document
			(source-region (file "var_captured_by_function.md") (start 6 26) (end 6 32) (annotation error) (line-text "\titems.map(|item| item / $total)"))
			(line-break)
			(reflow "Functions can't close over a ")
			(annotated keyword "var")
			(reflow ", because it might be reassigned after the function is defined. Instead, you can assign its value to a constant outside the function, and use that constant inside the function:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "total = $total")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Closing Over A Var")
		(region (start 21 9) (end 21 15))
		(headline
			(reflow "This function can't use ")
			(annotated symbol-unqualified "$items")
			(reflow ", because it is a ")
			(annotated keyword "var")
			(reflow " declared outside the function."))
		(document
			(source-region (file "var_captured_by_function.md") (start 21 9) (end 21 15) (annotation error) (line-text "\t|item| $items.append(item)"))
			(line-break)
			(reflow "Functions can't close over a ")
			(annotated keyword "var")
			(reflow ", because it might be reassigned after the function is defined. Instead, you can assign its value to a constant outside the function, and use that constant inside the function:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "current_items = $items")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Var Reassignment Error")
		(region (start 27 3) (end 27 9))
		(headline
			(reflow "Cannot reassign a ")
			(annotated keyword "var")
			(reflow " from outside the function where it was declared."))
		(document
			(source-region (file "var_captured_by_function.md") (start 27 3) (end 27 9) (annotation error) (line-text "\t\t$count = $count + 1"))
			(line-break)
			(reflow "Variables declared with ")
			(annotated keyword "var")
			(reflow " can only be reassigned within the same function scope.")))
	(report
		(severity runtime_error)
		(title "Closing Over A Var")
		(region (start 28 3) (end 28 9))
		(headline
			(reflow "This function can't use ")
			(annotated symbol-unqualified "$count")
			(reflow ", because it is a ")
			(annotated keyword "var")
			(reflow " declared outside the function."))
		(document
			(source-region (file "var_captured_by_function.md") (start 28 3) (end 28 9) (annotation error) (line-text "\t\t$count"))
			(line-break)
			(reflow "Functions can't close over a ")
			(annotated keyword "var")
			(reflow ", because it might be reassigned after the function is defined. Instead, you can assign its value to a constant outside the function, and use that constant inside the function:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "count = $count")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Closing Over A Var")
		(region (start 37 37) (end 37 44))
		(headline
			(reflow "This function can't use ")
			(annotated symbol-unqualified "$offset")
			(reflow ", because it is a ")
			(annotated keyword "var")
			(reflow " declared outside the function."))
		(document
			(source-region (file "var_captured_by_function.md") (start 37 37) (end 37 44) (annotation error) (line-text "\t\tvalue = |counter| counter.count + $offset"))
			(line-break)
			(reflow "Methods can't capture values from the function body around them. Pass ")
			(annotated symbol-unqualified "$offset")
			(reflow " to the method as an argument instead."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
KwFor,LowerIdent,KwIn,LowerIdent,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,LowerIdent,
CloseCurly,
LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,LowerIdent,OpSlash,LowerIdent,CloseRound,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
KwFor,LowerIdent,KwIn,LowerIdent,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,LowerIdent,
CloseCurly,
LowerIdent,OpAssign,LowerIdent,
LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,OpBar,LowerIdent,OpBar,LowerIdent,OpSlash,LowerIdent,CloseRound,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
LowerIdent,OpAssign,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,Int,CloseRound,
OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
CloseCurly,
LowerIdent,OpAssign,OpBar,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
LowerIdent,OpAssign,OpBar,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
LowerIdent,
CloseCurly,
OpenRound,LowerIdent,Comma,LowerIdent,CloseRound,
CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,LowerIdent,OpAssign,LowerIdent,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
UpperIdent,OpColonEqual,OpenCurly,LowerIdent,OpColon,UpperIdent,CloseCurly,Dot,OpenCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,NoSpaceDotLowerIdent,OpPlus,LowerIdent,
CloseCurly,
UpperIdent,Dot,OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "reads_outer"))
			(e-lambda
				(args
					(p-ident (raw "items")))
				(e-block
					(statements
						(s-var (name "$total")
							(e-int (raw "0")))
						(s-for
							(p-ident (raw "item"))
							(e-ident (raw "items"))
							(e-block
								(statements
									(s-decl
										(p-ident (raw "$total"))
										(e-binop (op "+")
											(e-ident (raw "$total"))
											(e-ident (raw "item")))))))
						(e-method-call (method ".map")
							(receiver
								(e-ident (raw "items")))
							(args
								(e-lambda
									(args
										(p-ident (raw "item")))
									(e-binop (op "/")
										(e-ident (raw "item"))
										(e-ident (raw "$total"))))))))))
		(s-decl
			(p-ident (raw "reads_constant"))
			(e-lambda
				(args
					(p-ident (raw "items")))
				(e-block
					(statements
						(s-var (name "$total")
							(e-int (raw "0")))
						(s-for
							(p-ident (raw "item"))
							(e-ident (raw "items"))
							(e-block
								(statements
									(s-decl
										(p-ident (raw "$total"))
										(e-binop (op "+")
											(e-ident (raw "$total"))
											(e-ident (raw "item")))))))
						(s-decl
							(p-ident (raw "total"))
							(e-ident (raw "$total")))
						(e-method-call (method ".map")
							(receiver
								(e-ident (raw "items")))
							(args
								(e-lambda
									(args
										(p-ident (raw "item")))
									(e-binop (op "/")
										(e-ident (raw "item"))
										(e-ident (raw "total"))))))))))
		(s-decl
			(p-ident (raw "name_is_taken"))
			(e-lambda
				(args
					(p-ident (raw "items")))
				(e-block
					(statements
						(s-var (name "$items")
							(e-ident (raw "items")))
						(s-decl
							(p-ident (raw "$items"))
							(e-method-call (method ".append")
								(receiver
									(e-ident (raw "$items")))
								(args
									(e-int (raw "1")))))
						(e-lambda
							(args
								(p-ident (raw "item")))
							(e-method-call (method ".append")
								(receiver
									(e-ident (raw "$items")))
								(args
									(e-ident (raw "item")))))))))
		(s-decl
			(p-ident (raw "reads_and_writes"))
			(e-lambda
				(args)
				(e-block
					(statements
						(s-var (name "$count")
							(e-int (raw "0")))
						(s-decl
							(p-ident (raw "add_one"))
							(e-lambda
								(args)
								(e-block
									(statements
										(s-decl
											(p-ident (raw "$count"))
											(e-binop (op "+")
												(e-ident (raw "$count"))
												(e-int (raw "1"))))
										(e-ident (raw "$count"))))))
						(e-tuple
							(e-ident (raw "add_one"))
							(e-ident (raw "$count")))))))
		(s-decl
			(p-ident (raw "reads_in_method"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-var (name "$offset")
							(e-ident (raw "n")))
						(s-decl
							(p-ident (raw "$offset"))
							(e-binop (op "+")
								(e-ident (raw "$offset"))
								(e-int (raw "1"))))
						(s-type-decl
							(header (name "Counter")
								(args))
							(ty-record
								(anno-record-field (name "count")
									(ty (name "U64"))))
							(associated
								(s-decl
									(p-ident (raw "value"))
									(e-lambda
										(args
											(p-ident (raw "counter")))
										(e-binop (op "+")
											(e-field-access
												(receiver
													(e-ident (raw "counter")))
												(segment (mode "required") (field "count")))
											(e-ident (raw "$offset")))))))
						(e-method-call (method ".value")
							(receiver
								(e-nominal-record
									(mapper (e-tag (raw "Counter")))
									(backing (e-record
											(field (field "count")
												(e-ident (raw "$offset")))))))
							(args))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "reads_outer"))
		(e-lambda
			(args
				(p-assign (ident "items")))
			(e-block
				(s-var
					(p-var-assign (ident "$total"))
					(e-num (value "0")))
				(s-for
					(p-assign (ident "item"))
					(e-lookup-local
						(p-assign (ident "items")))
					(e-block
						(s-reassign
							(p-var-assign (ident "$total"))
							(e-dispatch-call (method "plus") (constraint-fn-var 350)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$total"))))
								(args
									(e-lookup-local
										(p-assign (ident "item"))))))
						(e-empty_record)))
				(e-dispatch-call (method "map") (constraint-fn-var 353)
					(receiver
						(e-lookup-local
							(p-assign (ident "items"))))
					(args
						(e-lambda
							(args
								(p-assign (ident "item")))
							(e-runtime-error (tag "erroneous_value_expr")
								(e-lookup-local
									(p-assign (ident "item")))
								(e-runtime-error (tag "var_captured_by_function")))))))))
	(d-let
		(p-assign (ident "reads_constant"))
		(e-lambda
			(args
				(p-assign (ident "items")))
			(e-block
				(s-var
					(p-var-assign (ident "$total"))
					(e-num (value "0")))
				(s-for
					(p-assign (ident "item"))
					(e-lookup-local
						(p-assign (ident "items")))
					(e-block
						(s-reassign
							(p-var-assign (ident "$total"))
							(e-dispatch-call (method "plus") (constraint-fn-var 371)
								(receiver
									(e-lookup-local
										(p-var-assign (ident "$total"))))
								(args
									(e-lookup-local
										(p-assign (ident "item"))))))
						(e-empty_record)))
				(s-let
					(p-assign (ident "total"))
					(e-lookup-local
						(p-var-assign (ident "$total"))))
				(e-dispatch-call (method "map") (constraint-fn-var 374)
					(receiver
						(e-lookup-local
							(p-assign (ident "items"))))
					(args
						(e-closure
							(captures
								(capture (ident "total")))
							(e-lambda
								(args
									(p-assign (ident "item")))
								(e-dispatch-call (method "div_by") (constraint-fn-var 373)
									(receiver
										(e-lookup-local
											(p-assign (ident "item"))))
									(args
										(e-lookup-local
											(p-assign (ident "total"))))))))))))
	(d-let
		(p-assign (ident "name_is_taken"))
		(e-lambda
			(args
				(p-assign (ident "items")))
			(e-block
				(s-var
					(p-var-assign (ident "$items"))
					(e-lookup-local
						(p-assign (ident "items"))))
				(s-reassign
					(p-var-assign (ident "$items"))
					(e-dispatch-call (method "append") (constraint-fn-var 383)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$items"))))
						(args
							(e-num (value "1")))))
				(e-lambda
					(args
						(p-assign (ident "item")))
					(e-runtime-error (tag "erroneous_value_expr"))))))
	(d-let
		(p-assign (ident "reads_and_writes"))
		(e-lambda
			(args)
			(e-block
				(s-var
					(p-var-assign (ident "$count"))
					(e-num (value "0")))
				(s-let
					(p-assign (ident "add_one"))
					(e-lambda
						(args)
						(e-block
							(s-runtime-error (tag "var_across_function_boundary"))
							(e-runtime-error (tag "var_captured_by_function")))))
				(e-tuple
					(elems
						(e-lookup-local
							(p-assign (ident "add_one")))
						(e-lookup-local
							(p-var-assign (ident "$count"))))))))
	(d-let
		(p-assign (ident "reads_in_method"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-var
					(p-var-assign (ident "$offset"))
					(e-lookup-local
						(p-assign (ident "n"))))
				(s-reassign
					(p-var-assign (ident "$offset"))
					(e-dispatch-call (method "plus") (constraint-fn-var 401)
						(receiver
							(e-lookup-local
								(p-var-assign (ident "$offset"))))
						(args
							(e-num (value "1")))))
				(s-nominal-decl
					(ty-header (name "Counter"))
					(ty-record
						(field (field "count")
							(ty-lookup (name "U64") (builtin)))))
				(s-let
					(p-assign (ident "Counter.value"))
					(e-lambda
						(args
							(p-assign (ident "counter")))
						(e-runtime-error (tag "erroneous_value_expr")
							(e-field-access
								(receiver
									(e-lookup-local
										(p-assign (ident "counter"))))
								(segments
									(segment (name "count") (mode "required"))))
							(e-runtime-error (tag "var_captured_by_method")))))
				(e-dispatch-call (method "value") (constraint-fn-var 410)
					(receiver
						(e-nominal (nominal "Counter")
							(e-record
								(fields
									(field (name "count")
										(e-lookup-local
											(p-var-assign (ident "$offset"))))))))
					(args)))))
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
		(patt (type "a -> b where [a.iter : a -> Iter(item), a.map : a, (_arg -> _ret) -> b, item.from_numeral : Numeral -> Try(item, [InvalidNumeral(Str)]), item.plus : item, item -> item]"))
		(patt (type "a -> b where [a.iter : a -> Iter(item), a.map : a, (item -> item) -> b, item.div_by : item, item -> item, item.from_numeral : Numeral -> Try(item, [InvalidNumeral(Str)]), item.plus : item, item -> item]"))
		(patt (type "a -> (_arg -> _ret) where [a.append : a, b -> a, b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)])]"))
		(patt (type "() -> ((() -> _ret), a) where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]"))
		(patt (type "U64 -> _ret")))
	(type_decls
		(nominal (type "Counter")
			(ty-header (name "Counter"))))
	(expressions
		(expr (type "a -> b where [a.iter : a -> Iter(item), a.map : a, (_arg -> _ret) -> b, item.from_numeral : Numeral -> Try(item, [InvalidNumeral(Str)]), item.plus : item, item -> item]"))
		(expr (type "a -> b where [a.iter : a -> Iter(item), a.map : a, (item -> item) -> b, item.div_by : item, item -> item, item.from_numeral : Numeral -> Try(item, [InvalidNumeral(Str)]), item.plus : item, item -> item]"))
		(expr (type "a -> (_arg -> _ret) where [a.append : a, b -> a, b.from_numeral : Numeral -> Try(b, [InvalidNumeral(Str)])]"))
		(expr (type "() -> ((() -> _ret), a) where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)])]"))
		(expr (type "U64 -> _ret"))))
~~~
