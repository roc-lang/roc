# META
~~~ini
description=The left side of a var update call must be a var binding: an immutable binding, a top-level value, an undefined name, a field access and any other expression are each rejected with their own error; the target, arguments and handler of a rejected call are still canonicalized, so the names they use count as used and their errors are reported
type=snippet
~~~
# SOURCE
~~~roc
top_level = [1.U64]

f : List(U64) -> List(U64)
f = |items| {
	immutable = items
	immutable->append(1)
	top_level->append(2)
	$undefined->append(3)
	var $record = { list: items }
	$record.list->append(4)
	[1.U64]->append(5)
	extra = 6
	immutable->append(extra)
	immutable->append(missing)
	immutable
}
~~~
# EXPECTED
VAR UPDATE OF IMMUTABLE BINDING - var_update_call_target_errors.md:6:2:6:11
VAR UPDATE OF IMMUTABLE BINDING - var_update_call_target_errors.md:7:2:7:11
NAME NOT IN SCOPE - var_update_call_target_errors.md:8:2:8:12
VAR UPDATE OF A FIELD - var_update_call_target_errors.md:10:2:10:14
INVALID VAR UPDATE TARGET - var_update_call_target_errors.md:11:2:11:9
VAR UPDATE OF IMMUTABLE BINDING - var_update_call_target_errors.md:13:2:13:11
NAME NOT IN SCOPE - var_update_call_target_errors.md:14:20:14:27
VAR UPDATE OF IMMUTABLE BINDING - var_update_call_target_errors.md:14:2:14:11
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Var Update Of Immutable Binding")
		(region (start 6 2) (end 6 11))
		(headline
			(annotated symbol-unqualified "immutable")
			(reflow " is not a ")
			(annotated keyword "var")
			(reflow ", so ")
			(annotated code "->")
			(reflow " cannot update it."))
		(document
			(source-region (file "var_update_call_target_errors.md") (start 6 2) (end 6 11) (annotation error) (line-text "\timmutable->append(1)"))
			(line-break)
			(reflow "A var update call stores the method's result back into the binding on the left of ")
			(annotated code "->")
			(reflow ", so that binding must be declared with ")
			(annotated keyword "var")
			(reflow ". To call a method without storing its result, use ")
			(annotated code ".")
			(reflow " instead of ")
			(annotated code "->")
			(reflow ". To pass a value to a function, use ")
			(annotated code "|>")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Var Update Of Immutable Binding")
		(region (start 7 2) (end 7 11))
		(headline
			(annotated symbol-unqualified "top_level")
			(reflow " is not a ")
			(annotated keyword "var")
			(reflow ", so ")
			(annotated code "->")
			(reflow " cannot update it."))
		(document
			(source-region (file "var_update_call_target_errors.md") (start 7 2) (end 7 11) (annotation error) (line-text "\ttop_level->append(2)"))
			(line-break)
			(reflow "A var update call stores the method's result back into the binding on the left of ")
			(annotated code "->")
			(reflow ", so that binding must be declared with ")
			(annotated keyword "var")
			(reflow ". To call a method without storing its result, use ")
			(annotated code ".")
			(reflow " instead of ")
			(annotated code "->")
			(reflow ". To pass a value to a function, use ")
			(annotated code "|>")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Name Not In Scope")
		(region (start 8 2) (end 8 12))
		(headline
			(reflow "Nothing is named ")
			(annotated symbol-unqualified "$undefined")
			(reflow " in this scope."))
		(document
			(reflow "Is it misspelled, or is there an import missing?")
			(line-break)
			(line-break)
			(source-region (file "var_update_call_target_errors.md") (start 8 2) (end 8 12) (annotation error) (line-text "\t$undefined->append(3)"))))
	(report
		(severity runtime_error)
		(title "Var Update Of A Field")
		(region (start 10 2) (end 10 14))
		(headline
			(reflow "A var update call cannot update a record field."))
		(document
			(source-region (file "var_update_call_target_errors.md") (start 10 2) (end 10 14) (annotation error) (line-text "\t$record.list->append(4)"))
			(line-break)
			(annotated code "->")
			(reflow " stores the method's result back into a ")
			(annotated keyword "var")
			(reflow " binding, and a field is part of a record rather than a binding of its own. Update the whole record instead:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "$record = { ..$record, field: $record.field.method(args) }")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Invalid Var Update Target")
		(region (start 11 2) (end 11 9))
		(headline
			(reflow "The left side of ")
			(annotated code "->")
			(reflow " must be a ")
			(annotated keyword "var")
			(reflow " binding."))
		(document
			(source-region (file "var_update_call_target_errors.md") (start 11 2) (end 11 9) (annotation error) (line-text "\t[1.U64]->append(5)"))
			(line-break)
			(reflow "A var update call, like ")
			(annotated code "$items->append(item)")
			(reflow ", calls a method on a ")
			(annotated keyword "var")
			(reflow " binding and stores the result back into that binding. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Var Update Of Immutable Binding")
		(region (start 13 2) (end 13 11))
		(headline
			(annotated symbol-unqualified "immutable")
			(reflow " is not a ")
			(annotated keyword "var")
			(reflow ", so ")
			(annotated code "->")
			(reflow " cannot update it."))
		(document
			(source-region (file "var_update_call_target_errors.md") (start 13 2) (end 13 11) (annotation error) (line-text "\timmutable->append(extra)"))
			(line-break)
			(reflow "A var update call stores the method's result back into the binding on the left of ")
			(annotated code "->")
			(reflow ", so that binding must be declared with ")
			(annotated keyword "var")
			(reflow ". To call a method without storing its result, use ")
			(annotated code ".")
			(reflow " instead of ")
			(annotated code "->")
			(reflow ". To pass a value to a function, use ")
			(annotated code "|>")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Name Not In Scope")
		(region (start 14 20) (end 14 27))
		(headline
			(reflow "Nothing is named ")
			(annotated symbol-unqualified "missing")
			(reflow " in this scope."))
		(document
			(reflow "Is it misspelled, or is there an import missing?")
			(line-break)
			(line-break)
			(source-region (file "var_update_call_target_errors.md") (start 14 20) (end 14 27) (annotation error) (line-text "\timmutable->append(missing)"))))
	(report
		(severity runtime_error)
		(title "Var Update Of Immutable Binding")
		(region (start 14 2) (end 14 11))
		(headline
			(annotated symbol-unqualified "immutable")
			(reflow " is not a ")
			(annotated keyword "var")
			(reflow ", so ")
			(annotated code "->")
			(reflow " cannot update it."))
		(document
			(source-region (file "var_update_call_target_errors.md") (start 14 2) (end 14 11) (annotation error) (line-text "\timmutable->append(missing)"))
			(line-break)
			(reflow "A var update call stores the method's result back into the binding on the left of ")
			(annotated code "->")
			(reflow ", so that binding must be declared with ")
			(annotated keyword "var")
			(reflow ". To call a method without storing its result, use ")
			(annotated code ".")
			(reflow " instead of ")
			(annotated code "->")
			(reflow ". To pass a value to a function, use ")
			(annotated code "|>")
			(reflow "."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpenSquare,Int,NoSpaceDotUpperIdent,CloseSquare,
LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,OpArrow,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpAssign,LowerIdent,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
KwVar,LowerIdent,OpAssign,OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,
LowerIdent,NoSpaceDotLowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
OpenSquare,Int,NoSpaceDotUpperIdent,CloseSquare,OpArrow,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
LowerIdent,OpAssign,Int,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
LowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "top_level"))
			(e-list
				(e-typed-int (raw "1") (type "U64"))))
		(s-type-anno (name "f")
			(ty-fn
				(ty-apply
					(ty (name "List"))
					(ty (name "U64")))
				(ty-apply
					(ty (name "List"))
					(ty (name "U64")))))
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-ident (raw "items")))
				(e-block
					(statements
						(s-decl
							(p-ident (raw "immutable"))
							(e-ident (raw "items")))
						(e-var-update-call (method "append")
							(target
								(e-ident (raw "immutable")))
							(args
								(e-int (raw "1"))))
						(e-var-update-call (method "append")
							(target
								(e-ident (raw "top_level")))
							(args
								(e-int (raw "2"))))
						(e-var-update-call (method "append")
							(target
								(e-ident (raw "$undefined")))
							(args
								(e-int (raw "3"))))
						(s-var (name "$record")
							(e-record
								(field (field "list")
									(e-ident (raw "items")))))
						(e-var-update-call (method "append")
							(target
								(e-field-access
									(receiver
										(e-ident (raw "$record")))
									(segment (mode "required") (field "list"))))
							(args
								(e-int (raw "4"))))
						(e-var-update-call (method "append")
							(target
								(e-list
									(e-typed-int (raw "1") (type "U64"))))
							(args
								(e-int (raw "5"))))
						(s-decl
							(p-ident (raw "extra"))
							(e-int (raw "6")))
						(e-var-update-call (method "append")
							(target
								(e-ident (raw "immutable")))
							(args
								(e-ident (raw "extra"))))
						(e-var-update-call (method "append")
							(target
								(e-ident (raw "immutable")))
							(args
								(e-ident (raw "missing"))))
						(e-ident (raw "immutable"))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "top_level"))
		(e-list
			(elems
				(e-typed-int (value "1") (type "U64")))))
	(d-let
		(p-assign (ident "f"))
		(e-lambda
			(args
				(p-assign (ident "items")))
			(e-block
				(s-let
					(p-assign (ident "immutable"))
					(e-lookup-local
						(p-assign (ident "items"))))
				(s-runtime-error (tag "var_update_call_target_immutable"))
				(s-runtime-error (tag "var_update_call_target_immutable"))
				(s-runtime-error (tag "ident_not_in_scope"))
				(s-var
					(p-var-assign (ident "$record"))
					(e-record
						(fields
							(field (name "list")
								(e-lookup-local
									(p-assign (ident "items")))))))
				(s-runtime-error (tag "var_update_call_target_field"))
				(s-runtime-error (tag "var_update_call_target_not_binding"))
				(s-let
					(p-assign (ident "extra"))
					(e-num (value "6")))
				(s-runtime-error (tag "var_update_call_target_immutable"))
				(s-runtime-error (tag "var_update_call_target_immutable"))
				(e-lookup-local
					(p-assign (ident "immutable")))))
		(annotation
			(ty-fn (effectful false)
				(ty-apply (name "List") (builtin)
					(ty-lookup (name "U64") (builtin)))
				(ty-apply (name "List") (builtin)
					(ty-lookup (name "U64") (builtin)))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "List(U64)"))
		(patt (type "List(U64) -> List(U64)")))
	(expressions
		(expr (type "List(U64)"))
		(expr (type "List(U64) -> List(U64)"))))
~~~
