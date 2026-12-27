# META
~~~ini
description=A record pattern's rest lacks the fields the pattern takes out, so none of them can be updated, unset, read, or gained through a function
type=snippet
~~~
# SOURCE
~~~roc
push = |{ items, ..rest }, x| { ..rest, items: items.append(x) }

clear = |{ items: _, ..rest }| { ..rest, items: _ }

count = |{ items: _, ..rest }| rest.items.len()

strip = |{ items: _, ..rest }| rest

put_back = |record, items| { ..strip(record), items: record.items.concat(items) }

rename = |{ items: _, ..rest }, name| { ..rest, name: "${rest.name} ${name}" }
~~~
# EXPECTED
MISSING FIELD - record_rest_taken_field.md:1:41:1:63
MISSING FIELD - record_rest_taken_field.md:3:42:3:50
MISSING FIELD - record_rest_taken_field.md:5:36:5:42
CONFLICTING FIELD - record_rest_taken_field.md:9:1:9:9
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Missing Field")
		(region (start 1 41) (end 1 63))
		(headline
			(reflow "The")
			(reflow " ")
			(annotated code "rest")
			(reflow " ")
			(reflow "record does not have a field named")
			(reflow " ")
			(annotated code "items")
			(reflow "."))
		(document
			(source-region (file "record_rest_taken_field.md") (start 1 41) (end 1 63) (annotation error) (line-text "push = |{ items, ..rest }, x| { ..rest, items: items.append(x) }"))
			(line-break)
			(reflow "This pattern takes")
			(reflow " ")
			(annotated code "items")
			(reflow " ")
			(reflow "out of the record, so")
			(reflow " ")
			(annotated code "rest")
			(reflow " ")
			(reflow "holds only the other fields:")
			(line-break)
			(source-region (file "record_rest_taken_field.md") (start 1 9) (end 1 26) (annotation error) (line-text "push = |{ items, ..rest }, x| { ..rest, items: items.append(x) }"))
			(line-break)
			(annotated underline "Note:")
			(reflow " ")
			(reflow "You cannot add new fields to a record with the record update syntax.")
			(line-break)
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "To change")
			(reflow " ")
			(annotated code "items")
			(reflow " ")
			(reflow "and keep the other fields, give the whole record a name and update that.")))
	(report
		(severity runtime_error)
		(title "Missing Field")
		(region (start 3 42) (end 3 50))
		(headline
			(reflow "The")
			(reflow " ")
			(annotated code "rest")
			(reflow " ")
			(reflow "record does not have a field named")
			(reflow " ")
			(annotated code "items")
			(reflow "."))
		(document
			(source-region (file "record_rest_taken_field.md") (start 3 42) (end 3 50) (annotation error) (line-text "clear = |{ items: _, ..rest }| { ..rest, items: _ }"))
			(line-break)
			(reflow "This pattern takes")
			(reflow " ")
			(annotated code "items")
			(reflow " ")
			(reflow "out of the record, so")
			(reflow " ")
			(annotated code "rest")
			(reflow " ")
			(reflow "holds only the other fields:")
			(line-break)
			(source-region (file "record_rest_taken_field.md") (start 3 10) (end 3 30) (annotation error) (line-text "clear = |{ items: _, ..rest }| { ..rest, items: _ }"))
			(line-break)
			(annotated underline "Note:")
			(reflow " ")
			(reflow "You cannot add new fields to a record with the record update syntax.")
			(line-break)
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "To change")
			(reflow " ")
			(annotated code "items")
			(reflow " ")
			(reflow "and keep the other fields, give the whole record a name and update that.")))
	(report
		(severity runtime_error)
		(title "Missing Field")
		(region (start 5 36) (end 5 42))
		(headline
			(reflow "The")
			(reflow " ")
			(annotated code "rest")
			(reflow " ")
			(reflow "record does not have a field named")
			(reflow " ")
			(annotated code "items")
			(reflow "."))
		(document
			(source-region (file "record_rest_taken_field.md") (start 5 36) (end 5 42) (annotation error) (line-text "count = |{ items: _, ..rest }| rest.items.len()"))
			(line-break)
			(reflow "This pattern takes")
			(reflow " ")
			(annotated code "items")
			(reflow " ")
			(reflow "out of the record, so")
			(reflow " ")
			(annotated code "rest")
			(reflow " ")
			(reflow "holds only the other fields:")
			(line-break)
			(source-region (file "record_rest_taken_field.md") (start 5 10) (end 5 30) (annotation error) (line-text "count = |{ items: _, ..rest }| rest.items.len()"))
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "Get")
			(reflow " ")
			(annotated code "items")
			(reflow " ")
			(reflow "from the pattern instead of from")
			(reflow " ")
			(annotated code "rest")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Conflicting Field")
		(region (start 9 1) (end 9 9))
		(headline
			(reflow "The")
			(reflow " ")
			(annotated code "items")
			(reflow " ")
			(reflow "field")
			(reflow " ")
			(reflow "would be in the same record twice."))
		(document
			(source-region (file "record_rest_taken_field.md") (start 9 1) (end 9 9) (annotation error) (line-text "put_back = |record, items| { ..strip(record), items: record.items.concat(items) }"))
			(line-break)
			(reflow "One comes from here:")
			(line-break)
			(source-region (file "record_rest_taken_field.md") (start 9 13) (end 9 19) (annotation error) (line-text "put_back = |record, items| { ..strip(record), items: record.items.concat(items) }"))
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "{ items: a } where [a.concat : a, _arg -> _ret]")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "It also comes from here:")
			(line-break)
			(source-region (file "record_rest_taken_field.md") (start 9 28) (end 9 82) (annotation error) (line-text "put_back = |record, items| { ..strip(record), items: record.items.concat(items) }"))
			(line-break)
			(line-break)
			(reflow "where it is:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "{ items: _field }")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "A record has each field once. When a type or a pattern names a field next to `..`, the `..` part holds only the record's other fields."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,Comma,DoubleDot,LowerIdent,CloseCurly,Comma,LowerIdent,OpBar,OpenCurly,DoubleDot,LowerIdent,Comma,LowerIdent,OpColon,LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,CloseCurly,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,OpColon,Underscore,Comma,DoubleDot,LowerIdent,CloseCurly,OpBar,OpenCurly,DoubleDot,LowerIdent,Comma,LowerIdent,OpColon,Underscore,CloseCurly,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,OpColon,Underscore,Comma,DoubleDot,LowerIdent,CloseCurly,OpBar,LowerIdent,NoSpaceDotLowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,OpColon,Underscore,Comma,DoubleDot,LowerIdent,CloseCurly,OpBar,LowerIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,Comma,LowerIdent,OpBar,OpenCurly,DoubleDot,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,Comma,LowerIdent,OpColon,LowerIdent,NoSpaceDotLowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,CloseCurly,
LowerIdent,OpAssign,OpBar,OpenCurly,LowerIdent,OpColon,Underscore,Comma,DoubleDot,LowerIdent,CloseCurly,Comma,LowerIdent,OpBar,OpenCurly,DoubleDot,LowerIdent,Comma,LowerIdent,OpColon,StringStart,StringPart,OpenStringInterpolation,LowerIdent,NoSpaceDotLowerIdent,CloseStringInterpolation,StringPart,OpenStringInterpolation,LowerIdent,CloseStringInterpolation,StringPart,StringEnd,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "push"))
			(e-lambda
				(args
					(p-record
						(field (name "items") (rest false))
						(field (name "rest") (rest true)))
					(p-ident (raw "x")))
				(e-record
					(ext
						(e-ident (raw "rest")))
					(field (field "items")
						(e-method-call (method ".append")
							(receiver
								(e-ident (raw "items")))
							(args
								(e-ident (raw "x"))))))))
		(s-decl
			(p-ident (raw "clear"))
			(e-lambda
				(args
					(p-record
						(field (name "items") (rest false)
							(p-underscore))
						(field (name "rest") (rest true))))
				(e-record
					(ext
						(e-ident (raw "rest")))
					(field (field "items") (unset true)))))
		(s-decl
			(p-ident (raw "count"))
			(e-lambda
				(args
					(p-record
						(field (name "items") (rest false)
							(p-underscore))
						(field (name "rest") (rest true))))
				(e-method-call (method ".len")
					(receiver
						(e-field-access
							(receiver
								(e-ident (raw "rest")))
							(segment (mode "required") (field "items"))))
					(args))))
		(s-decl
			(p-ident (raw "strip"))
			(e-lambda
				(args
					(p-record
						(field (name "items") (rest false)
							(p-underscore))
						(field (name "rest") (rest true))))
				(e-ident (raw "rest"))))
		(s-decl
			(p-ident (raw "put_back"))
			(e-lambda
				(args
					(p-ident (raw "record"))
					(p-ident (raw "items")))
				(e-record
					(ext
						(e-apply
							(e-ident (raw "strip"))
							(e-ident (raw "record"))))
					(field (field "items")
						(e-method-call (method ".concat")
							(receiver
								(e-field-access
									(receiver
										(e-ident (raw "record")))
									(segment (mode "required") (field "items"))))
							(args
								(e-ident (raw "items"))))))))
		(s-decl
			(p-ident (raw "rename"))
			(e-lambda
				(args
					(p-record
						(field (name "items") (rest false)
							(p-underscore))
						(field (name "rest") (rest true)))
					(p-ident (raw "name")))
				(e-record
					(ext
						(e-ident (raw "rest")))
					(field (field "name")
						(e-string
							(e-string-part (raw ""))
							(e-field-access
								(receiver
									(e-ident (raw "rest")))
								(segment (mode "required") (field "name")))
							(e-string-part (raw " "))
							(e-ident (raw "name"))
							(e-string-part (raw "")))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "push"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "items") (ident "items")
							(required
								(p-assign (ident "items"))))
						(record-destruct (label "rest") (ident "rest")
							(rest-pattern
								(p-assign (ident "rest"))))))
				(p-assign (ident "x")))
			(e-runtime-error (tag "erroneous_value_expr"))))
	(d-let
		(p-assign (ident "clear"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "items") (ident "items")
							(sub-pattern
								(p-underscore)))
						(record-destruct (label "rest") (ident "rest")
							(rest-pattern
								(p-assign (ident "rest")))))))
			(e-runtime-error (tag "erroneous_value_expr"))))
	(d-let
		(p-assign (ident "count"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "items") (ident "items")
							(sub-pattern
								(p-underscore)))
						(record-destruct (label "rest") (ident "rest")
							(rest-pattern
								(p-assign (ident "rest")))))))
			(e-runtime-error (tag "erroneous_value_expr"))))
	(d-let
		(p-assign (ident "strip"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "items") (ident "items")
							(sub-pattern
								(p-underscore)))
						(record-destruct (label "rest") (ident "rest")
							(rest-pattern
								(p-assign (ident "rest")))))))
			(e-lookup-local
				(p-assign (ident "rest")))))
	(d-let
		(p-assign (ident "put_back"))
		(e-runtime-error (tag "erroneous_value_expr")))
	(d-let
		(p-assign (ident "rename"))
		(e-lambda
			(args
				(p-record-destructure
					(destructs
						(record-destruct (label "items") (ident "items")
							(sub-pattern
								(p-underscore)))
						(record-destruct (label "rest") (ident "rest")
							(rest-pattern
								(p-assign (ident "rest"))))))
				(p-assign (ident "name")))
			(e-record
				(ext
					(e-lookup-local
						(p-assign (ident "rest"))))
				(fields
					(field (name "name")
						(e-block
							(s-let
								(p-assign (ident "#interp_0"))
								(e-field-access
									(receiver
										(e-lookup-local
											(p-assign (ident "rest"))))
									(segments
										(segment (name "name") (mode "required")))))
							(s-let
								(p-assign (ident "#interp_1"))
								(e-lookup-local
									(p-assign (ident "name"))))
							(e-interpolation (constraint-fn-var 325) (dispatcher-var 85)
								(first
									(e-literal (string "")))
								(parts
									(e-lookup-local
										(p-assign (ident "#interp_0")))
									(e-literal (string " "))
									(e-lookup-local
										(p-assign (ident "#interp_1")))
									(e-literal (string "")))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ items: a, .. }, b -> _ret where [a.append : a, b -> _ret2]"))
		(patt (type "{ items: _field, .. } -> _ret"))
		(patt (type "{ items: _field, .. } -> _ret"))
		(patt (type "{ items: _field, ..a } -> a"))
		(patt (type "Error, _arg -> { items: _field, .. }"))
		(patt (type "{ items: _field, name: item, ..a }, item -> { name: item, ..a } where [item.from_interpolation : List(Str) -> Try(Iter(item) -> item, [InvalidInterpolation(Str)])]")))
	(expressions
		(expr (type "{ items: a, .. }, b -> _ret where [a.append : a, b -> _ret2]"))
		(expr (type "{ items: _field, .. } -> _ret"))
		(expr (type "{ items: _field, .. } -> _ret"))
		(expr (type "{ items: _field, ..a } -> a"))
		(expr (type "Error, _arg -> { items: _field, .. }"))
		(expr (type "{ items: _field, name: item, ..a }, item -> { name: item, ..a } where [item.from_interpolation : List(Str) -> Try(Iter(item) -> item, [InvalidInterpolation(Str)])]"))))
~~~
