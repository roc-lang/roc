# META
~~~ini
description=An access with nothing after its dot keeps its receiver, which is still checked
type=snippet
~~~
# SOURCE
~~~roc
person = { name: "Ada", age: 36 }

make = |n| { inner: { count: n } }

a = person.

b = make(1).inner.

c = missing.
~~~
# EXPECTED
EXPECTED RECORD ACCESSOR - incomplete_access_keeps_receiver.md:5:11:5:12
EXPECTED RECORD ACCESSOR - incomplete_access_keeps_receiver.md:7:18:7:19
EXPECTED RECORD ACCESSOR - incomplete_access_keeps_receiver.md:9:12:9:13
NAME NOT IN SCOPE - incomplete_access_keeps_receiver.md:9:5:9:12
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Expected Record Accessor")
		(region (start 5 11) (end 5 12))
		(headline
			(reflow "I was parsing access after `.`, and I expected a field name or tuple index."))
		(document
			(reflow "Required record access uses ")
			(annotated code ".name")
			(reflow ", optional record access uses ")
			(annotated code ".?name")
			(reflow ", and tuple access uses ")
			(annotated code ".0")
			(reflow ". Accessor names must be lowercase and adjacent to their punctuation.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "person.name")
			(line-break)
			(indent 1)
			(text "maybe_person.?name")
			(line-break)
			(indent 1)
			(text "pair.0")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "incomplete_access_keeps_receiver.md") (start 5 11) (end 5 12) (annotation error) (line-text "a = person."))))
	(report
		(severity runtime_error)
		(title "Expected Record Accessor")
		(region (start 7 18) (end 7 19))
		(headline
			(reflow "I was parsing access after `.`, and I expected a field name or tuple index."))
		(document
			(reflow "Required record access uses ")
			(annotated code ".name")
			(reflow ", optional record access uses ")
			(annotated code ".?name")
			(reflow ", and tuple access uses ")
			(annotated code ".0")
			(reflow ". Accessor names must be lowercase and adjacent to their punctuation.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "person.name")
			(line-break)
			(indent 1)
			(text "maybe_person.?name")
			(line-break)
			(indent 1)
			(text "pair.0")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "incomplete_access_keeps_receiver.md") (start 7 18) (end 7 19) (annotation error) (line-text "b = make(1).inner."))))
	(report
		(severity runtime_error)
		(title "Expected Record Accessor")
		(region (start 9 12) (end 9 13))
		(headline
			(reflow "I was parsing access after `.`, and I expected a field name or tuple index."))
		(document
			(reflow "Required record access uses ")
			(annotated code ".name")
			(reflow ", optional record access uses ")
			(annotated code ".?name")
			(reflow ", and tuple access uses ")
			(annotated code ".0")
			(reflow ". Accessor names must be lowercase and adjacent to their punctuation.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "person.name")
			(line-break)
			(indent 1)
			(text "maybe_person.?name")
			(line-break)
			(indent 1)
			(text "pair.0")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "incomplete_access_keeps_receiver.md") (start 9 12) (end 9 13) (annotation error) (line-text "c = missing."))))
	(report
		(severity runtime_error)
		(title "Name Not In Scope")
		(region (start 9 5) (end 9 12))
		(headline
			(reflow "Nothing is named ")
			(annotated symbol-unqualified "missing")
			(reflow " in this scope."))
		(document
			(reflow "Is it misspelled, or is there an import missing?")
			(line-break)
			(line-break)
			(source-region (file "incomplete_access_keeps_receiver.md") (start 9 5) (end 9 12) (annotation error) (line-text "c = missing.")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,OpenCurly,LowerIdent,OpColon,StringStart,StringPart,StringEnd,Comma,LowerIdent,OpColon,Int,CloseCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,LowerIdent,CloseCurly,CloseCurly,
LowerIdent,OpAssign,LowerIdent,Dot,
LowerIdent,OpAssign,LowerIdent,NoSpaceOpenRound,Int,CloseRound,NoSpaceDotLowerIdent,Dot,
LowerIdent,OpAssign,LowerIdent,Dot,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "person"))
			(e-record
				(field (field "name")
					(e-string
						(e-string-part (raw "Ada"))))
				(field (field "age")
					(e-int (raw "36")))))
		(s-decl
			(p-ident (raw "make"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-record
					(field (field "inner")
						(e-record
							(field (field "count")
								(e-ident (raw "n"))))))))
		(s-decl
			(p-ident (raw "a"))
			(e-incomplete-access
				(e-ident (raw "person"))))
		(s-decl
			(p-ident (raw "b"))
			(e-incomplete-access
				(e-field-access
					(receiver
						(e-apply
							(e-ident (raw "make"))
							(e-int (raw "1"))))
					(segment (mode "required") (field "inner")))))
		(s-decl
			(p-ident (raw "c"))
			(e-incomplete-access
				(e-ident (raw "missing"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "person"))
		(e-record
			(fields
				(field (name "name")
					(e-string
						(e-literal (string "Ada"))))
				(field (name "age")
					(e-num (value "36"))))))
	(d-let
		(p-assign (ident "make"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-record
				(fields
					(field (name "inner")
						(e-record
							(fields
								(field (name "count")
									(e-lookup-local
										(p-assign (ident "n")))))))))))
	(d-let
		(p-assign (ident "a"))
		(e-runtime-error (tag "expr_syntax_error")
			(e-lookup-local
				(p-assign (ident "person")))))
	(d-let
		(p-assign (ident "b"))
		(e-runtime-error (tag "expr_syntax_error")
			(e-field-access
				(receiver
					(e-call (constraint-fn-var 257)
						(e-lookup-local
							(p-assign (ident "make")))
						(e-num (value "1"))))
				(segments
					(segment (name "inner") (mode "required"))))))
	(d-let
		(p-assign (ident "c"))
		(e-runtime-error (tag "expr_syntax_error"))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ age: Dec, name: Str }"))
		(patt (type "d -> { inner: { count: d } }"))
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "Error")))
	(expressions
		(expr (type "{ age: Dec, name: Str }"))
		(expr (type "d -> { inner: { count: d } }"))
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "Error"))))
~~~
