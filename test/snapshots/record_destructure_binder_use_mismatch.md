# META
~~~ini
description=A destructured binder whose use demands another type is reported at that use
type=snippet
~~~
# SOURCE
~~~roc
first_tag : { name : Str, tags : List(Str) } -> Str
first_tag = |item| {
	{ tags, .. } = item
	Str.concat(tags, "!")
}
~~~
# EXPECTED
TYPE MISMATCH - record_destructure_binder_use_mismatch.md:4:13:4:17
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 4 13) (end 4 17))
		(headline
			(reflow "The")
			(reflow " ")
			(reflow "first")
			(reflow " ")
			(reflow "argument being passed to this function has the wrong type."))
		(document
			(source-region (file "record_destructure_binder_use_mismatch.md") (start 4 13) (end 4 17) (annotation error) (line-text "\tStr.concat(tags, \"!\")"))
			(line-break)
			(reflow "This argument has the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "List(Str)")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "But the function needs the")
			(reflow " ")
			(reflow "first")
			(reflow " ")
			(reflow "argument to be:")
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
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,CloseCurly,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
OpenCurly,LowerIdent,Comma,DoubleDot,CloseCurly,OpAssign,LowerIdent,
UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,Comma,StringStart,StringPart,StringEnd,CloseRound,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "first_tag")
			(ty-fn
				(ty-record
					(anno-record-field (name "name")
						(ty (name "Str")))
					(anno-record-field (name "tags")
						(ty-apply
							(ty (name "List"))
							(ty (name "Str")))))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "first_tag"))
			(e-lambda
				(args
					(p-ident (raw "item")))
				(e-block
					(statements
						(s-decl
							(p-record
								(field (name "tags") (rest false))
								(field (rest true)))
							(e-ident (raw "item")))
						(e-apply
							(e-ident (raw "Str.concat"))
							(e-ident (raw "tags"))
							(e-string
								(e-string-part (raw "!"))))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "first_tag"))
		(e-lambda
			(args
				(p-assign (ident "item")))
			(e-block
				(s-let
					(p-record-destructure
						(destructs
							(record-destruct (label "tags") (ident "tags")
								(required
									(p-assign (ident "tags"))))
							(record-destruct (label "#others") (ident "#others")
								(rest-pattern
									(p-underscore)))))
					(e-lookup-local
						(p-assign (ident "item"))))
				(e-runtime-error (tag "erroneous_value_expr"))))
		(annotation
			(ty-fn (effectful false)
				(ty-record
					(field (field "name")
						(ty-lookup (name "Str") (builtin)))
					(field (field "tags")
						(ty-apply (name "List") (builtin)
							(ty-lookup (name "Str") (builtin)))))
				(ty-lookup (name "Str") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "{ name: Str, tags: List(Str) } -> Str")))
	(expressions
		(expr (type "{ name: Str, tags: List(Str) } -> Str"))))
~~~
