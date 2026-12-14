# META
~~~ini
description=List with type mismatch followed by nested heterogeneous list
type=expr
~~~
# SOURCE
~~~roc
[1, "hello", [3, "world"]]
~~~
# EXPECTED
TYPE MISMATCH - can_list_mismatch_then_nested_error.md:1:2:1:3
TYPE MISMATCH - can_list_mismatch_then_nested_error.md:1:5:1:12
TYPE MISMATCH - can_list_mismatch_then_nested_error.md:1:18:1:25
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 1 2) (end 1 3))
		(headline
			(reflow "This number is being used where a non-number type is needed."))
		(document
			(source-region (file "can_list_mismatch_then_nested_error.md") (start 1 2) (end 1 3) (annotation error) (line-text "[1, \"hello\", [3, \"world\"]]"))
			(line-break)
			(reflow "It gets that type from here:")
			(line-break)
			(source-region (file "can_list_mismatch_then_nested_error.md") (start 1 14) (end 1 26) (annotation error) (line-text "[1, \"hello\", [3, \"world\"]]"))
			(line-break)
			(reflow "Other code expects this to have the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "List(a)")
			(line-break)
			(indent 1)
			(text "  where [")
			(line-break)
			(indent 1)
			(text "    a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]),")
			(line-break)
			(indent 1)
			(text "    a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)]),")
			(line-break)
			(indent 1)
			(text "  ]")
			(annotation-end)))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 1 5) (end 1 12))
		(headline
			(reflow "This string literal is being used where a non-string type is needed."))
		(document
			(source-region (file "can_list_mismatch_then_nested_error.md") (start 1 5) (end 1 12) (annotation error) (line-text "[1, \"hello\", [3, \"world\"]]"))
			(line-break)
			(reflow "Other code expects this to have the type:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "List(a)")
			(line-break)
			(indent 1)
			(text "  where [")
			(line-break)
			(indent 1)
			(text "    a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]),")
			(line-break)
			(indent 1)
			(text "    a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)]),")
			(line-break)
			(indent 1)
			(text "  ]")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "String literals can only have the type")
			(reflow " ")
			(annotated code "Str")
			(reflow ", or another type with a")
			(reflow " ")
			(annotated code "from_quote")
			(reflow " ")
			(reflow "method.")))
	(report
		(severity runtime_error)
		(title "Type Mismatch")
		(region (start 1 18) (end 1 25))
		(headline
			(reflow "This string literal must have the same type as a number literal, and nothing in this program determines a type that can be both."))
		(document
			(source-region (file "can_list_mismatch_then_nested_error.md") (start 1 18) (end 1 25) (annotation error) (line-text "[1, \"hello\", [3, \"world\"]]"))
			(line-break)
			(annotated emphasis "Hint:")
			(reflow " ")
			(reflow "Add a type annotation saying which type it should be."))))
~~~
# TOKENS
~~~zig
OpenSquare,Int,Comma,StringStart,StringPart,StringEnd,Comma,OpenSquare,Int,Comma,StringStart,StringPart,StringEnd,CloseSquare,CloseSquare,
EndOfFile,
~~~
# PARSE
~~~clojure
(e-list
	(e-int (raw "1"))
	(e-string
		(e-string-part (raw "hello")))
	(e-list
		(e-int (raw "3"))
		(e-string
			(e-string-part (raw "world")))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(e-list
	(elems
		(e-runtime-error (tag "erroneous_value_expr"))
		(e-runtime-error (tag "erroneous_value_expr"))
		(e-list
			(elems
				(e-runtime-error (tag "erroneous_value_expr"))
				(e-runtime-error (tag "erroneous_value_expr"))))))
~~~
# TYPES
~~~clojure
(expr (type "List(List(Dec))"))
~~~
