# META
~~~ini
description=if else multiline without curly brackets
type=expr
~~~
# SOURCE
~~~roc
if True
	"true"
else
	"false"
~~~
# EXPECTED
UNCONDITIONAL CONDITION - if_then_else_multiline_no_curlies.md:1:4:1:8
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Unconditional Condition")
		(region (start 1 4) (end 1 8))
		(headline
			(reflow "This")
			(reflow " ")
			(reflow "if condition")
			(reflow " ")
			(reflow "is known at compile time, so")
			(reflow " ")
			(reflow "this conditional will always make the same choice."))
		(document
			(source-region (file "if_then_else_multiline_no_curlies.md") (start 1 4) (end 1 8) (annotation warning) (line-text "if True")))))
~~~
# TOKENS
~~~zig
KwIf,UpperIdent,
StringStart,StringPart,StringEnd,
KwElse,
StringStart,StringPart,StringEnd,
EndOfFile,
~~~
# PARSE
~~~clojure
(e-if-then-else
	(e-tag (raw "True"))
	(e-string
		(e-string-part (raw "true")))
	(e-string
		(e-string-part (raw "false"))))
~~~
# FORMATTED
~~~roc
if (True)
	"true"
else
	"false"
~~~
# CANONICALIZE
~~~clojure
(e-if
	(if-branches
		(if-branch
			(e-tag (name "True"))
			(e-string
				(e-literal (string "true")))))
	(if-else
		(e-string
			(e-literal (string "false")))))
~~~
# TYPES
~~~clojure
(expr (type "Str"))
~~~
