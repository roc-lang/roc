# META
~~~ini
description=Regression test for https://github.com/roc-lang/roc/issues/14004: an unused mutable var binding prefixed with an underscore (var _$x) must not produce an UNUSED VARIABLE warning
type=snippet
~~~
# SOURCE
~~~roc
f : U64 -> U64
f = |n| {
	var _$visited = 0
	n
}
~~~
# EXPECTED
NIL
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Expected Var Name")
		(region (start 3 6) (end 3 7))
		(headline
			(reflow "I was parsing a `var` statement, and I expected a lowercase name."))
		(document
			(reflow "A mutable variable declaration starts with ")
			(annotated code "var")
			(reflow ", followed by the variable name.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "var $count = 0")
			(annotation-end)
			(line-break)
			(line-break)
			(source-region (file "var_underscore_dollar_unused_no_warning.md") (start 3 6) (end 3 7) (annotation error) (line-text "\tvar _$visited = 0"))))
	(report
		(severity warning)
		(title "Dollar Prefix Without `var`")
		(region (start 3 7) (end 3 15))
		(headline
			(reflow "The immutable binding ")
			(annotated symbol-unqualified "$visited")
			(reflow " starts with ")
			(annotated code "$")
			(reflow " but is not declared with ")
			(annotated keyword "var")
			(reflow "."))
		(document
			(reflow "Either rename this binding and all of its uses to ")
			(annotated symbol-unqualified "visited")
			(reflow ", or declare it with ")
			(annotated keyword "var")
			(reflow " if it should be mutable.")
			(line-break)
			(line-break)
			(source-region (file "var_underscore_dollar_unused_no_warning.md") (start 3 7) (end 3 15) (annotation warning) (line-text "\tvar _$visited = 0"))))
	(report
		(severity warning)
		(title "Unused Variable")
		(region (start 3 7) (end 3 15))
		(headline
			(reflow "Variable ")
			(annotated symbol-unqualified "$visited")
			(reflow " is defined here and then never used."))
		(document
			(reflow "If this variable is intentionally unused, rename it to ")
			(annotated symbol-unqualified "_$visited")
			(reflow ".")
			(line-break)
			(source-region (file "var_underscore_dollar_unused_no_warning.md") (start 3 7) (end 3 15) (annotation error) (line-text "\tvar _$visited = 0")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwVar,Underscore,LowerIdent,OpAssign,Int,
LowerIdent,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "f")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "f"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-malformed (tag "var_must_have_ident"))
						(s-decl
							(p-ident (raw "$visited"))
							(e-int (raw "0")))
						(e-ident (raw "n"))))))))
~~~
# FORMATTED
~~~roc
f : U64 -> U64
f = |n| {
	$visited = 0
	n
}
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "f"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-let
					(p-assign (ident "$visited"))
					(e-num (value "0")))
				(e-lookup-local
					(p-assign (ident "n")))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "U64 -> U64")))
	(expressions
		(expr (type "U64 -> U64"))))
~~~
