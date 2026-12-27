# META
~~~ini
description=`->` needs a var on its left and one unqualified method call on its right
type=snippet
~~~
# SOURCE
~~~roc
# Test qualified function calls with arrow syntax
test1 = "hello"->Str.is_empty
test2 = "hello"->Str.is_empty()
test3 = "hello"->Str.concat("bar")

# Test unqualified function calls
fn0 = |a| a
test4 = 10->fn0
test5 = 10->fn0()

# Test tag syntax
test6 = 42->Ok
test7 = 42->Ok()
~~~
# EXPECTED
EXPECTED METHOD CALL AFTER `->` - arrow_qualified_functions.md:2:18:2:21
EXPECTED METHOD CALL AFTER `->` - arrow_qualified_functions.md:3:18:3:21
EXPECTED METHOD CALL AFTER `->` - arrow_qualified_functions.md:4:18:4:21
EXPECTED METHOD CALL AFTER `->` - arrow_qualified_functions.md:8:13:8:16
EXPECTED METHOD CALL AFTER `->` - arrow_qualified_functions.md:12:13:12:15
EXPECTED METHOD CALL AFTER `->` - arrow_qualified_functions.md:13:13:13:15
INVALID VAR UPDATE TARGET - arrow_qualified_functions.md:9:9:9:11
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 2 18) (end 2 21))
		(headline
			(reflow "I was parsing a var update call, and I expected a method call after `->`."))
		(document
			(annotated code "$x->f(args)")
			(reflow " calls the method ")
			(annotated code "f")
			(reflow " on the ")
			(annotated code "var")
			(reflow " binding ")
			(annotated code "$x")
			(reflow " and stores the result back in ")
			(annotated code "$x")
			(reflow ". The right side of ")
			(annotated code "->")
			(reflow " must be one method name followed directly by its arguments in parentheses. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow " instead.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "$items->append(item)")
			(line-break)
			(indent 1)
			(text "value |> next")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "Names that start with uppercase letters are used for tags, type names, and mod names in Roc.")
			(line-break)
			(line-break)
			(source-region (file "arrow_qualified_functions.md") (start 2 18) (end 2 21) (annotation error) (line-text "test1 = \"hello\"->Str.is_empty"))))
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 3 18) (end 3 21))
		(headline
			(reflow "I was parsing a var update call, and I expected a method call after `->`."))
		(document
			(annotated code "$x->f(args)")
			(reflow " calls the method ")
			(annotated code "f")
			(reflow " on the ")
			(annotated code "var")
			(reflow " binding ")
			(annotated code "$x")
			(reflow " and stores the result back in ")
			(annotated code "$x")
			(reflow ". The right side of ")
			(annotated code "->")
			(reflow " must be one method name followed directly by its arguments in parentheses. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow " instead.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "$items->append(item)")
			(line-break)
			(indent 1)
			(text "value |> next")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "Names that start with uppercase letters are used for tags, type names, and mod names in Roc.")
			(line-break)
			(line-break)
			(source-region (file "arrow_qualified_functions.md") (start 3 18) (end 3 21) (annotation error) (line-text "test2 = \"hello\"->Str.is_empty()"))))
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 4 18) (end 4 21))
		(headline
			(reflow "I was parsing a var update call, and I expected a method call after `->`."))
		(document
			(annotated code "$x->f(args)")
			(reflow " calls the method ")
			(annotated code "f")
			(reflow " on the ")
			(annotated code "var")
			(reflow " binding ")
			(annotated code "$x")
			(reflow " and stores the result back in ")
			(annotated code "$x")
			(reflow ". The right side of ")
			(annotated code "->")
			(reflow " must be one method name followed directly by its arguments in parentheses. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow " instead.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "$items->append(item)")
			(line-break)
			(indent 1)
			(text "value |> next")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "Names that start with uppercase letters are used for tags, type names, and mod names in Roc.")
			(line-break)
			(line-break)
			(source-region (file "arrow_qualified_functions.md") (start 4 18) (end 4 21) (annotation error) (line-text "test3 = \"hello\"->Str.concat(\"bar\")"))))
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 8 13) (end 8 16))
		(headline
			(reflow "I was parsing a var update call, and I expected a method call after `->`."))
		(document
			(annotated code "$x->f(args)")
			(reflow " calls the method ")
			(annotated code "f")
			(reflow " on the ")
			(annotated code "var")
			(reflow " binding ")
			(annotated code "$x")
			(reflow " and stores the result back in ")
			(annotated code "$x")
			(reflow ". The right side of ")
			(annotated code "->")
			(reflow " must be one method name followed directly by its arguments in parentheses. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow " instead.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "$items->append(item)")
			(line-break)
			(indent 1)
			(text "value |> next")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "Names that start with lowercase letters are value names or record field names, depending on the surrounding syntax.")
			(line-break)
			(line-break)
			(source-region (file "arrow_qualified_functions.md") (start 8 13) (end 8 16) (annotation error) (line-text "test4 = 10->fn0"))))
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 12 13) (end 12 15))
		(headline
			(reflow "I was parsing a var update call, and I expected a method call after `->`."))
		(document
			(annotated code "$x->f(args)")
			(reflow " calls the method ")
			(annotated code "f")
			(reflow " on the ")
			(annotated code "var")
			(reflow " binding ")
			(annotated code "$x")
			(reflow " and stores the result back in ")
			(annotated code "$x")
			(reflow ". The right side of ")
			(annotated code "->")
			(reflow " must be one method name followed directly by its arguments in parentheses. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow " instead.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "$items->append(item)")
			(line-break)
			(indent 1)
			(text "value |> next")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "Names that start with uppercase letters are used for tags, type names, and mod names in Roc.")
			(line-break)
			(line-break)
			(source-region (file "arrow_qualified_functions.md") (start 12 13) (end 12 15) (annotation error) (line-text "test6 = 42->Ok"))))
	(report
		(severity runtime_error)
		(title "Expected Method Call After `->`")
		(region (start 13 13) (end 13 15))
		(headline
			(reflow "I was parsing a var update call, and I expected a method call after `->`."))
		(document
			(annotated code "$x->f(args)")
			(reflow " calls the method ")
			(annotated code "f")
			(reflow " on the ")
			(annotated code "var")
			(reflow " binding ")
			(annotated code "$x")
			(reflow " and stores the result back in ")
			(annotated code "$x")
			(reflow ". The right side of ")
			(annotated code "->")
			(reflow " must be one method name followed directly by its arguments in parentheses. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow " instead.")
			(line-break)
			(line-break)
			(text "For example:")
			(line-break)
			(line-break)
			(annotation-start code-block)
			(indent 1)
			(text "$items->append(item)")
			(line-break)
			(indent 1)
			(text "value |> next")
			(annotation-end)
			(line-break)
			(line-break)
			(reflow "Names that start with uppercase letters are used for tags, type names, and mod names in Roc.")
			(line-break)
			(line-break)
			(source-region (file "arrow_qualified_functions.md") (start 13 13) (end 13 15) (annotation error) (line-text "test7 = 42->Ok()"))))
	(report
		(severity runtime_error)
		(title "Invalid Var Update Target")
		(region (start 9 9) (end 9 11))
		(headline
			(reflow "The left side of ")
			(annotated code "->")
			(reflow " must be a ")
			(annotated keyword "var")
			(reflow " binding."))
		(document
			(source-region (file "arrow_qualified_functions.md") (start 9 9) (end 9 11) (annotation error) (line-text "test5 = 10->fn0()"))
			(line-break)
			(reflow "A var update call, like ")
			(annotated code "$items->append(item)")
			(reflow ", calls a method on a ")
			(annotated keyword "var")
			(reflow " binding and stores the result back into that binding. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow "."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,OpArrow,UpperIdent,NoSpaceDotLowerIdent,
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,OpArrow,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,OpArrow,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,StringStart,StringPart,StringEnd,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,
LowerIdent,OpAssign,Int,OpArrow,LowerIdent,
LowerIdent,OpAssign,Int,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,
LowerIdent,OpAssign,Int,OpArrow,UpperIdent,
LowerIdent,OpAssign,Int,OpArrow,UpperIdent,NoSpaceOpenRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-decl
			(p-ident (raw "test1"))
			(e-malformed (reason "expr_var_update_call_expects_method")))
		(s-decl
			(p-ident (raw "test2"))
			(e-malformed (reason "expr_var_update_call_expects_method")))
		(s-decl
			(p-ident (raw "test3"))
			(e-malformed (reason "expr_var_update_call_expects_method")))
		(s-decl
			(p-ident (raw "fn0"))
			(e-lambda
				(args
					(p-ident (raw "a")))
				(e-ident (raw "a"))))
		(s-decl
			(p-ident (raw "test4"))
			(e-malformed (reason "expr_var_update_call_expects_method")))
		(s-decl
			(p-ident (raw "test5"))
			(e-var-update-call (method "fn0")
				(target
					(e-int (raw "10")))
				(args)))
		(s-decl
			(p-ident (raw "test6"))
			(e-malformed (reason "expr_var_update_call_expects_method")))
		(s-decl
			(p-ident (raw "test7"))
			(e-malformed (reason "expr_var_update_call_expects_method")))))
~~~
# FORMATTED
~~~roc
# Test qualified function calls with arrow syntax
test1 =

test2 =

test3 =

# Test unqualified function calls
fn0 = |a| a

test4 =

test5 = (10)->fn0()

# Test tag syntax
test6 =

test7 =
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "test1"))
		(e-runtime-error (tag "expr_syntax_error")))
	(d-let
		(p-assign (ident "test2"))
		(e-runtime-error (tag "expr_syntax_error")))
	(d-let
		(p-assign (ident "test3"))
		(e-runtime-error (tag "expr_syntax_error")))
	(d-let
		(p-assign (ident "fn0"))
		(e-lambda
			(args
				(p-assign (ident "a")))
			(e-lookup-local
				(p-assign (ident "a")))))
	(d-let
		(p-assign (ident "test4"))
		(e-runtime-error (tag "expr_syntax_error")))
	(d-let
		(p-assign (ident "test5"))
		(e-runtime-error (tag "var_update_call_target_not_binding")))
	(d-let
		(p-assign (ident "test6"))
		(e-runtime-error (tag "expr_syntax_error")))
	(d-let
		(p-assign (ident "test7"))
		(e-runtime-error (tag "expr_syntax_error"))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "b -> b"))
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "Error"))
		(patt (type "Error")))
	(expressions
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "b -> b"))
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "Error"))
		(expr (type "Error"))))
~~~
