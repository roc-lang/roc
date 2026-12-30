# META
~~~ini
description=An effectful static dispatch in an expect condition is rejected
type=snippet
~~~
# SOURCE
~~~roc
Task := [Task].{
	run! : Task => Bool
	run! = |_| Bool.True
}

expect {
	task = Task.Task
	task.run!()
}
~~~
# EXPECTED
EFFECTFUL EXPECT - effectful_dispatch_in_expect.md:6:1:9:2
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Effectful Expect")
		(region (start 6 1) (end 9 2))
		(headline
			(reflow "This expect")
			(reflow " ")
			(reflow "calls an effectful function")
			(reflow " while evaluating its condition."))
		(document
			(source-region (file "effectful_dispatch_in_expect.md") (start 6 1) (end 9 2) (annotation error) (line-text "expect {\n\ttask = Task.Task\n\ttask.run!()\n}"))
			(line-break)
			(line-break)
			(reflow "It calls an effectful function here:")
			(line-break)
			(source-region (file "effectful_dispatch_in_expect.md") (start 8 2) (end 8 13) (annotation error) (line-text "\ttask.run!()"))
			(line-break)
			(line-break)
			(reflow "Keep expect conditions pure, and test effectful behavior from a function body instead."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,CloseSquare,Dot,OpenCurly,
LowerIdent,OpColon,UpperIdent,OpFatArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,Underscore,OpBar,UpperIdent,NoSpaceDotUpperIdent,
CloseCurly,
KwExpect,OpenCurly,
LowerIdent,OpAssign,UpperIdent,NoSpaceDotUpperIdent,
LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "Task")
				(args))
			(ty-tag-union
				(tags
					(ty (name "Task"))))
			(associated
				(s-type-anno (name "run!")
					(ty-fn
						(ty (name "Task"))
						(ty (name "Bool"))))
				(s-decl
					(p-ident (raw "run!"))
					(e-lambda
						(args
							(p-underscore))
						(e-tag (raw "Bool.True"))))))
		(s-expect
			(e-block
				(statements
					(s-decl
						(p-ident (raw "task"))
						(e-tag (raw "Task.Task")))
					(e-method-call (method ".run!")
						(receiver
							(e-ident (raw "task")))
						(args)))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "effectful_dispatch_in_expect.Task.run!"))
		(e-lambda
			(args
				(p-underscore))
			(e-nominal-external
				(builtin)
				(e-tag (name "True"))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "Task") (local))
				(ty-lookup (name "Bool") (builtin)))))
	(s-nominal-decl
		(ty-header (name "Task"))
		(ty-tag-union
			(ty-tag-name (name "Task"))))
	(s-expect
		(e-runtime-error (tag "erroneous_value_expr"))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Task => Bool")))
	(type_decls
		(nominal (type "Task")
			(ty-header (name "Task"))))
	(expressions
		(expr (type "Task => Bool"))))
~~~
