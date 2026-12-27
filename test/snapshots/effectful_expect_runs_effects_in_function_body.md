# META
~~~ini
description=Inside a function, an effectful expect! is only misplaced, and an effectful plain expect is reported for its effect
type=snippet
~~~
# SOURCE
~~~roc
Task := [Task].{
	run! : Task => Bool
	run! = |_| True
}

next! : U64 => U64
next! = |n| n + 1

misplaced! : U64 => U64
misplaced! = |n| {
	expect! next!(n) == 2
	n
}

misplaced_method! : U64 => U64
misplaced_method! = |n| {
	expect! {
		task = Task.Task
		task.run!()
	}
	n
}

effectful! : U64 => U64
effectful! = |n| {
	expect next!(n) == 2
	n
}

expect! next!(1) == 2
~~~
# EXPECTED
EFFECTFUL EXPECT NOT AT TOP LEVEL - effectful_expect_runs_effects_in_function_body.md:11:2:11:23
EFFECTFUL EXPECT NOT AT TOP LEVEL - effectful_expect_runs_effects_in_function_body.md:17:2:20:3
EFFECTFUL EXPECT - effectful_expect_runs_effects_in_function_body.md:26:2:26:22
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Effectful Expect Not At Top Level")
		(region (start 11 2) (end 11 23))
		(headline
			(reflow "An ")
			(annotated code "expect!")
			(reflow " can only be written at the top level of a mod. Only ")
			(annotated code "roc test")
			(reflow " runs it, so it cannot be part of a function body. Use a plain ")
			(annotated code "expect")
			(reflow " here instead."))
		(document
			(source-region (file "effectful_expect_runs_effects_in_function_body.md") (start 11 2) (end 11 23) (annotation error) (line-text "\texpect! next!(n) == 2"))))
	(report
		(severity runtime_error)
		(title "Effectful Expect Not At Top Level")
		(region (start 17 2) (end 20 3))
		(headline
			(reflow "An ")
			(annotated code "expect!")
			(reflow " can only be written at the top level of a mod. Only ")
			(annotated code "roc test")
			(reflow " runs it, so it cannot be part of a function body. Use a plain ")
			(annotated code "expect")
			(reflow " here instead."))
		(document
			(source-region (file "effectful_expect_runs_effects_in_function_body.md") (start 17 2) (end 20 3) (annotation error) (line-text "\texpect! {\n\t\ttask = Task.Task\n\t\ttask.run!()\n\t}"))))
	(report
		(severity runtime_error)
		(title "Effectful Expect")
		(region (start 26 2) (end 26 22))
		(headline
			(reflow "This expect")
			(reflow " ")
			(reflow "calls an effectful function")
			(reflow " while evaluating its condition."))
		(document
			(source-region (file "effectful_expect_runs_effects_in_function_body.md") (start 26 2) (end 26 22) (annotation error) (line-text "\texpect next!(n) == 2"))
			(line-break)
			(line-break)
			(reflow "It calls an effectful function here:")
			(line-break)
			(source-region (file "effectful_expect_runs_effects_in_function_body.md") (start 26 9) (end 26 17) (annotation error) (line-text "\texpect next!(n) == 2"))
			(line-break)
			(line-break)
			(reflow "Keep expect conditions pure, and test effectful behavior from a function body instead."))))
~~~
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenSquare,UpperIdent,CloseSquare,Dot,OpenCurly,
LowerIdent,OpColon,UpperIdent,OpFatArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,Underscore,OpBar,UpperIdent,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpFatArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,
LowerIdent,OpColon,UpperIdent,OpFatArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwExpectBang,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpEquals,Int,
LowerIdent,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpFatArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwExpectBang,OpenCurly,
LowerIdent,OpAssign,UpperIdent,NoSpaceDotUpperIdent,
LowerIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
CloseCurly,
LowerIdent,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpFatArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwExpect,LowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpEquals,Int,
LowerIdent,
CloseCurly,
KwExpectBang,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpEquals,Int,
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
						(e-tag (raw "True"))))))
		(s-type-anno (name "next!")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "next!"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-binop (op "+")
					(e-ident (raw "n"))
					(e-int (raw "1")))))
		(s-type-anno (name "misplaced!")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "misplaced!"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-expect-effectful
							(e-binop (op "==")
								(e-apply
									(e-ident (raw "next!"))
									(e-ident (raw "n")))
								(e-int (raw "2"))))
						(e-ident (raw "n"))))))
		(s-type-anno (name "misplaced_method!")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "misplaced_method!"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-expect-effectful
							(e-block
								(statements
									(s-decl
										(p-ident (raw "task"))
										(e-tag (raw "Task.Task")))
									(e-method-call (method ".run!")
										(receiver
											(e-ident (raw "task")))
										(args)))))
						(e-ident (raw "n"))))))
		(s-type-anno (name "effectful!")
			(ty-fn
				(ty (name "U64"))
				(ty (name "U64"))))
		(s-decl
			(p-ident (raw "effectful!"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(s-expect
							(e-binop (op "==")
								(e-apply
									(e-ident (raw "next!"))
									(e-ident (raw "n")))
								(e-int (raw "2"))))
						(e-ident (raw "n"))))))
		(s-expect-effectful
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "next!"))
					(e-int (raw "1")))
				(e-int (raw "2"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "effectful_expect_runs_effects_in_function_body.Task.run!"))
		(e-lambda
			(args
				(p-underscore))
			(e-tag (name "True")))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "Task") (local))
				(ty-lookup (name "Bool") (builtin)))))
	(d-let
		(p-assign (ident "next!"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-dispatch-call (method "plus") (constraint-fn-var 330)
				(receiver
					(e-lookup-local
						(p-assign (ident "n"))))
				(args
					(e-num (value "1")))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin)))))
	(d-let
		(p-assign (ident "misplaced!"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-expect-effectful
					(e-runtime-error (tag "erroneous_value_expr")))
				(e-lookup-local
					(p-assign (ident "n")))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin)))))
	(d-let
		(p-assign (ident "misplaced_method!"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-expect-effectful
					(e-runtime-error (tag "erroneous_value_expr")))
				(e-lookup-local
					(p-assign (ident "n")))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin)))))
	(d-let
		(p-assign (ident "effectful!"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-expect
					(e-runtime-error (tag "erroneous_value_expr")))
				(e-lookup-local
					(p-assign (ident "n")))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin)))))
	(s-nominal-decl
		(ty-header (name "Task"))
		(ty-tag-union
			(ty-tag-name (name "Task"))))
	(s-expect-effectful
		(e-block
			(s-var
				(p-var-assign (ident "#expect_slot_0"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_1"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(e-if
				(if-branches
					(if-branch
						(e-block
							(s-let
								(p-assign (ident "#expect_value_1"))
								(e-method-eq (negated "false")
									(lhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-call (constraint-fn-var 347)
													(e-lookup-local
														(p-assign (ident "next!")))
													(e-num (value "1"))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_0"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))
									(rhs
										(e-num (value "2")))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_1"))
								(e-nominal-external
									(builtin)
									(e-tag (name "Ok")
										(args
											(e-lookup-local
												(p-assign (ident "#expect_value_1")))))))
							(e-lookup-local
								(p-assign (ident "#expect_value_1"))))
						(e-nominal-external
							(builtin)
							(e-tag (name "True")))))
				(if-else
					(e-expect-err (snippet "expect! next!(1) == 2")
						(e-list
							(elems
								(e-call (constraint-fn-var 360)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 363)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_1"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Task => Bool"))
		(patt (type "U64 => U64"))
		(patt (type "U64 => U64"))
		(patt (type "U64 => U64"))
		(patt (type "U64 => U64")))
	(type_decls
		(nominal (type "Task")
			(ty-header (name "Task"))))
	(expressions
		(expr (type "Task => Bool"))
		(expr (type "U64 => U64"))
		(expr (type "U64 => U64"))
		(expr (type "U64 => U64"))
		(expr (type "U64 => U64"))))
~~~
