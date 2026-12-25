# META
~~~ini
description=A top-level expect! may perform effects
type=snippet
~~~
# SOURCE
~~~roc
next! : U64 => U64
next! = |n| n + 1

expect! next!(1) == 2

expect! {
	x = next!(5)
	x == 6
}
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,OpFatArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,LowerIdent,OpPlus,Int,
KwExpectBang,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpEquals,Int,
KwExpectBang,OpenCurly,
LowerIdent,OpAssign,LowerIdent,NoSpaceOpenRound,Int,CloseRound,
LowerIdent,OpEquals,Int,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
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
		(s-expect-effectful
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "next!"))
					(e-int (raw "1")))
				(e-int (raw "2"))))
		(s-expect-effectful
			(e-block
				(statements
					(s-decl
						(p-ident (raw "x"))
						(e-apply
							(e-ident (raw "next!"))
							(e-int (raw "5"))))
					(e-binop (op "==")
						(e-ident (raw "x"))
						(e-int (raw "6"))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "next!"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-dispatch-call (method "plus") (constraint-fn-var 301)
				(receiver
					(e-lookup-local
						(p-assign (ident "n"))))
				(args
					(e-num (value "1")))))
		(annotation
			(ty-fn (effectful true)
				(ty-lookup (name "U64") (builtin))
				(ty-lookup (name "U64") (builtin)))))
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
												(e-call (constraint-fn-var 306)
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
								(e-call (constraint-fn-var 323)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 327)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_1")))))))))))
	(s-expect-effectful
		(e-block
			(s-var
				(p-var-assign (ident "#expect_slot_2"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_3"))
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
								(p-assign (ident "x"))
								(e-call (constraint-fn-var 331)
									(e-lookup-local
										(p-assign (ident "next!")))
									(e-num (value "5"))))
							(e-block
								(s-let
									(p-assign (ident "#expect_value_1"))
									(e-method-eq (negated "false")
										(lhs
											(e-block
												(s-let
													(p-assign (ident "#expect_value_0"))
													(e-lookup-local
														(p-assign (ident "x"))))
												(s-reassign
													(p-var-assign (ident "#expect_slot_2"))
													(e-nominal-external
														(builtin)
														(e-tag (name "Ok")
															(args
																(e-lookup-local
																	(p-assign (ident "#expect_value_0")))))))
												(e-lookup-local
													(p-assign (ident "#expect_value_0")))))
										(rhs
											(e-num (value "6")))))
								(s-reassign
									(p-var-assign (ident "#expect_slot_3"))
									(e-nominal-external
										(builtin)
										(e-tag (name "Ok")
											(args
												(e-lookup-local
													(p-assign (ident "#expect_value_1")))))))
								(e-lookup-local
									(p-assign (ident "#expect_value_1")))))
						(e-nominal-external
							(builtin)
							(e-tag (name "True")))))
				(if-else
					(e-expect-err (snippet "expect! {
	x = next!(5)
	x == 6
}")
						(e-list
							(elems
								(e-call (constraint-fn-var 342)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_2"))))
								(e-call (constraint-fn-var 346)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_3"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "U64 => U64")))
	(expressions
		(expr (type "U64 => U64"))))
~~~
