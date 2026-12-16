# META
~~~ini
description=A newline before .method() still resolves the associated item of the type name it qualifies (issue 10708)
type=file:Blub.roc
~~~
# SOURCE
~~~roc
Blub :: [].{
	go : () -> U8
	go = || 5
}

expect 5 == Blub.go()

expect 5 ==
	Blub
		.go()
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
UpperIdent,OpDoubleColon,OpenSquare,CloseSquare,Dot,OpenCurly,
LowerIdent,OpColon,OpenRound,CloseRound,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,OpBar,Int,
CloseCurly,
KwExpect,Int,OpEquals,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
KwExpect,Int,OpEquals,
UpperIdent,
DotLowerIdent,NoSpaceOpenRound,CloseRound,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "Blub")
				(args))
			(ty-tag-union
				(tags))
			(associated
				(s-type-anno (name "go")
					(ty-fn
						(ty (name "U8"))))
				(s-decl
					(p-ident (raw "go"))
					(e-lambda
						(args)
						(e-int (raw "5"))))))
		(s-expect
			(e-binop (op "==")
				(e-int (raw "5"))
				(e-apply
					(e-ident (raw "Blub.go")))))
		(s-expect
			(e-binop (op "==")
				(e-int (raw "5"))
				(e-apply
					(e-ident (raw "Blub.go")))))))
~~~
# FORMATTED
~~~roc
Blub :: [].{
	go : () -> U8
	go = || 5
}

expect 5 == Blub.go()

expect 5 ==
	Blub.go()
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "Blub.go"))
		(e-lambda
			(args)
			(e-num (value "5")))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "U8") (builtin)))))
	(s-nominal-decl
		(ty-header (name "Blub"))
		(ty-tag-union))
	(s-expect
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
										(e-num (value "5")))
									(rhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-call (constraint-fn-var 321)
													(e-lookup-local
														(p-assign (ident "Blub.go")))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_0"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))))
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
					(e-expect-err (snippet "expect 5 == Blub.go()")
						(e-list
							(elems
								(e-call (constraint-fn-var 343)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 347)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_1")))))))))))
	(s-expect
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
								(p-assign (ident "#expect_value_1"))
								(e-method-eq (negated "false")
									(lhs
										(e-num (value "5")))
									(rhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-call (constraint-fn-var 354)
													(e-lookup-local
														(p-assign (ident "Blub.go")))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_2"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_3"))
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
					(e-expect-err (snippet "expect 5 ==
	Blub
		.go()")
						(e-list
							(elems
								(e-call (constraint-fn-var 368)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_2"))))
								(e-call (constraint-fn-var 372)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_3"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "() -> U8")))
	(type_decls
		(nominal (type "Blub")
			(ty-header (name "Blub"))))
	(expressions
		(expr (type "() -> U8"))))
~~~
