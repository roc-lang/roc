# META
~~~ini
description=Record update with I64 field type and arithmetic
type=snippet
~~~
# SOURCE
~~~roc
Robot : { x : I64, y : I64 }

advance : Robot -> Robot
advance = |robot| { ..robot, y: robot.y + 1 }

retreat : Robot -> Robot
retreat = |robot| { ..robot, y: robot.y - 1 }

expect advance({ x: 7, y: 3 }) == { x: 7, y: 4 }
expect retreat({ x: 7, y: 3 }) == { x: 7, y: 2 }
expect advance(retreat({ x: 0, y: 0 })) == { x: 0, y: 0 }
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
UpperIdent,OpColon,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,DoubleDot,LowerIdent,Comma,LowerIdent,OpColon,LowerIdent,NoSpaceDotLowerIdent,OpPlus,Int,CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,DoubleDot,LowerIdent,Comma,LowerIdent,OpColon,LowerIdent,NoSpaceDotLowerIdent,OpBinaryMinus,Int,CloseCurly,
KwExpect,LowerIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,CloseRound,OpEquals,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,
KwExpect,LowerIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,CloseRound,OpEquals,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,
KwExpect,LowerIdent,NoSpaceOpenRound,LowerIdent,NoSpaceOpenRound,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,CloseRound,CloseRound,OpEquals,OpenCurly,LowerIdent,OpColon,Int,Comma,LowerIdent,OpColon,Int,CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "Robot")
				(args))
			(ty-record
				(anno-record-field (name "x")
					(ty (name "I64")))
				(anno-record-field (name "y")
					(ty (name "I64")))))
		(s-type-anno (name "advance")
			(ty-fn
				(ty (name "Robot"))
				(ty (name "Robot"))))
		(s-decl
			(p-ident (raw "advance"))
			(e-lambda
				(args
					(p-ident (raw "robot")))
				(e-record
					(ext
						(e-ident (raw "robot")))
					(field (field "y")
						(e-binop (op "+")
							(e-field-access
								(receiver
									(e-ident (raw "robot")))
								(segment (mode "required") (field "y")))
							(e-int (raw "1")))))))
		(s-type-anno (name "retreat")
			(ty-fn
				(ty (name "Robot"))
				(ty (name "Robot"))))
		(s-decl
			(p-ident (raw "retreat"))
			(e-lambda
				(args
					(p-ident (raw "robot")))
				(e-record
					(ext
						(e-ident (raw "robot")))
					(field (field "y")
						(e-binop (op "-")
							(e-field-access
								(receiver
									(e-ident (raw "robot")))
								(segment (mode "required") (field "y")))
							(e-int (raw "1")))))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "advance"))
					(e-record
						(field (field "x")
							(e-int (raw "7")))
						(field (field "y")
							(e-int (raw "3")))))
				(e-record
					(field (field "x")
						(e-int (raw "7")))
					(field (field "y")
						(e-int (raw "4"))))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "retreat"))
					(e-record
						(field (field "x")
							(e-int (raw "7")))
						(field (field "y")
							(e-int (raw "3")))))
				(e-record
					(field (field "x")
						(e-int (raw "7")))
					(field (field "y")
						(e-int (raw "2"))))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "advance"))
					(e-apply
						(e-ident (raw "retreat"))
						(e-record
							(field (field "x")
								(e-int (raw "0")))
							(field (field "y")
								(e-int (raw "0"))))))
				(e-record
					(field (field "x")
						(e-int (raw "0")))
					(field (field "y")
						(e-int (raw "0"))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "advance"))
		(e-lambda
			(args
				(p-assign (ident "robot")))
			(e-record
				(ext
					(e-lookup-local
						(p-assign (ident "robot"))))
				(fields
					(field (name "y")
						(e-dispatch-call (method "plus") (constraint-fn-var 460)
							(receiver
								(e-field-access
									(receiver
										(e-lookup-local
											(p-assign (ident "robot"))))
									(segments
										(segment (name "y") (mode "required")))))
							(args
								(e-num (value "1"))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Robot") (local))
				(ty-lookup (name "Robot") (local)))))
	(d-let
		(p-assign (ident "retreat"))
		(e-lambda
			(args
				(p-assign (ident "robot")))
			(e-record
				(ext
					(e-lookup-local
						(p-assign (ident "robot"))))
				(fields
					(field (name "y")
						(e-dispatch-call (method "minus") (constraint-fn-var 472)
							(receiver
								(e-field-access
									(receiver
										(e-lookup-local
											(p-assign (ident "robot"))))
									(segments
										(segment (name "y") (mode "required")))))
							(args
								(e-num (value "1"))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "Robot") (local))
				(ty-lookup (name "Robot") (local)))))
	(s-alias-decl
		(ty-header (name "Robot"))
		(ty-record
			(field (field "x")
				(ty-lookup (name "I64") (builtin)))
			(field (field "y")
				(ty-lookup (name "I64") (builtin)))))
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
								(e-structural-eq (negated "false")
									(lhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-call (constraint-fn-var 484)
													(e-lookup-local
														(p-assign (ident "advance")))
													(e-record
														(fields
															(field (name "x")
																(e-num (value "7")))
															(field (name "y")
																(e-num (value "3")))))))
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
										(e-record
											(fields
												(field (name "x")
													(e-num (value "7")))
												(field (name "y")
													(e-num (value "4"))))))))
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
					(e-expect-err (snippet "expect advance({ x: 7, y: 3 }) == { x: 7, y: 4 }")
						(e-list
							(elems
								(e-call (constraint-fn-var 512)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 516)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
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
								(e-structural-eq (negated "false")
									(lhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-call (constraint-fn-var 522)
													(e-lookup-local
														(p-assign (ident "retreat")))
													(e-record
														(fields
															(field (name "x")
																(e-num (value "7")))
															(field (name "y")
																(e-num (value "3")))))))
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
										(e-record
											(fields
												(field (name "x")
													(e-num (value "7")))
												(field (name "y")
													(e-num (value "2"))))))))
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
					(e-expect-err (snippet "expect retreat({ x: 7, y: 3 }) == { x: 7, y: 2 }")
						(e-list
							(elems
								(e-call (constraint-fn-var 545)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_2"))))
								(e-call (constraint-fn-var 549)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_3")))))))))))
	(s-expect
		(e-block
			(s-var
				(p-var-assign (ident "#expect_slot_4"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_5"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_6"))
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
								(p-assign (ident "#expect_value_2"))
								(e-structural-eq (negated "false")
									(lhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_1"))
												(e-call (constraint-fn-var 562)
													(e-lookup-local
														(p-assign (ident "advance")))
													(e-block
														(s-let
															(p-assign (ident "#expect_value_0"))
															(e-call (constraint-fn-var 557)
																(e-lookup-local
																	(p-assign (ident "retreat")))
																(e-record
																	(fields
																		(field (name "x")
																			(e-num (value "0")))
																		(field (name "y")
																			(e-num (value "0")))))))
														(s-reassign
															(p-var-assign (ident "#expect_slot_4"))
															(e-nominal-external
																(builtin)
																(e-tag (name "Ok")
																	(args
																		(e-lookup-local
																			(p-assign (ident "#expect_value_0")))))))
														(e-lookup-local
															(p-assign (ident "#expect_value_0"))))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_5"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_1")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_1")))))
									(rhs
										(e-record
											(fields
												(field (name "x")
													(e-num (value "0")))
												(field (name "y")
													(e-num (value "0"))))))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_6"))
								(e-nominal-external
									(builtin)
									(e-tag (name "Ok")
										(args
											(e-lookup-local
												(p-assign (ident "#expect_value_2")))))))
							(e-lookup-local
								(p-assign (ident "#expect_value_2"))))
						(e-nominal-external
							(builtin)
							(e-tag (name "True")))))
				(if-else
					(e-expect-err (snippet "expect advance(retreat({ x: 0, y: 0 })) == { x: 0, y: 0 }")
						(e-list
							(elems
								(e-call (constraint-fn-var 585)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_4"))))
								(e-call (constraint-fn-var 588)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_5"))))
								(e-call (constraint-fn-var 592)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_6"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Robot -> Robot"))
		(patt (type "Robot -> Robot")))
	(type_decls
		(alias (type "Robot")
			(ty-header (name "Robot"))))
	(expressions
		(expr (type "Robot -> Robot"))
		(expr (type "Robot -> Robot"))))
~~~
