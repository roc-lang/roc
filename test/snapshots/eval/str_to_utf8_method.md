# META
~~~ini
description=Test str.to_utf8() method call syntax
type=snippet
~~~
# SOURCE
~~~roc
bytes : List(U8)
bytes = "hello".to_utf8()

expect bytes == [104, 101, 108, 108, 111]
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,
LowerIdent,OpAssign,StringStart,StringPart,StringEnd,NoSpaceDotLowerIdent,NoSpaceOpenRound,CloseRound,
KwExpect,LowerIdent,OpEquals,OpenSquare,Int,Comma,Int,Comma,Int,Comma,Int,Comma,Int,CloseSquare,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "bytes")
			(ty-apply
				(ty (name "List"))
				(ty (name "U8"))))
		(s-decl
			(p-ident (raw "bytes"))
			(e-method-call (method ".to_utf8")
				(receiver
					(e-string
						(e-string-part (raw "hello"))))
				(args)))
		(s-expect
			(e-binop (op "==")
				(e-ident (raw "bytes"))
				(e-list
					(e-int (raw "104"))
					(e-int (raw "101"))
					(e-int (raw "108"))
					(e-int (raw "108"))
					(e-int (raw "111")))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "bytes"))
		(e-dispatch-call (method "to_utf8") (constraint-fn-var 270)
			(receiver
				(e-string
					(e-literal (string "hello"))))
			(args))
		(annotation
			(ty-apply (name "List") (builtin)
				(ty-lookup (name "U8") (builtin)))))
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
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-lookup-local
													(p-assign (ident "bytes"))))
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
										(e-list
											(elems
												(e-num (value "104"))
												(e-num (value "101"))
												(e-num (value "108"))
												(e-num (value "108"))
												(e-num (value "111")))))))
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
					(e-expect-err (snippet "expect bytes == [104, 101, 108, 108, 111]")
						(e-list
							(elems
								(e-call (constraint-fn-var 310)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 314)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_1"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "List(U8)")))
	(expressions
		(expr (type "List(U8)"))))
~~~
