# META
~~~ini
description=Use break in for loop
type=snippet
~~~
# SOURCE
~~~roc
result : Bool
result = {
	var $allTrue = True
	for b in [True, True, False, True, True, True] {
		if b == False {
			$allTrue = False
			break
		} else {
			{}
		}
	}
	$allTrue
}

expect result == False
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,OpenCurly,
KwVar,LowerIdent,OpAssign,UpperIdent,
KwFor,LowerIdent,KwIn,OpenSquare,UpperIdent,Comma,UpperIdent,Comma,UpperIdent,Comma,UpperIdent,Comma,UpperIdent,Comma,UpperIdent,CloseSquare,OpenCurly,
KwIf,LowerIdent,OpEquals,UpperIdent,OpenCurly,
LowerIdent,OpAssign,UpperIdent,
KwBreak,
CloseCurly,KwElse,OpenCurly,
OpenCurly,CloseCurly,
CloseCurly,
CloseCurly,
LowerIdent,
CloseCurly,
KwExpect,LowerIdent,OpEquals,UpperIdent,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "result")
			(ty (name "Bool")))
		(s-decl
			(p-ident (raw "result"))
			(e-block
				(statements
					(s-var (name "$allTrue")
						(e-tag (raw "True")))
					(s-for
						(p-ident (raw "b"))
						(e-list
							(e-tag (raw "True"))
							(e-tag (raw "True"))
							(e-tag (raw "False"))
							(e-tag (raw "True"))
							(e-tag (raw "True"))
							(e-tag (raw "True")))
						(e-block
							(statements
								(e-if-then-else
									(e-binop (op "==")
										(e-ident (raw "b"))
										(e-tag (raw "False")))
									(e-block
										(statements
											(s-decl
												(p-ident (raw "$allTrue"))
												(e-tag (raw "False")))
											(s-break)))
									(e-block
										(statements
											(e-record)))))))
					(e-ident (raw "$allTrue")))))
		(s-expect
			(e-binop (op "==")
				(e-ident (raw "result"))
				(e-tag (raw "False"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "result"))
		(e-block
			(s-var
				(p-var-assign (ident "$allTrue"))
				(e-tag (name "True")))
			(s-for
				(p-assign (ident "b"))
				(e-list
					(elems
						(e-tag (name "True"))
						(e-tag (name "True"))
						(e-tag (name "False"))
						(e-tag (name "True"))
						(e-tag (name "True"))
						(e-tag (name "True"))))
				(e-block
					(s-expr
						(e-if
							(if-branches
								(if-branch
									(e-structural-eq (negated "false")
										(lhs
											(e-lookup-local
												(p-assign (ident "b"))))
										(rhs
											(e-tag (name "False"))))
									(e-block
										(s-reassign
											(p-var-assign (ident "$allTrue"))
											(e-tag (name "False")))
										(s-break)
										(e-empty_record))))
							(if-else
								(e-block
									(e-empty_record)))))
					(e-empty_record)))
			(e-lookup-local
				(p-var-assign (ident "$allTrue"))))
		(annotation
			(ty-lookup (name "Bool") (builtin))))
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
													(p-assign (ident "result"))))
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
										(e-tag (name "False")))))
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
					(e-expect-err (snippet "expect result == False")
						(e-list
							(elems
								(e-call (constraint-fn-var 360)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 364)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_1"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Bool")))
	(expressions
		(expr (type "Bool"))))
~~~
