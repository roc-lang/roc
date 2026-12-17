# META
~~~ini
description=For loop with complex var mutation
type=snippet
~~~
# SOURCE
~~~roc
countEvens : U64
countEvens = {
	var count_ = 0
	var sum_ = 0
	for n in [1, 2, 3, 4, 5, 6, 7, 8, 9, 10] {
		if n % 2 == 0 {
			count_ = count_ + 1
			sum_ = sum_ + n
		} else {
			{}
		}
	}
	count_ * sum_
}

expect countEvens == 150
~~~
# EXPECTED
VAR NAME MISSING `$` - for_loop_complex_mutation.md:3:6:3:12
VAR NAME MISSING `$` - for_loop_complex_mutation.md:4:6:4:10
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Var Name Missing `$`")
		(region (start 3 6) (end 3 12))
		(headline
			(reflow "The mutable binding ")
			(annotated symbol-unqualified "count_")
			(reflow " is declared with ")
			(annotated keyword "var")
			(reflow " but its name does not start with ")
			(annotated code "$")
			(reflow "."))
		(document
			(reflow "Rename this binding and all of its uses to ")
			(annotated symbol-unqualified "$count_")
			(reflow ". The name is only a convention; mutability comes from the ")
			(annotated keyword "var")
			(reflow " declaration.")
			(line-break)
			(line-break)
			(source-region (file "for_loop_complex_mutation.md") (start 3 6) (end 3 12) (annotation warning) (line-text "\tvar count_ = 0"))))
	(report
		(severity warning)
		(title "Var Name Missing `$`")
		(region (start 4 6) (end 4 10))
		(headline
			(reflow "The mutable binding ")
			(annotated symbol-unqualified "sum_")
			(reflow " is declared with ")
			(annotated keyword "var")
			(reflow " but its name does not start with ")
			(annotated code "$")
			(reflow "."))
		(document
			(reflow "Rename this binding and all of its uses to ")
			(annotated symbol-unqualified "$sum_")
			(reflow ". The name is only a convention; mutability comes from the ")
			(annotated keyword "var")
			(reflow " declaration.")
			(line-break)
			(line-break)
			(source-region (file "for_loop_complex_mutation.md") (start 4 6) (end 4 10) (annotation warning) (line-text "\tvar sum_ = 0")))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,OpenCurly,
KwVar,LowerIdent,OpAssign,Int,
KwVar,LowerIdent,OpAssign,Int,
KwFor,LowerIdent,KwIn,OpenSquare,Int,Comma,Int,Comma,Int,Comma,Int,Comma,Int,Comma,Int,Comma,Int,Comma,Int,Comma,Int,Comma,Int,CloseSquare,OpenCurly,
KwIf,LowerIdent,OpPercent,Int,OpEquals,Int,OpenCurly,
LowerIdent,OpAssign,LowerIdent,OpPlus,Int,
LowerIdent,OpAssign,LowerIdent,OpPlus,LowerIdent,
CloseCurly,KwElse,OpenCurly,
OpenCurly,CloseCurly,
CloseCurly,
CloseCurly,
LowerIdent,OpStar,LowerIdent,
CloseCurly,
KwExpect,LowerIdent,OpEquals,Int,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "countEvens")
			(ty (name "U64")))
		(s-decl
			(p-ident (raw "countEvens"))
			(e-block
				(statements
					(s-var (name "count_")
						(e-int (raw "0")))
					(s-var (name "sum_")
						(e-int (raw "0")))
					(s-for
						(p-ident (raw "n"))
						(e-list
							(e-int (raw "1"))
							(e-int (raw "2"))
							(e-int (raw "3"))
							(e-int (raw "4"))
							(e-int (raw "5"))
							(e-int (raw "6"))
							(e-int (raw "7"))
							(e-int (raw "8"))
							(e-int (raw "9"))
							(e-int (raw "10")))
						(e-block
							(statements
								(e-if-then-else
									(e-binop (op "==")
										(e-binop (op "%")
											(e-ident (raw "n"))
											(e-int (raw "2")))
										(e-int (raw "0")))
									(e-block
										(statements
											(s-decl
												(p-ident (raw "count_"))
												(e-binop (op "+")
													(e-ident (raw "count_"))
													(e-int (raw "1"))))
											(s-decl
												(p-ident (raw "sum_"))
												(e-binop (op "+")
													(e-ident (raw "sum_"))
													(e-ident (raw "n"))))))
									(e-block
										(statements
											(e-record)))))))
					(e-binop (op "*")
						(e-ident (raw "count_"))
						(e-ident (raw "sum_"))))))
		(s-expect
			(e-binop (op "==")
				(e-ident (raw "countEvens"))
				(e-int (raw "150"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "countEvens"))
		(e-block
			(s-var
				(p-var-assign (ident "count_"))
				(e-num (value "0")))
			(s-var
				(p-var-assign (ident "sum_"))
				(e-num (value "0")))
			(s-for
				(p-assign (ident "n"))
				(e-list
					(elems
						(e-num (value "1"))
						(e-num (value "2"))
						(e-num (value "3"))
						(e-num (value "4"))
						(e-num (value "5"))
						(e-num (value "6"))
						(e-num (value "7"))
						(e-num (value "8"))
						(e-num (value "9"))
						(e-num (value "10"))))
				(e-block
					(s-expr
						(e-if
							(if-branches
								(if-branch
									(e-method-eq (negated "false")
										(lhs
											(e-dispatch-call (method "rem_by") (constraint-fn-var 333)
												(receiver
													(e-lookup-local
														(p-assign (ident "n"))))
												(args
													(e-num (value "2")))))
										(rhs
											(e-num (value "0"))))
									(e-block
										(s-reassign
											(p-var-assign (ident "count_"))
											(e-dispatch-call (method "plus") (constraint-fn-var 336)
												(receiver
													(e-lookup-local
														(p-var-assign (ident "count_"))))
												(args
													(e-num (value "1")))))
										(s-reassign
											(p-var-assign (ident "sum_"))
											(e-dispatch-call (method "plus") (constraint-fn-var 337)
												(receiver
													(e-lookup-local
														(p-var-assign (ident "sum_"))))
												(args
													(e-lookup-local
														(p-assign (ident "n"))))))
										(e-empty_record))))
							(if-else
								(e-block
									(e-empty_record)))))
					(e-empty_record)))
			(e-dispatch-call (method "times") (constraint-fn-var 340)
				(receiver
					(e-lookup-local
						(p-var-assign (ident "count_"))))
				(args
					(e-lookup-local
						(p-var-assign (ident "sum_"))))))
		(annotation
			(ty-lookup (name "U64") (builtin))))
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
													(p-assign (ident "countEvens"))))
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
										(e-num (value "150")))))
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
					(e-expect-err (snippet "expect countEvens == 150")
						(e-list
							(elems
								(e-call (constraint-fn-var 375)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 379)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_1"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "U64")))
	(expressions
		(expr (type "U64"))))
~~~
