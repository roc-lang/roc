# META
~~~ini
description=Warn on redundant final returns while preserving early returns and remove them during formatting
type=snippet
~~~
# SOURCE
~~~roc
sign_label : I64 -> Str
sign_label = |n| {
    if n < 0 {
        return "negative"
    }
    return "non-negative"
}

fizz_buzz : I64 -> Str
fizz_buzz = |n| {
    if n % 15 == 0 {
        return "fizzbuzz"
    } else if n % 3 == 0 {
        return "fizz"
    } else if n % 5 == 0 {
        return "buzz"
    } else {
        return "other"
    }
}

identity : I64 -> I64
identity = |n| { { return n } }

expect identity(42) == 42
expect sign_label(-1) == "negative"
expect sign_label(1) == "non-negative"
expect fizz_buzz(15) == "fizzbuzz"
expect fizz_buzz(3) == "fizz"
expect fizz_buzz(5) == "buzz"
expect fizz_buzz(1) == "other"
~~~
# EXPECTED
REDUNDANT RETURN - issue_12106_redundant_returns.md:6:5:6:26
REDUNDANT RETURN - issue_12106_redundant_returns.md:12:9:12:26
REDUNDANT RETURN - issue_12106_redundant_returns.md:14:9:14:22
REDUNDANT RETURN - issue_12106_redundant_returns.md:16:9:16:22
REDUNDANT RETURN - issue_12106_redundant_returns.md:18:9:18:23
REDUNDANT RETURN - issue_12106_redundant_returns.md:23:20:23:28
# PROBLEMS
~~~clojure
(reports
	(report
		(severity warning)
		(title "Redundant Return")
		(region (start 6 5) (end 6 26))
		(headline
			(reflow "This return is unnecessary because its value is already the function's final expression."))
		(document
			(source-region (file "issue_12106_redundant_returns.md") (start 6 5) (end 6 26) (annotation error) (line-text "    return \"non-negative\""))
			(reflow "Remove `return` or run `roc fmt` to remove it automatically.")))
	(report
		(severity warning)
		(title "Redundant Return")
		(region (start 12 9) (end 12 26))
		(headline
			(reflow "This return is unnecessary because its value is already the function's final expression."))
		(document
			(source-region (file "issue_12106_redundant_returns.md") (start 12 9) (end 12 26) (annotation error) (line-text "        return \"fizzbuzz\""))
			(reflow "Remove `return` or run `roc fmt` to remove it automatically.")))
	(report
		(severity warning)
		(title "Redundant Return")
		(region (start 14 9) (end 14 22))
		(headline
			(reflow "This return is unnecessary because its value is already the function's final expression."))
		(document
			(source-region (file "issue_12106_redundant_returns.md") (start 14 9) (end 14 22) (annotation error) (line-text "        return \"fizz\""))
			(reflow "Remove `return` or run `roc fmt` to remove it automatically.")))
	(report
		(severity warning)
		(title "Redundant Return")
		(region (start 16 9) (end 16 22))
		(headline
			(reflow "This return is unnecessary because its value is already the function's final expression."))
		(document
			(source-region (file "issue_12106_redundant_returns.md") (start 16 9) (end 16 22) (annotation error) (line-text "        return \"buzz\""))
			(reflow "Remove `return` or run `roc fmt` to remove it automatically.")))
	(report
		(severity warning)
		(title "Redundant Return")
		(region (start 18 9) (end 18 23))
		(headline
			(reflow "This return is unnecessary because its value is already the function's final expression."))
		(document
			(source-region (file "issue_12106_redundant_returns.md") (start 18 9) (end 18 23) (annotation error) (line-text "        return \"other\""))
			(reflow "Remove `return` or run `roc fmt` to remove it automatically.")))
	(report
		(severity warning)
		(title "Redundant Return")
		(region (start 23 20) (end 23 28))
		(headline
			(reflow "This return is unnecessary because its value is already the function's final expression."))
		(document
			(source-region (file "issue_12106_redundant_returns.md") (start 23 20) (end 23 28) (annotation error) (line-text "identity = |n| { { return n } }"))
			(reflow "Remove `return` or run `roc fmt` to remove it automatically."))))
~~~
# TOKENS
~~~zig
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwIf,LowerIdent,OpLessThan,Int,OpenCurly,
KwReturn,StringStart,StringPart,StringEnd,
CloseCurly,
KwReturn,StringStart,StringPart,StringEnd,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwIf,LowerIdent,OpPercent,Int,OpEquals,Int,OpenCurly,
KwReturn,StringStart,StringPart,StringEnd,
CloseCurly,KwElse,KwIf,LowerIdent,OpPercent,Int,OpEquals,Int,OpenCurly,
KwReturn,StringStart,StringPart,StringEnd,
CloseCurly,KwElse,KwIf,LowerIdent,OpPercent,Int,OpEquals,Int,OpenCurly,
KwReturn,StringStart,StringPart,StringEnd,
CloseCurly,KwElse,OpenCurly,
KwReturn,StringStart,StringPart,StringEnd,
CloseCurly,
CloseCurly,
LowerIdent,OpColon,UpperIdent,OpArrow,UpperIdent,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,OpenCurly,KwReturn,LowerIdent,CloseCurly,CloseCurly,
KwExpect,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpEquals,Int,
KwExpect,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpEquals,StringStart,StringPart,StringEnd,
KwExpect,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpEquals,StringStart,StringPart,StringEnd,
KwExpect,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpEquals,StringStart,StringPart,StringEnd,
KwExpect,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpEquals,StringStart,StringPart,StringEnd,
KwExpect,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpEquals,StringStart,StringPart,StringEnd,
KwExpect,LowerIdent,NoSpaceOpenRound,Int,CloseRound,OpEquals,StringStart,StringPart,StringEnd,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-anno (name "sign_label")
			(ty-fn
				(ty (name "I64"))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "sign_label"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(e-if-without-else
							(e-binop (op "<")
								(e-ident (raw "n"))
								(e-int (raw "0")))
							(e-block
								(statements
									(s-return
										(e-string
											(e-string-part (raw "negative")))))))
						(s-return
							(e-string
								(e-string-part (raw "non-negative"))))))))
		(s-type-anno (name "fizz_buzz")
			(ty-fn
				(ty (name "I64"))
				(ty (name "Str"))))
		(s-decl
			(p-ident (raw "fizz_buzz"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(e-if-then-else
							(e-binop (op "==")
								(e-binop (op "%")
									(e-ident (raw "n"))
									(e-int (raw "15")))
								(e-int (raw "0")))
							(e-block
								(statements
									(s-return
										(e-string
											(e-string-part (raw "fizzbuzz"))))))
							(e-if-then-else
								(e-binop (op "==")
									(e-binop (op "%")
										(e-ident (raw "n"))
										(e-int (raw "3")))
									(e-int (raw "0")))
								(e-block
									(statements
										(s-return
											(e-string
												(e-string-part (raw "fizz"))))))
								(e-if-then-else
									(e-binop (op "==")
										(e-binop (op "%")
											(e-ident (raw "n"))
											(e-int (raw "5")))
										(e-int (raw "0")))
									(e-block
										(statements
											(s-return
												(e-string
													(e-string-part (raw "buzz"))))))
									(e-block
										(statements
											(s-return
												(e-string
													(e-string-part (raw "other")))))))))))))
		(s-type-anno (name "identity")
			(ty-fn
				(ty (name "I64"))
				(ty (name "I64"))))
		(s-decl
			(p-ident (raw "identity"))
			(e-lambda
				(args
					(p-ident (raw "n")))
				(e-block
					(statements
						(e-block
							(statements
								(s-return
									(e-ident (raw "n")))))))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "identity"))
					(e-int (raw "42")))
				(e-int (raw "42"))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "sign_label"))
					(e-int (raw "-1")))
				(e-string
					(e-string-part (raw "negative")))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "sign_label"))
					(e-int (raw "1")))
				(e-string
					(e-string-part (raw "non-negative")))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "fizz_buzz"))
					(e-int (raw "15")))
				(e-string
					(e-string-part (raw "fizzbuzz")))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "fizz_buzz"))
					(e-int (raw "3")))
				(e-string
					(e-string-part (raw "fizz")))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "fizz_buzz"))
					(e-int (raw "5")))
				(e-string
					(e-string-part (raw "buzz")))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "fizz_buzz"))
					(e-int (raw "1")))
				(e-string
					(e-string-part (raw "other")))))))
~~~
# FORMATTED
~~~roc
sign_label : I64 -> Str
sign_label = |n| {
	if n < 0 {
		return "negative"
	}
	"non-negative"
}

fizz_buzz : I64 -> Str
fizz_buzz = |n| {
	if n % 15 == 0 {
		"fizzbuzz"
	} else if n % 3 == 0 {
		"fizz"
	} else if n % 5 == 0 {
		"buzz"
	} else {
		"other"
	}
}

identity : I64 -> I64
identity = |n| {
	{
		(n)
	}
}

expect identity(42) == 42
expect sign_label(-1) == "negative"
expect sign_label(1) == "non-negative"
expect fizz_buzz(15) == "fizzbuzz"
expect fizz_buzz(3) == "fizz"
expect fizz_buzz(5) == "buzz"
expect fizz_buzz(1) == "other"
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "sign_label"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(s-expr
					(e-if
						(if-branches
							(if-branch
								(e-dispatch-call (method "is_lt") (constraint-fn-var 622)
									(receiver
										(e-lookup-local
											(p-assign (ident "n"))))
									(args
										(e-num (value "0"))))
								(e-block
									(e-return
										(e-string
											(e-literal (string "negative")))))))
						(if-else
							(e-empty_record))))
				(e-string
					(e-literal (string "non-negative")))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "I64") (builtin))
				(ty-lookup (name "Str") (builtin)))))
	(d-let
		(p-assign (ident "fizz_buzz"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(e-if
					(if-branches
						(if-branch
							(e-method-eq (negated "false")
								(lhs
									(e-dispatch-call (method "rem_by") (constraint-fn-var 627)
										(receiver
											(e-lookup-local
												(p-assign (ident "n"))))
										(args
											(e-num (value "15")))))
								(rhs
									(e-num (value "0"))))
							(e-block
								(e-string
									(e-literal (string "fizzbuzz")))))
						(if-branch
							(e-method-eq (negated "false")
								(lhs
									(e-dispatch-call (method "rem_by") (constraint-fn-var 627)
										(receiver
											(e-lookup-local
												(p-assign (ident "n"))))
										(args
											(e-num (value "3")))))
								(rhs
									(e-num (value "0"))))
							(e-block
								(e-string
									(e-literal (string "fizz")))))
						(if-branch
							(e-method-eq (negated "false")
								(lhs
									(e-dispatch-call (method "rem_by") (constraint-fn-var 627)
										(receiver
											(e-lookup-local
												(p-assign (ident "n"))))
										(args
											(e-num (value "5")))))
								(rhs
									(e-num (value "0"))))
							(e-block
								(e-string
									(e-literal (string "buzz"))))))
					(if-else
						(e-block
							(e-string
								(e-literal (string "other"))))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "I64") (builtin))
				(ty-lookup (name "Str") (builtin)))))
	(d-let
		(p-assign (ident "identity"))
		(e-lambda
			(args
				(p-assign (ident "n")))
			(e-block
				(e-block
					(e-lookup-local
						(p-assign (ident "n"))))))
		(annotation
			(ty-fn (effectful false)
				(ty-lookup (name "I64") (builtin))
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
								(e-method-eq (negated "false")
									(lhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-call (constraint-fn-var 644)
													(e-lookup-local
														(p-assign (ident "identity")))
													(e-num (value "42"))))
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
										(e-num (value "42")))))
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
					(e-expect-err (snippet "expect identity(42) == 42")
						(e-list
							(elems
								(e-call (constraint-fn-var 662)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 666)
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
								(e-method-eq (negated "false")
									(lhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_0"))
												(e-call (constraint-fn-var 672)
													(e-lookup-local
														(p-assign (ident "sign_label")))
													(e-num (value "-1"))))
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
										(e-string
											(e-literal (string "negative"))))))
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
					(e-expect-err (snippet "expect sign_label(-1) == "negative"")
						(e-list
							(elems
								(e-call (constraint-fn-var 689)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_2"))))
								(e-call (constraint-fn-var 693)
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
												(e-call (constraint-fn-var 699)
													(e-lookup-local
														(p-assign (ident "sign_label")))
													(e-num (value "1"))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_4"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))
									(rhs
										(e-string
											(e-literal (string "non-negative"))))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_5"))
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
					(e-expect-err (snippet "expect sign_label(1) == "non-negative"")
						(e-list
							(elems
								(e-call (constraint-fn-var 713)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_4"))))
								(e-call (constraint-fn-var 717)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_5")))))))))))
	(s-expect
		(e-block
			(s-var
				(p-var-assign (ident "#expect_slot_6"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_7"))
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
												(e-call (constraint-fn-var 723)
													(e-lookup-local
														(p-assign (ident "fizz_buzz")))
													(e-num (value "15"))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_6"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))
									(rhs
										(e-string
											(e-literal (string "fizzbuzz"))))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_7"))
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
					(e-expect-err (snippet "expect fizz_buzz(15) == "fizzbuzz"")
						(e-list
							(elems
								(e-call (constraint-fn-var 737)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_6"))))
								(e-call (constraint-fn-var 741)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_7")))))))))))
	(s-expect
		(e-block
			(s-var
				(p-var-assign (ident "#expect_slot_8"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_9"))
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
												(e-call (constraint-fn-var 747)
													(e-lookup-local
														(p-assign (ident "fizz_buzz")))
													(e-num (value "3"))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_8"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))
									(rhs
										(e-string
											(e-literal (string "fizz"))))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_9"))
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
					(e-expect-err (snippet "expect fizz_buzz(3) == "fizz"")
						(e-list
							(elems
								(e-call (constraint-fn-var 761)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_8"))))
								(e-call (constraint-fn-var 765)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_9")))))))))))
	(s-expect
		(e-block
			(s-var
				(p-var-assign (ident "#expect_slot_10"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_11"))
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
												(e-call (constraint-fn-var 771)
													(e-lookup-local
														(p-assign (ident "fizz_buzz")))
													(e-num (value "5"))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_10"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))
									(rhs
										(e-string
											(e-literal (string "buzz"))))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_11"))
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
					(e-expect-err (snippet "expect fizz_buzz(5) == "buzz"")
						(e-list
							(elems
								(e-call (constraint-fn-var 785)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_10"))))
								(e-call (constraint-fn-var 789)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_11")))))))))))
	(s-expect
		(e-block
			(s-var
				(p-var-assign (ident "#expect_slot_12"))
				(e-nominal-external
					(builtin)
					(e-tag (name "Err")
						(args
							(e-empty_record)))))
			(s-var
				(p-var-assign (ident "#expect_slot_13"))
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
												(e-call (constraint-fn-var 795)
													(e-lookup-local
														(p-assign (ident "fizz_buzz")))
													(e-num (value "1"))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_12"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_0")))))
									(rhs
										(e-string
											(e-literal (string "other"))))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_13"))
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
					(e-expect-err (snippet "expect fizz_buzz(1) == "other"")
						(e-list
							(elems
								(e-call (constraint-fn-var 809)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_12"))))
								(e-call (constraint-fn-var 813)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_13"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "I64 -> Str"))
		(patt (type "I64 -> Str"))
		(patt (type "I64 -> I64")))
	(expressions
		(expr (type "I64 -> Str"))
		(expr (type "I64 -> Str"))
		(expr (type "I64 -> I64"))))
~~~
