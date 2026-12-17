# META
~~~ini
description=File import as both Str and List(U8)
type=snippet
~~~
# SOURCE
~~~roc
import "test/snapshots/eval/file_import_test_data.txt" as text : Str
import "test/snapshots/eval/file_import_test_data.txt" as bytes : List(U8)

expect text == "hello world"
expect List.len(bytes) == 11
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
KwImport,StringStart,StringPart,StringEnd,KwAs,LowerIdent,OpColon,UpperIdent,
KwImport,StringStart,StringPart,StringEnd,KwAs,LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,
KwExpect,LowerIdent,OpEquals,StringStart,StringPart,StringEnd,
KwExpect,UpperIdent,NoSpaceDotLowerIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpEquals,Int,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-file-import
			(path "test/snapshots/eval/file_import_test_data.txt")
			(name "text")
			(type "Str"))
		(s-file-import
			(path "test/snapshots/eval/file_import_test_data.txt")
			(name "bytes")
			(type "List(U8)"))
		(s-expect
			(e-binop (op "==")
				(e-ident (raw "text"))
				(e-string
					(e-string-part (raw "hello world")))))
		(s-expect
			(e-binop (op "==")
				(e-apply
					(e-ident (raw "List.len"))
					(e-ident (raw "bytes")))
				(e-int (raw "11"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "text"))
		(e-literal (string "hello world")))
	(d-let
		(p-assign (ident "bytes"))
		(e-bytes-literal (len "11")))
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
													(p-assign (ident "text"))))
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
										(e-string
											(e-literal (string "hello world"))))))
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
					(e-expect-err (snippet "expect text == "hello world"")
						(e-list
							(elems
								(e-call (constraint-fn-var 348)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 352)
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
			(s-var
				(p-var-assign (ident "#expect_slot_4"))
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
								(e-method-eq (negated "false")
									(lhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_1"))
												(e-call (constraint-fn-var 371)
													(e-lookup-external
														(builtin))
													(e-block
														(s-let
															(p-assign (ident "#expect_value_0"))
															(e-lookup-local
																(p-assign (ident "bytes"))))
														(s-reassign
															(p-var-assign (ident "#expect_slot_2"))
															(e-nominal-external
																(builtin)
																(e-tag (name "Ok")
																	(args
																		(e-lookup-local
																			(p-assign (ident "#expect_value_0")))))))
														(e-lookup-local
															(p-assign (ident "#expect_value_0"))))))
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
									(rhs
										(e-num (value "11")))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_4"))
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
					(e-expect-err (snippet "expect List.len(bytes) == 11")
						(e-list
							(elems
								(e-call (constraint-fn-var 388)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_2"))))
								(e-call (constraint-fn-var 391)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_3"))))
								(e-call (constraint-fn-var 395)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11820") (target-def "11820"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_4"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "Str"))
		(patt (type "List(U8)")))
	(expressions
		(expr (type "Str"))
		(expr (type "List(U8)"))))
~~~
