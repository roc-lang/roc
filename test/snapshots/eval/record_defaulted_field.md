# META
~~~ini
description=Omitted defaulted record field materializes its default at construction
type=snippet
~~~
# SOURCE
~~~roc
MyRecord := { hello : Str, count : U8 ?? 10 }

my_record : MyRecord
my_record = MyRecord.{ hello: "hi" }

Supplied := { count : U8 ?? 10 }

supplied : Supplied
supplied = Supplied.{ count: 5 }

expect my_record.count == 10
expect supplied.count == 5
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
UpperIdent,OpColonEqual,OpenCurly,LowerIdent,OpColon,UpperIdent,Comma,LowerIdent,OpColon,UpperIdent,OpDoubleQuestion,Int,CloseCurly,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,UpperIdent,Dot,OpenCurly,LowerIdent,OpColon,StringStart,StringPart,StringEnd,CloseCurly,
UpperIdent,OpColonEqual,OpenCurly,LowerIdent,OpColon,UpperIdent,OpDoubleQuestion,Int,CloseCurly,
LowerIdent,OpColon,UpperIdent,
LowerIdent,OpAssign,UpperIdent,Dot,OpenCurly,LowerIdent,OpColon,Int,CloseCurly,
KwExpect,LowerIdent,NoSpaceDotLowerIdent,OpEquals,Int,
KwExpect,LowerIdent,NoSpaceDotLowerIdent,OpEquals,Int,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "MyRecord")
				(args))
			(ty-record
				(anno-record-field (name "hello")
					(ty (name "Str")))
				(anno-record-field (name "count")
					(ty (name "U8"))
					(default
						(e-int (raw "10"))))))
		(s-type-anno (name "my_record")
			(ty (name "MyRecord")))
		(s-decl
			(p-ident (raw "my_record"))
			(e-nominal-record
				(mapper (e-tag (raw "MyRecord")))
				(backing (e-record
						(field (field "hello")
							(e-string
								(e-string-part (raw "hi"))))))))
		(s-type-decl
			(header (name "Supplied")
				(args))
			(ty-record
				(anno-record-field (name "count")
					(ty (name "U8"))
					(default
						(e-int (raw "10"))))))
		(s-type-anno (name "supplied")
			(ty (name "Supplied")))
		(s-decl
			(p-ident (raw "supplied"))
			(e-nominal-record
				(mapper (e-tag (raw "Supplied")))
				(backing (e-record
						(field (field "count")
							(e-int (raw "5")))))))
		(s-expect
			(e-binop (op "==")
				(e-field-access
					(receiver
						(e-ident (raw "my_record")))
					(segment (mode "required") (field "count")))
				(e-int (raw "10"))))
		(s-expect
			(e-binop (op "==")
				(e-field-access
					(receiver
						(e-ident (raw "supplied")))
					(segment (mode "required") (field "count")))
				(e-int (raw "5"))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "my_record"))
		(e-nominal (nominal "MyRecord")
			(e-record
				(fields
					(field (name "hello")
						(e-string
							(e-literal (string "hi")))))))
		(annotation
			(ty-lookup (name "MyRecord") (local))))
	(d-let
		(p-assign (ident "supplied"))
		(e-nominal (nominal "Supplied")
			(e-record
				(fields
					(field (name "count")
						(e-num (value "5"))))))
		(annotation
			(ty-lookup (name "Supplied") (local))))
	(s-nominal-decl
		(ty-header (name "MyRecord"))
		(ty-record
			(field (field "hello")
				(ty-lookup (name "Str") (builtin)))
			(field (field "count") (defaulted true)
				(ty-lookup (name "U8") (builtin)))))
	(s-nominal-decl
		(ty-header (name "Supplied"))
		(ty-record
			(field (field "count") (defaulted true)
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
			(s-var
				(p-var-assign (ident "#expect_slot_2"))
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
												(e-field-access
													(receiver
														(e-block
															(s-let
																(p-assign (ident "#expect_value_0"))
																(e-lookup-local
																	(p-assign (ident "my_record"))))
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
													(segments
														(segment (name "count") (mode "required")))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_1"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_1")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_1")))))
									(rhs
										(e-num (value "10")))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_2"))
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
					(e-expect-err (snippet "expect my_record.count == 10")
						(e-list
							(elems
								(e-call (constraint-fn-var 420)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_0"))))
								(e-call (constraint-fn-var 423)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_1"))))
								(e-call (constraint-fn-var 427)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_2")))))))))))
	(s-expect
		(e-block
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
								(p-assign (ident "#expect_value_2"))
								(e-method-eq (negated "false")
									(lhs
										(e-block
											(s-let
												(p-assign (ident "#expect_value_1"))
												(e-field-access
													(receiver
														(e-block
															(s-let
																(p-assign (ident "#expect_value_0"))
																(e-lookup-local
																	(p-assign (ident "supplied"))))
															(s-reassign
																(p-var-assign (ident "#expect_slot_3"))
																(e-nominal-external
																	(builtin)
																	(e-tag (name "Ok")
																		(args
																			(e-lookup-local
																				(p-assign (ident "#expect_value_0")))))))
															(e-lookup-local
																(p-assign (ident "#expect_value_0")))))
													(segments
														(segment (name "count") (mode "required")))))
											(s-reassign
												(p-var-assign (ident "#expect_slot_4"))
												(e-nominal-external
													(builtin)
													(e-tag (name "Ok")
														(args
															(e-lookup-local
																(p-assign (ident "#expect_value_1")))))))
											(e-lookup-local
												(p-assign (ident "#expect_value_1")))))
									(rhs
										(e-num (value "5")))))
							(s-reassign
								(p-var-assign (ident "#expect_slot_5"))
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
					(e-expect-err (snippet "expect supplied.count == 5")
						(e-list
							(elems
								(e-call (constraint-fn-var 455)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_3"))))
								(e-call (constraint-fn-var 458)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_4"))))
								(e-call (constraint-fn-var 462)
									(e-lookup-associated-resolved (source "Str.inspect") (builtin) (target-node "11819") (target-def "11819"))
									(e-lookup-local
										(p-var-assign (ident "#expect_slot_5"))))))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "MyRecord"))
		(patt (type "Supplied")))
	(type_decls
		(nominal (type "MyRecord")
			(ty-header (name "MyRecord")))
		(nominal (type "Supplied")
			(ty-header (name "Supplied"))))
	(expressions
		(expr (type "MyRecord"))
		(expr (type "Supplied"))))
~~~
