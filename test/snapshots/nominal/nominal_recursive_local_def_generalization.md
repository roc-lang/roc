# META
~~~ini
description=Parametric recursive nominal type with local recursive function defs generalizes correctly (issue #9491)
type=file:RBTree.roc
~~~
# SOURCE
~~~roc
RBTree(k) := [
	Empty,
	Node(RBTree(k)),
].{
	delete = |tree| {
		delRBTree : RBTree(k) -> RBTree(k)
		delRBTree = |inner| {
			match inner {
				RBTree.Node(Empty) => Empty
				RBTree.Node(RBTree.Node(x)) => RBTree.Node(x) |> delRBTree()
				Empty => Empty
			}
		}
		delCurr : RBTree(k) -> RBTree(k)
		delCurr = |t| {
			match t {
				RBTree.Node(inner) => inner |> delRBTree()
				_ => t
			}
		}
		tree |> delCurr()
	}
}
~~~
# EXPECTED
INVALID VAR UPDATE TARGET - nominal_recursive_local_def_generalization.md:10:36:10:50
UNUSED VARIABLE - nominal_recursive_local_def_generalization.md:10:29:10:30
VAR UPDATE OF IMMUTABLE BINDING - nominal_recursive_local_def_generalization.md:17:27:17:32
VAR UPDATE OF IMMUTABLE BINDING - nominal_recursive_local_def_generalization.md:21:3:21:7
UNUSED VARIABLE - nominal_recursive_local_def_generalization.md:7:3:7:12
UNUSED VARIABLE - nominal_recursive_local_def_generalization.md:15:3:15:10
# PROBLEMS
~~~clojure
(reports
	(report
		(severity runtime_error)
		(title "Invalid Var Update Target")
		(region (start 10 36) (end 10 50))
		(headline
			(reflow "The left side of ")
			(annotated code "->")
			(reflow " must be a ")
			(annotated keyword "var")
			(reflow " binding."))
		(document
			(source-region (file "nominal_recursive_local_def_generalization.md") (start 10 36) (end 10 50) (annotation error) (line-text "\t\t\t\tRBTree.Node(RBTree.Node(x)) => RBTree.Node(x) |> delRBTree()"))
			(line-break)
			(reflow "A var update call, like ")
			(annotated code "$items->append(item)")
			(reflow ", calls a method on a ")
			(annotated keyword "var")
			(reflow " binding and stores the result back into that binding. To pass a value to a function, use ")
			(annotated code "|>")
			(reflow ".")))
	(report
		(severity warning)
		(title "Unused Variable")
		(region (start 10 29) (end 10 30))
		(headline
			(reflow "Variable ")
			(annotated symbol-unqualified "x")
			(reflow " is defined here and then never used."))
		(document
			(reflow "If this variable is intentionally unused, rename it to ")
			(annotated symbol-unqualified "_x")
			(reflow ".")
			(line-break)
			(source-region (file "nominal_recursive_local_def_generalization.md") (start 10 29) (end 10 30) (annotation error) (line-text "\t\t\t\tRBTree.Node(RBTree.Node(x)) => RBTree.Node(x) |> delRBTree()"))))
	(report
		(severity runtime_error)
		(title "Var Update Of Immutable Binding")
		(region (start 17 27) (end 17 32))
		(headline
			(annotated symbol-unqualified "inner")
			(reflow " is not a ")
			(annotated keyword "var")
			(reflow ", so ")
			(annotated code "->")
			(reflow " cannot update it."))
		(document
			(source-region (file "nominal_recursive_local_def_generalization.md") (start 17 27) (end 17 32) (annotation error) (line-text "\t\t\t\tRBTree.Node(inner) => inner |> delRBTree()"))
			(line-break)
			(reflow "A var update call stores the method's result back into the binding on the left of ")
			(annotated code "->")
			(reflow ", so that binding must be declared with ")
			(annotated keyword "var")
			(reflow ". To call a method without storing its result, use ")
			(annotated code ".")
			(reflow " instead of ")
			(annotated code "->")
			(reflow ". To pass a value to a function, use ")
			(annotated code "|>")
			(reflow ".")))
	(report
		(severity runtime_error)
		(title "Var Update Of Immutable Binding")
		(region (start 21 3) (end 21 7))
		(headline
			(annotated symbol-unqualified "tree")
			(reflow " is not a ")
			(annotated keyword "var")
			(reflow ", so ")
			(annotated code "->")
			(reflow " cannot update it."))
		(document
			(source-region (file "nominal_recursive_local_def_generalization.md") (start 21 3) (end 21 7) (annotation error) (line-text "\t\ttree |> delCurr()"))
			(line-break)
			(reflow "A var update call stores the method's result back into the binding on the left of ")
			(annotated code "->")
			(reflow ", so that binding must be declared with ")
			(annotated keyword "var")
			(reflow ". To call a method without storing its result, use ")
			(annotated code ".")
			(reflow " instead of ")
			(annotated code "->")
			(reflow ". To pass a value to a function, use ")
			(annotated code "|>")
			(reflow ".")))
	(report
		(severity warning)
		(title "Unused Variable")
		(region (start 7 3) (end 7 12))
		(headline
			(reflow "Variable ")
			(annotated symbol-unqualified "delRBTree")
			(reflow " is defined here and then never used."))
		(document
			(reflow "If this variable is intentionally unused, rename it to ")
			(annotated symbol-unqualified "_delRBTree")
			(reflow ".")
			(line-break)
			(source-region (file "nominal_recursive_local_def_generalization.md") (start 7 3) (end 7 12) (annotation error) (line-text "\t\tdelRBTree = |inner| {"))))
	(report
		(severity warning)
		(title "Unused Variable")
		(region (start 15 3) (end 15 10))
		(headline
			(reflow "Variable ")
			(annotated symbol-unqualified "delCurr")
			(reflow " is defined here and then never used."))
		(document
			(reflow "If this variable is intentionally unused, rename it to ")
			(annotated symbol-unqualified "_delCurr")
			(reflow ".")
			(line-break)
			(source-region (file "nominal_recursive_local_def_generalization.md") (start 15 3) (end 15 10) (annotation error) (line-text "\t\tdelCurr = |t| {")))))
~~~
# TOKENS
~~~zig
UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpColonEqual,OpenSquare,
UpperIdent,Comma,
UpperIdent,NoSpaceOpenRound,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,CloseRound,Comma,
CloseSquare,Dot,OpenCurly,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpArrow,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwMatch,LowerIdent,OpenCurly,
UpperIdent,NoSpaceDotUpperIdent,NoSpaceOpenRound,UpperIdent,CloseRound,OpFatArrow,UpperIdent,
UpperIdent,NoSpaceDotUpperIdent,NoSpaceOpenRound,UpperIdent,NoSpaceDotUpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,CloseRound,OpFatArrow,UpperIdent,NoSpaceDotUpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,
UpperIdent,OpFatArrow,UpperIdent,
CloseCurly,
CloseCurly,
LowerIdent,OpColon,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpArrow,UpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,
LowerIdent,OpAssign,OpBar,LowerIdent,OpBar,OpenCurly,
KwMatch,LowerIdent,OpenCurly,
UpperIdent,NoSpaceDotUpperIdent,NoSpaceOpenRound,LowerIdent,CloseRound,OpFatArrow,LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,
Underscore,OpFatArrow,LowerIdent,
CloseCurly,
CloseCurly,
LowerIdent,OpArrow,LowerIdent,NoSpaceOpenRound,CloseRound,
CloseCurly,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(type-mod)
	(statements
		(s-type-decl
			(header (name "RBTree")
				(args
					(ty-var (raw "k"))))
			(ty-tag-union
				(tags
					(ty (name "Empty"))
					(ty-apply
						(ty (name "Node"))
						(ty-apply
							(ty (name "RBTree"))
							(ty-var (raw "k"))))))
			(associated
				(s-decl
					(p-ident (raw "delete"))
					(e-lambda
						(args
							(p-ident (raw "tree")))
						(e-block
							(statements
								(s-type-anno (name "delRBTree")
									(ty-fn
										(ty-apply
											(ty (name "RBTree"))
											(ty-var (raw "k")))
										(ty-apply
											(ty (name "RBTree"))
											(ty-var (raw "k")))))
								(s-decl
									(p-ident (raw "delRBTree"))
									(e-lambda
										(args
											(p-ident (raw "inner")))
										(e-block
											(statements
												(e-match
													(e-ident (raw "inner"))
													(branches
														(branch
															(p-tag (raw ".Node")
																(p-tag (raw "Empty")))
															(e-tag (raw "Empty")))
														(branch
															(p-tag (raw ".Node")
																(p-tag (raw ".Node")
																	(p-ident (raw "x"))))
															(e-var-update-call (method "delRBTree")
																(target
																	(e-apply
																		(e-tag (raw "RBTree.Node"))
																		(e-ident (raw "x"))))
																(args)))
														(branch
															(p-tag (raw "Empty"))
															(e-tag (raw "Empty")))))))))
								(s-type-anno (name "delCurr")
									(ty-fn
										(ty-apply
											(ty (name "RBTree"))
											(ty-var (raw "k")))
										(ty-apply
											(ty (name "RBTree"))
											(ty-var (raw "k")))))
								(s-decl
									(p-ident (raw "delCurr"))
									(e-lambda
										(args
											(p-ident (raw "t")))
										(e-block
											(statements
												(e-match
													(e-ident (raw "t"))
													(branches
														(branch
															(p-tag (raw ".Node")
																(p-ident (raw "inner")))
															(e-var-update-call (method "delRBTree")
																(target
																	(e-ident (raw "inner")))
																(args)))
														(branch
															(p-underscore)
															(e-ident (raw "t")))))))))
								(e-var-update-call (method "delCurr")
									(target
										(e-ident (raw "tree")))
									(args))))))))))
~~~
# FORMATTED
~~~roc
NO CHANGE
~~~
# CANONICALIZE
~~~clojure
(can-ir
	(d-let
		(p-assign (ident "RBTree.delete"))
		(e-lambda
			(args
				(p-assign (ident "tree")))
			(e-block
				(s-let
					(p-assign (ident "delRBTree"))
					(e-lambda
						(args
							(p-assign (ident "inner")))
						(e-block
							(e-match
								(match
									(cond
										(e-lookup-local
											(p-assign (ident "inner"))))
									(branches
										(branch
											(patterns
												(pattern (degenerate false)
													(p-nominal
														(p-applied-tag))))
											(value
												(e-tag (name "Empty"))))
										(branch
											(patterns
												(pattern (degenerate false)
													(p-nominal
														(p-applied-tag))))
											(value
												(e-runtime-error (tag "var_update_call_target_not_binding"))))
										(branch
											(patterns
												(pattern (degenerate false)
													(p-applied-tag)))
											(value
												(e-tag (name "Empty"))))))))))
				(s-let
					(p-assign (ident "delCurr"))
					(e-lambda
						(args
							(p-assign (ident "t")))
						(e-block
							(e-match
								(match
									(cond
										(e-lookup-local
											(p-assign (ident "t"))))
									(branches
										(branch
											(patterns
												(pattern (degenerate false)
													(p-nominal
														(p-applied-tag))))
											(value
												(e-runtime-error (tag "var_update_call_target_immutable"))))
										(branch
											(patterns
												(pattern (degenerate false)
													(p-underscore)))
											(value
												(e-lookup-local
													(p-assign (ident "t")))))))))))
				(s-runtime-error (tag "var_update_call_target_immutable"))
				(e-empty_record))))
	(s-nominal-decl
		(ty-header (name "RBTree")
			(ty-args
				(ty-rigid-var (name "k"))))
		(ty-tag-union
			(ty-tag-name (name "Empty"))
			(ty-tag-name (name "Node")
				(ty-apply (name "RBTree") (local)
					(ty-rigid-var-lookup (ty-rigid-var (name "k"))))))))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs
		(patt (type "_arg -> {}")))
	(type_decls
		(nominal (type "RBTree(k)")
			(ty-header (name "RBTree")
				(ty-args
					(ty-rigid-var (name "k"))))))
	(expressions
		(expr (type "_arg -> {}"))))
~~~
