platform "glue-one-tag-heap-payload"
	requires {
		answer : U64 -> Answer,
		boxed : U64 -> Boxed
	}
	exposes []
	packages {}
	provides {
		"roc_answer": answer_for_host,
		"roc_boxed": boxed_for_host,
	}
	targets: {}

Frame := { window : U64 }

Answer := [Frames(List(Frame))]

Boxed := [Framed(Box(Frame))]

answer_for_host : U64 -> Answer
answer_for_host = |n| answer(n)

boxed_for_host : U64 -> Boxed
boxed_for_host = |n| boxed(n)
