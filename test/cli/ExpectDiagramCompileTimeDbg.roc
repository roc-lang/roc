import ExpectDiagramCompileTimeDbgLimit

# The constants run at compile time and print once, though the failed expect's
# module is compiled a second time to draw its diagram.
limit = {
	dbg "computing"
	10.U64
}

expect limit + ExpectDiagramCompileTimeDbgLimit.offset == 11
