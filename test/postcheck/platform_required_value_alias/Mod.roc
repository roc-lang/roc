import pf.Program

## `program`'s type keeps the open tag union `[Rows, ..]`, so it is a
## polymorphic constant.
Mod := [Rows].{
	program : Program(_)
	program = Program.make(|| Rows, |_| 1)
}
