app [main!] { pf: platform "./platform/main.roc" }

import pf.Host
import pf.Stdout

## Calls a few Roc functions deep before the host walks the stack, so the
## walk crosses several Roc frames, each needing its own unwind entry. The
## recursive call is not in tail position, so each level keeps its frame.
depth! : U64 => Str
depth! = |n| if n == 0 { Host.unwind_check!() } else { Str.concat(depth!(n - 1), "") }

main! = || {
    Stdout.line!(depth!(3))
}
