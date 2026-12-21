app [main!] { pf: platform "../fx/platform/main.roc" }

import pf.Stdout

# Var update calls on effectful methods, in both forms.
Log := { lines : List(Str) }.{
    new : {} -> Log
    new = |{}| { lines: [] }

    # Prints the line and returns the log with the line added.
    record! : Log, Str => Log
    record! = |{ lines }, line| {
        Stdout.line!("recording ${line}")
        { lines: lines.append(line) }
    }

    # Returns how many lines the log held, and the emptied log.
    drain! : Log => (U64, Log)
    drain! = |{ lines }| {
        Stdout.line!("draining")
        (lines.len(), { lines: [] })
    }

    len : Log -> U64
    len = |{ lines }| lines.len()
}

main! = || {
    var $log = Log.new({})
    $log->record!("first")
    $log->record!("second")
    drained = $log->drain!()
    Stdout.line!("drained ${drained.to_str()}, ${Log.len($log).to_str()} left")
    $log->record!("third")
    Stdout.line!("${Log.len($log).to_str()} left after recording again")
}
