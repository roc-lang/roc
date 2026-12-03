platform ""
    requires {} { run! : Str => Str }
    exposes []
    packages {}
    provides { "roc_run": run_for_host! }
    targets: {
        inputs_dir: "targets/",
        x64mac: { inputs: ["libhost.a", app] },
        arm64mac: { inputs: ["libhost.a", app] },
        x64glibc: { inputs: ["libhost.a", app] },
        arm64glibc: { inputs: ["libhost.a", app] },
        x64musl: { inputs: ["libhost.a", app] },
        arm64musl: { inputs: ["libhost.a", app] },
    }

run_for_host! : Str => Str
run_for_host! = |input| run!(input)
