platform ""
    requires { handlers : List((U64, Io => U64)) }
    exposes [Host]
    packages {}
    provides { "roc_fire": fire_for_host! }
    hosted {
        "roc_effect": Host.effect!,
    }
    targets: {
        inputs_dir: "targets/",
        wasm32: { inputs: ["host.wasm", app], exports: ["fire"] },
    }

import Host

Io : { effect! : U64 => U64 }

# Runs handler i, giving it a record whose one field is an effect that captures i.
fire_for_host! : U64, U64 => U64
fire_for_host! = |i, n|
    match handlers.get(i) {
        Ok(h) => h(n, { effect!: |x| Host.effect!(x + i) })
        Err(_) => n
    }
