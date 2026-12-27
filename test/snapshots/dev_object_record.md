# META
~~~ini
description=Multiple provides entries with two entrypoints
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [name, score] { pf: platform "./platform.roc" }

name = "Alice"

score : I64
score = 42
~~~
## platform.roc
~~~roc
platform ""
    requires {} { name : Str, score : I64 }
    exposes []
    packages {}
    provides { "roc_name": name_for_host, "roc_score": score_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

name_for_host : Str
name_for_host = name

score_for_host : I64
score_for_host = score
~~~
# MONO
~~~roc
# platform
name_for_host = <required>
score_for_host = <required>

# app
name = "Alice"
score = 42

~~~
# DEV OUTPUT
~~~ini
x64mac=8df9c46b13409d76b1cc0b86facb7b7406c5e0b42f7f3bb252d285c8fc47029e
x64win=f59b2da8ce3cafdc76d46621e312adce0f7e62584f30a22e6df102585204a6f6
x64mingw=f59b2da8ce3cafdc76d46621e312adce0f7e62584f30a22e6df102585204a6f6
x64freebsd=091268d95e2a978761f2735c0b8cf09405533e10e51aae40364fad1cc3e5c737
x64openbsd=c658aa39a9f6ed68630777e213bb9d6b6b9cf3c28c7aca0042da6b82572c025c
x64netbsd=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
x64musl=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
x64glibc=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
x64linux=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
x64elf=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
x64v1mac=8df9c46b13409d76b1cc0b86facb7b7406c5e0b42f7f3bb252d285c8fc47029e
x64v1win=f59b2da8ce3cafdc76d46621e312adce0f7e62584f30a22e6df102585204a6f6
x64v1mingw=f59b2da8ce3cafdc76d46621e312adce0f7e62584f30a22e6df102585204a6f6
x64v1freebsd=091268d95e2a978761f2735c0b8cf09405533e10e51aae40364fad1cc3e5c737
x64v1openbsd=c658aa39a9f6ed68630777e213bb9d6b6b9cf3c28c7aca0042da6b82572c025c
x64v1netbsd=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
x64v1musl=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
x64v1glibc=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
x64v1linux=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
x64v1elf=6e8114a9b43d574d84dfa0680752a97d59571a86dfe251353a75f8fa1eef3274
arm64mac=b5d0e6b4b8457f12c4707ce5caf1701f921a64db8a7b7227e99bc38692bdbb73
arm64win=ce21521302fcdb0c2d5439484783d785346fb0ac87848da38130955c36c2d67d
arm64mingw=ce21521302fcdb0c2d5439484783d785346fb0ac87848da38130955c36c2d67d
arm64linux=dbfa267fe3fc1d112517020a696c56bc88d65c567b950a16f3a1af5565ec4ed1
arm64musl=dbfa267fe3fc1d112517020a696c56bc88d65c567b950a16f3a1af5565ec4ed1
arm64glibc=dbfa267fe3fc1d112517020a696c56bc88d65c567b950a16f3a1af5565ec4ed1
arm64v1win=ce21521302fcdb0c2d5439484783d785346fb0ac87848da38130955c36c2d67d
arm64v1mingw=ce21521302fcdb0c2d5439484783d785346fb0ac87848da38130955c36c2d67d
arm64v1linux=dbfa267fe3fc1d112517020a696c56bc88d65c567b950a16f3a1af5565ec4ed1
arm64v1musl=dbfa267fe3fc1d112517020a696c56bc88d65c567b950a16f3a1af5565ec4ed1
arm64v1glibc=dbfa267fe3fc1d112517020a696c56bc88d65c567b950a16f3a1af5565ec4ed1
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
