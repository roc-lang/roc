# META
~~~ini
description=F32/F64 arithmetic, comparisons, and F64 to I64 conversion in host-called functions
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

main : F64, F32, I64 -> I64
main = |x, y, n| {
    scaled = x * 2.5 - I64.to_f64(n) / 3.0
    narrowed = F32.to_f64(y * 1.5 + 0.25)
    total = if scaled > narrowed { scaled - narrowed } else { narrowed + scaled }
    F64.to_i64_wrap(total)
}
~~~
## platform.roc
~~~roc
platform ""
    requires {} { main : F64, F32, I64 -> I64 }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : F64, F32, I64 -> I64
main_for_host = main
~~~
# MONO
~~~roc
# platform
main_for_host = <required>

# app
main = |x, y, n| {
	scaled = x * 2.5 - to_f64(n) / 3
	narrowed = to_f64(y * 1.5 + 0.25)
	total = if (scaled > narrowed) {
		scaled - narrowed
	} else {
		narrowed + scaled
	}
	to_i64_wrap(total)
}

~~~
# DEV OUTPUT
~~~ini
x64mac=e2f1d99d80f5bf0f1d3313d42fe68138c382d414af6d20b38bd95e3625d9a532
x64win=79c02455b3fc4b3e76779b2a563b98e26f9cefb39966d76f92402a7f98344fc8
x64mingw=79c02455b3fc4b3e76779b2a563b98e26f9cefb39966d76f92402a7f98344fc8
x64freebsd=36bf190ddb6be26acfec66b2274eb8330bb1464aa84895a07c9d9f7424c39897
x64openbsd=0276e18a1b31404aa8a71c75ea5a7f9c81d69e87cd3749b8efc85802172c9798
x64netbsd=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
x64musl=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
x64glibc=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
x64linux=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
x64elf=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
x64v1mac=e2f1d99d80f5bf0f1d3313d42fe68138c382d414af6d20b38bd95e3625d9a532
x64v1win=79c02455b3fc4b3e76779b2a563b98e26f9cefb39966d76f92402a7f98344fc8
x64v1mingw=79c02455b3fc4b3e76779b2a563b98e26f9cefb39966d76f92402a7f98344fc8
x64v1freebsd=36bf190ddb6be26acfec66b2274eb8330bb1464aa84895a07c9d9f7424c39897
x64v1openbsd=0276e18a1b31404aa8a71c75ea5a7f9c81d69e87cd3749b8efc85802172c9798
x64v1netbsd=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
x64v1musl=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
x64v1glibc=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
x64v1linux=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
x64v1elf=de19cb66cfbb18d2dae45d20b2cfaa009a7fd2de3c8dd55bdb8957ee85010cd8
arm64mac=0c92819c10ec32a27eb9751d5fbef85b5593b16f3b6e2e90eb3ac96c60d55c7e
arm64win=2e2428b5f5f37cd63f74412aa16bbb317f7e50421b4301f1464a004e71040a9f
arm64mingw=2e2428b5f5f37cd63f74412aa16bbb317f7e50421b4301f1464a004e71040a9f
arm64linux=836b71c2b59d37bedd3e2e595671ff073e971259a7d29988135937cd68ba0863
arm64musl=836b71c2b59d37bedd3e2e595671ff073e971259a7d29988135937cd68ba0863
arm64glibc=836b71c2b59d37bedd3e2e595671ff073e971259a7d29988135937cd68ba0863
arm64v1win=2e2428b5f5f37cd63f74412aa16bbb317f7e50421b4301f1464a004e71040a9f
arm64v1mingw=2e2428b5f5f37cd63f74412aa16bbb317f7e50421b4301f1464a004e71040a9f
arm64v1linux=836b71c2b59d37bedd3e2e595671ff073e971259a7d29988135937cd68ba0863
arm64v1musl=836b71c2b59d37bedd3e2e595671ff073e971259a7d29988135937cd68ba0863
arm64v1glibc=836b71c2b59d37bedd3e2e595671ff073e971259a7d29988135937cd68ba0863
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
