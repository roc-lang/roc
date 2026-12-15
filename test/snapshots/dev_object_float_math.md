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
x64mac=20695f7a3145ed1bdf9ee3158a091ed2a853d953d7a17d7a3fc38500aa94d2b4
x64win=13261280df213678c9ff60fd745a1edc929a651ea07da38e775d9066545db390
x64mingw=13261280df213678c9ff60fd745a1edc929a651ea07da38e775d9066545db390
x64freebsd=8bd53936f8a3bac58488164abd32bb7175117f3aaec01a6e481d5a99851df3fe
x64openbsd=a8b894e484e79e99c21fe1f48af89113358eeef06fbfd3472621ee356c6bd540
x64netbsd=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
x64musl=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
x64glibc=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
x64linux=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
x64elf=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
x64v1mac=20695f7a3145ed1bdf9ee3158a091ed2a853d953d7a17d7a3fc38500aa94d2b4
x64v1win=13261280df213678c9ff60fd745a1edc929a651ea07da38e775d9066545db390
x64v1mingw=13261280df213678c9ff60fd745a1edc929a651ea07da38e775d9066545db390
x64v1freebsd=8bd53936f8a3bac58488164abd32bb7175117f3aaec01a6e481d5a99851df3fe
x64v1openbsd=a8b894e484e79e99c21fe1f48af89113358eeef06fbfd3472621ee356c6bd540
x64v1netbsd=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
x64v1musl=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
x64v1glibc=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
x64v1linux=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
x64v1elf=3b0ce660c45b61214dc226267f4fd02cba496b185323f6409ba96714c1c74287
arm64mac=8b8ac7b72109517048113c340be0909dde93560161f46859d8d72a8f1e570bee
arm64win=278384fb4b9d31b43909f7fe524050da222c13b9f200ab17ea0f0676e1bfa2f5
arm64mingw=278384fb4b9d31b43909f7fe524050da222c13b9f200ab17ea0f0676e1bfa2f5
arm64linux=4dfff14c1373ad0837b923121dd39faa8be5d5694bac203134dccff7246a4a78
arm64musl=4dfff14c1373ad0837b923121dd39faa8be5d5694bac203134dccff7246a4a78
arm64glibc=4dfff14c1373ad0837b923121dd39faa8be5d5694bac203134dccff7246a4a78
arm64v1win=278384fb4b9d31b43909f7fe524050da222c13b9f200ab17ea0f0676e1bfa2f5
arm64v1mingw=278384fb4b9d31b43909f7fe524050da222c13b9f200ab17ea0f0676e1bfa2f5
arm64v1linux=4dfff14c1373ad0837b923121dd39faa8be5d5694bac203134dccff7246a4a78
arm64v1musl=4dfff14c1373ad0837b923121dd39faa8be5d5694bac203134dccff7246a4a78
arm64v1glibc=4dfff14c1373ad0837b923121dd39faa8be5d5694bac203134dccff7246a4a78
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
