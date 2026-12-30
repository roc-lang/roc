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
x64mac=3633dee1156102736b9cbfd4d7829d5cef803c1c92fa394bf2fae7f86a7d2a4b
x64win=10e2d361bead53ecfe8d0f48f492a8815b707e1f18a971df4bb36ea146d4076d
x64mingw=10e2d361bead53ecfe8d0f48f492a8815b707e1f18a971df4bb36ea146d4076d
x64freebsd=d908e8d0ccd616a440c0037bcdee327fc19e3fcd4d34c8c527f0d2ff97ecf0a1
x64openbsd=32b1fa5b0d8dd55e4b77c6498add8869a478c93c72af5899365456693f360a5b
x64netbsd=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
x64musl=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
x64glibc=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
x64linux=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
x64elf=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
x64v1mac=3633dee1156102736b9cbfd4d7829d5cef803c1c92fa394bf2fae7f86a7d2a4b
x64v1win=10e2d361bead53ecfe8d0f48f492a8815b707e1f18a971df4bb36ea146d4076d
x64v1mingw=10e2d361bead53ecfe8d0f48f492a8815b707e1f18a971df4bb36ea146d4076d
x64v1freebsd=d908e8d0ccd616a440c0037bcdee327fc19e3fcd4d34c8c527f0d2ff97ecf0a1
x64v1openbsd=32b1fa5b0d8dd55e4b77c6498add8869a478c93c72af5899365456693f360a5b
x64v1netbsd=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
x64v1musl=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
x64v1glibc=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
x64v1linux=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
x64v1elf=62119743782b63cdca9a038e2fedc75c3f4dddd74ca3429f446d02d3e20a8834
arm64mac=90f9e0fade8a888db07b170c4fbeebdf2c137fd3d9b86fa83e1f6cca98d9d33d
arm64win=e7394d6c824fbcba43a4bca71b9c28410296edf397fd82791abeea1f1c0e82de
arm64mingw=e7394d6c824fbcba43a4bca71b9c28410296edf397fd82791abeea1f1c0e82de
arm64linux=2e9cc382fc064211b889152316ab1589f73a062603772dbc42a7ca43a72fdc3b
arm64musl=2e9cc382fc064211b889152316ab1589f73a062603772dbc42a7ca43a72fdc3b
arm64glibc=2e9cc382fc064211b889152316ab1589f73a062603772dbc42a7ca43a72fdc3b
arm64v1win=e7394d6c824fbcba43a4bca71b9c28410296edf397fd82791abeea1f1c0e82de
arm64v1mingw=e7394d6c824fbcba43a4bca71b9c28410296edf397fd82791abeea1f1c0e82de
arm64v1linux=2e9cc382fc064211b889152316ab1589f73a062603772dbc42a7ca43a72fdc3b
arm64v1musl=2e9cc382fc064211b889152316ab1589f73a062603772dbc42a7ca43a72fdc3b
arm64v1glibc=2e9cc382fc064211b889152316ab1589f73a062603772dbc42a7ca43a72fdc3b
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
