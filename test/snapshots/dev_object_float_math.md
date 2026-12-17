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
x64mac=9abb31ae60cd096c13d7ab53c7b263a4aeb2b38bbbbebe963b6c6426579a23e6
x64win=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64mingw=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64freebsd=5da4153acd09a0d935288eaa8e753eec5234a87a1c4bd49c3184e34e4880c24d
x64openbsd=d44fbbe71a03ff667befd592d6d2b5d97f016bfac22ee49d0c1f88a4af5cdef6
x64netbsd=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
x64musl=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
x64glibc=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
x64linux=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
x64elf=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
x64v1mac=9abb31ae60cd096c13d7ab53c7b263a4aeb2b38bbbbebe963b6c6426579a23e6
x64v1win=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64v1mingw=946598bd78bc6a24fe38799a42e33ac05830b36f6a2f214621ef5581f758a806
x64v1freebsd=5da4153acd09a0d935288eaa8e753eec5234a87a1c4bd49c3184e34e4880c24d
x64v1openbsd=d44fbbe71a03ff667befd592d6d2b5d97f016bfac22ee49d0c1f88a4af5cdef6
x64v1netbsd=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
x64v1musl=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
x64v1glibc=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
x64v1linux=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
x64v1elf=d97e990a368394f98a86b7e463bbcf02e8a2faaf1c7d5973855a54140a20e6f3
arm64mac=8897f982cff970bc13422cd9f0c7fd25507953531d4646e729ba165bca13b89d
arm64win=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64mingw=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64linux=4370a5a4aa15df2658eb7828cee2ef229ae998b91e3b17a9531a1ad8ebfc44e3
arm64musl=4370a5a4aa15df2658eb7828cee2ef229ae998b91e3b17a9531a1ad8ebfc44e3
arm64glibc=4370a5a4aa15df2658eb7828cee2ef229ae998b91e3b17a9531a1ad8ebfc44e3
arm64v1win=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64v1mingw=c82cbfbe63c985749e94b5f6a62674ccef517e432a6db661342797cdcdffd19b
arm64v1linux=4370a5a4aa15df2658eb7828cee2ef229ae998b91e3b17a9531a1ad8ebfc44e3
arm64v1musl=4370a5a4aa15df2658eb7828cee2ef229ae998b91e3b17a9531a1ad8ebfc44e3
arm64v1glibc=4370a5a4aa15df2658eb7828cee2ef229ae998b91e3b17a9531a1ad8ebfc44e3
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
