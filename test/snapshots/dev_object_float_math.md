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
x64mac=a311faffa6331f87760b951d913731ab1648b543d63a915a8a0f4133ddd9d091
x64win=1cb33183496b93762ec177f2b08e5464484149c071bc2723facbbb1f8396ea2b
x64mingw=1cb33183496b93762ec177f2b08e5464484149c071bc2723facbbb1f8396ea2b
x64freebsd=3c8f0052843f04ea1ed461b398807647f570e3c74921c230e82914ba36bba96a
x64openbsd=05d48bbb1e9ac7bfaf85c642ed77302669d59cb7412c93e4f38e7423264f31c5
x64netbsd=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
x64musl=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
x64glibc=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
x64linux=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
x64elf=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
x64v1mac=a311faffa6331f87760b951d913731ab1648b543d63a915a8a0f4133ddd9d091
x64v1win=1cb33183496b93762ec177f2b08e5464484149c071bc2723facbbb1f8396ea2b
x64v1mingw=1cb33183496b93762ec177f2b08e5464484149c071bc2723facbbb1f8396ea2b
x64v1freebsd=3c8f0052843f04ea1ed461b398807647f570e3c74921c230e82914ba36bba96a
x64v1openbsd=05d48bbb1e9ac7bfaf85c642ed77302669d59cb7412c93e4f38e7423264f31c5
x64v1netbsd=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
x64v1musl=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
x64v1glibc=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
x64v1linux=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
x64v1elf=cfb00e71e7ad65e3c37e429a4edb55ca488efaaa667091e7db9ab91df813534f
arm64mac=13ac7a5b83ec473aac0794489311d2008b871f5a33d8b56fb1892894546b1979
arm64win=7106f038d116b6bcbfb23e9cce346c5a883ad88ff40bd6843c10bb584ad568bd
arm64mingw=7106f038d116b6bcbfb23e9cce346c5a883ad88ff40bd6843c10bb584ad568bd
arm64linux=2f9a20db17d552a9fa4d34a493309a4aff9eb123886a38457c6933ff1efd1331
arm64musl=2f9a20db17d552a9fa4d34a493309a4aff9eb123886a38457c6933ff1efd1331
arm64glibc=2f9a20db17d552a9fa4d34a493309a4aff9eb123886a38457c6933ff1efd1331
arm64v1win=7106f038d116b6bcbfb23e9cce346c5a883ad88ff40bd6843c10bb584ad568bd
arm64v1mingw=7106f038d116b6bcbfb23e9cce346c5a883ad88ff40bd6843c10bb584ad568bd
arm64v1linux=2f9a20db17d552a9fa4d34a493309a4aff9eb123886a38457c6933ff1efd1331
arm64v1musl=2f9a20db17d552a9fa4d34a493309a4aff9eb123886a38457c6933ff1efd1331
arm64v1glibc=2f9a20db17d552a9fa4d34a493309a4aff9eb123886a38457c6933ff1efd1331
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
