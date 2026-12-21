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
x64mac=69a58b4cfd489172f2f11fc185747e66d0fdc80de9e29abeff5fc0152fe61017
x64win=3f0d024bf552721fc7c02137b7c8a152d7a8e0a1268cf2266f139b7fb47be68a
x64mingw=3f0d024bf552721fc7c02137b7c8a152d7a8e0a1268cf2266f139b7fb47be68a
x64freebsd=e2d8e0e8f006dfc6cfe6831cc8001a5fd0ddc639ac152c942a6864ad40fd910c
x64openbsd=59f0220a08e222f43174a6030bae4b94f66eda1500b05ce9ba479e17f39f1b9a
x64netbsd=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
x64musl=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
x64glibc=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
x64linux=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
x64elf=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
x64v1mac=69a58b4cfd489172f2f11fc185747e66d0fdc80de9e29abeff5fc0152fe61017
x64v1win=3f0d024bf552721fc7c02137b7c8a152d7a8e0a1268cf2266f139b7fb47be68a
x64v1mingw=3f0d024bf552721fc7c02137b7c8a152d7a8e0a1268cf2266f139b7fb47be68a
x64v1freebsd=e2d8e0e8f006dfc6cfe6831cc8001a5fd0ddc639ac152c942a6864ad40fd910c
x64v1openbsd=59f0220a08e222f43174a6030bae4b94f66eda1500b05ce9ba479e17f39f1b9a
x64v1netbsd=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
x64v1musl=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
x64v1glibc=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
x64v1linux=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
x64v1elf=e69540133042805105b96d18913a02f6e6a5822b277d6fa2ca44438603602407
arm64mac=788fd5c2ceacba79ca78e1838db7622e4470946ff6b3f1e2834cc7380abbc362
arm64win=c61fce71cb0d53c81c4816bf7634ad69fc76f9b6fcb4405ca309a8ac6c7ee2b4
arm64mingw=c61fce71cb0d53c81c4816bf7634ad69fc76f9b6fcb4405ca309a8ac6c7ee2b4
arm64linux=c220496e39cfeceb9099a31bc75bceb7909ddb82bf78aa5d098b15aab32a7ef1
arm64musl=c220496e39cfeceb9099a31bc75bceb7909ddb82bf78aa5d098b15aab32a7ef1
arm64glibc=c220496e39cfeceb9099a31bc75bceb7909ddb82bf78aa5d098b15aab32a7ef1
arm64v1win=c61fce71cb0d53c81c4816bf7634ad69fc76f9b6fcb4405ca309a8ac6c7ee2b4
arm64v1mingw=c61fce71cb0d53c81c4816bf7634ad69fc76f9b6fcb4405ca309a8ac6c7ee2b4
arm64v1linux=c220496e39cfeceb9099a31bc75bceb7909ddb82bf78aa5d098b15aab32a7ef1
arm64v1musl=c220496e39cfeceb9099a31bc75bceb7909ddb82bf78aa5d098b15aab32a7ef1
arm64v1glibc=c220496e39cfeceb9099a31bc75bceb7909ddb82bf78aa5d098b15aab32a7ef1
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
