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
x64mac=1411457b918cc62e76686126e8861a5f29cc324b60a9e532a84805cef9286b20
x64win=3ded60d142d8ba7bee16b25005a213d8b351f5c5125ae661e9af2f9fcbdd0921
x64mingw=3ded60d142d8ba7bee16b25005a213d8b351f5c5125ae661e9af2f9fcbdd0921
x64freebsd=581b9453c9f78dab62219544268a4d5adbd10852a1156bd2544074254f7ed299
x64openbsd=af83d5f7aae336bf56aea0b26a09e1d0c3b16f6322c2f3fd1d65cddc151a34d3
x64netbsd=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
x64musl=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
x64glibc=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
x64linux=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
x64elf=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
x64v1mac=1411457b918cc62e76686126e8861a5f29cc324b60a9e532a84805cef9286b20
x64v1win=3ded60d142d8ba7bee16b25005a213d8b351f5c5125ae661e9af2f9fcbdd0921
x64v1mingw=3ded60d142d8ba7bee16b25005a213d8b351f5c5125ae661e9af2f9fcbdd0921
x64v1freebsd=581b9453c9f78dab62219544268a4d5adbd10852a1156bd2544074254f7ed299
x64v1openbsd=af83d5f7aae336bf56aea0b26a09e1d0c3b16f6322c2f3fd1d65cddc151a34d3
x64v1netbsd=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
x64v1musl=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
x64v1glibc=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
x64v1linux=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
x64v1elf=a75970845516bbd561a1e9ed347e28966d05edda2d061160a803c623f796760c
arm64mac=b1867aff6f36a1fab58d6c63a02a1d68fce45ca642aa096f79ce5f53ad0c1793
arm64win=73a82101e70e6f0b3d53673818ad05c40b9f7b4fe9f8b0a0538fd491426654c9
arm64mingw=73a82101e70e6f0b3d53673818ad05c40b9f7b4fe9f8b0a0538fd491426654c9
arm64linux=c3bfb6c48fa23a6fe7353ae304bc0440dbc8cab9a90ed79801ef21736e554211
arm64musl=c3bfb6c48fa23a6fe7353ae304bc0440dbc8cab9a90ed79801ef21736e554211
arm64glibc=c3bfb6c48fa23a6fe7353ae304bc0440dbc8cab9a90ed79801ef21736e554211
arm64v1win=73a82101e70e6f0b3d53673818ad05c40b9f7b4fe9f8b0a0538fd491426654c9
arm64v1mingw=73a82101e70e6f0b3d53673818ad05c40b9f7b4fe9f8b0a0538fd491426654c9
arm64v1linux=c3bfb6c48fa23a6fe7353ae304bc0440dbc8cab9a90ed79801ef21736e554211
arm64v1musl=c3bfb6c48fa23a6fe7353ae304bc0440dbc8cab9a90ed79801ef21736e554211
arm64v1glibc=c3bfb6c48fa23a6fe7353ae304bc0440dbc8cab9a90ed79801ef21736e554211
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
