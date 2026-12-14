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
x64mac=daed3c5bbe925e84ad213824bc656ea5a2d60213b04c43388586969b79420078
x64win=cecc687f1b5f415170c7dbfea3ad39176b29ed0b690112de420bb9a938cc65bd
x64mingw=cecc687f1b5f415170c7dbfea3ad39176b29ed0b690112de420bb9a938cc65bd
x64freebsd=fb3a49af1ccf494623e3b2956926ec0d245d2c93f44afa6e75b3f76b8587b954
x64openbsd=a6dfb8a89d8729512d9aa2340f8c5eceacd5b641ef68695e74bd23b3e8a92f51
x64netbsd=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
x64musl=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
x64glibc=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
x64linux=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
x64elf=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
x64v1mac=daed3c5bbe925e84ad213824bc656ea5a2d60213b04c43388586969b79420078
x64v1win=cecc687f1b5f415170c7dbfea3ad39176b29ed0b690112de420bb9a938cc65bd
x64v1mingw=cecc687f1b5f415170c7dbfea3ad39176b29ed0b690112de420bb9a938cc65bd
x64v1freebsd=fb3a49af1ccf494623e3b2956926ec0d245d2c93f44afa6e75b3f76b8587b954
x64v1openbsd=a6dfb8a89d8729512d9aa2340f8c5eceacd5b641ef68695e74bd23b3e8a92f51
x64v1netbsd=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
x64v1musl=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
x64v1glibc=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
x64v1linux=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
x64v1elf=933654357fc2a879080ebd05a16a54efe2edd196ff29f11b1a827b46aa9bb4ed
arm64mac=baa954fe27dbf193f0975ad94d4d1a9119b6985cbd488b41f6069f6301351280
arm64win=e5e72c1bbdc54bbbe0b7c323a01589e449c579eeb8da5bab249102e8381e1b2d
arm64mingw=e5e72c1bbdc54bbbe0b7c323a01589e449c579eeb8da5bab249102e8381e1b2d
arm64linux=4a49675439243038b7cf7da285dd4c297bade0adf329075faf0eff24cd8a85e4
arm64musl=4a49675439243038b7cf7da285dd4c297bade0adf329075faf0eff24cd8a85e4
arm64glibc=4a49675439243038b7cf7da285dd4c297bade0adf329075faf0eff24cd8a85e4
arm64v1win=e5e72c1bbdc54bbbe0b7c323a01589e449c579eeb8da5bab249102e8381e1b2d
arm64v1mingw=e5e72c1bbdc54bbbe0b7c323a01589e449c579eeb8da5bab249102e8381e1b2d
arm64v1linux=4a49675439243038b7cf7da285dd4c297bade0adf329075faf0eff24cd8a85e4
arm64v1musl=4a49675439243038b7cf7da285dd4c297bade0adf329075faf0eff24cd8a85e4
arm64v1glibc=4a49675439243038b7cf7da285dd4c297bade0adf329075faf0eff24cd8a85e4
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
