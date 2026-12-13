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
x64mac=a9bc6dbbf1a9a824aa6c38c2b0d361aefb9b18b46cf3a7d242ce4a8edf354a46
x64win=3be61cab478e661540b8efc1d8594c1a78dc0da8a5cb78fd58217d1cd8666f94
x64mingw=3be61cab478e661540b8efc1d8594c1a78dc0da8a5cb78fd58217d1cd8666f94
x64freebsd=0dd6fbe024cbb69b4211867285bac747242a06cecfcca80dafccb41d642e18d8
x64openbsd=51261a9d78e5f185859ce364578a07cc5abb6053578f5d3149b8d2eb3dfcb963
x64netbsd=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
x64musl=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
x64glibc=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
x64linux=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
x64elf=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
x64v1mac=a9bc6dbbf1a9a824aa6c38c2b0d361aefb9b18b46cf3a7d242ce4a8edf354a46
x64v1win=3be61cab478e661540b8efc1d8594c1a78dc0da8a5cb78fd58217d1cd8666f94
x64v1mingw=3be61cab478e661540b8efc1d8594c1a78dc0da8a5cb78fd58217d1cd8666f94
x64v1freebsd=0dd6fbe024cbb69b4211867285bac747242a06cecfcca80dafccb41d642e18d8
x64v1openbsd=51261a9d78e5f185859ce364578a07cc5abb6053578f5d3149b8d2eb3dfcb963
x64v1netbsd=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
x64v1musl=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
x64v1glibc=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
x64v1linux=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
x64v1elf=667a9211eb11a4fcf1a92fface80236953a6a225184d77d1ba03e89513b707a6
arm64mac=3000e3335608c5fcede206cdc6967660562e766bef94b7dc17d682135194ed36
arm64win=50f019232ad587e52fc32d3fbb283a6928ab0ebad6f0f0a6c769b4d62ba334e4
arm64mingw=50f019232ad587e52fc32d3fbb283a6928ab0ebad6f0f0a6c769b4d62ba334e4
arm64linux=92e6f9f40b4a71d1585116203811067f44d7de85c91e03c6028139bfa92b0e38
arm64musl=92e6f9f40b4a71d1585116203811067f44d7de85c91e03c6028139bfa92b0e38
arm64glibc=92e6f9f40b4a71d1585116203811067f44d7de85c91e03c6028139bfa92b0e38
arm64v1win=50f019232ad587e52fc32d3fbb283a6928ab0ebad6f0f0a6c769b4d62ba334e4
arm64v1mingw=50f019232ad587e52fc32d3fbb283a6928ab0ebad6f0f0a6c769b4d62ba334e4
arm64v1linux=92e6f9f40b4a71d1585116203811067f44d7de85c91e03c6028139bfa92b0e38
arm64v1musl=92e6f9f40b4a71d1585116203811067f44d7de85c91e03c6028139bfa92b0e38
arm64v1glibc=92e6f9f40b4a71d1585116203811067f44d7de85c91e03c6028139bfa92b0e38
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
