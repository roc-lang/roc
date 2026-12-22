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
x64mac=598c385faaaf50291e5971a6e540077e149c8300bf73c2246ca4b12f7ff884df
x64win=1b7fd8f2ad9638aebab0f90906dc221e06487654f62eda1eaf2da71c676da9b6
x64mingw=1b7fd8f2ad9638aebab0f90906dc221e06487654f62eda1eaf2da71c676da9b6
x64freebsd=b1521ade246a42c1b8642bf6515c068a248d6aacaf22b86034f82edb72ba6ae3
x64openbsd=4947d9a9ca27d5eb8a4d41f3460018f57463c52c43efdb9e497633fe6d7e382b
x64netbsd=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
x64musl=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
x64glibc=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
x64linux=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
x64elf=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
x64v1mac=598c385faaaf50291e5971a6e540077e149c8300bf73c2246ca4b12f7ff884df
x64v1win=1b7fd8f2ad9638aebab0f90906dc221e06487654f62eda1eaf2da71c676da9b6
x64v1mingw=1b7fd8f2ad9638aebab0f90906dc221e06487654f62eda1eaf2da71c676da9b6
x64v1freebsd=b1521ade246a42c1b8642bf6515c068a248d6aacaf22b86034f82edb72ba6ae3
x64v1openbsd=4947d9a9ca27d5eb8a4d41f3460018f57463c52c43efdb9e497633fe6d7e382b
x64v1netbsd=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
x64v1musl=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
x64v1glibc=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
x64v1linux=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
x64v1elf=d180cd9d0a4472fd1e21b527ecc89192c9ab3c118a3250c205020f0fff435367
arm64mac=dd757bf169a1410191410a05b5302ad57cb5201f21a1225732adb350eb07e7ef
arm64win=d0fabaeb199cef1cc85c0dfbe907be86723afade9e7c935e37e64ed2a06734bc
arm64mingw=d0fabaeb199cef1cc85c0dfbe907be86723afade9e7c935e37e64ed2a06734bc
arm64linux=8b3421c9eafdc87376819dd47955923fdfd8a55cc3792d871a6b66aa2c90aca5
arm64musl=8b3421c9eafdc87376819dd47955923fdfd8a55cc3792d871a6b66aa2c90aca5
arm64glibc=8b3421c9eafdc87376819dd47955923fdfd8a55cc3792d871a6b66aa2c90aca5
arm64v1win=d0fabaeb199cef1cc85c0dfbe907be86723afade9e7c935e37e64ed2a06734bc
arm64v1mingw=d0fabaeb199cef1cc85c0dfbe907be86723afade9e7c935e37e64ed2a06734bc
arm64v1linux=8b3421c9eafdc87376819dd47955923fdfd8a55cc3792d871a6b66aa2c90aca5
arm64v1musl=8b3421c9eafdc87376819dd47955923fdfd8a55cc3792d871a6b66aa2c90aca5
arm64v1glibc=8b3421c9eafdc87376819dd47955923fdfd8a55cc3792d871a6b66aa2c90aca5
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
