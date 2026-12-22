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
x64mac=7963a75df8130bd84c89d8b3816ccd2ac5413bdbe7143e3e150a1094a917c8e8
x64win=9f9f960642dbf50d3c4e3003e22ed583d6e839161cc675b04094dfb7df6d9413
x64mingw=9f9f960642dbf50d3c4e3003e22ed583d6e839161cc675b04094dfb7df6d9413
x64freebsd=7f9085d91cefca98fa44f7b74d3ab99d434e64e9ccef676cfcf3f593b25909ad
x64openbsd=f08aca1b4fa10d80a697c196862fc084eb85ca4dcd0bbf5650f1041b49952818
x64netbsd=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
x64musl=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
x64glibc=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
x64linux=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
x64elf=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
x64v1mac=7963a75df8130bd84c89d8b3816ccd2ac5413bdbe7143e3e150a1094a917c8e8
x64v1win=9f9f960642dbf50d3c4e3003e22ed583d6e839161cc675b04094dfb7df6d9413
x64v1mingw=9f9f960642dbf50d3c4e3003e22ed583d6e839161cc675b04094dfb7df6d9413
x64v1freebsd=7f9085d91cefca98fa44f7b74d3ab99d434e64e9ccef676cfcf3f593b25909ad
x64v1openbsd=f08aca1b4fa10d80a697c196862fc084eb85ca4dcd0bbf5650f1041b49952818
x64v1netbsd=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
x64v1musl=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
x64v1glibc=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
x64v1linux=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
x64v1elf=ae219a4527611c5deb3f4e4c6349f13590559788be913f1211f3dd2465d2ee2d
arm64mac=71fb3efd398fa5208fc09c9f35d021d53d49438a20f3746f9a09c037fcbdc2e7
arm64win=958ae4e4341f88024149b9870e109b185367abc2cc5d8bbb03c1589c22ebf2cc
arm64mingw=958ae4e4341f88024149b9870e109b185367abc2cc5d8bbb03c1589c22ebf2cc
arm64linux=e90d3de3c6625ab7ca6524b8aa13b9a550baef003456a2ca160fdefd5b794d47
arm64musl=e90d3de3c6625ab7ca6524b8aa13b9a550baef003456a2ca160fdefd5b794d47
arm64glibc=e90d3de3c6625ab7ca6524b8aa13b9a550baef003456a2ca160fdefd5b794d47
arm64v1win=958ae4e4341f88024149b9870e109b185367abc2cc5d8bbb03c1589c22ebf2cc
arm64v1mingw=958ae4e4341f88024149b9870e109b185367abc2cc5d8bbb03c1589c22ebf2cc
arm64v1linux=e90d3de3c6625ab7ca6524b8aa13b9a550baef003456a2ca160fdefd5b794d47
arm64v1musl=e90d3de3c6625ab7ca6524b8aa13b9a550baef003456a2ca160fdefd5b794d47
arm64v1glibc=e90d3de3c6625ab7ca6524b8aa13b9a550baef003456a2ca160fdefd5b794d47
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
