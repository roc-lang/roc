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
x64mac=8df45bb62fdc4920b0490a1fc5a5bc76ef84b14bac3c8e9d67f30ceff3367b64
x64win=8809523b6750094d4358d8d141341472f81d62c2d70f09597f068332517da3f4
x64mingw=8809523b6750094d4358d8d141341472f81d62c2d70f09597f068332517da3f4
x64freebsd=d95516915b55ac981e3c7c89e2fd76d670d0db23e59171accbbcafe8f5adb56b
x64openbsd=aefcc59958402e344fe021e2bcc105e98efd48235fbedb81c803d573f1c685b3
x64netbsd=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
x64musl=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
x64glibc=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
x64linux=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
x64elf=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
x64v1mac=8df45bb62fdc4920b0490a1fc5a5bc76ef84b14bac3c8e9d67f30ceff3367b64
x64v1win=8809523b6750094d4358d8d141341472f81d62c2d70f09597f068332517da3f4
x64v1mingw=8809523b6750094d4358d8d141341472f81d62c2d70f09597f068332517da3f4
x64v1freebsd=d95516915b55ac981e3c7c89e2fd76d670d0db23e59171accbbcafe8f5adb56b
x64v1openbsd=aefcc59958402e344fe021e2bcc105e98efd48235fbedb81c803d573f1c685b3
x64v1netbsd=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
x64v1musl=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
x64v1glibc=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
x64v1linux=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
x64v1elf=407cc7c27cfa6b6b32a7ff918293bfbfb843cd29f3f824a19746dc78b3e706af
arm64mac=6ac2612ffdcb51987dc6fc515771676f9cf736f3c1c8f036d36653572c1b9045
arm64win=55e8dd3c4a8d82edd8b698d3c316c0bad62cc2c91b07333c6123c30183c8e3a9
arm64mingw=55e8dd3c4a8d82edd8b698d3c316c0bad62cc2c91b07333c6123c30183c8e3a9
arm64linux=9903726d646fc2d18541f2c20b3150ab1cfccf59d6bc80e0b4ab6df6761be892
arm64musl=9903726d646fc2d18541f2c20b3150ab1cfccf59d6bc80e0b4ab6df6761be892
arm64glibc=9903726d646fc2d18541f2c20b3150ab1cfccf59d6bc80e0b4ab6df6761be892
arm64v1win=55e8dd3c4a8d82edd8b698d3c316c0bad62cc2c91b07333c6123c30183c8e3a9
arm64v1mingw=55e8dd3c4a8d82edd8b698d3c316c0bad62cc2c91b07333c6123c30183c8e3a9
arm64v1linux=9903726d646fc2d18541f2c20b3150ab1cfccf59d6bc80e0b4ab6df6761be892
arm64v1musl=9903726d646fc2d18541f2c20b3150ab1cfccf59d6bc80e0b4ab6df6761be892
arm64v1glibc=9903726d646fc2d18541f2c20b3150ab1cfccf59d6bc80e0b4ab6df6761be892
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
