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
x64mac=ab4876b12d2bf78f3b97fbb07911b04801b8838faf106653dbd2170fe9dc05fb
x64win=692e5419b54b204818b66312349b19f5c440d4a56b807d4be80faeb4063be4db
x64mingw=692e5419b54b204818b66312349b19f5c440d4a56b807d4be80faeb4063be4db
x64freebsd=86a80f255b5621b571a774452cec60b835aaf63539d664bf20470fa09f74b6c2
x64openbsd=6333e785dff94ebd942ec1fe23117ff4b202d778f5b6882fd5a78f429b4e4ace
x64netbsd=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
x64musl=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
x64glibc=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
x64linux=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
x64elf=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
x64v1mac=ab4876b12d2bf78f3b97fbb07911b04801b8838faf106653dbd2170fe9dc05fb
x64v1win=692e5419b54b204818b66312349b19f5c440d4a56b807d4be80faeb4063be4db
x64v1mingw=692e5419b54b204818b66312349b19f5c440d4a56b807d4be80faeb4063be4db
x64v1freebsd=86a80f255b5621b571a774452cec60b835aaf63539d664bf20470fa09f74b6c2
x64v1openbsd=6333e785dff94ebd942ec1fe23117ff4b202d778f5b6882fd5a78f429b4e4ace
x64v1netbsd=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
x64v1musl=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
x64v1glibc=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
x64v1linux=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
x64v1elf=ff9f8d4cb35d53d600e2146c03b9ed9531b897f35aa5d5c9399635d3d453682c
arm64mac=88f02f5ed0d2f969cac467813e98a35aa84b81f4b808130fb25b72c357022a8c
arm64win=871cfe414a9d5ac69717be0603bd27cd449e1716d4cf038a6b54d81110cde609
arm64mingw=871cfe414a9d5ac69717be0603bd27cd449e1716d4cf038a6b54d81110cde609
arm64linux=60a8d29d00ed1d94b896be9701e41c48ae3ff0ce147b4935b469da9e47c3a4ad
arm64musl=60a8d29d00ed1d94b896be9701e41c48ae3ff0ce147b4935b469da9e47c3a4ad
arm64glibc=60a8d29d00ed1d94b896be9701e41c48ae3ff0ce147b4935b469da9e47c3a4ad
arm64v1win=871cfe414a9d5ac69717be0603bd27cd449e1716d4cf038a6b54d81110cde609
arm64v1mingw=871cfe414a9d5ac69717be0603bd27cd449e1716d4cf038a6b54d81110cde609
arm64v1linux=60a8d29d00ed1d94b896be9701e41c48ae3ff0ce147b4935b469da9e47c3a4ad
arm64v1musl=60a8d29d00ed1d94b896be9701e41c48ae3ff0ce147b4935b469da9e47c3a4ad
arm64v1glibc=60a8d29d00ed1d94b896be9701e41c48ae3ff0ce147b4935b469da9e47c3a4ad
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
