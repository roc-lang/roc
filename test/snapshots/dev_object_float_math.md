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
x64mac=d7e66a4af7af664ada44411b2ff9edab2ef1d339cd7eee1469e34e346bf9a96a
x64win=cbd0d4f3f2f2e513f1e6e5b34611f3a8188a25c98c4302def7b8bc197eb9725d
x64mingw=cbd0d4f3f2f2e513f1e6e5b34611f3a8188a25c98c4302def7b8bc197eb9725d
x64freebsd=a169bc1825eeaf67007a3e3cd1741bd8463041ac77a93acb4e00af2d7f48cf03
x64openbsd=56a74b3d20e39a1feb2ea48a0aeab063e35fbdbdb3f3f18928a1ca8191dea866
x64netbsd=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
x64musl=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
x64glibc=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
x64linux=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
x64elf=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
x64v1mac=d7e66a4af7af664ada44411b2ff9edab2ef1d339cd7eee1469e34e346bf9a96a
x64v1win=cbd0d4f3f2f2e513f1e6e5b34611f3a8188a25c98c4302def7b8bc197eb9725d
x64v1mingw=cbd0d4f3f2f2e513f1e6e5b34611f3a8188a25c98c4302def7b8bc197eb9725d
x64v1freebsd=a169bc1825eeaf67007a3e3cd1741bd8463041ac77a93acb4e00af2d7f48cf03
x64v1openbsd=56a74b3d20e39a1feb2ea48a0aeab063e35fbdbdb3f3f18928a1ca8191dea866
x64v1netbsd=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
x64v1musl=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
x64v1glibc=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
x64v1linux=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
x64v1elf=0215f90ceffb58736c2c418e4f7203a97e99bab4a4094377b4fa700b04292813
arm64mac=fc89f3abd806acbb9dc5c04bd2537d0b183df577e60ca08f5c593bbc392f40e2
arm64win=1df1a779178fec9e4f2f288cfb51033a0e1803d4a70bfab5a48132efecb218ab
arm64mingw=1df1a779178fec9e4f2f288cfb51033a0e1803d4a70bfab5a48132efecb218ab
arm64linux=31d5400d3a466410035bb166e9b601ca8ead8b11a118b40d13dc0c65f5e8593a
arm64musl=31d5400d3a466410035bb166e9b601ca8ead8b11a118b40d13dc0c65f5e8593a
arm64glibc=31d5400d3a466410035bb166e9b601ca8ead8b11a118b40d13dc0c65f5e8593a
arm64v1win=1df1a779178fec9e4f2f288cfb51033a0e1803d4a70bfab5a48132efecb218ab
arm64v1mingw=1df1a779178fec9e4f2f288cfb51033a0e1803d4a70bfab5a48132efecb218ab
arm64v1linux=31d5400d3a466410035bb166e9b601ca8ead8b11a118b40d13dc0c65f5e8593a
arm64v1musl=31d5400d3a466410035bb166e9b601ca8ead8b11a118b40d13dc0c65f5e8593a
arm64v1glibc=31d5400d3a466410035bb166e9b601ca8ead8b11a118b40d13dc0c65f5e8593a
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
