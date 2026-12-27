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
x64mac=4b7931f0d1048446b934d6016dfe41f5f8f3dea1d783939ff5ae0eea663fe4a6
x64win=40a0e2969cdcb4972e50ccd4f089945dbd6dd844fb11635b480fb5ae061e33ed
x64mingw=40a0e2969cdcb4972e50ccd4f089945dbd6dd844fb11635b480fb5ae061e33ed
x64freebsd=a7e8fa68ce5459ce2d4cce8aa773e00520cc316512db8d2ce59263b52d8165fa
x64openbsd=2ee884025517209744837eda1f9a3c8618ff4ffc1307ce5bf49c31a1bda8d2ff
x64netbsd=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
x64musl=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
x64glibc=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
x64linux=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
x64elf=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
x64v1mac=4b7931f0d1048446b934d6016dfe41f5f8f3dea1d783939ff5ae0eea663fe4a6
x64v1win=40a0e2969cdcb4972e50ccd4f089945dbd6dd844fb11635b480fb5ae061e33ed
x64v1mingw=40a0e2969cdcb4972e50ccd4f089945dbd6dd844fb11635b480fb5ae061e33ed
x64v1freebsd=a7e8fa68ce5459ce2d4cce8aa773e00520cc316512db8d2ce59263b52d8165fa
x64v1openbsd=2ee884025517209744837eda1f9a3c8618ff4ffc1307ce5bf49c31a1bda8d2ff
x64v1netbsd=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
x64v1musl=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
x64v1glibc=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
x64v1linux=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
x64v1elf=ab35a40a51cbb339d94862506345a536982dadf5500e8769fabeabf21a19b50d
arm64mac=864e1188d9f4341c1b81c325c609aec0bbda69af8e79741f1d930e3da1c888c8
arm64win=307d346827ff1587e4c463011f547bee4b921b997ce8c7cd2741a06936cb2252
arm64mingw=307d346827ff1587e4c463011f547bee4b921b997ce8c7cd2741a06936cb2252
arm64linux=4828710090eeb3a734240f00b46b35d51fcbd0d4f30cda6146cd4331775476e5
arm64musl=4828710090eeb3a734240f00b46b35d51fcbd0d4f30cda6146cd4331775476e5
arm64glibc=4828710090eeb3a734240f00b46b35d51fcbd0d4f30cda6146cd4331775476e5
arm64v1win=307d346827ff1587e4c463011f547bee4b921b997ce8c7cd2741a06936cb2252
arm64v1mingw=307d346827ff1587e4c463011f547bee4b921b997ce8c7cd2741a06936cb2252
arm64v1linux=4828710090eeb3a734240f00b46b35d51fcbd0d4f30cda6146cd4331775476e5
arm64v1musl=4828710090eeb3a734240f00b46b35d51fcbd0d4f30cda6146cd4331775476e5
arm64v1glibc=4828710090eeb3a734240f00b46b35d51fcbd0d4f30cda6146cd4331775476e5
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
