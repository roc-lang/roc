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
x64mac=29e48ede817dce6ca85669ace7a3f848bd60d95fe9494590bcca59416b533755
x64win=0dbe77b1d01ea9a8322c235d2f3dcb3987bddbc16b05a3453716026c4c5df23a
x64mingw=0dbe77b1d01ea9a8322c235d2f3dcb3987bddbc16b05a3453716026c4c5df23a
x64freebsd=937e7285e3cefc40285df547b746444a7e3dde3c86aa0834b60f7c3805723d9f
x64openbsd=7d300887c0bac321d205da5b330dac14273f3b8bc15e12c5eb5dc181faccba92
x64netbsd=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
x64musl=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
x64glibc=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
x64linux=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
x64elf=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
x64v1mac=29e48ede817dce6ca85669ace7a3f848bd60d95fe9494590bcca59416b533755
x64v1win=0dbe77b1d01ea9a8322c235d2f3dcb3987bddbc16b05a3453716026c4c5df23a
x64v1mingw=0dbe77b1d01ea9a8322c235d2f3dcb3987bddbc16b05a3453716026c4c5df23a
x64v1freebsd=937e7285e3cefc40285df547b746444a7e3dde3c86aa0834b60f7c3805723d9f
x64v1openbsd=7d300887c0bac321d205da5b330dac14273f3b8bc15e12c5eb5dc181faccba92
x64v1netbsd=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
x64v1musl=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
x64v1glibc=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
x64v1linux=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
x64v1elf=7816b6ba22b19bb9d19cfbd5a553e3443125d75e744f6282d272c562fd5882d3
arm64mac=e7a6e3c193e708366876708e02695e95b8a49c592a704a60ff85d6f8780968bf
arm64win=1c7fd5cbaf19cc3483fa542f6d93270440e763b58f319e2457f2e2dae22e8c00
arm64mingw=1c7fd5cbaf19cc3483fa542f6d93270440e763b58f319e2457f2e2dae22e8c00
arm64linux=bb9532e43e3d88bbbd3190c9bdd2e6b484d583ef114258d4a398ecd6fb793a98
arm64musl=bb9532e43e3d88bbbd3190c9bdd2e6b484d583ef114258d4a398ecd6fb793a98
arm64glibc=bb9532e43e3d88bbbd3190c9bdd2e6b484d583ef114258d4a398ecd6fb793a98
arm64v1win=1c7fd5cbaf19cc3483fa542f6d93270440e763b58f319e2457f2e2dae22e8c00
arm64v1mingw=1c7fd5cbaf19cc3483fa542f6d93270440e763b58f319e2457f2e2dae22e8c00
arm64v1linux=bb9532e43e3d88bbbd3190c9bdd2e6b484d583ef114258d4a398ecd6fb793a98
arm64v1musl=bb9532e43e3d88bbbd3190c9bdd2e6b484d583ef114258d4a398ecd6fb793a98
arm64v1glibc=bb9532e43e3d88bbbd3190c9bdd2e6b484d583ef114258d4a398ecd6fb793a98
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
