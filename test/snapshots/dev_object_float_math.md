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
x64mac=19761c93251a4ee9f7d97512ac1527c482d53201e165073f2e119a113ace1d39
x64win=7fabc5d8d381a4bdb213819c2e26ab9c42ece5e09fd31acd9e0dec273fc26f48
x64mingw=7fabc5d8d381a4bdb213819c2e26ab9c42ece5e09fd31acd9e0dec273fc26f48
x64freebsd=7a40fb38fc442e81efdcf62771a1db94d45f62eea67a55ff4c28fb37f2670b14
x64openbsd=71c6793d6ec285d5feda88cfe98d90ab5759fc2c82c87459a222a7ad15710faa
x64netbsd=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
x64musl=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
x64glibc=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
x64linux=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
x64elf=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
x64v1mac=19761c93251a4ee9f7d97512ac1527c482d53201e165073f2e119a113ace1d39
x64v1win=7fabc5d8d381a4bdb213819c2e26ab9c42ece5e09fd31acd9e0dec273fc26f48
x64v1mingw=7fabc5d8d381a4bdb213819c2e26ab9c42ece5e09fd31acd9e0dec273fc26f48
x64v1freebsd=7a40fb38fc442e81efdcf62771a1db94d45f62eea67a55ff4c28fb37f2670b14
x64v1openbsd=71c6793d6ec285d5feda88cfe98d90ab5759fc2c82c87459a222a7ad15710faa
x64v1netbsd=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
x64v1musl=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
x64v1glibc=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
x64v1linux=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
x64v1elf=1ff771df56ffcca946e32a10d0a476a1771cbd5f135c47e2829a4ac43675fd4e
arm64mac=44de319377548e99a45622b12450a554df047ced5dc7b1a874f69bc4fcea77b9
arm64win=69da1ed6c9fa14486150f3ec020cea7a93bbcd022e56b00c21960db6ab11bbe2
arm64mingw=69da1ed6c9fa14486150f3ec020cea7a93bbcd022e56b00c21960db6ab11bbe2
arm64linux=e4d837aadda60b9d1e6c38a9b7fcf0e4aec55f44ff97e4fe31473c987e2a5204
arm64musl=e4d837aadda60b9d1e6c38a9b7fcf0e4aec55f44ff97e4fe31473c987e2a5204
arm64glibc=e4d837aadda60b9d1e6c38a9b7fcf0e4aec55f44ff97e4fe31473c987e2a5204
arm64v1win=69da1ed6c9fa14486150f3ec020cea7a93bbcd022e56b00c21960db6ab11bbe2
arm64v1mingw=69da1ed6c9fa14486150f3ec020cea7a93bbcd022e56b00c21960db6ab11bbe2
arm64v1linux=e4d837aadda60b9d1e6c38a9b7fcf0e4aec55f44ff97e4fe31473c987e2a5204
arm64v1musl=e4d837aadda60b9d1e6c38a9b7fcf0e4aec55f44ff97e4fe31473c987e2a5204
arm64v1glibc=e4d837aadda60b9d1e6c38a9b7fcf0e4aec55f44ff97e4fe31473c987e2a5204
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
