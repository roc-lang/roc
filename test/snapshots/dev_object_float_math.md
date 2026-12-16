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
x64mac=d50324e2d3d74ef05b40fd53e90d0b1b3c6b2cc1d8c1205d6f8ce2b331426912
x64win=c1c969927ab85c947093ba198d1344acaf94845b5d34ce7d71b242b9b2bdbf7e
x64mingw=c1c969927ab85c947093ba198d1344acaf94845b5d34ce7d71b242b9b2bdbf7e
x64freebsd=7861eca37f756b2e9be91430ce336cd6bfac57b4ef7b82debc74dded0ea85fad
x64openbsd=70fca3653ddb0fef9a953bc233b8ac1e6b966a941329c5ca4501166c5ddecb2e
x64netbsd=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
x64musl=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
x64glibc=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
x64linux=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
x64elf=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
x64v1mac=d50324e2d3d74ef05b40fd53e90d0b1b3c6b2cc1d8c1205d6f8ce2b331426912
x64v1win=c1c969927ab85c947093ba198d1344acaf94845b5d34ce7d71b242b9b2bdbf7e
x64v1mingw=c1c969927ab85c947093ba198d1344acaf94845b5d34ce7d71b242b9b2bdbf7e
x64v1freebsd=7861eca37f756b2e9be91430ce336cd6bfac57b4ef7b82debc74dded0ea85fad
x64v1openbsd=70fca3653ddb0fef9a953bc233b8ac1e6b966a941329c5ca4501166c5ddecb2e
x64v1netbsd=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
x64v1musl=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
x64v1glibc=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
x64v1linux=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
x64v1elf=25e443c7088f45438b47c5316619884ee696dae5ecd7d97e3aacdc6f6c76982a
arm64mac=7fe0af7d565aae170bf306e03971653f2fab1eefe200834024be53ab1c1e45f0
arm64win=576680a24c2bfeb3688234cd240ed6cf0a14a604e4f8e76a06a284a1dddc6004
arm64mingw=576680a24c2bfeb3688234cd240ed6cf0a14a604e4f8e76a06a284a1dddc6004
arm64linux=991ae4ce2ba7166751a1660b48d5980cf4583e0533cb6278d901641678229351
arm64musl=991ae4ce2ba7166751a1660b48d5980cf4583e0533cb6278d901641678229351
arm64glibc=991ae4ce2ba7166751a1660b48d5980cf4583e0533cb6278d901641678229351
arm64v1win=576680a24c2bfeb3688234cd240ed6cf0a14a604e4f8e76a06a284a1dddc6004
arm64v1mingw=576680a24c2bfeb3688234cd240ed6cf0a14a604e4f8e76a06a284a1dddc6004
arm64v1linux=991ae4ce2ba7166751a1660b48d5980cf4583e0533cb6278d901641678229351
arm64v1musl=991ae4ce2ba7166751a1660b48d5980cf4583e0533cb6278d901641678229351
arm64v1glibc=991ae4ce2ba7166751a1660b48d5980cf4583e0533cb6278d901641678229351
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
