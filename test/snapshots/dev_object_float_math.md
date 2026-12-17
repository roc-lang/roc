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
x64mac=eaab6fa351d37d56110d0a057d910c9e9fbc5c31ac7c1f93ec22488c2464fd7c
x64win=692d0444c408e8dbd4093d624b686b1c13c17c638ab23001bbf4505830746406
x64mingw=692d0444c408e8dbd4093d624b686b1c13c17c638ab23001bbf4505830746406
x64freebsd=6250aeb49b4640e8a3be2c69bc5b87f9ecbe1995361dd92691ff071c5b41509a
x64openbsd=40aa5f3d215fef4b124ea2ca002c6ef18da9c975d647986650da50d09c143a53
x64netbsd=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
x64musl=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
x64glibc=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
x64linux=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
x64elf=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
x64v1mac=eaab6fa351d37d56110d0a057d910c9e9fbc5c31ac7c1f93ec22488c2464fd7c
x64v1win=692d0444c408e8dbd4093d624b686b1c13c17c638ab23001bbf4505830746406
x64v1mingw=692d0444c408e8dbd4093d624b686b1c13c17c638ab23001bbf4505830746406
x64v1freebsd=6250aeb49b4640e8a3be2c69bc5b87f9ecbe1995361dd92691ff071c5b41509a
x64v1openbsd=40aa5f3d215fef4b124ea2ca002c6ef18da9c975d647986650da50d09c143a53
x64v1netbsd=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
x64v1musl=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
x64v1glibc=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
x64v1linux=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
x64v1elf=c653ef584a23414bf92e0fae0f71a675ca42fa97a9eaea7ad168fd31398f7462
arm64mac=46b016e9ea0ed26730aa11e75a30422bbe4cd8ffb7a0b58bbb737a7769832558
arm64win=f2ab2da506e4d0e4477ed088f2426d51d6318fdeff765fe36d9b2511e69957a0
arm64mingw=f2ab2da506e4d0e4477ed088f2426d51d6318fdeff765fe36d9b2511e69957a0
arm64linux=4209fbd7aa8c5811993881ab0c272edb8f6d05003d89148cffd1d850c1f364f6
arm64musl=4209fbd7aa8c5811993881ab0c272edb8f6d05003d89148cffd1d850c1f364f6
arm64glibc=4209fbd7aa8c5811993881ab0c272edb8f6d05003d89148cffd1d850c1f364f6
arm64v1win=f2ab2da506e4d0e4477ed088f2426d51d6318fdeff765fe36d9b2511e69957a0
arm64v1mingw=f2ab2da506e4d0e4477ed088f2426d51d6318fdeff765fe36d9b2511e69957a0
arm64v1linux=4209fbd7aa8c5811993881ab0c272edb8f6d05003d89148cffd1d850c1f364f6
arm64v1musl=4209fbd7aa8c5811993881ab0c272edb8f6d05003d89148cffd1d850c1f364f6
arm64v1glibc=4209fbd7aa8c5811993881ab0c272edb8f6d05003d89148cffd1d850c1f364f6
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
