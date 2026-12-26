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
x64mac=09b3fb2dcec0621fd5939674f00e4109d91e79cae1ab45fd171978c5fdaee514
x64win=2ec799ccc48b2d0273e10e51446223b187f7f0406430527596da11ea6a267c7d
x64mingw=2ec799ccc48b2d0273e10e51446223b187f7f0406430527596da11ea6a267c7d
x64freebsd=a968f8195f4a6959ed6e83094a8e0fb4a21b9d351873420460a44871b4f60531
x64openbsd=e33393157b3f769359246fb720406aecb54bd0fd9e72b1d3a08827b72bdd166a
x64netbsd=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
x64musl=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
x64glibc=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
x64linux=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
x64elf=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
x64v1mac=09b3fb2dcec0621fd5939674f00e4109d91e79cae1ab45fd171978c5fdaee514
x64v1win=2ec799ccc48b2d0273e10e51446223b187f7f0406430527596da11ea6a267c7d
x64v1mingw=2ec799ccc48b2d0273e10e51446223b187f7f0406430527596da11ea6a267c7d
x64v1freebsd=a968f8195f4a6959ed6e83094a8e0fb4a21b9d351873420460a44871b4f60531
x64v1openbsd=e33393157b3f769359246fb720406aecb54bd0fd9e72b1d3a08827b72bdd166a
x64v1netbsd=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
x64v1musl=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
x64v1glibc=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
x64v1linux=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
x64v1elf=6553da8b101f3ce0cf45543c699f25e9296cb4b62c230bff16871381b66f3e2b
arm64mac=9a3e1d0a84b1c8ca36ab9de4dcfca289c9e5c564bfd517476b149a06d0bd65fe
arm64win=0f01bb2247cfe08bd754ac9ccb91ac0261288c02100ecec673d427de4764bda6
arm64mingw=0f01bb2247cfe08bd754ac9ccb91ac0261288c02100ecec673d427de4764bda6
arm64linux=3ea6cf847eca1744127619418073087f71a2356ff0194c6a3afa81689ccb6219
arm64musl=3ea6cf847eca1744127619418073087f71a2356ff0194c6a3afa81689ccb6219
arm64glibc=3ea6cf847eca1744127619418073087f71a2356ff0194c6a3afa81689ccb6219
arm64v1win=0f01bb2247cfe08bd754ac9ccb91ac0261288c02100ecec673d427de4764bda6
arm64v1mingw=0f01bb2247cfe08bd754ac9ccb91ac0261288c02100ecec673d427de4764bda6
arm64v1linux=3ea6cf847eca1744127619418073087f71a2356ff0194c6a3afa81689ccb6219
arm64v1musl=3ea6cf847eca1744127619418073087f71a2356ff0194c6a3afa81689ccb6219
arm64v1glibc=3ea6cf847eca1744127619418073087f71a2356ff0194c6a3afa81689ccb6219
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
