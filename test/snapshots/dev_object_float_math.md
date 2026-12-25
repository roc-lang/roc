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
x64mac=ffa65228deca2aff7ff022f526d8684babf71eb087c20b7505c1a6915b866068
x64win=6ff4ede84585fd9b9d62c79be4f355c699f0be6c3f8b8170008d9a2d8f259c4c
x64mingw=6ff4ede84585fd9b9d62c79be4f355c699f0be6c3f8b8170008d9a2d8f259c4c
x64freebsd=6e0635f88dc5b3c42654742d1b81447602b36880a64131babf163511a83403e6
x64openbsd=de28b3617f6d1e1edf86ca42fef5bbb0faff5081524569ce0d691551978b929c
x64netbsd=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
x64musl=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
x64glibc=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
x64linux=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
x64elf=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
x64v1mac=ffa65228deca2aff7ff022f526d8684babf71eb087c20b7505c1a6915b866068
x64v1win=6ff4ede84585fd9b9d62c79be4f355c699f0be6c3f8b8170008d9a2d8f259c4c
x64v1mingw=6ff4ede84585fd9b9d62c79be4f355c699f0be6c3f8b8170008d9a2d8f259c4c
x64v1freebsd=6e0635f88dc5b3c42654742d1b81447602b36880a64131babf163511a83403e6
x64v1openbsd=de28b3617f6d1e1edf86ca42fef5bbb0faff5081524569ce0d691551978b929c
x64v1netbsd=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
x64v1musl=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
x64v1glibc=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
x64v1linux=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
x64v1elf=7edd5a83276ec082f6ad673de2879ada168a5ef90ee578d677b5281f3c67ded2
arm64mac=5de474ecc94aac0122fc6241f608e5c9649954bee9cacd287e6043d62d2cb305
arm64win=d78f936b86454f65988a20918fdd4d5b4001e5f6e74a2e870197d9972c7ea080
arm64mingw=d78f936b86454f65988a20918fdd4d5b4001e5f6e74a2e870197d9972c7ea080
arm64linux=d7cca28a013a6413d22e10e0328aa7c9fd053d5651f75e09405eb1e164804f2c
arm64musl=d7cca28a013a6413d22e10e0328aa7c9fd053d5651f75e09405eb1e164804f2c
arm64glibc=d7cca28a013a6413d22e10e0328aa7c9fd053d5651f75e09405eb1e164804f2c
arm64v1win=d78f936b86454f65988a20918fdd4d5b4001e5f6e74a2e870197d9972c7ea080
arm64v1mingw=d78f936b86454f65988a20918fdd4d5b4001e5f6e74a2e870197d9972c7ea080
arm64v1linux=d7cca28a013a6413d22e10e0328aa7c9fd053d5651f75e09405eb1e164804f2c
arm64v1musl=d7cca28a013a6413d22e10e0328aa7c9fd053d5651f75e09405eb1e164804f2c
arm64v1glibc=d7cca28a013a6413d22e10e0328aa7c9fd053d5651f75e09405eb1e164804f2c
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
