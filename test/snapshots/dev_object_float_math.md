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
x64mac=ec1955532a851d53752bc626cf5a42bf0544060034dbc1e986cad438900478bf
x64win=bd9435c606f4bb605e52e17841adae722a1406f8c53d6992ee99c93bafbf5151
x64mingw=bd9435c606f4bb605e52e17841adae722a1406f8c53d6992ee99c93bafbf5151
x64freebsd=a13249dce83e4f58a5418d4149e809b7ac5fec3e2622a76d2a20b4db600a3ae8
x64openbsd=2741565f0270ac0fc63b384a3d5d222b281d024dd63f62a257103ffbf500d2e8
x64netbsd=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
x64musl=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
x64glibc=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
x64linux=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
x64elf=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
x64v1mac=ec1955532a851d53752bc626cf5a42bf0544060034dbc1e986cad438900478bf
x64v1win=bd9435c606f4bb605e52e17841adae722a1406f8c53d6992ee99c93bafbf5151
x64v1mingw=bd9435c606f4bb605e52e17841adae722a1406f8c53d6992ee99c93bafbf5151
x64v1freebsd=a13249dce83e4f58a5418d4149e809b7ac5fec3e2622a76d2a20b4db600a3ae8
x64v1openbsd=2741565f0270ac0fc63b384a3d5d222b281d024dd63f62a257103ffbf500d2e8
x64v1netbsd=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
x64v1musl=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
x64v1glibc=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
x64v1linux=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
x64v1elf=974c7eadaddef5767cf5423250647a6b574d24756c9ab716c607e00e60c76b90
arm64mac=f34026a015832731f14c5f6db6d5c1c35f1a017bccd1d193cd4cd4457c834fc0
arm64win=ee35ef4bdbb4f1348448a79e4b618b2e32e21ed3a47ec1b7b0a8c21a5ce39ff9
arm64mingw=ee35ef4bdbb4f1348448a79e4b618b2e32e21ed3a47ec1b7b0a8c21a5ce39ff9
arm64linux=8894bffa2c9efdfddc1a1678c868be13c8a1f84dc4a4cb8b3d25749f43ae8159
arm64musl=8894bffa2c9efdfddc1a1678c868be13c8a1f84dc4a4cb8b3d25749f43ae8159
arm64glibc=8894bffa2c9efdfddc1a1678c868be13c8a1f84dc4a4cb8b3d25749f43ae8159
arm64v1win=ee35ef4bdbb4f1348448a79e4b618b2e32e21ed3a47ec1b7b0a8c21a5ce39ff9
arm64v1mingw=ee35ef4bdbb4f1348448a79e4b618b2e32e21ed3a47ec1b7b0a8c21a5ce39ff9
arm64v1linux=8894bffa2c9efdfddc1a1678c868be13c8a1f84dc4a4cb8b3d25749f43ae8159
arm64v1musl=8894bffa2c9efdfddc1a1678c868be13c8a1f84dc4a4cb8b3d25749f43ae8159
arm64v1glibc=8894bffa2c9efdfddc1a1678c868be13c8a1f84dc4a4cb8b3d25749f43ae8159
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
