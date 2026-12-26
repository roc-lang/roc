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
x64mac=30f9dc74e4727994aa33f594f26061831f8e8fec315bcac0d9f0abecadaf9ff8
x64win=f571923d479b08f10d1a7387248526ff04a2717ea907627e136a8868db8c488e
x64mingw=f571923d479b08f10d1a7387248526ff04a2717ea907627e136a8868db8c488e
x64freebsd=f2395325cf6e983f536fd89e66eab4a15f8cbf62150038d329d436fe334f120a
x64openbsd=e1806ac6830c7dc69e5ea903514e3c503e83a5614a91aebc00573e6584d0b640
x64netbsd=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
x64musl=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
x64glibc=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
x64linux=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
x64elf=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
x64v1mac=30f9dc74e4727994aa33f594f26061831f8e8fec315bcac0d9f0abecadaf9ff8
x64v1win=f571923d479b08f10d1a7387248526ff04a2717ea907627e136a8868db8c488e
x64v1mingw=f571923d479b08f10d1a7387248526ff04a2717ea907627e136a8868db8c488e
x64v1freebsd=f2395325cf6e983f536fd89e66eab4a15f8cbf62150038d329d436fe334f120a
x64v1openbsd=e1806ac6830c7dc69e5ea903514e3c503e83a5614a91aebc00573e6584d0b640
x64v1netbsd=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
x64v1musl=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
x64v1glibc=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
x64v1linux=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
x64v1elf=16a450a09090f0a030a9bdd3353829ca7c0f9265321aeb097fb515c50938e015
arm64mac=5629001fe57b6c87aab342cba935c8e3c6ec8fe331a5f07af0bc7d7eb34f5a68
arm64win=b8d2312f777b5a913b54c7ad15ac27349291a02e8538d9b9a56cccda5f13f13e
arm64mingw=b8d2312f777b5a913b54c7ad15ac27349291a02e8538d9b9a56cccda5f13f13e
arm64linux=e1b7492dc691eca33dc6f983daaf14589cf4b0a91e716c37c2363b19eadd8715
arm64musl=e1b7492dc691eca33dc6f983daaf14589cf4b0a91e716c37c2363b19eadd8715
arm64glibc=e1b7492dc691eca33dc6f983daaf14589cf4b0a91e716c37c2363b19eadd8715
arm64v1win=b8d2312f777b5a913b54c7ad15ac27349291a02e8538d9b9a56cccda5f13f13e
arm64v1mingw=b8d2312f777b5a913b54c7ad15ac27349291a02e8538d9b9a56cccda5f13f13e
arm64v1linux=e1b7492dc691eca33dc6f983daaf14589cf4b0a91e716c37c2363b19eadd8715
arm64v1musl=e1b7492dc691eca33dc6f983daaf14589cf4b0a91e716c37c2363b19eadd8715
arm64v1glibc=e1b7492dc691eca33dc6f983daaf14589cf4b0a91e716c37c2363b19eadd8715
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
