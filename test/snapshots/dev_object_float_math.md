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
x64mac=7849e486d045f291d1978af5b63100b93fbb1b274c1da63778429fb9d4ee26ef
x64win=1beb8e0210ef6e5cf2a1e7cfc357d1911facdcc60259bd853e78aa6d4918cda4
x64mingw=1beb8e0210ef6e5cf2a1e7cfc357d1911facdcc60259bd853e78aa6d4918cda4
x64freebsd=25566a6a9c0aca51123bb3eba502ab3d175cd9af52cee5d8dd7f9b068f2ccf49
x64openbsd=dbadf68fe9bb867d599bac45c36ead39b8c43aad4609f0efc96af4ca155a27eb
x64netbsd=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
x64musl=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
x64glibc=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
x64linux=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
x64elf=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
x64v1mac=7849e486d045f291d1978af5b63100b93fbb1b274c1da63778429fb9d4ee26ef
x64v1win=1beb8e0210ef6e5cf2a1e7cfc357d1911facdcc60259bd853e78aa6d4918cda4
x64v1mingw=1beb8e0210ef6e5cf2a1e7cfc357d1911facdcc60259bd853e78aa6d4918cda4
x64v1freebsd=25566a6a9c0aca51123bb3eba502ab3d175cd9af52cee5d8dd7f9b068f2ccf49
x64v1openbsd=dbadf68fe9bb867d599bac45c36ead39b8c43aad4609f0efc96af4ca155a27eb
x64v1netbsd=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
x64v1musl=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
x64v1glibc=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
x64v1linux=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
x64v1elf=ecb4fbf002c7d239f236eb68b86c5c618060aa654bfcce335e5e3deeb27013d8
arm64mac=80c91e844134a6110e4b10074b98c1ab8ffb9145b414504d07554af493d33794
arm64win=423df8861cb4b0f989ab138338c6019cfd549b143d6b6b6ed19803dfdc107915
arm64mingw=423df8861cb4b0f989ab138338c6019cfd549b143d6b6b6ed19803dfdc107915
arm64linux=c5d1b105b11804cd1bf4c152ce3dbfff5e5645269d431b4b0c88d56865d0ca95
arm64musl=c5d1b105b11804cd1bf4c152ce3dbfff5e5645269d431b4b0c88d56865d0ca95
arm64glibc=c5d1b105b11804cd1bf4c152ce3dbfff5e5645269d431b4b0c88d56865d0ca95
arm64v1win=423df8861cb4b0f989ab138338c6019cfd549b143d6b6b6ed19803dfdc107915
arm64v1mingw=423df8861cb4b0f989ab138338c6019cfd549b143d6b6b6ed19803dfdc107915
arm64v1linux=c5d1b105b11804cd1bf4c152ce3dbfff5e5645269d431b4b0c88d56865d0ca95
arm64v1musl=c5d1b105b11804cd1bf4c152ce3dbfff5e5645269d431b4b0c88d56865d0ca95
arm64v1glibc=c5d1b105b11804cd1bf4c152ce3dbfff5e5645269d431b4b0c88d56865d0ca95
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
