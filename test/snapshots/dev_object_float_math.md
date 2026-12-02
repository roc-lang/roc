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
x64mac=2b6de4cd4459790d4c19b07df15a4e6677b2d017ee35239154d56056d1a6f209
x64win=9732f3039d0b0aa2154e2366ce0c5b3e19f99567eea0bb26b2639d0f6a8a1c4e
x64mingw=9732f3039d0b0aa2154e2366ce0c5b3e19f99567eea0bb26b2639d0f6a8a1c4e
x64freebsd=89bc5b55a30b7c21876f1c8763dd1354a9b9616f8fc54333a21c5d4ca2a6fcbf
x64openbsd=13477185c949dd3ed9bbae504398aabf50ae3d8a837ce381a28417d3a55c388a
x64netbsd=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
x64musl=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
x64glibc=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
x64linux=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
x64elf=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
x64v1mac=2b6de4cd4459790d4c19b07df15a4e6677b2d017ee35239154d56056d1a6f209
x64v1win=9732f3039d0b0aa2154e2366ce0c5b3e19f99567eea0bb26b2639d0f6a8a1c4e
x64v1mingw=9732f3039d0b0aa2154e2366ce0c5b3e19f99567eea0bb26b2639d0f6a8a1c4e
x64v1freebsd=89bc5b55a30b7c21876f1c8763dd1354a9b9616f8fc54333a21c5d4ca2a6fcbf
x64v1openbsd=13477185c949dd3ed9bbae504398aabf50ae3d8a837ce381a28417d3a55c388a
x64v1netbsd=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
x64v1musl=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
x64v1glibc=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
x64v1linux=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
x64v1elf=4d9eeb74cb32e2208959812f5d4933472a6bb4011bd15baf2e4fb37a8585fbf7
arm64mac=c17848c8856468c2582b7394540552764b42723b902b08911d77e326d0128e2a
arm64win=976b6d328b9541caab3b4844ae35ee200d8558e94ef3ef6953e27fe1a91942aa
arm64mingw=976b6d328b9541caab3b4844ae35ee200d8558e94ef3ef6953e27fe1a91942aa
arm64linux=aa81a979115558b96ed1d0955446c6afcbe221c15d502a8b807e9f99b7b99717
arm64musl=aa81a979115558b96ed1d0955446c6afcbe221c15d502a8b807e9f99b7b99717
arm64glibc=aa81a979115558b96ed1d0955446c6afcbe221c15d502a8b807e9f99b7b99717
arm64v1win=976b6d328b9541caab3b4844ae35ee200d8558e94ef3ef6953e27fe1a91942aa
arm64v1mingw=976b6d328b9541caab3b4844ae35ee200d8558e94ef3ef6953e27fe1a91942aa
arm64v1linux=aa81a979115558b96ed1d0955446c6afcbe221c15d502a8b807e9f99b7b99717
arm64v1musl=aa81a979115558b96ed1d0955446c6afcbe221c15d502a8b807e9f99b7b99717
arm64v1glibc=aa81a979115558b96ed1d0955446c6afcbe221c15d502a8b807e9f99b7b99717
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
