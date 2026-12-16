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
x64mac=dcb60265208835a97134259a9195c140bb307dbf49cf1f858a46e9bb74cf1a4d
x64win=3d411236fccad7a2a8239454e2910a394ba1d57f0d8af75afb3d6dfe5ca762e7
x64mingw=3d411236fccad7a2a8239454e2910a394ba1d57f0d8af75afb3d6dfe5ca762e7
x64freebsd=828c4b25009685632201eab7b92935d67d430543618938eef00da38501917ffb
x64openbsd=9af0ed3c5da39694cfd3cb3d00525a599a166be811321cd2e4abb6b31669d01b
x64netbsd=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
x64musl=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
x64glibc=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
x64linux=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
x64elf=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
x64v1mac=dcb60265208835a97134259a9195c140bb307dbf49cf1f858a46e9bb74cf1a4d
x64v1win=3d411236fccad7a2a8239454e2910a394ba1d57f0d8af75afb3d6dfe5ca762e7
x64v1mingw=3d411236fccad7a2a8239454e2910a394ba1d57f0d8af75afb3d6dfe5ca762e7
x64v1freebsd=828c4b25009685632201eab7b92935d67d430543618938eef00da38501917ffb
x64v1openbsd=9af0ed3c5da39694cfd3cb3d00525a599a166be811321cd2e4abb6b31669d01b
x64v1netbsd=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
x64v1musl=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
x64v1glibc=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
x64v1linux=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
x64v1elf=c4f7a4842773ea52de308c94b3706e422247a3df4c1f297a4c2f4197b809ca3a
arm64mac=c7769b1e59d3259be06ef9bf15865fd33fc516ed9bdc5c5db7554fbef1217d79
arm64win=0f60a06a1fd2d70b6f33682bb7793237174cc3885a452bb899d2b2e0c06a9876
arm64mingw=0f60a06a1fd2d70b6f33682bb7793237174cc3885a452bb899d2b2e0c06a9876
arm64linux=4c0b1c2e0da1dfb5a4b6fcdce0e66a6b2b9db7826f225f7989fd2bc4be6ffec5
arm64musl=4c0b1c2e0da1dfb5a4b6fcdce0e66a6b2b9db7826f225f7989fd2bc4be6ffec5
arm64glibc=4c0b1c2e0da1dfb5a4b6fcdce0e66a6b2b9db7826f225f7989fd2bc4be6ffec5
arm64v1win=0f60a06a1fd2d70b6f33682bb7793237174cc3885a452bb899d2b2e0c06a9876
arm64v1mingw=0f60a06a1fd2d70b6f33682bb7793237174cc3885a452bb899d2b2e0c06a9876
arm64v1linux=4c0b1c2e0da1dfb5a4b6fcdce0e66a6b2b9db7826f225f7989fd2bc4be6ffec5
arm64v1musl=4c0b1c2e0da1dfb5a4b6fcdce0e66a6b2b9db7826f225f7989fd2bc4be6ffec5
arm64v1glibc=4c0b1c2e0da1dfb5a4b6fcdce0e66a6b2b9db7826f225f7989fd2bc4be6ffec5
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
