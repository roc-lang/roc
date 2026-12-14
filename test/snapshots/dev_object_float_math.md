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
x64mac=4d8096870c66eccbbae5d7ea0902d0c0423756800da5623a4c8b68ea4a30aa5e
x64win=229e3f36218070c0dec070ec29a383d989dc097ff2d5285b62e2e15164ea3b27
x64mingw=229e3f36218070c0dec070ec29a383d989dc097ff2d5285b62e2e15164ea3b27
x64freebsd=db0d32900814cbc52b3372a1a27efe1468ded6cddc4f8a0d4b5265f0771d3d3d
x64openbsd=4adba371f327d6c6d0aa95c7ddd3cd9542f1eb0a9b97d8ff741de862d0a7c9fb
x64netbsd=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
x64musl=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
x64glibc=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
x64linux=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
x64elf=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
x64v1mac=4d8096870c66eccbbae5d7ea0902d0c0423756800da5623a4c8b68ea4a30aa5e
x64v1win=229e3f36218070c0dec070ec29a383d989dc097ff2d5285b62e2e15164ea3b27
x64v1mingw=229e3f36218070c0dec070ec29a383d989dc097ff2d5285b62e2e15164ea3b27
x64v1freebsd=db0d32900814cbc52b3372a1a27efe1468ded6cddc4f8a0d4b5265f0771d3d3d
x64v1openbsd=4adba371f327d6c6d0aa95c7ddd3cd9542f1eb0a9b97d8ff741de862d0a7c9fb
x64v1netbsd=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
x64v1musl=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
x64v1glibc=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
x64v1linux=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
x64v1elf=de4b08ba1b5344d8f8d52342973b2a3aa3cbbb752b03cdde6aa7106400f91318
arm64mac=f4096481eb5af759873a642799521d8bac92593725c963d7b75cc4469d124d35
arm64win=85390b289b631b069c6fe9907b349c084d5f84e685d6ce69948ab629bc45fab0
arm64mingw=85390b289b631b069c6fe9907b349c084d5f84e685d6ce69948ab629bc45fab0
arm64linux=2e62e9f1921eda9b4ae658428b018abf1c09a0c09fc69e26ec6934015a29c18f
arm64musl=2e62e9f1921eda9b4ae658428b018abf1c09a0c09fc69e26ec6934015a29c18f
arm64glibc=2e62e9f1921eda9b4ae658428b018abf1c09a0c09fc69e26ec6934015a29c18f
arm64v1win=85390b289b631b069c6fe9907b349c084d5f84e685d6ce69948ab629bc45fab0
arm64v1mingw=85390b289b631b069c6fe9907b349c084d5f84e685d6ce69948ab629bc45fab0
arm64v1linux=2e62e9f1921eda9b4ae658428b018abf1c09a0c09fc69e26ec6934015a29c18f
arm64v1musl=2e62e9f1921eda9b4ae658428b018abf1c09a0c09fc69e26ec6934015a29c18f
arm64v1glibc=2e62e9f1921eda9b4ae658428b018abf1c09a0c09fc69e26ec6934015a29c18f
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
