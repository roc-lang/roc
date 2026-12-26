# META
~~~ini
description=Integer arithmetic with I64 return type
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

main : I64
main = add(3, 4) * 2

add : I64, I64 -> I64
add = |a, b| a + b
~~~
## platform.roc
~~~roc
platform ""
    requires {} { main : I64 }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : I64
main_for_host = main
~~~
# MONO
~~~roc
# platform
main_for_host = <required>

# app
main = add(3, 4) * 2
add = |a, b| a + b

~~~
# DEV OUTPUT
~~~ini
x64mac=85d7c643c8cd3039098d2cc20550e76dfa7f912545e8d707b2aafa9496ca7aa6
x64win=89ccabf0cfba991ef180d6b0be4f36455b8b9ba8314bbc3d9603f0a3ecd8c43f
x64mingw=89ccabf0cfba991ef180d6b0be4f36455b8b9ba8314bbc3d9603f0a3ecd8c43f
x64freebsd=a0524616920fe7cbff5dbf8898cdb427bb2d2d41072f4e27df29073d26f5a66c
x64openbsd=92cceaa18d7beeac58cb3fe86b1f208135682ab9a29e009264116069e82342c5
x64netbsd=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
x64musl=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
x64glibc=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
x64linux=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
x64elf=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
x64v1mac=85d7c643c8cd3039098d2cc20550e76dfa7f912545e8d707b2aafa9496ca7aa6
x64v1win=89ccabf0cfba991ef180d6b0be4f36455b8b9ba8314bbc3d9603f0a3ecd8c43f
x64v1mingw=89ccabf0cfba991ef180d6b0be4f36455b8b9ba8314bbc3d9603f0a3ecd8c43f
x64v1freebsd=a0524616920fe7cbff5dbf8898cdb427bb2d2d41072f4e27df29073d26f5a66c
x64v1openbsd=92cceaa18d7beeac58cb3fe86b1f208135682ab9a29e009264116069e82342c5
x64v1netbsd=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
x64v1musl=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
x64v1glibc=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
x64v1linux=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
x64v1elf=f064acf1d26b0992bf45210df23f7b56455a1d68aa5a0c4a7da23e9fae890dcd
arm64mac=7d248ca2afd8037ea76ab0b500502a1a7f20b24874e42f7f1f99ecb615da31d4
arm64win=08148391ad8eb8ec3698604a5945f1100672078218e9916697e7439173e679e0
arm64mingw=08148391ad8eb8ec3698604a5945f1100672078218e9916697e7439173e679e0
arm64linux=c8f60c05da0f990739845b92733216a75de367df9e9fbc07301ca8425f89ec07
arm64musl=c8f60c05da0f990739845b92733216a75de367df9e9fbc07301ca8425f89ec07
arm64glibc=c8f60c05da0f990739845b92733216a75de367df9e9fbc07301ca8425f89ec07
arm64v1win=08148391ad8eb8ec3698604a5945f1100672078218e9916697e7439173e679e0
arm64v1mingw=08148391ad8eb8ec3698604a5945f1100672078218e9916697e7439173e679e0
arm64v1linux=c8f60c05da0f990739845b92733216a75de367df9e9fbc07301ca8425f89ec07
arm64v1musl=c8f60c05da0f990739845b92733216a75de367df9e9fbc07301ca8425f89ec07
arm64v1glibc=c8f60c05da0f990739845b92733216a75de367df9e9fbc07301ca8425f89ec07
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
