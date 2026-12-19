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
x64mac=87d3434d08f20a687d5b8f1eced15aa08b2750ca541414d57868d7acc0c495c0
x64win=53b9c231db287282689f2dd5db145f867dbbcecfcb9b5caeab6ffe27f06e31e5
x64mingw=53b9c231db287282689f2dd5db145f867dbbcecfcb9b5caeab6ffe27f06e31e5
x64freebsd=e5737f752dd989b8f9e3d4bc8e1679ad2b1ee66e009fbabd1569ca5a0aca3a5c
x64openbsd=b322b3ab4e6c84eecca7e06d09f4d221f0b663db99c39f3186e382e19b59c114
x64netbsd=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
x64musl=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
x64glibc=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
x64linux=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
x64elf=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
x64v1mac=87d3434d08f20a687d5b8f1eced15aa08b2750ca541414d57868d7acc0c495c0
x64v1win=53b9c231db287282689f2dd5db145f867dbbcecfcb9b5caeab6ffe27f06e31e5
x64v1mingw=53b9c231db287282689f2dd5db145f867dbbcecfcb9b5caeab6ffe27f06e31e5
x64v1freebsd=e5737f752dd989b8f9e3d4bc8e1679ad2b1ee66e009fbabd1569ca5a0aca3a5c
x64v1openbsd=b322b3ab4e6c84eecca7e06d09f4d221f0b663db99c39f3186e382e19b59c114
x64v1netbsd=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
x64v1musl=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
x64v1glibc=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
x64v1linux=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
x64v1elf=e74f917811e94969d3bd159262cc13bc4e0642eab4912b4f53fe216996551923
arm64mac=8d14d68832a5f8a6e39c188ac74cff027ef8734865b26d3de2e9634ac59f78f5
arm64win=35bdfc836487489a99fab7a48c72f6c566bf9d6c2047e4932ef4eeedb8979f72
arm64mingw=35bdfc836487489a99fab7a48c72f6c566bf9d6c2047e4932ef4eeedb8979f72
arm64linux=9a3ba8c6e61cf4f3698b84ffd21ee24e5e9f88ca65c5ad38b78fc285d8db675e
arm64musl=9a3ba8c6e61cf4f3698b84ffd21ee24e5e9f88ca65c5ad38b78fc285d8db675e
arm64glibc=9a3ba8c6e61cf4f3698b84ffd21ee24e5e9f88ca65c5ad38b78fc285d8db675e
arm64v1win=35bdfc836487489a99fab7a48c72f6c566bf9d6c2047e4932ef4eeedb8979f72
arm64v1mingw=35bdfc836487489a99fab7a48c72f6c566bf9d6c2047e4932ef4eeedb8979f72
arm64v1linux=9a3ba8c6e61cf4f3698b84ffd21ee24e5e9f88ca65c5ad38b78fc285d8db675e
arm64v1musl=9a3ba8c6e61cf4f3698b84ffd21ee24e5e9f88ca65c5ad38b78fc285d8db675e
arm64v1glibc=9a3ba8c6e61cf4f3698b84ffd21ee24e5e9f88ca65c5ad38b78fc285d8db675e
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
