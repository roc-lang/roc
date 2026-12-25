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
x64mac=be006dcdfde15a195e00c19d42d2fa1388820fbc49dd4051130528cf7caec808
x64win=91ef01a4b3feaf93d61e478164a775de1471c00861f327c19cda732ebc14a344
x64mingw=91ef01a4b3feaf93d61e478164a775de1471c00861f327c19cda732ebc14a344
x64freebsd=43f1742b257100f28f90d600fa2cb5df59087279a4f4babba60588ad2f98f4ed
x64openbsd=f499beee6798eb8b0724f808532760552c424516385c795c53e857e1d4833e77
x64netbsd=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
x64musl=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
x64glibc=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
x64linux=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
x64elf=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
x64v1mac=be006dcdfde15a195e00c19d42d2fa1388820fbc49dd4051130528cf7caec808
x64v1win=91ef01a4b3feaf93d61e478164a775de1471c00861f327c19cda732ebc14a344
x64v1mingw=91ef01a4b3feaf93d61e478164a775de1471c00861f327c19cda732ebc14a344
x64v1freebsd=43f1742b257100f28f90d600fa2cb5df59087279a4f4babba60588ad2f98f4ed
x64v1openbsd=f499beee6798eb8b0724f808532760552c424516385c795c53e857e1d4833e77
x64v1netbsd=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
x64v1musl=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
x64v1glibc=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
x64v1linux=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
x64v1elf=712faa3009f8a502d46059397fdbc286b48b643f1ec9dbe4a45cb574de5f302b
arm64mac=59384d1893ff4fa79008f33bfe89b71c7498232d56098d1c5e59069b3b8fdc80
arm64win=f75117343d238821ec4e21d8deffc49a5db658942be33eb9b3bda2428e7ad5d6
arm64mingw=f75117343d238821ec4e21d8deffc49a5db658942be33eb9b3bda2428e7ad5d6
arm64linux=b3280643fd847f09ea647b7b8ae7e32788a632827a3de4865ed28163db877713
arm64musl=b3280643fd847f09ea647b7b8ae7e32788a632827a3de4865ed28163db877713
arm64glibc=b3280643fd847f09ea647b7b8ae7e32788a632827a3de4865ed28163db877713
arm64v1win=f75117343d238821ec4e21d8deffc49a5db658942be33eb9b3bda2428e7ad5d6
arm64v1mingw=f75117343d238821ec4e21d8deffc49a5db658942be33eb9b3bda2428e7ad5d6
arm64v1linux=b3280643fd847f09ea647b7b8ae7e32788a632827a3de4865ed28163db877713
arm64v1musl=b3280643fd847f09ea647b7b8ae7e32788a632827a3de4865ed28163db877713
arm64v1glibc=b3280643fd847f09ea647b7b8ae7e32788a632827a3de4865ed28163db877713
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
