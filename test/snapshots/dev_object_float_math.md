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
x64mac=a6498cd82f0d004fe4460a60b8e26cdf42914806dc12aaa91052a70ea56d36a2
x64win=10fdc7955cf2327e0aa3dcebdb59257d1809cf741197f8b8cabee0712b10e203
x64mingw=10fdc7955cf2327e0aa3dcebdb59257d1809cf741197f8b8cabee0712b10e203
x64freebsd=ffe9677ecc9f082a01297986c2b734564f57957fbfaf2adb58c47daac84674ae
x64openbsd=825ad3af1523d127f0c8b34cd7203d176f26f8fef7e06f54a1f7a8a2334d1aab
x64netbsd=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
x64musl=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
x64glibc=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
x64linux=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
x64elf=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
x64v1mac=a6498cd82f0d004fe4460a60b8e26cdf42914806dc12aaa91052a70ea56d36a2
x64v1win=10fdc7955cf2327e0aa3dcebdb59257d1809cf741197f8b8cabee0712b10e203
x64v1mingw=10fdc7955cf2327e0aa3dcebdb59257d1809cf741197f8b8cabee0712b10e203
x64v1freebsd=ffe9677ecc9f082a01297986c2b734564f57957fbfaf2adb58c47daac84674ae
x64v1openbsd=825ad3af1523d127f0c8b34cd7203d176f26f8fef7e06f54a1f7a8a2334d1aab
x64v1netbsd=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
x64v1musl=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
x64v1glibc=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
x64v1linux=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
x64v1elf=abd2d711e57bd702bec47d07811b4f458e3d0634a0dc3bd93947b0d5bf6e2ca4
arm64mac=b01a1b3ad172e380e401a290d5760956fb970fa33a01575b0e6fd4249fcde884
arm64win=f352b9c732b19da5c92f4794415b4ff6d8e1abf5bc458191d345e7d6b7569a08
arm64mingw=f352b9c732b19da5c92f4794415b4ff6d8e1abf5bc458191d345e7d6b7569a08
arm64linux=bd1eaee138332d7bb76df5137460028e73589f0e824239b813d3dc2923230b46
arm64musl=bd1eaee138332d7bb76df5137460028e73589f0e824239b813d3dc2923230b46
arm64glibc=bd1eaee138332d7bb76df5137460028e73589f0e824239b813d3dc2923230b46
arm64v1win=f352b9c732b19da5c92f4794415b4ff6d8e1abf5bc458191d345e7d6b7569a08
arm64v1mingw=f352b9c732b19da5c92f4794415b4ff6d8e1abf5bc458191d345e7d6b7569a08
arm64v1linux=bd1eaee138332d7bb76df5137460028e73589f0e824239b813d3dc2923230b46
arm64v1musl=bd1eaee138332d7bb76df5137460028e73589f0e824239b813d3dc2923230b46
arm64v1glibc=bd1eaee138332d7bb76df5137460028e73589f0e824239b813d3dc2923230b46
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
