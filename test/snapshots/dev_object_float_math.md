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
x64mac=61e9fa18da7fe238096fbd5016ee82111ab5faf28754f8020b13e40c15213cd8
x64win=0563332083f6c733227e17caae926206c0b3a8a1a5312d2df11b93597c54b709
x64mingw=0563332083f6c733227e17caae926206c0b3a8a1a5312d2df11b93597c54b709
x64freebsd=ff4faff430f19ac1783d712421b5e2dbd54dc370feb4ec816ef91c224e9c0c37
x64openbsd=f97af14434c77059ecd91597ce84564e669ab67eb9c6258ddc60d9a15c774e01
x64netbsd=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
x64musl=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
x64glibc=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
x64linux=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
x64elf=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
x64v1mac=61e9fa18da7fe238096fbd5016ee82111ab5faf28754f8020b13e40c15213cd8
x64v1win=0563332083f6c733227e17caae926206c0b3a8a1a5312d2df11b93597c54b709
x64v1mingw=0563332083f6c733227e17caae926206c0b3a8a1a5312d2df11b93597c54b709
x64v1freebsd=ff4faff430f19ac1783d712421b5e2dbd54dc370feb4ec816ef91c224e9c0c37
x64v1openbsd=f97af14434c77059ecd91597ce84564e669ab67eb9c6258ddc60d9a15c774e01
x64v1netbsd=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
x64v1musl=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
x64v1glibc=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
x64v1linux=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
x64v1elf=b326aacc94dbe5271a3e3415f66886b62a5f42d77ab5b62cce19a73f9dcc3c52
arm64mac=72d3b5d851140b029fc45a0fe6395c402ea40029cf1544af026c89a874f149a0
arm64win=d3896f0020f4425ae49344d12fc877a53b43d09146347f33578c3ee3fe0767da
arm64mingw=d3896f0020f4425ae49344d12fc877a53b43d09146347f33578c3ee3fe0767da
arm64linux=0186fd309de54ef1acd729776c5b80d2cb3f28260a2bd24eb8b0c2a947af6b62
arm64musl=0186fd309de54ef1acd729776c5b80d2cb3f28260a2bd24eb8b0c2a947af6b62
arm64glibc=0186fd309de54ef1acd729776c5b80d2cb3f28260a2bd24eb8b0c2a947af6b62
arm64v1win=d3896f0020f4425ae49344d12fc877a53b43d09146347f33578c3ee3fe0767da
arm64v1mingw=d3896f0020f4425ae49344d12fc877a53b43d09146347f33578c3ee3fe0767da
arm64v1linux=0186fd309de54ef1acd729776c5b80d2cb3f28260a2bd24eb8b0c2a947af6b62
arm64v1musl=0186fd309de54ef1acd729776c5b80d2cb3f28260a2bd24eb8b0c2a947af6b62
arm64v1glibc=0186fd309de54ef1acd729776c5b80d2cb3f28260a2bd24eb8b0c2a947af6b62
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
