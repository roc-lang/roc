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
x64mac=91395142a3ca891afeea577fce7da2cab66d52753f69afa027e97734a51dee4d
x64win=fb934ada191fe187b1889e35e8a6c618627e89376aa4315be1e1e74e25a04611
x64mingw=fb934ada191fe187b1889e35e8a6c618627e89376aa4315be1e1e74e25a04611
x64freebsd=4aa7a8ab8f23bfd8970dade3edfd14f1a4867d4613317858d99cc2f78f2294f8
x64openbsd=a81e98d66c146870375bdea05f2f42d4b732f1ddda417da0da9d30a5ef552d8f
x64netbsd=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
x64musl=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
x64glibc=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
x64linux=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
x64elf=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
x64v1mac=91395142a3ca891afeea577fce7da2cab66d52753f69afa027e97734a51dee4d
x64v1win=fb934ada191fe187b1889e35e8a6c618627e89376aa4315be1e1e74e25a04611
x64v1mingw=fb934ada191fe187b1889e35e8a6c618627e89376aa4315be1e1e74e25a04611
x64v1freebsd=4aa7a8ab8f23bfd8970dade3edfd14f1a4867d4613317858d99cc2f78f2294f8
x64v1openbsd=a81e98d66c146870375bdea05f2f42d4b732f1ddda417da0da9d30a5ef552d8f
x64v1netbsd=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
x64v1musl=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
x64v1glibc=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
x64v1linux=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
x64v1elf=bcb0c2b78773dfa956ad554e17f6e285cfc3febbd7538c65b37c117fd8899c15
arm64mac=d959b007d945c0230fe2a07558ecf002116f6134efa8db3669fa5b731ccc2235
arm64win=3d8b1a7ffca133c37729aa75b48aee4dbf651c774968492a155cbeca8e949d01
arm64mingw=3d8b1a7ffca133c37729aa75b48aee4dbf651c774968492a155cbeca8e949d01
arm64linux=1bb413659c4596901392f055fa45d85a92708c07871c537afab5f5d641b44f04
arm64musl=1bb413659c4596901392f055fa45d85a92708c07871c537afab5f5d641b44f04
arm64glibc=1bb413659c4596901392f055fa45d85a92708c07871c537afab5f5d641b44f04
arm64v1win=3d8b1a7ffca133c37729aa75b48aee4dbf651c774968492a155cbeca8e949d01
arm64v1mingw=3d8b1a7ffca133c37729aa75b48aee4dbf651c774968492a155cbeca8e949d01
arm64v1linux=1bb413659c4596901392f055fa45d85a92708c07871c537afab5f5d641b44f04
arm64v1musl=1bb413659c4596901392f055fa45d85a92708c07871c537afab5f5d641b44f04
arm64v1glibc=1bb413659c4596901392f055fa45d85a92708c07871c537afab5f5d641b44f04
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
