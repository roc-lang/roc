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
x64mac=863df9f2ce930bdc9747f4a9508e8de6ea1903466a72f375c6203b612d81c17a
x64win=ed5d1d7c8ff06f9921cd259ed631bfabd3a8765a2eb7b528ebaec1d0387222a4
x64mingw=ed5d1d7c8ff06f9921cd259ed631bfabd3a8765a2eb7b528ebaec1d0387222a4
x64freebsd=924be825d06ccf75f91eadd3f96235a9f6438902521c6170d011ad1915e4f592
x64openbsd=22f0245d171b191c9d9efff4784c8f85302dbce3a062ed6e9850c31196cddb62
x64netbsd=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
x64musl=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
x64glibc=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
x64linux=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
x64elf=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
x64v1mac=863df9f2ce930bdc9747f4a9508e8de6ea1903466a72f375c6203b612d81c17a
x64v1win=ed5d1d7c8ff06f9921cd259ed631bfabd3a8765a2eb7b528ebaec1d0387222a4
x64v1mingw=ed5d1d7c8ff06f9921cd259ed631bfabd3a8765a2eb7b528ebaec1d0387222a4
x64v1freebsd=924be825d06ccf75f91eadd3f96235a9f6438902521c6170d011ad1915e4f592
x64v1openbsd=22f0245d171b191c9d9efff4784c8f85302dbce3a062ed6e9850c31196cddb62
x64v1netbsd=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
x64v1musl=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
x64v1glibc=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
x64v1linux=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
x64v1elf=a8927ce4a89bd5aa630615bd8c07d70fec389a65eaa8aaa81a6ffdf7e3c495b5
arm64mac=20d682d297781b2859a25570c3eee567f0591420469a4e405bbc5982112cdbc6
arm64win=32a083068a0833544ef89aa84c0404ead06112871332c2d5f2123a3a0cf1bf66
arm64mingw=32a083068a0833544ef89aa84c0404ead06112871332c2d5f2123a3a0cf1bf66
arm64linux=dad7929bbaf8fd6576a424e82c6452b9ef960e3715a406a7a826d039e49265b2
arm64musl=dad7929bbaf8fd6576a424e82c6452b9ef960e3715a406a7a826d039e49265b2
arm64glibc=dad7929bbaf8fd6576a424e82c6452b9ef960e3715a406a7a826d039e49265b2
arm64v1win=32a083068a0833544ef89aa84c0404ead06112871332c2d5f2123a3a0cf1bf66
arm64v1mingw=32a083068a0833544ef89aa84c0404ead06112871332c2d5f2123a3a0cf1bf66
arm64v1linux=dad7929bbaf8fd6576a424e82c6452b9ef960e3715a406a7a826d039e49265b2
arm64v1musl=dad7929bbaf8fd6576a424e82c6452b9ef960e3715a406a7a826d039e49265b2
arm64v1glibc=dad7929bbaf8fd6576a424e82c6452b9ef960e3715a406a7a826d039e49265b2
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
