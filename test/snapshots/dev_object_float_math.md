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
x64mac=6eb1e9f32efc4a3647f7f86c50c4d75d45e75fa19d3200f51972737c7dd68f4c
x64win=815b94eab35781631d2ef11f06bd8db5269882280b80de879e072e578fab8012
x64mingw=815b94eab35781631d2ef11f06bd8db5269882280b80de879e072e578fab8012
x64freebsd=dee81dadba10a3e6ad1fcfc68aca8146b5f08003164c2efe138d5cb2f2464698
x64openbsd=47a6d93c2d25413f0d3cc0bfaa18c2d216903466851b68ca41df7d255b4953ac
x64netbsd=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
x64musl=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
x64glibc=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
x64linux=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
x64elf=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
x64v1mac=6eb1e9f32efc4a3647f7f86c50c4d75d45e75fa19d3200f51972737c7dd68f4c
x64v1win=815b94eab35781631d2ef11f06bd8db5269882280b80de879e072e578fab8012
x64v1mingw=815b94eab35781631d2ef11f06bd8db5269882280b80de879e072e578fab8012
x64v1freebsd=dee81dadba10a3e6ad1fcfc68aca8146b5f08003164c2efe138d5cb2f2464698
x64v1openbsd=47a6d93c2d25413f0d3cc0bfaa18c2d216903466851b68ca41df7d255b4953ac
x64v1netbsd=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
x64v1musl=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
x64v1glibc=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
x64v1linux=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
x64v1elf=e16627e6d04d49de5d0d0b67153ea1ef5319d6ce7ede4b60c5a258afd23b6627
arm64mac=5796dbf7f4b14a6997456fb701c4e55a93254d6c57005ef6a1ceb221ded4b732
arm64win=73dfe58cdd2ede57e7362c99421cc0c61f0e5289764e258212bc1519f8954a01
arm64mingw=73dfe58cdd2ede57e7362c99421cc0c61f0e5289764e258212bc1519f8954a01
arm64linux=958d62420dcd8f9a78194665161eb9f528f93ec177e8e811d10d5b123969e75d
arm64musl=958d62420dcd8f9a78194665161eb9f528f93ec177e8e811d10d5b123969e75d
arm64glibc=958d62420dcd8f9a78194665161eb9f528f93ec177e8e811d10d5b123969e75d
arm64v1win=73dfe58cdd2ede57e7362c99421cc0c61f0e5289764e258212bc1519f8954a01
arm64v1mingw=73dfe58cdd2ede57e7362c99421cc0c61f0e5289764e258212bc1519f8954a01
arm64v1linux=958d62420dcd8f9a78194665161eb9f528f93ec177e8e811d10d5b123969e75d
arm64v1musl=958d62420dcd8f9a78194665161eb9f528f93ec177e8e811d10d5b123969e75d
arm64v1glibc=958d62420dcd8f9a78194665161eb9f528f93ec177e8e811d10d5b123969e75d
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
