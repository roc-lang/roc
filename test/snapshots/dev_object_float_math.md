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
x64mac=0b46be02e45a3c04b0495660f89a4765c345cdef8706a4c9e680126e69c80a51
x64win=85fa81675812fb0ecf42a2e654843703225bd702715211df07466bfa9456c7a1
x64mingw=85fa81675812fb0ecf42a2e654843703225bd702715211df07466bfa9456c7a1
x64freebsd=f0f22cdf43d716f2b29e9da86debe59dfd8eb29cfc0925449a871b39298d34bf
x64openbsd=3aa53dec6c2361da6d3e6191ed5a5c846e2cc1a083a6041bd0044cb2a56dd264
x64netbsd=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
x64musl=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
x64glibc=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
x64linux=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
x64elf=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
x64v1mac=0b46be02e45a3c04b0495660f89a4765c345cdef8706a4c9e680126e69c80a51
x64v1win=85fa81675812fb0ecf42a2e654843703225bd702715211df07466bfa9456c7a1
x64v1mingw=85fa81675812fb0ecf42a2e654843703225bd702715211df07466bfa9456c7a1
x64v1freebsd=f0f22cdf43d716f2b29e9da86debe59dfd8eb29cfc0925449a871b39298d34bf
x64v1openbsd=3aa53dec6c2361da6d3e6191ed5a5c846e2cc1a083a6041bd0044cb2a56dd264
x64v1netbsd=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
x64v1musl=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
x64v1glibc=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
x64v1linux=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
x64v1elf=e47a68afdf6670e49ec5d57db89e2b8dfa95d74b9cf5a69defa60c66c5c4b719
arm64mac=a5bfc5d04e4bd3470fe175675fb9393101d201b0a4aae474b7b6371287152485
arm64win=62971035700ed674fa5c018492d100b3ee796a379c478793d671fce4ede1dfb9
arm64mingw=62971035700ed674fa5c018492d100b3ee796a379c478793d671fce4ede1dfb9
arm64linux=aea1d5975467823820dcf03a3cb33c8b5d1778a4d1876d729c4b7c3986fcda86
arm64musl=aea1d5975467823820dcf03a3cb33c8b5d1778a4d1876d729c4b7c3986fcda86
arm64glibc=aea1d5975467823820dcf03a3cb33c8b5d1778a4d1876d729c4b7c3986fcda86
arm64v1win=62971035700ed674fa5c018492d100b3ee796a379c478793d671fce4ede1dfb9
arm64v1mingw=62971035700ed674fa5c018492d100b3ee796a379c478793d671fce4ede1dfb9
arm64v1linux=aea1d5975467823820dcf03a3cb33c8b5d1778a4d1876d729c4b7c3986fcda86
arm64v1musl=aea1d5975467823820dcf03a3cb33c8b5d1778a4d1876d729c4b7c3986fcda86
arm64v1glibc=aea1d5975467823820dcf03a3cb33c8b5d1778a4d1876d729c4b7c3986fcda86
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
