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
x64mac=44b3dfe7b57f05924df2efc72cb3b164d3eaf9327cb15aed3a68bc14373ded63
x64win=4538ac772789984f9cba209348c8d046b38253b7a2e10f5c1b0bc5b43f931d0b
x64mingw=4538ac772789984f9cba209348c8d046b38253b7a2e10f5c1b0bc5b43f931d0b
x64freebsd=dda7af7899b1cb83e470c5c59fcecd0f688c276306024572b0b7fd4c8fa838e1
x64openbsd=53f49b0241030172dc2216dadca2cf691d8f8f1c087a7b2757fcb1f1880ffb1a
x64netbsd=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
x64musl=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
x64glibc=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
x64linux=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
x64elf=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
x64v1mac=44b3dfe7b57f05924df2efc72cb3b164d3eaf9327cb15aed3a68bc14373ded63
x64v1win=4538ac772789984f9cba209348c8d046b38253b7a2e10f5c1b0bc5b43f931d0b
x64v1mingw=4538ac772789984f9cba209348c8d046b38253b7a2e10f5c1b0bc5b43f931d0b
x64v1freebsd=dda7af7899b1cb83e470c5c59fcecd0f688c276306024572b0b7fd4c8fa838e1
x64v1openbsd=53f49b0241030172dc2216dadca2cf691d8f8f1c087a7b2757fcb1f1880ffb1a
x64v1netbsd=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
x64v1musl=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
x64v1glibc=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
x64v1linux=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
x64v1elf=b4dfbc072ea1b246fc25c45227772076164dafc3660f29c3ac354205156284ce
arm64mac=fc590056566915b19448f4fc4f3489bdd1c40a287c87b6ca50f5f21a4b068abd
arm64win=28afc7218b3261f24db070cdd7f9cd55ee792fb63dfd6996a534bf131f392de6
arm64mingw=28afc7218b3261f24db070cdd7f9cd55ee792fb63dfd6996a534bf131f392de6
arm64linux=6277a6b96852b4813e58a15fcbe3a49158c789c3113be5b34ae11edb8c3a857a
arm64musl=6277a6b96852b4813e58a15fcbe3a49158c789c3113be5b34ae11edb8c3a857a
arm64glibc=6277a6b96852b4813e58a15fcbe3a49158c789c3113be5b34ae11edb8c3a857a
arm64v1win=28afc7218b3261f24db070cdd7f9cd55ee792fb63dfd6996a534bf131f392de6
arm64v1mingw=28afc7218b3261f24db070cdd7f9cd55ee792fb63dfd6996a534bf131f392de6
arm64v1linux=6277a6b96852b4813e58a15fcbe3a49158c789c3113be5b34ae11edb8c3a857a
arm64v1musl=6277a6b96852b4813e58a15fcbe3a49158c789c3113be5b34ae11edb8c3a857a
arm64v1glibc=6277a6b96852b4813e58a15fcbe3a49158c789c3113be5b34ae11edb8c3a857a
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
