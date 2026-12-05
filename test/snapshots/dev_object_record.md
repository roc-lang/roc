# META
~~~ini
description=Multiple provides entries with two entrypoints
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [name, score] { pf: platform "./platform.roc" }

name = "Alice"

score : I64
score = 42
~~~
## platform.roc
~~~roc
platform ""
    requires {} { name : Str, score : I64 }
    exposes []
    packages {}
    provides { "roc_name": name_for_host, "roc_score": score_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

name_for_host : Str
name_for_host = name

score_for_host : I64
score_for_host = score
~~~
# MONO
~~~roc
# platform
name_for_host = <required>
score_for_host = <required>

# app
name = "Alice"
score = 42

~~~
# DEV OUTPUT
~~~ini
x64mac=9eddb37c45b5be6b9344a8dbb0dc209e66d7bdf84d2741ecc26d9e87850781e0
x64win=ed68f8e8d690468c1a1cba3ec53631850e279658e1258890e38a79bba5fb57ba
x64mingw=ed68f8e8d690468c1a1cba3ec53631850e279658e1258890e38a79bba5fb57ba
x64freebsd=e3a1e0183428de902e5296c97f0fe1a9fd194fdaba1932a4090743fb12f2008e
x64openbsd=0d3684b7c2e8fb4b18409fe9da66d9f06f23a763756d065b7cfefe30e469b2f4
x64netbsd=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
x64musl=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
x64glibc=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
x64linux=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
x64elf=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
x64v1mac=9eddb37c45b5be6b9344a8dbb0dc209e66d7bdf84d2741ecc26d9e87850781e0
x64v1win=ed68f8e8d690468c1a1cba3ec53631850e279658e1258890e38a79bba5fb57ba
x64v1mingw=ed68f8e8d690468c1a1cba3ec53631850e279658e1258890e38a79bba5fb57ba
x64v1freebsd=e3a1e0183428de902e5296c97f0fe1a9fd194fdaba1932a4090743fb12f2008e
x64v1openbsd=0d3684b7c2e8fb4b18409fe9da66d9f06f23a763756d065b7cfefe30e469b2f4
x64v1netbsd=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
x64v1musl=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
x64v1glibc=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
x64v1linux=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
x64v1elf=3ad43fd8d3230cdd27a2183d6d7bb7321640cc40701c3e9fa87acf7c0969ce28
arm64mac=26f9e768731ed0d4b3ec81f01f3003ffcaf82f5682cebabc8803cba1bf329cfd
arm64win=312f114b6dec7620dd4486339455e4d586e3a498c940d26800a835d084f8f125
arm64mingw=312f114b6dec7620dd4486339455e4d586e3a498c940d26800a835d084f8f125
arm64linux=683ecf4f1840606a2a8d5e3b7388ff86455d5e19f27f43342a155ae28f809e81
arm64musl=683ecf4f1840606a2a8d5e3b7388ff86455d5e19f27f43342a155ae28f809e81
arm64glibc=683ecf4f1840606a2a8d5e3b7388ff86455d5e19f27f43342a155ae28f809e81
arm64v1win=312f114b6dec7620dd4486339455e4d586e3a498c940d26800a835d084f8f125
arm64v1mingw=312f114b6dec7620dd4486339455e4d586e3a498c940d26800a835d084f8f125
arm64v1linux=683ecf4f1840606a2a8d5e3b7388ff86455d5e19f27f43342a155ae28f809e81
arm64v1musl=683ecf4f1840606a2a8d5e3b7388ff86455d5e19f27f43342a155ae28f809e81
arm64v1glibc=683ecf4f1840606a2a8d5e3b7388ff86455d5e19f27f43342a155ae28f809e81
arm32linux=a9cfe100f14588dea50bbb74ce21348ddd1fbbaa513bce9e6e7e896e0668bd5b
arm32musl=a9cfe100f14588dea50bbb74ce21348ddd1fbbaa513bce9e6e7e896e0668bd5b
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
