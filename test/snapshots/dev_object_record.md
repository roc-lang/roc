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
x64mac=5268cb7a69e4b35e3a5de19b2c3dc63bfa20c1391c573790cd2eb5392c343633
x64win=331a4fd243de944e1991a197ccdc8d9225fb0587d3166e0e23f847af91aaca38
x64mingw=331a4fd243de944e1991a197ccdc8d9225fb0587d3166e0e23f847af91aaca38
x64freebsd=ef216b02853bd181f7cb781098ba9abaf554fd6f33a3f26999960f0c287ac1b6
x64openbsd=03b6a491b2906a10a630528ab67de8ec979d0e78e32b90cd41b971c214834520
x64netbsd=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
x64musl=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
x64glibc=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
x64linux=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
x64elf=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
x64v1mac=5268cb7a69e4b35e3a5de19b2c3dc63bfa20c1391c573790cd2eb5392c343633
x64v1win=331a4fd243de944e1991a197ccdc8d9225fb0587d3166e0e23f847af91aaca38
x64v1mingw=331a4fd243de944e1991a197ccdc8d9225fb0587d3166e0e23f847af91aaca38
x64v1freebsd=ef216b02853bd181f7cb781098ba9abaf554fd6f33a3f26999960f0c287ac1b6
x64v1openbsd=03b6a491b2906a10a630528ab67de8ec979d0e78e32b90cd41b971c214834520
x64v1netbsd=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
x64v1musl=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
x64v1glibc=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
x64v1linux=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
x64v1elf=e1af418b5f2cd05db2ff70868f4cadf36c833916aa239641dbe15c240ec18a4e
arm64mac=4bc3f6019696ec87b856636dcddb6c6861b09321333780b2bb6ff999442fae99
arm64win=8ebaf9e2b116a572d1930caa9598675fa6ac6efc0dc5939c6c05c4fd10b28c8a
arm64mingw=8ebaf9e2b116a572d1930caa9598675fa6ac6efc0dc5939c6c05c4fd10b28c8a
arm64linux=58ee1ec9093ba873cfbc41058aab77fd68c35502c32d569935eb81ef1c08559c
arm64musl=58ee1ec9093ba873cfbc41058aab77fd68c35502c32d569935eb81ef1c08559c
arm64glibc=58ee1ec9093ba873cfbc41058aab77fd68c35502c32d569935eb81ef1c08559c
arm64v1win=8ebaf9e2b116a572d1930caa9598675fa6ac6efc0dc5939c6c05c4fd10b28c8a
arm64v1mingw=8ebaf9e2b116a572d1930caa9598675fa6ac6efc0dc5939c6c05c4fd10b28c8a
arm64v1linux=58ee1ec9093ba873cfbc41058aab77fd68c35502c32d569935eb81ef1c08559c
arm64v1musl=58ee1ec9093ba873cfbc41058aab77fd68c35502c32d569935eb81ef1c08559c
arm64v1glibc=58ee1ec9093ba873cfbc41058aab77fd68c35502c32d569935eb81ef1c08559c
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
