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
x64freebsd=ffd0538efb541f46ca1033476bb7581f7d9879d71386e7f530ad7dddecad667b
x64openbsd=97a8ad2eb96592df9c2298004db0edc7dd80ef44cab1dc0108f2db8650778696
x64netbsd=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
x64musl=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
x64glibc=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
x64linux=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
x64elf=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
x64v1mac=9eddb37c45b5be6b9344a8dbb0dc209e66d7bdf84d2741ecc26d9e87850781e0
x64v1win=ed68f8e8d690468c1a1cba3ec53631850e279658e1258890e38a79bba5fb57ba
x64v1mingw=ed68f8e8d690468c1a1cba3ec53631850e279658e1258890e38a79bba5fb57ba
x64v1freebsd=ffd0538efb541f46ca1033476bb7581f7d9879d71386e7f530ad7dddecad667b
x64v1openbsd=97a8ad2eb96592df9c2298004db0edc7dd80ef44cab1dc0108f2db8650778696
x64v1netbsd=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
x64v1musl=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
x64v1glibc=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
x64v1linux=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
x64v1elf=ee0c191e72d3be3d481bde8985892f01ebcd90b68f0e6a788f61784c45145c2f
arm64mac=26f9e768731ed0d4b3ec81f01f3003ffcaf82f5682cebabc8803cba1bf329cfd
arm64win=312f114b6dec7620dd4486339455e4d586e3a498c940d26800a835d084f8f125
arm64mingw=312f114b6dec7620dd4486339455e4d586e3a498c940d26800a835d084f8f125
arm64linux=b17a420b84063efac3e0a2cc6f5244eb2f0e173ebc7fee43a6efca5ec6899f2a
arm64musl=b17a420b84063efac3e0a2cc6f5244eb2f0e173ebc7fee43a6efca5ec6899f2a
arm64glibc=b17a420b84063efac3e0a2cc6f5244eb2f0e173ebc7fee43a6efca5ec6899f2a
arm64v1win=312f114b6dec7620dd4486339455e4d586e3a498c940d26800a835d084f8f125
arm64v1mingw=312f114b6dec7620dd4486339455e4d586e3a498c940d26800a835d084f8f125
arm64v1linux=b17a420b84063efac3e0a2cc6f5244eb2f0e173ebc7fee43a6efca5ec6899f2a
arm64v1musl=b17a420b84063efac3e0a2cc6f5244eb2f0e173ebc7fee43a6efca5ec6899f2a
arm64v1glibc=b17a420b84063efac3e0a2cc6f5244eb2f0e173ebc7fee43a6efca5ec6899f2a
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
