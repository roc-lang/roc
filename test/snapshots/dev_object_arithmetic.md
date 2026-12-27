# META
~~~ini
description=Integer arithmetic with I64 return type
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

main : I64
main = add(3, 4) * 2

add : I64, I64 -> I64
add = |a, b| a + b
~~~
## platform.roc
~~~roc
platform ""
    requires {} { main : I64 }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : I64
main_for_host = main
~~~
# MONO
~~~roc
# platform
main_for_host = <required>

# app
main = add(3, 4) * 2
add = |a, b| a + b

~~~
# DEV OUTPUT
~~~ini
x64mac=4c8f0c8ccc25ec47f986d97d196138f57005aea71b6ed8a78127c7e6b1289f4f
x64win=2b89c6eb0f5c019971ce378a9630183eabb1d5dbc8d023f13b57e46b7fff6601
x64mingw=2b89c6eb0f5c019971ce378a9630183eabb1d5dbc8d023f13b57e46b7fff6601
x64freebsd=f47a67a8a21c02046bc3f061bd3ab9894ca60abc785571c6bb48e4654bce1351
x64openbsd=80e4657c29b72be8d54a83fe0a709f6404f66e1d3b93f85fcf9c299f15839613
x64netbsd=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
x64musl=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
x64glibc=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
x64linux=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
x64elf=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
x64v1mac=4c8f0c8ccc25ec47f986d97d196138f57005aea71b6ed8a78127c7e6b1289f4f
x64v1win=2b89c6eb0f5c019971ce378a9630183eabb1d5dbc8d023f13b57e46b7fff6601
x64v1mingw=2b89c6eb0f5c019971ce378a9630183eabb1d5dbc8d023f13b57e46b7fff6601
x64v1freebsd=f47a67a8a21c02046bc3f061bd3ab9894ca60abc785571c6bb48e4654bce1351
x64v1openbsd=80e4657c29b72be8d54a83fe0a709f6404f66e1d3b93f85fcf9c299f15839613
x64v1netbsd=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
x64v1musl=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
x64v1glibc=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
x64v1linux=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
x64v1elf=0b16b6d8fad0ecaa71643b8ad762b4d17d63933d3d102c2b62160d5ad24fedea
arm64mac=4144fc268fbc8c68c7b750b47d67b6475bb711b5c32a9f20e16a7b72d67f1a7d
arm64win=86f8db7746f10e03adbcd62c240a1806ecd05f9e36869e59d3bec231171a446d
arm64mingw=86f8db7746f10e03adbcd62c240a1806ecd05f9e36869e59d3bec231171a446d
arm64linux=5a69805ef2ee73edd6256a45cf2250f086411a0de320a46358fd29b526e4325e
arm64musl=5a69805ef2ee73edd6256a45cf2250f086411a0de320a46358fd29b526e4325e
arm64glibc=5a69805ef2ee73edd6256a45cf2250f086411a0de320a46358fd29b526e4325e
arm64v1win=86f8db7746f10e03adbcd62c240a1806ecd05f9e36869e59d3bec231171a446d
arm64v1mingw=86f8db7746f10e03adbcd62c240a1806ecd05f9e36869e59d3bec231171a446d
arm64v1linux=5a69805ef2ee73edd6256a45cf2250f086411a0de320a46358fd29b526e4325e
arm64v1musl=5a69805ef2ee73edd6256a45cf2250f086411a0de320a46358fd29b526e4325e
arm64v1glibc=5a69805ef2ee73edd6256a45cf2250f086411a0de320a46358fd29b526e4325e
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
