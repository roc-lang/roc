# META
~~~ini
description=Tag unions and pattern matching
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

Color : [Red, Green, Blue]

to_str : Color -> Str
to_str = |color|
    match color {
        Red => "red"
        Green => "green"
        Blue => "blue"
    }

main = to_str(Red)
~~~
## platform.roc
~~~roc
platform ""
    requires {} { main : Str }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : Str
main_for_host = main
~~~
# MONO
~~~roc
# platform
main_for_host = <required>

# app
to_str = |color| match color {
	Red => "red"
	Green => "green"
	Blue => "blue"
}
main = to_str(Red)

~~~
# DEV OUTPUT
~~~ini
x64mac=a8674fbca4f140e842d599ec708bc701e8decae5745f2a28de79961d00ce7832
x64win=45b54793cd354a3d30294f5106210a8dda71e8cfba8f04ba9e17c9cf0f196c2a
x64mingw=45b54793cd354a3d30294f5106210a8dda71e8cfba8f04ba9e17c9cf0f196c2a
x64freebsd=6f92e319948ce41e568bfde1c4166a9fe098e18fda153b14f288c0f5c6584cff
x64openbsd=f79f9caedf6c3bab81e696caa707b0c02c1f4a2222e55e88438ec7f429a01338
x64netbsd=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
x64musl=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
x64glibc=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
x64linux=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
x64elf=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
x64v1mac=a8674fbca4f140e842d599ec708bc701e8decae5745f2a28de79961d00ce7832
x64v1win=45b54793cd354a3d30294f5106210a8dda71e8cfba8f04ba9e17c9cf0f196c2a
x64v1mingw=45b54793cd354a3d30294f5106210a8dda71e8cfba8f04ba9e17c9cf0f196c2a
x64v1freebsd=6f92e319948ce41e568bfde1c4166a9fe098e18fda153b14f288c0f5c6584cff
x64v1openbsd=f79f9caedf6c3bab81e696caa707b0c02c1f4a2222e55e88438ec7f429a01338
x64v1netbsd=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
x64v1musl=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
x64v1glibc=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
x64v1linux=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
x64v1elf=f754c017d2a694cae869265fe1075c5365f25159b83c385eeca789d38d4107df
arm64mac=57ab246382c421082fd5eb27016862dc2c95c4d83aff4caa8169b4c214a4712d
arm64win=1fd7af3eb9b056ec3aec6cf78db80b9d73209ea40ae66b1f49c9ace9cd9cf01f
arm64mingw=1fd7af3eb9b056ec3aec6cf78db80b9d73209ea40ae66b1f49c9ace9cd9cf01f
arm64linux=32a5a322248f4134933592d600257f7ecbb9b6c6beb125d9177a95e2120b936e
arm64musl=32a5a322248f4134933592d600257f7ecbb9b6c6beb125d9177a95e2120b936e
arm64glibc=32a5a322248f4134933592d600257f7ecbb9b6c6beb125d9177a95e2120b936e
arm64v1win=1fd7af3eb9b056ec3aec6cf78db80b9d73209ea40ae66b1f49c9ace9cd9cf01f
arm64v1mingw=1fd7af3eb9b056ec3aec6cf78db80b9d73209ea40ae66b1f49c9ace9cd9cf01f
arm64v1linux=32a5a322248f4134933592d600257f7ecbb9b6c6beb125d9177a95e2120b936e
arm64v1musl=32a5a322248f4134933592d600257f7ecbb9b6c6beb125d9177a95e2120b936e
arm64v1glibc=32a5a322248f4134933592d600257f7ecbb9b6c6beb125d9177a95e2120b936e
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
