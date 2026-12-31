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
x64mac=f303026d6c2a06f7dd44633e9f0a39abde85cb78f9634d382dba54fba598309d
x64win=b3aa0539e6ed4d479bb1f4b36410f82668a4eda336f117679eca0461ea6b920c
x64mingw=b3aa0539e6ed4d479bb1f4b36410f82668a4eda336f117679eca0461ea6b920c
x64freebsd=4fa2e88aa7c4c8cd3865474d1b04dcebb9ce07ad9c6f41fbc02902ca5b6e34ae
x64openbsd=e4e8e19f4a962de2e39437974d9accf6129b9dc2c263e638aa2dbd3d552e8c0e
x64netbsd=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
x64musl=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
x64glibc=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
x64linux=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
x64elf=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
x64v1mac=f303026d6c2a06f7dd44633e9f0a39abde85cb78f9634d382dba54fba598309d
x64v1win=b3aa0539e6ed4d479bb1f4b36410f82668a4eda336f117679eca0461ea6b920c
x64v1mingw=b3aa0539e6ed4d479bb1f4b36410f82668a4eda336f117679eca0461ea6b920c
x64v1freebsd=4fa2e88aa7c4c8cd3865474d1b04dcebb9ce07ad9c6f41fbc02902ca5b6e34ae
x64v1openbsd=e4e8e19f4a962de2e39437974d9accf6129b9dc2c263e638aa2dbd3d552e8c0e
x64v1netbsd=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
x64v1musl=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
x64v1glibc=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
x64v1linux=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
x64v1elf=97d59c1a63c9b549884222a77db579e724a176d103bb26aebd8a7321cb0bf8db
arm64mac=52942788acaea0953566befff55c4da0476cdd7d9d5eebb899bee3a9f10e0fd3
arm64win=be65fad878f5f1321d6c7b800846066175be08ac759fd959b201451a1f43b9d5
arm64mingw=be65fad878f5f1321d6c7b800846066175be08ac759fd959b201451a1f43b9d5
arm64linux=ecc5f06f241f08310555e4767a2878720aa9416450126802d3759b5b9645489f
arm64musl=ecc5f06f241f08310555e4767a2878720aa9416450126802d3759b5b9645489f
arm64glibc=ecc5f06f241f08310555e4767a2878720aa9416450126802d3759b5b9645489f
arm64v1win=be65fad878f5f1321d6c7b800846066175be08ac759fd959b201451a1f43b9d5
arm64v1mingw=be65fad878f5f1321d6c7b800846066175be08ac759fd959b201451a1f43b9d5
arm64v1linux=ecc5f06f241f08310555e4767a2878720aa9416450126802d3759b5b9645489f
arm64v1musl=ecc5f06f241f08310555e4767a2878720aa9416450126802d3759b5b9645489f
arm64v1glibc=ecc5f06f241f08310555e4767a2878720aa9416450126802d3759b5b9645489f
arm32linux=427fe25fb553ef170f72718a073c5f5cbd68b905a5d68d10c7a636e5dbe56068
arm32musl=427fe25fb553ef170f72718a073c5f5cbd68b905a5d68d10c7a636e5dbe56068
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
