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
x64mac=7286541561c19bc18c150f5e0d18248e674b4ecebf17655102903b215c782c46
x64win=73a528ca13ba42893f8f8d68c0297dc32044e4c327a9f936bf85b65b670bbd75
x64mingw=73a528ca13ba42893f8f8d68c0297dc32044e4c327a9f936bf85b65b670bbd75
x64freebsd=717fa74cc436dc91b4875af32aff1a5b83d358bba90f3c4eb5790625cb6747bb
x64openbsd=a0abf60deee3488e3c35efd7ad58c2aa4d979090ce2ea05f29b9ba4c5f3f27e3
x64netbsd=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
x64musl=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
x64glibc=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
x64linux=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
x64elf=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
x64v1mac=7286541561c19bc18c150f5e0d18248e674b4ecebf17655102903b215c782c46
x64v1win=73a528ca13ba42893f8f8d68c0297dc32044e4c327a9f936bf85b65b670bbd75
x64v1mingw=73a528ca13ba42893f8f8d68c0297dc32044e4c327a9f936bf85b65b670bbd75
x64v1freebsd=717fa74cc436dc91b4875af32aff1a5b83d358bba90f3c4eb5790625cb6747bb
x64v1openbsd=a0abf60deee3488e3c35efd7ad58c2aa4d979090ce2ea05f29b9ba4c5f3f27e3
x64v1netbsd=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
x64v1musl=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
x64v1glibc=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
x64v1linux=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
x64v1elf=fa0659e19a926fd1e06e18d0edac14a1367b7fce226a5c2859e8807deafe3c9c
arm64mac=1b46f9f212bf806d2f6a201175685f78ccdf4810c1bae8d6d02a8e74a86e7289
arm64win=36e6fb4ad7e52ea09be99bb1269cdcd273d50d005f5d935c313e21d43b100912
arm64mingw=36e6fb4ad7e52ea09be99bb1269cdcd273d50d005f5d935c313e21d43b100912
arm64linux=a421bc95be3f29b3e9e9e39346f41a19e46771b4fd0a08c4ed92b815ad6152b3
arm64musl=a421bc95be3f29b3e9e9e39346f41a19e46771b4fd0a08c4ed92b815ad6152b3
arm64glibc=a421bc95be3f29b3e9e9e39346f41a19e46771b4fd0a08c4ed92b815ad6152b3
arm64v1win=36e6fb4ad7e52ea09be99bb1269cdcd273d50d005f5d935c313e21d43b100912
arm64v1mingw=36e6fb4ad7e52ea09be99bb1269cdcd273d50d005f5d935c313e21d43b100912
arm64v1linux=a421bc95be3f29b3e9e9e39346f41a19e46771b4fd0a08c4ed92b815ad6152b3
arm64v1musl=a421bc95be3f29b3e9e9e39346f41a19e46771b4fd0a08c4ed92b815ad6152b3
arm64v1glibc=a421bc95be3f29b3e9e9e39346f41a19e46771b4fd0a08c4ed92b815ad6152b3
arm32linux=430d9e710f2c617eb63bea5e693dfbb473d909773a6845d2c35bdb8eebf47aa8
arm32musl=430d9e710f2c617eb63bea5e693dfbb473d909773a6845d2c35bdb8eebf47aa8
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
