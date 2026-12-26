# META
~~~ini
description=Type mod import with multi-mod compilation
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

import Color

main = Color.to_str(Color.red({}))
~~~
## Color.roc
~~~roc
Color := [Red, Green, Blue].{
    red : {} -> Color
    red = |{}| Red

    green : {} -> Color
    green = |{}| Green

    blue : {} -> Color
    blue = |{}| Blue

    to_str : Color -> Str
    to_str = |color|
        match color {
            Red => "red"
            Green => "green"
            Blue => "blue"
        }
}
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

# Color
Color.red = |{}| Red
Color.green = |{}| Green
Color.blue = |{}| Blue
Color.to_str = |color| match color {
	Red => "red"
	Green => "green"
	Blue => "blue"
}

# app
main = to_str(red({}))

~~~
# DEV OUTPUT
~~~ini
x64mac=48d0f5355087e9dfde23972ae8ac3bd0304910b147333c371f796e8f5ebe12ae
x64win=bc2db4db7e9628162beb40533de265da225ea56df15e5ab134a446f41c1777d8
x64mingw=bc2db4db7e9628162beb40533de265da225ea56df15e5ab134a446f41c1777d8
x64freebsd=2c4d14dafccc0224b7f7fcbf90b296317e958f5e20175990c33be56f4069595b
x64openbsd=e2db42fcd450b495e03af433ec0482072ec098ba3c55ee1bf88a1b0772f4e946
x64netbsd=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
x64musl=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
x64glibc=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
x64linux=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
x64elf=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
x64v1mac=48d0f5355087e9dfde23972ae8ac3bd0304910b147333c371f796e8f5ebe12ae
x64v1win=bc2db4db7e9628162beb40533de265da225ea56df15e5ab134a446f41c1777d8
x64v1mingw=bc2db4db7e9628162beb40533de265da225ea56df15e5ab134a446f41c1777d8
x64v1freebsd=2c4d14dafccc0224b7f7fcbf90b296317e958f5e20175990c33be56f4069595b
x64v1openbsd=e2db42fcd450b495e03af433ec0482072ec098ba3c55ee1bf88a1b0772f4e946
x64v1netbsd=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
x64v1musl=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
x64v1glibc=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
x64v1linux=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
x64v1elf=6265e743fe7b921e39afda62310a58792176d8c80b1714bce629eb258ed0bc8f
arm64mac=7412d6c949a3e442850df52197bafbfdde5848f90bd6dbb9c353cc89c129e11a
arm64win=c50f933e274a0dbb2e78a8dfe42a67b5c32f135cf0768f7823a8d603f9c51f50
arm64mingw=c50f933e274a0dbb2e78a8dfe42a67b5c32f135cf0768f7823a8d603f9c51f50
arm64linux=d4c19346a55c58cd3745d9a5b25d75bd581a624cc0e9dd038136aa8b8d1280ad
arm64musl=d4c19346a55c58cd3745d9a5b25d75bd581a624cc0e9dd038136aa8b8d1280ad
arm64glibc=d4c19346a55c58cd3745d9a5b25d75bd581a624cc0e9dd038136aa8b8d1280ad
arm64v1win=c50f933e274a0dbb2e78a8dfe42a67b5c32f135cf0768f7823a8d603f9c51f50
arm64v1mingw=c50f933e274a0dbb2e78a8dfe42a67b5c32f135cf0768f7823a8d603f9c51f50
arm64v1linux=d4c19346a55c58cd3745d9a5b25d75bd581a624cc0e9dd038136aa8b8d1280ad
arm64v1musl=d4c19346a55c58cd3745d9a5b25d75bd581a624cc0e9dd038136aa8b8d1280ad
arm64v1glibc=d4c19346a55c58cd3745d9a5b25d75bd581a624cc0e9dd038136aa8b8d1280ad
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
