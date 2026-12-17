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
x64mac=7add5f8261ffe3fbd13b0f0aee966e6c21cce5e104c713ad437f3a23253f20fd
x64win=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64mingw=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64freebsd=782e4c43f1f5134b6ea29c0ce6fee6081e95ee788f754e74c18c75886d3253d7
x64openbsd=6da8d0b9f3df6de96f984e2702fca4ce97d506998e9e491a0155f6c001324561
x64netbsd=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
x64musl=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
x64glibc=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
x64linux=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
x64elf=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
x64v1mac=7add5f8261ffe3fbd13b0f0aee966e6c21cce5e104c713ad437f3a23253f20fd
x64v1win=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64v1mingw=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64v1freebsd=782e4c43f1f5134b6ea29c0ce6fee6081e95ee788f754e74c18c75886d3253d7
x64v1openbsd=6da8d0b9f3df6de96f984e2702fca4ce97d506998e9e491a0155f6c001324561
x64v1netbsd=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
x64v1musl=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
x64v1glibc=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
x64v1linux=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
x64v1elf=e0939f16caec59bdc8cf1e9c3959c2bfdeb731b9e6a5d21d277fb75093b4e2cd
arm64mac=e734e52286a837ab66bc62273219248cd15b03e07541e5d42979ab2fac07b1b7
arm64win=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64mingw=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64linux=9d89af1527773b4ff5219919e978ea9e1383b19f8bf143201db905889e9b7d25
arm64musl=9d89af1527773b4ff5219919e978ea9e1383b19f8bf143201db905889e9b7d25
arm64glibc=9d89af1527773b4ff5219919e978ea9e1383b19f8bf143201db905889e9b7d25
arm64v1win=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64v1mingw=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64v1linux=9d89af1527773b4ff5219919e978ea9e1383b19f8bf143201db905889e9b7d25
arm64v1musl=9d89af1527773b4ff5219919e978ea9e1383b19f8bf143201db905889e9b7d25
arm64v1glibc=9d89af1527773b4ff5219919e978ea9e1383b19f8bf143201db905889e9b7d25
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
