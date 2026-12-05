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
x64freebsd=e78f45ba28cfd6c0ca4750caa8a9bc3afb6c125f10a84cf6de9e4915cbb32efc
x64openbsd=58873aa0b6ab593a9d0bb4442309c1d37762302de039271f47f94e9399bc7356
x64netbsd=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
x64musl=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
x64glibc=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
x64linux=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
x64elf=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
x64v1mac=7add5f8261ffe3fbd13b0f0aee966e6c21cce5e104c713ad437f3a23253f20fd
x64v1win=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64v1mingw=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64v1freebsd=e78f45ba28cfd6c0ca4750caa8a9bc3afb6c125f10a84cf6de9e4915cbb32efc
x64v1openbsd=58873aa0b6ab593a9d0bb4442309c1d37762302de039271f47f94e9399bc7356
x64v1netbsd=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
x64v1musl=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
x64v1glibc=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
x64v1linux=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
x64v1elf=5540234fe37d03691e21e983a9ed6bd3e248ff7b0a616fc6f360340d78d5c099
arm64mac=e734e52286a837ab66bc62273219248cd15b03e07541e5d42979ab2fac07b1b7
arm64win=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64mingw=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64linux=a380d76ccba742cf852937efb6b5b89f552459d0f5dd9e6e47695329ff44f8b7
arm64musl=a380d76ccba742cf852937efb6b5b89f552459d0f5dd9e6e47695329ff44f8b7
arm64glibc=a380d76ccba742cf852937efb6b5b89f552459d0f5dd9e6e47695329ff44f8b7
arm64v1win=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64v1mingw=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64v1linux=a380d76ccba742cf852937efb6b5b89f552459d0f5dd9e6e47695329ff44f8b7
arm64v1musl=a380d76ccba742cf852937efb6b5b89f552459d0f5dd9e6e47695329ff44f8b7
arm64v1glibc=a380d76ccba742cf852937efb6b5b89f552459d0f5dd9e6e47695329ff44f8b7
arm32linux=45245153fc3974d1cc24aecb1ff8559487af2f0db91382a886c4e28449c7dcb0
arm32musl=45245153fc3974d1cc24aecb1ff8559487af2f0db91382a886c4e28449c7dcb0
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
