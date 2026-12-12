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
x64mac=b87c35a8169ada3145fb6062760e60f08008645ababff15ddfc8059b2c9d9d2f
x64win=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64mingw=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64freebsd=a244d70b1f75ce0a2334a88116d9d2cd11f8ad82fe9c638f2e3467f2d136e4ea
x64openbsd=9cd9d65b9bc0cc4284e715bd55dd7ad6ec273c4cbcdf5ce3712ffff84ed5ac01
x64netbsd=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
x64musl=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
x64glibc=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
x64linux=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
x64elf=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
x64v1mac=b87c35a8169ada3145fb6062760e60f08008645ababff15ddfc8059b2c9d9d2f
x64v1win=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64v1mingw=9e004f4cd65a81026c20821f3160b370348286b70db0e74f7f8795b406462e93
x64v1freebsd=a244d70b1f75ce0a2334a88116d9d2cd11f8ad82fe9c638f2e3467f2d136e4ea
x64v1openbsd=9cd9d65b9bc0cc4284e715bd55dd7ad6ec273c4cbcdf5ce3712ffff84ed5ac01
x64v1netbsd=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
x64v1musl=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
x64v1glibc=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
x64v1linux=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
x64v1elf=fea2a597a77a151287852331ef883ffd703f3d042fa83ce36ca38355044baef8
arm64mac=9f0b0754d71fbffcb84e6abd636f0a0d48716ed01da274a26684cc77eaa2f99c
arm64win=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64mingw=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64linux=82df8aabdbd896a65195e31ebade27cc025bd1141ac347a432f0ce5c25131621
arm64musl=82df8aabdbd896a65195e31ebade27cc025bd1141ac347a432f0ce5c25131621
arm64glibc=82df8aabdbd896a65195e31ebade27cc025bd1141ac347a432f0ce5c25131621
arm64v1win=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64v1mingw=3235c1d49027b36a011941306948007b47a257e4752f32273ae72fa412624f31
arm64v1linux=82df8aabdbd896a65195e31ebade27cc025bd1141ac347a432f0ce5c25131621
arm64v1musl=82df8aabdbd896a65195e31ebade27cc025bd1141ac347a432f0ce5c25131621
arm64v1glibc=82df8aabdbd896a65195e31ebade27cc025bd1141ac347a432f0ce5c25131621
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
