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
x64mac=9351652f51cd5bb2a1c6bf7a922cb6c556c663f5ac52d8fd1175caf5ae634c7f
x64win=4fb54824b4a3f4a1f132830e81f1388a2eadf93126fa21c230619236e1d2ede5
x64mingw=4fb54824b4a3f4a1f132830e81f1388a2eadf93126fa21c230619236e1d2ede5
x64freebsd=7c778256f89e1234e94f1692e5bc19c30d99b11d09f216426c0ae8b7c67b08d3
x64openbsd=0c63ab8a242b50369d6146826122f2c886c04ca69754edc505e0abcdaf898e38
x64netbsd=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
x64musl=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
x64glibc=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
x64linux=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
x64elf=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
x64v1mac=9351652f51cd5bb2a1c6bf7a922cb6c556c663f5ac52d8fd1175caf5ae634c7f
x64v1win=4fb54824b4a3f4a1f132830e81f1388a2eadf93126fa21c230619236e1d2ede5
x64v1mingw=4fb54824b4a3f4a1f132830e81f1388a2eadf93126fa21c230619236e1d2ede5
x64v1freebsd=7c778256f89e1234e94f1692e5bc19c30d99b11d09f216426c0ae8b7c67b08d3
x64v1openbsd=0c63ab8a242b50369d6146826122f2c886c04ca69754edc505e0abcdaf898e38
x64v1netbsd=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
x64v1musl=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
x64v1glibc=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
x64v1linux=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
x64v1elf=2f0397ae10cf6953b143f129a3f41b685eb309f85657a2b3576327b8af8b5aad
arm64mac=ab720082987ac444b8d65587bc148a081d0d2b119869dadb8ee5bc629480abd8
arm64win=e580c82ad9bbcf0234b0ae23f841d462521b167e751410ad02b512b5be0bb0c2
arm64mingw=e580c82ad9bbcf0234b0ae23f841d462521b167e751410ad02b512b5be0bb0c2
arm64linux=9cad5b3cca55cc532ae4e3e114d3c970afa84c414ee3457d38365603c40cff62
arm64musl=9cad5b3cca55cc532ae4e3e114d3c970afa84c414ee3457d38365603c40cff62
arm64glibc=9cad5b3cca55cc532ae4e3e114d3c970afa84c414ee3457d38365603c40cff62
arm64v1win=e580c82ad9bbcf0234b0ae23f841d462521b167e751410ad02b512b5be0bb0c2
arm64v1mingw=e580c82ad9bbcf0234b0ae23f841d462521b167e751410ad02b512b5be0bb0c2
arm64v1linux=9cad5b3cca55cc532ae4e3e114d3c970afa84c414ee3457d38365603c40cff62
arm64v1musl=9cad5b3cca55cc532ae4e3e114d3c970afa84c414ee3457d38365603c40cff62
arm64v1glibc=9cad5b3cca55cc532ae4e3e114d3c970afa84c414ee3457d38365603c40cff62
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
