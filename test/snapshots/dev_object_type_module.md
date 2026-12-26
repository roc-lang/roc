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
x64mac=934261b970cf3f5591b0a9c5d22103bf18adba886a68377cc8a1af375304a70a
x64win=5f85387dcd9368b1363bd834697dbaeae06e18b64715c1cbec5bf5d35847a46e
x64mingw=5f85387dcd9368b1363bd834697dbaeae06e18b64715c1cbec5bf5d35847a46e
x64freebsd=95bedaa695551a30713ba9fb323bc8d6efbe3c24b8a11ec24bbced1ea31605dd
x64openbsd=8f87aea6b7353cf333c88b5b056f4c6f797d37cc0110ff22aca76f8e26ac444d
x64netbsd=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
x64musl=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
x64glibc=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
x64linux=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
x64elf=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
x64v1mac=934261b970cf3f5591b0a9c5d22103bf18adba886a68377cc8a1af375304a70a
x64v1win=5f85387dcd9368b1363bd834697dbaeae06e18b64715c1cbec5bf5d35847a46e
x64v1mingw=5f85387dcd9368b1363bd834697dbaeae06e18b64715c1cbec5bf5d35847a46e
x64v1freebsd=95bedaa695551a30713ba9fb323bc8d6efbe3c24b8a11ec24bbced1ea31605dd
x64v1openbsd=8f87aea6b7353cf333c88b5b056f4c6f797d37cc0110ff22aca76f8e26ac444d
x64v1netbsd=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
x64v1musl=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
x64v1glibc=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
x64v1linux=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
x64v1elf=50fc025a2ecbb5d3cc99599fed433267a53439c8bfa0e3ad7586b436dc2835d2
arm64mac=e672a26fc39fcb2d6726b29e7897d58b2d270e218c38d26ab1445a026b56032f
arm64win=95d36d7ac9ddb006284553b740c1965fc1b03a2eb0299dc8f4f14c568759bcaa
arm64mingw=95d36d7ac9ddb006284553b740c1965fc1b03a2eb0299dc8f4f14c568759bcaa
arm64linux=80a8c690eeeddbb87ccf5fb80da83212dec4d86a2024e1a71f3edc6e125511f0
arm64musl=80a8c690eeeddbb87ccf5fb80da83212dec4d86a2024e1a71f3edc6e125511f0
arm64glibc=80a8c690eeeddbb87ccf5fb80da83212dec4d86a2024e1a71f3edc6e125511f0
arm64v1win=95d36d7ac9ddb006284553b740c1965fc1b03a2eb0299dc8f4f14c568759bcaa
arm64v1mingw=95d36d7ac9ddb006284553b740c1965fc1b03a2eb0299dc8f4f14c568759bcaa
arm64v1linux=80a8c690eeeddbb87ccf5fb80da83212dec4d86a2024e1a71f3edc6e125511f0
arm64v1musl=80a8c690eeeddbb87ccf5fb80da83212dec4d86a2024e1a71f3edc6e125511f0
arm64v1glibc=80a8c690eeeddbb87ccf5fb80da83212dec4d86a2024e1a71f3edc6e125511f0
arm32linux=20614f53dc61b08b5f7c74cc65e8dcd9501a4739e55f049150ca861e265309e9
arm32musl=20614f53dc61b08b5f7c74cc65e8dcd9501a4739e55f049150ca861e265309e9
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
