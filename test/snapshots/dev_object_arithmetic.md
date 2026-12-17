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
x64mac=595e14b82e6b617ad0e5adf4cfdc4ca1e1960a0fc7dcf1c93af67adac3fdb308
x64win=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64mingw=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64freebsd=f5a1efba51f8b0f954fdec2b93f3b86c1a50e850dc181fc273704e260839ecf8
x64openbsd=75079c25eb7fc6025d6dd9c48876763c96aa304c54fee677b9d0ed1e0e11e184
x64netbsd=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
x64musl=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
x64glibc=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
x64linux=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
x64elf=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
x64v1mac=595e14b82e6b617ad0e5adf4cfdc4ca1e1960a0fc7dcf1c93af67adac3fdb308
x64v1win=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64v1mingw=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64v1freebsd=f5a1efba51f8b0f954fdec2b93f3b86c1a50e850dc181fc273704e260839ecf8
x64v1openbsd=75079c25eb7fc6025d6dd9c48876763c96aa304c54fee677b9d0ed1e0e11e184
x64v1netbsd=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
x64v1musl=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
x64v1glibc=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
x64v1linux=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
x64v1elf=a9ae5104b63517b8e9b7875487c7fae5ff3de14b5ba4b5389dabaf61b008ff1d
arm64mac=02029cc1dab6892da8d13524b015e2d2f86dad781ed1805bc0696d472b2c55b4
arm64win=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64mingw=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64linux=0e329a63bdb3a107bed34f25d26a5227bc82c25c623d93770430a254f9230cc1
arm64musl=0e329a63bdb3a107bed34f25d26a5227bc82c25c623d93770430a254f9230cc1
arm64glibc=0e329a63bdb3a107bed34f25d26a5227bc82c25c623d93770430a254f9230cc1
arm64v1win=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64v1mingw=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64v1linux=0e329a63bdb3a107bed34f25d26a5227bc82c25c623d93770430a254f9230cc1
arm64v1musl=0e329a63bdb3a107bed34f25d26a5227bc82c25c623d93770430a254f9230cc1
arm64v1glibc=0e329a63bdb3a107bed34f25d26a5227bc82c25c623d93770430a254f9230cc1
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
