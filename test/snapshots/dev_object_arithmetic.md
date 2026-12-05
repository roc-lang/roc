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
x64freebsd=4fe1382e0d3a67465b9955bc8dc361fe2fb06b0967674fb6ecc4f9d6f1b33690
x64openbsd=237509463eced50e462c0b659d5be1189687638fa44b93c68a6714fe394c4309
x64netbsd=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
x64musl=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
x64glibc=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
x64linux=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
x64elf=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
x64v1mac=595e14b82e6b617ad0e5adf4cfdc4ca1e1960a0fc7dcf1c93af67adac3fdb308
x64v1win=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64v1mingw=798f2c679b2b15ba6f4802ad9c98fd16084bcd96732f208345fe7d11c7956314
x64v1freebsd=4fe1382e0d3a67465b9955bc8dc361fe2fb06b0967674fb6ecc4f9d6f1b33690
x64v1openbsd=237509463eced50e462c0b659d5be1189687638fa44b93c68a6714fe394c4309
x64v1netbsd=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
x64v1musl=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
x64v1glibc=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
x64v1linux=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
x64v1elf=ff89bfcc4605269bd59994aced543bccfcc32567c406dcd01e99432f34cd98e3
arm64mac=02029cc1dab6892da8d13524b015e2d2f86dad781ed1805bc0696d472b2c55b4
arm64win=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64mingw=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64linux=0c32c809c1449cc1fa45c0fe8fd509b623c7b7b42489fee1f5aeea30a5944df4
arm64musl=0c32c809c1449cc1fa45c0fe8fd509b623c7b7b42489fee1f5aeea30a5944df4
arm64glibc=0c32c809c1449cc1fa45c0fe8fd509b623c7b7b42489fee1f5aeea30a5944df4
arm64v1win=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64v1mingw=5e6eb30e6419f7efed5e13f4391aec3839a2781fab96b9783f899fe6ebb1bb11
arm64v1linux=0c32c809c1449cc1fa45c0fe8fd509b623c7b7b42489fee1f5aeea30a5944df4
arm64v1musl=0c32c809c1449cc1fa45c0fe8fd509b623c7b7b42489fee1f5aeea30a5944df4
arm64v1glibc=0c32c809c1449cc1fa45c0fe8fd509b623c7b7b42489fee1f5aeea30a5944df4
arm32linux=770ca4bd87d2d37365bb405a94c43e74966889254077ab79c27ad75885c3998f
arm32musl=770ca4bd87d2d37365bb405a94c43e74966889254077ab79c27ad75885c3998f
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
