# META
~~~ini
description=String interpolation and concatenation
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

greeting = "Hello"
name = "World"
main = "${greeting}, ${name}!"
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
greeting = "Hello"
name = "World"
main = {
	cinterp_0 = greeting
	cinterp_1 = name
	<interpolation>("", [cinterp_0, ", ", cinterp_1, "!"])
}

~~~
# DEV OUTPUT
~~~ini
x64mac=10147da4ecef21ae81dc1d716b33d6db6a348546528361268823ec50c6bb6c2e
x64win=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64mingw=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64freebsd=369623af532fbe8c2c3caa02d1c4b6eeeec069f004351ec4cda88c710fbf306b
x64openbsd=74b9abdd012e72daeb10011c9ac648d79c1869920b22b2f84b4473b40fb4daed
x64netbsd=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
x64musl=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
x64glibc=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
x64linux=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
x64elf=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
x64v1mac=10147da4ecef21ae81dc1d716b33d6db6a348546528361268823ec50c6bb6c2e
x64v1win=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64v1mingw=1575c4cb38d2aa6d7570c42896cae8c9578ad018d559442bd8da84a85d0561f7
x64v1freebsd=369623af532fbe8c2c3caa02d1c4b6eeeec069f004351ec4cda88c710fbf306b
x64v1openbsd=74b9abdd012e72daeb10011c9ac648d79c1869920b22b2f84b4473b40fb4daed
x64v1netbsd=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
x64v1musl=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
x64v1glibc=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
x64v1linux=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
x64v1elf=597cd987471891f7cb6c24cd1704f1582f196186fbc47517cee48cea54323517
arm64mac=734a0de9167aae33c896674f0872d499b0d658674e8b111276c6ea33bf4e79e3
arm64win=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64mingw=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64linux=400b1e98f23f495d8e1fa1228761449eab6699b1e5f75b31a4b3339764eb8277
arm64musl=400b1e98f23f495d8e1fa1228761449eab6699b1e5f75b31a4b3339764eb8277
arm64glibc=400b1e98f23f495d8e1fa1228761449eab6699b1e5f75b31a4b3339764eb8277
arm64v1win=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64v1mingw=ccaa8f0b05520fb92e891e98c15fa2623e8c2e668ccbcf0ecd999b83bcafe83c
arm64v1linux=400b1e98f23f495d8e1fa1228761449eab6699b1e5f75b31a4b3339764eb8277
arm64v1musl=400b1e98f23f495d8e1fa1228761449eab6699b1e5f75b31a4b3339764eb8277
arm64v1glibc=400b1e98f23f495d8e1fa1228761449eab6699b1e5f75b31a4b3339764eb8277
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
