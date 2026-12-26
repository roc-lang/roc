# META
~~~ini
description=F32/F64 arithmetic, comparisons, and F64 to I64 conversion in host-called functions
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

main : F64, F32, I64 -> I64
main = |x, y, n| {
    scaled = x * 2.5 - I64.to_f64(n) / 3.0
    narrowed = F32.to_f64(y * 1.5 + 0.25)
    total = if scaled > narrowed { scaled - narrowed } else { narrowed + scaled }
    F64.to_i64_wrap(total)
}
~~~
## platform.roc
~~~roc
platform ""
    requires {} { main : F64, F32, I64 -> I64 }
    exposes []
    packages {}
    provides { "roc_main": main_for_host }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

main_for_host : F64, F32, I64 -> I64
main_for_host = main
~~~
# MONO
~~~roc
# platform
main_for_host = <required>

# app
main = |x, y, n| {
	scaled = x * 2.5 - to_f64(n) / 3
	narrowed = to_f64(y * 1.5 + 0.25)
	total = if (scaled > narrowed) {
		scaled - narrowed
	} else {
		narrowed + scaled
	}
	to_i64_wrap(total)
}

~~~
# DEV OUTPUT
~~~ini
x64mac=36039372e3d796f6ead995f68bf906ade7990d2cefab5278dd664a2c2138b9e6
x64win=4aad3e8b67263d5e885a1eaf8cf662d1fc2a2b95e3714c1700a096e7c593c4b2
x64mingw=4aad3e8b67263d5e885a1eaf8cf662d1fc2a2b95e3714c1700a096e7c593c4b2
x64freebsd=49f1ee0eda6887d2c16fe33bafb99ad83de10bb94da3d7b17c18e2603afcf393
x64openbsd=b25527521e0906047307ba88f4d09a723c5d1389c0c4f5223d60ba8b7883f8eb
x64netbsd=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
x64musl=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
x64glibc=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
x64linux=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
x64elf=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
x64v1mac=36039372e3d796f6ead995f68bf906ade7990d2cefab5278dd664a2c2138b9e6
x64v1win=4aad3e8b67263d5e885a1eaf8cf662d1fc2a2b95e3714c1700a096e7c593c4b2
x64v1mingw=4aad3e8b67263d5e885a1eaf8cf662d1fc2a2b95e3714c1700a096e7c593c4b2
x64v1freebsd=49f1ee0eda6887d2c16fe33bafb99ad83de10bb94da3d7b17c18e2603afcf393
x64v1openbsd=b25527521e0906047307ba88f4d09a723c5d1389c0c4f5223d60ba8b7883f8eb
x64v1netbsd=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
x64v1musl=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
x64v1glibc=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
x64v1linux=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
x64v1elf=a18291a9f8991754454524d5ec29823d21fcda11530e90a88390643c805fe819
arm64mac=06efa36e2b414fb59ad2b7b2855734042ce69446a9190196ebdaad9d6f6921eb
arm64win=6fec328a5e8e46e3d90a4f8895f3940683bb18782b1a12af1c80741ab1863c5c
arm64mingw=6fec328a5e8e46e3d90a4f8895f3940683bb18782b1a12af1c80741ab1863c5c
arm64linux=9f62035942957065d38b52ae6e5cb7fb8787668df502684990e933c4d5c9b076
arm64musl=9f62035942957065d38b52ae6e5cb7fb8787668df502684990e933c4d5c9b076
arm64glibc=9f62035942957065d38b52ae6e5cb7fb8787668df502684990e933c4d5c9b076
arm64v1win=6fec328a5e8e46e3d90a4f8895f3940683bb18782b1a12af1c80741ab1863c5c
arm64v1mingw=6fec328a5e8e46e3d90a4f8895f3940683bb18782b1a12af1c80741ab1863c5c
arm64v1linux=9f62035942957065d38b52ae6e5cb7fb8787668df502684990e933c4d5c9b076
arm64v1musl=9f62035942957065d38b52ae6e5cb7fb8787668df502684990e933c4d5c9b076
arm64v1glibc=9f62035942957065d38b52ae6e5cb7fb8787668df502684990e933c4d5c9b076
arm32linux=a0aebb1af4e076c6ad61cdcf3d0c6f2835a6b96fda912687ecb0cf2f4246f4e6
arm32musl=a0aebb1af4e076c6ad61cdcf3d0c6f2835a6b96fda912687ecb0cf2f4246f4e6
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
