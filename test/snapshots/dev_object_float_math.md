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
x64mac=9d5ce3c549abfd763b5e232b973a40bf6fa99c2f4eccbcac3692d526289dae26
x64win=0ef752a7e48d500fa52351b1c3e5cd4ce3f039823a00da6cb6db2ee09c98c76d
x64mingw=0ef752a7e48d500fa52351b1c3e5cd4ce3f039823a00da6cb6db2ee09c98c76d
x64freebsd=0db2ec218840ed366480e14f4d94d388402710e624136419b9a4b97c8993721d
x64openbsd=fe5efc5391a3bdee802b3806d3736a94198bb2843691da0d1254312fc7b8f5b3
x64netbsd=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
x64musl=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
x64glibc=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
x64linux=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
x64elf=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
x64v1mac=9d5ce3c549abfd763b5e232b973a40bf6fa99c2f4eccbcac3692d526289dae26
x64v1win=0ef752a7e48d500fa52351b1c3e5cd4ce3f039823a00da6cb6db2ee09c98c76d
x64v1mingw=0ef752a7e48d500fa52351b1c3e5cd4ce3f039823a00da6cb6db2ee09c98c76d
x64v1freebsd=0db2ec218840ed366480e14f4d94d388402710e624136419b9a4b97c8993721d
x64v1openbsd=fe5efc5391a3bdee802b3806d3736a94198bb2843691da0d1254312fc7b8f5b3
x64v1netbsd=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
x64v1musl=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
x64v1glibc=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
x64v1linux=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
x64v1elf=967f6191ed5996e22a03b5a3b20056c6737ff8a7caafccdb217493ff85072d6a
arm64mac=e508d95f82f2cdc04f504349877bb889844feb6435a08e7910e874ef280abf3f
arm64win=cb41dfc4aaed358265f79300875cde2160e60c26f8a985179f20b39c2c90e6d0
arm64mingw=cb41dfc4aaed358265f79300875cde2160e60c26f8a985179f20b39c2c90e6d0
arm64linux=4d673ac12ff19cca126cc2787553449e013f6e16ee8b05feba089af57bcded3a
arm64musl=4d673ac12ff19cca126cc2787553449e013f6e16ee8b05feba089af57bcded3a
arm64glibc=4d673ac12ff19cca126cc2787553449e013f6e16ee8b05feba089af57bcded3a
arm64v1win=cb41dfc4aaed358265f79300875cde2160e60c26f8a985179f20b39c2c90e6d0
arm64v1mingw=cb41dfc4aaed358265f79300875cde2160e60c26f8a985179f20b39c2c90e6d0
arm64v1linux=4d673ac12ff19cca126cc2787553449e013f6e16ee8b05feba089af57bcded3a
arm64v1musl=4d673ac12ff19cca126cc2787553449e013f6e16ee8b05feba089af57bcded3a
arm64v1glibc=4d673ac12ff19cca126cc2787553449e013f6e16ee8b05feba089af57bcded3a
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
