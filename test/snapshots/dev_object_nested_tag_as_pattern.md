# META
~~~ini
description=Nested tag matching through as-pattern wrapper
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [main] { pf: platform "./platform.roc" }

Error : [Exit(I64), NotFound]
Result : [Ok(I64), Err(Error)]

extract_code : Result -> I64
extract_code = |result|
    match result {
        Ok(n) => n
        Err(Exit(code) as inner) =>
            match inner {
                Exit(_) => code
                _ => -2
            }
        Err(_) => -1
    }

main = Str.inspect(extract_code(Err(Exit(42))))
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
extract_code = |result| match result {
	Ok(n) => n
	Err(Exit(code) as inner) => match Exit(code) as inner {
		Exit(_) => code
		_ => -2
	}
	Err(_) => -1
}
main = inspect(extract_code(Err(Exit(42))))

~~~
# DEV OUTPUT
~~~ini
x64mac=de9a2d4745a9d35bca973783d138c4c0f97fb4460bec426cc4f0ef0505607096
x64win=3ed5e3e06cfb7e57a2f0c061d8b0919323f50132b301fac25fa242a9a7746889
x64mingw=3ed5e3e06cfb7e57a2f0c061d8b0919323f50132b301fac25fa242a9a7746889
x64freebsd=bf04a3e1cab8441e47963ebc7a7abf01292974b8b864195b8cd331813c0f13ff
x64openbsd=7ed4e15dc98d5b89667c7216eaef1a27c5a2fde66ccccddc566cd9eb3211588c
x64netbsd=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
x64musl=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
x64glibc=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
x64linux=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
x64elf=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
x64v1mac=de9a2d4745a9d35bca973783d138c4c0f97fb4460bec426cc4f0ef0505607096
x64v1win=3ed5e3e06cfb7e57a2f0c061d8b0919323f50132b301fac25fa242a9a7746889
x64v1mingw=3ed5e3e06cfb7e57a2f0c061d8b0919323f50132b301fac25fa242a9a7746889
x64v1freebsd=bf04a3e1cab8441e47963ebc7a7abf01292974b8b864195b8cd331813c0f13ff
x64v1openbsd=7ed4e15dc98d5b89667c7216eaef1a27c5a2fde66ccccddc566cd9eb3211588c
x64v1netbsd=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
x64v1musl=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
x64v1glibc=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
x64v1linux=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
x64v1elf=9edaf0dad3033aa93aa00971b14ae9aebd1e10b710f3961df964734b09ef346d
arm64mac=f72e609cf3403a8e998337810aa95872c5bfc9fd76aa97af9b21f5f1b08d7cf0
arm64win=eb39d17d702145f31f2f6289d05cc57dc2e19ec71c01b7148ab49c9b8859c8ea
arm64mingw=eb39d17d702145f31f2f6289d05cc57dc2e19ec71c01b7148ab49c9b8859c8ea
arm64linux=92d94b21a8de1c69119dd120a93ef1a23adeb4ff3e217821508d9fc490005993
arm64musl=92d94b21a8de1c69119dd120a93ef1a23adeb4ff3e217821508d9fc490005993
arm64glibc=92d94b21a8de1c69119dd120a93ef1a23adeb4ff3e217821508d9fc490005993
arm64v1win=eb39d17d702145f31f2f6289d05cc57dc2e19ec71c01b7148ab49c9b8859c8ea
arm64v1mingw=eb39d17d702145f31f2f6289d05cc57dc2e19ec71c01b7148ab49c9b8859c8ea
arm64v1linux=92d94b21a8de1c69119dd120a93ef1a23adeb4ff3e217821508d9fc490005993
arm64v1musl=92d94b21a8de1c69119dd120a93ef1a23adeb4ff3e217821508d9fc490005993
arm64v1glibc=92d94b21a8de1c69119dd120a93ef1a23adeb4ff3e217821508d9fc490005993
arm32linux=d458429e00aab269d9ba2cc565a26571355cb43dcda495f86a4a2545eb1d52eb
arm32musl=d458429e00aab269d9ba2cc565a26571355cb43dcda495f86a4a2545eb1d52eb
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
