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
x64mac=830c499f8db8c57df3c98c26ba151da085259797e8cf10df9c2ab49c6be52ef0
x64win=b4785cb4523e628fc71ade30224c81b4ff6379d77da678978e2540cffaf36e84
x64mingw=b4785cb4523e628fc71ade30224c81b4ff6379d77da678978e2540cffaf36e84
x64freebsd=08f7909d40610313ac79d81ce9570f6b2cd0bc5fd8d3b9628b6550eaf1b4e8fe
x64openbsd=904e6f05c6cf103210de79fba3168c4532e3eeeecb67dd70b3efd73e72fea77b
x64netbsd=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
x64musl=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
x64glibc=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
x64linux=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
x64elf=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
x64v1mac=830c499f8db8c57df3c98c26ba151da085259797e8cf10df9c2ab49c6be52ef0
x64v1win=b4785cb4523e628fc71ade30224c81b4ff6379d77da678978e2540cffaf36e84
x64v1mingw=b4785cb4523e628fc71ade30224c81b4ff6379d77da678978e2540cffaf36e84
x64v1freebsd=08f7909d40610313ac79d81ce9570f6b2cd0bc5fd8d3b9628b6550eaf1b4e8fe
x64v1openbsd=904e6f05c6cf103210de79fba3168c4532e3eeeecb67dd70b3efd73e72fea77b
x64v1netbsd=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
x64v1musl=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
x64v1glibc=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
x64v1linux=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
x64v1elf=e15031c1ab68c0c8b5418a041773c4aeea918b9d892e9795af232bdbffd34f80
arm64mac=50c8eb9354fb7a4a1c612316fb78ea332d394befcb6f8aa4a3745ebcd2c31341
arm64win=2a511e4abf87281b34eed6bb3740823cadb2aa0265369e677c64e75d0b8315ee
arm64mingw=2a511e4abf87281b34eed6bb3740823cadb2aa0265369e677c64e75d0b8315ee
arm64linux=f1e3c661f58da24c3289944cc7bbcf4235b4327d944f8a744326c2030c182d13
arm64musl=f1e3c661f58da24c3289944cc7bbcf4235b4327d944f8a744326c2030c182d13
arm64glibc=f1e3c661f58da24c3289944cc7bbcf4235b4327d944f8a744326c2030c182d13
arm64v1win=2a511e4abf87281b34eed6bb3740823cadb2aa0265369e677c64e75d0b8315ee
arm64v1mingw=2a511e4abf87281b34eed6bb3740823cadb2aa0265369e677c64e75d0b8315ee
arm64v1linux=f1e3c661f58da24c3289944cc7bbcf4235b4327d944f8a744326c2030c182d13
arm64v1musl=f1e3c661f58da24c3289944cc7bbcf4235b4327d944f8a744326c2030c182d13
arm64v1glibc=f1e3c661f58da24c3289944cc7bbcf4235b4327d944f8a744326c2030c182d13
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
