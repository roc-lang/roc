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
x64mac=586154b4030d46207f469f6aff76d77cb3b86243d66d2b00a228ad4215025eb0
x64win=0e664e416ac3f63ea7b9b208c2de57d543b7cdc28f948e27b01ca0d0fea7d820
x64mingw=0e664e416ac3f63ea7b9b208c2de57d543b7cdc28f948e27b01ca0d0fea7d820
x64freebsd=0507f29c8fb09edcfc23dc966768c2a7a2139302f97bb40c26b328a67cd183b5
x64openbsd=e92ffde4168727ce8fd6e877a5cc1c04596f79716d3a7524cc92f056a4fa2734
x64netbsd=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
x64musl=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
x64glibc=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
x64linux=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
x64elf=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
x64v1mac=586154b4030d46207f469f6aff76d77cb3b86243d66d2b00a228ad4215025eb0
x64v1win=0e664e416ac3f63ea7b9b208c2de57d543b7cdc28f948e27b01ca0d0fea7d820
x64v1mingw=0e664e416ac3f63ea7b9b208c2de57d543b7cdc28f948e27b01ca0d0fea7d820
x64v1freebsd=0507f29c8fb09edcfc23dc966768c2a7a2139302f97bb40c26b328a67cd183b5
x64v1openbsd=e92ffde4168727ce8fd6e877a5cc1c04596f79716d3a7524cc92f056a4fa2734
x64v1netbsd=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
x64v1musl=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
x64v1glibc=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
x64v1linux=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
x64v1elf=c179d745fa139cecc4d714e360e6b6aa0a4d5fa3b20717a3e1fbbe0eed28bd39
arm64mac=0774861b0bb163a67d64af9d63264b79cb36866956ec867a7a0d5af795269247
arm64win=277593e6a8fd0ad3fa12f5e467eeaaf02a74f3b32bb1e3c0550c03645eb05ef6
arm64mingw=277593e6a8fd0ad3fa12f5e467eeaaf02a74f3b32bb1e3c0550c03645eb05ef6
arm64linux=01a6d4cf4f5f5eb7fc980641934b9ec30e91c3af6b77bb4d37a5a9cdd5355213
arm64musl=01a6d4cf4f5f5eb7fc980641934b9ec30e91c3af6b77bb4d37a5a9cdd5355213
arm64glibc=01a6d4cf4f5f5eb7fc980641934b9ec30e91c3af6b77bb4d37a5a9cdd5355213
arm64v1win=277593e6a8fd0ad3fa12f5e467eeaaf02a74f3b32bb1e3c0550c03645eb05ef6
arm64v1mingw=277593e6a8fd0ad3fa12f5e467eeaaf02a74f3b32bb1e3c0550c03645eb05ef6
arm64v1linux=01a6d4cf4f5f5eb7fc980641934b9ec30e91c3af6b77bb4d37a5a9cdd5355213
arm64v1musl=01a6d4cf4f5f5eb7fc980641934b9ec30e91c3af6b77bb4d37a5a9cdd5355213
arm64v1glibc=01a6d4cf4f5f5eb7fc980641934b9ec30e91c3af6b77bb4d37a5a9cdd5355213
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
