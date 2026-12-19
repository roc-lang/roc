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
x64mac=b221ed063a59fece1a6d50bf810f077112eaba0d63efdcef60d3c719bc08c8c3
x64win=6186e464d92b955a5ef454053e2e516bea1cc45d10303ec45c9ef4426c48083c
x64mingw=6186e464d92b955a5ef454053e2e516bea1cc45d10303ec45c9ef4426c48083c
x64freebsd=f83936e2bbc749ae0bcccc3045c644b858f9311912fa3f201cd968299ea31331
x64openbsd=56a0fbcd841b2410728f6d00d95acd0b55a68d72b55915dd052a04f1d1a7b98b
x64netbsd=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
x64musl=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
x64glibc=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
x64linux=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
x64elf=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
x64v1mac=b221ed063a59fece1a6d50bf810f077112eaba0d63efdcef60d3c719bc08c8c3
x64v1win=6186e464d92b955a5ef454053e2e516bea1cc45d10303ec45c9ef4426c48083c
x64v1mingw=6186e464d92b955a5ef454053e2e516bea1cc45d10303ec45c9ef4426c48083c
x64v1freebsd=f83936e2bbc749ae0bcccc3045c644b858f9311912fa3f201cd968299ea31331
x64v1openbsd=56a0fbcd841b2410728f6d00d95acd0b55a68d72b55915dd052a04f1d1a7b98b
x64v1netbsd=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
x64v1musl=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
x64v1glibc=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
x64v1linux=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
x64v1elf=7d51211a9dd3176c74a273852d2b7d6cd06ae41a230a53709c14bda050d1cbf1
arm64mac=55a8bddef844fa08abede5f72588bb629374ca2ea2cc60c33e6c0a12bdc00ff4
arm64win=caf1b00728adf6541d73ea6063609ac27806ec4b353672207d73d964ef878f94
arm64mingw=caf1b00728adf6541d73ea6063609ac27806ec4b353672207d73d964ef878f94
arm64linux=986c8fa2ab9e39a891510c587c510ed34f16f0aaa452015f5e7ee684d1d89489
arm64musl=986c8fa2ab9e39a891510c587c510ed34f16f0aaa452015f5e7ee684d1d89489
arm64glibc=986c8fa2ab9e39a891510c587c510ed34f16f0aaa452015f5e7ee684d1d89489
arm64v1win=caf1b00728adf6541d73ea6063609ac27806ec4b353672207d73d964ef878f94
arm64v1mingw=caf1b00728adf6541d73ea6063609ac27806ec4b353672207d73d964ef878f94
arm64v1linux=986c8fa2ab9e39a891510c587c510ed34f16f0aaa452015f5e7ee684d1d89489
arm64v1musl=986c8fa2ab9e39a891510c587c510ed34f16f0aaa452015f5e7ee684d1d89489
arm64v1glibc=986c8fa2ab9e39a891510c587c510ed34f16f0aaa452015f5e7ee684d1d89489
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
