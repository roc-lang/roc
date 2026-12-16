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
x64mac=d5356c8224bdcbfdc9610a6c3b2fd8616c3790681fbacd95739b8e66d99e2a66
x64win=c1c969927ab85c947093ba198d1344acaf94845b5d34ce7d71b242b9b2bdbf7e
x64mingw=c1c969927ab85c947093ba198d1344acaf94845b5d34ce7d71b242b9b2bdbf7e
x64freebsd=cfe34abb985f48b5e5380150024959b7dbc44f6e79fcd8fccfa4ff9ad8be8bc1
x64openbsd=0a85a541577ef76ee0c91b529d94c878d548c5d89c4b71c84d8a402535728683
x64netbsd=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
x64musl=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
x64glibc=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
x64linux=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
x64elf=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
x64v1mac=d5356c8224bdcbfdc9610a6c3b2fd8616c3790681fbacd95739b8e66d99e2a66
x64v1win=c1c969927ab85c947093ba198d1344acaf94845b5d34ce7d71b242b9b2bdbf7e
x64v1mingw=c1c969927ab85c947093ba198d1344acaf94845b5d34ce7d71b242b9b2bdbf7e
x64v1freebsd=cfe34abb985f48b5e5380150024959b7dbc44f6e79fcd8fccfa4ff9ad8be8bc1
x64v1openbsd=0a85a541577ef76ee0c91b529d94c878d548c5d89c4b71c84d8a402535728683
x64v1netbsd=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
x64v1musl=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
x64v1glibc=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
x64v1linux=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
x64v1elf=b7ed7be86a976e0049ede8e711ba72116e9bb909bf8892e9330eb8bcb3f1345a
arm64mac=04cd698bac88bb6b065caccf3759304b439674b9b595906e5ff16d8d35cc8d49
arm64win=576680a24c2bfeb3688234cd240ed6cf0a14a604e4f8e76a06a284a1dddc6004
arm64mingw=576680a24c2bfeb3688234cd240ed6cf0a14a604e4f8e76a06a284a1dddc6004
arm64linux=e0c895ac87ebf869105797548b8103c2d8c9be9e16dedb644583cddf75266280
arm64musl=e0c895ac87ebf869105797548b8103c2d8c9be9e16dedb644583cddf75266280
arm64glibc=e0c895ac87ebf869105797548b8103c2d8c9be9e16dedb644583cddf75266280
arm64v1win=576680a24c2bfeb3688234cd240ed6cf0a14a604e4f8e76a06a284a1dddc6004
arm64v1mingw=576680a24c2bfeb3688234cd240ed6cf0a14a604e4f8e76a06a284a1dddc6004
arm64v1linux=e0c895ac87ebf869105797548b8103c2d8c9be9e16dedb644583cddf75266280
arm64v1musl=e0c895ac87ebf869105797548b8103c2d8c9be9e16dedb644583cddf75266280
arm64v1glibc=e0c895ac87ebf869105797548b8103c2d8c9be9e16dedb644583cddf75266280
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
