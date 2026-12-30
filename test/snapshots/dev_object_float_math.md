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
x64mac=63b93fe4f8f8004f2aa58ba851e6a3e55360f71bbbaf009ef0c06e5c485bd80f
x64win=f9c88fc7f070d7997d731e0a0a8e484c09587b6d5ef99f752b5926d2d0bde61d
x64mingw=f9c88fc7f070d7997d731e0a0a8e484c09587b6d5ef99f752b5926d2d0bde61d
x64freebsd=d8bde9c5079e88a85286a7958cca0797e71b1ea63b4fd7febd1e4f4961e074dc
x64openbsd=4e3f23beee287bddaaa4691ddc504a01eaca9d6b723211f170fb803e8cd09ef4
x64netbsd=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
x64musl=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
x64glibc=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
x64linux=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
x64elf=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
x64v1mac=63b93fe4f8f8004f2aa58ba851e6a3e55360f71bbbaf009ef0c06e5c485bd80f
x64v1win=f9c88fc7f070d7997d731e0a0a8e484c09587b6d5ef99f752b5926d2d0bde61d
x64v1mingw=f9c88fc7f070d7997d731e0a0a8e484c09587b6d5ef99f752b5926d2d0bde61d
x64v1freebsd=d8bde9c5079e88a85286a7958cca0797e71b1ea63b4fd7febd1e4f4961e074dc
x64v1openbsd=4e3f23beee287bddaaa4691ddc504a01eaca9d6b723211f170fb803e8cd09ef4
x64v1netbsd=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
x64v1musl=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
x64v1glibc=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
x64v1linux=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
x64v1elf=90936c332d7940c105d88eb5366ac74a650fc58e58b95a0f0c4fc53a0c94873c
arm64mac=ded117aea475e665b723dff1b9f016eddf60af326a02c68ebeb24c4671a89e85
arm64win=6c45beee19a303334e3c5c1fea32d933bb2dfc4482394aa4d4264d43a22b2143
arm64mingw=6c45beee19a303334e3c5c1fea32d933bb2dfc4482394aa4d4264d43a22b2143
arm64linux=2b143b78b86d56576ece2cad7130c61eada13760eb54d03ef33f19f043a0fe26
arm64musl=2b143b78b86d56576ece2cad7130c61eada13760eb54d03ef33f19f043a0fe26
arm64glibc=2b143b78b86d56576ece2cad7130c61eada13760eb54d03ef33f19f043a0fe26
arm64v1win=6c45beee19a303334e3c5c1fea32d933bb2dfc4482394aa4d4264d43a22b2143
arm64v1mingw=6c45beee19a303334e3c5c1fea32d933bb2dfc4482394aa4d4264d43a22b2143
arm64v1linux=2b143b78b86d56576ece2cad7130c61eada13760eb54d03ef33f19f043a0fe26
arm64v1musl=2b143b78b86d56576ece2cad7130c61eada13760eb54d03ef33f19f043a0fe26
arm64v1glibc=2b143b78b86d56576ece2cad7130c61eada13760eb54d03ef33f19f043a0fe26
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
