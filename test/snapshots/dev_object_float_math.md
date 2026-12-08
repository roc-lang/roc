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
x64mac=11e103a1bd6acd8479332a69eb73feb9ecee7e64117ff478b7daecf0a000dc33
x64win=c5ef9dd97be94aa56bb47d8c00ebd9c66d72d2ff4e6d351061afc6f458c2550e
x64mingw=c5ef9dd97be94aa56bb47d8c00ebd9c66d72d2ff4e6d351061afc6f458c2550e
x64freebsd=d9bda025c86223f400596895b5e49c37769c95c83ea8c0340609f52a765bfd12
x64openbsd=06e37f75bc2fe1c29da8111f9f52f07ac4ef8fd7fb17a2660a9aa58834f147cd
x64netbsd=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
x64musl=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
x64glibc=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
x64linux=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
x64elf=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
x64v1mac=11e103a1bd6acd8479332a69eb73feb9ecee7e64117ff478b7daecf0a000dc33
x64v1win=c5ef9dd97be94aa56bb47d8c00ebd9c66d72d2ff4e6d351061afc6f458c2550e
x64v1mingw=c5ef9dd97be94aa56bb47d8c00ebd9c66d72d2ff4e6d351061afc6f458c2550e
x64v1freebsd=d9bda025c86223f400596895b5e49c37769c95c83ea8c0340609f52a765bfd12
x64v1openbsd=06e37f75bc2fe1c29da8111f9f52f07ac4ef8fd7fb17a2660a9aa58834f147cd
x64v1netbsd=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
x64v1musl=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
x64v1glibc=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
x64v1linux=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
x64v1elf=96c0deb48b2c6a5896f9e1ff030194cfbc9923a1feeba379de1958fb579bef51
arm64mac=ebd0a48bd9b725963f17d0b7592deb33d96546476fdd360f7c32d673d01f9666
arm64win=cb6d419a45f1536fe04114a9bf97605e5a9cfb60cbf1a86ca3712bed0493f26a
arm64mingw=cb6d419a45f1536fe04114a9bf97605e5a9cfb60cbf1a86ca3712bed0493f26a
arm64linux=3b04b4a1cd9eb0b3d162ca639a23d100dce5298677e2879b92bf88d0b728e5d3
arm64musl=3b04b4a1cd9eb0b3d162ca639a23d100dce5298677e2879b92bf88d0b728e5d3
arm64glibc=3b04b4a1cd9eb0b3d162ca639a23d100dce5298677e2879b92bf88d0b728e5d3
arm64v1win=cb6d419a45f1536fe04114a9bf97605e5a9cfb60cbf1a86ca3712bed0493f26a
arm64v1mingw=cb6d419a45f1536fe04114a9bf97605e5a9cfb60cbf1a86ca3712bed0493f26a
arm64v1linux=3b04b4a1cd9eb0b3d162ca639a23d100dce5298677e2879b92bf88d0b728e5d3
arm64v1musl=3b04b4a1cd9eb0b3d162ca639a23d100dce5298677e2879b92bf88d0b728e5d3
arm64v1glibc=3b04b4a1cd9eb0b3d162ca639a23d100dce5298677e2879b92bf88d0b728e5d3
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
