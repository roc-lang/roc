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
x64mac=69ebd6adfa54647d8e2ebc7a2543964bcbf1b3e93fbec840ecd52f34c71d8957
x64win=735368f82ececed3db90022f6fe70a75a0506ada952e95ab16ac6c1c201ec584
x64mingw=735368f82ececed3db90022f6fe70a75a0506ada952e95ab16ac6c1c201ec584
x64freebsd=1f6b8b33a1eb5827507244680ac929a91d1f6fa257f4957c313c7db4ecaad7e6
x64openbsd=c7cd3a9b841b3e596699e685c4a93ccba38f68f8f73f823cbbf19f4a64807721
x64netbsd=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
x64musl=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
x64glibc=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
x64linux=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
x64elf=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
x64v1mac=69ebd6adfa54647d8e2ebc7a2543964bcbf1b3e93fbec840ecd52f34c71d8957
x64v1win=735368f82ececed3db90022f6fe70a75a0506ada952e95ab16ac6c1c201ec584
x64v1mingw=735368f82ececed3db90022f6fe70a75a0506ada952e95ab16ac6c1c201ec584
x64v1freebsd=1f6b8b33a1eb5827507244680ac929a91d1f6fa257f4957c313c7db4ecaad7e6
x64v1openbsd=c7cd3a9b841b3e596699e685c4a93ccba38f68f8f73f823cbbf19f4a64807721
x64v1netbsd=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
x64v1musl=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
x64v1glibc=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
x64v1linux=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
x64v1elf=b7772e8b0bfd44f5049b34f510657c6418afc5ee75edc252818194e961ae183f
arm64mac=bb923695224181c12b1a6814fd26eae1e5ff4036bd42de1c737228ff156b87a5
arm64win=a3abc74b8179f6a1a89e5e9f7e6845d27ed7cfc66a8df150476bdc7b47323647
arm64mingw=a3abc74b8179f6a1a89e5e9f7e6845d27ed7cfc66a8df150476bdc7b47323647
arm64linux=6d65a66b2ad2311cf40a1507e788a3a2d75a90a5efabc46170164474ffa65ecb
arm64musl=6d65a66b2ad2311cf40a1507e788a3a2d75a90a5efabc46170164474ffa65ecb
arm64glibc=6d65a66b2ad2311cf40a1507e788a3a2d75a90a5efabc46170164474ffa65ecb
arm64v1win=a3abc74b8179f6a1a89e5e9f7e6845d27ed7cfc66a8df150476bdc7b47323647
arm64v1mingw=a3abc74b8179f6a1a89e5e9f7e6845d27ed7cfc66a8df150476bdc7b47323647
arm64v1linux=6d65a66b2ad2311cf40a1507e788a3a2d75a90a5efabc46170164474ffa65ecb
arm64v1musl=6d65a66b2ad2311cf40a1507e788a3a2d75a90a5efabc46170164474ffa65ecb
arm64v1glibc=6d65a66b2ad2311cf40a1507e788a3a2d75a90a5efabc46170164474ffa65ecb
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
