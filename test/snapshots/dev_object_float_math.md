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
x64mac=6e3d0f7bee8349dab85a8ec65f48acabf7295744d97cba349dc46cb7a625e11c
x64win=efadf9ec0a905392a1f6ec7238791c7a459f71bf65eba4d713eb165a763d4411
x64mingw=efadf9ec0a905392a1f6ec7238791c7a459f71bf65eba4d713eb165a763d4411
x64freebsd=f6a96cc5269caf148e7fb925cd21fdbd03c3dfc463edfe96363442e24b9612c0
x64openbsd=baba8dd36ace87ae8175cec62c744c7df0af7a942df03d72d7388dadfd406da9
x64netbsd=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
x64musl=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
x64glibc=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
x64linux=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
x64elf=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
x64v1mac=6e3d0f7bee8349dab85a8ec65f48acabf7295744d97cba349dc46cb7a625e11c
x64v1win=efadf9ec0a905392a1f6ec7238791c7a459f71bf65eba4d713eb165a763d4411
x64v1mingw=efadf9ec0a905392a1f6ec7238791c7a459f71bf65eba4d713eb165a763d4411
x64v1freebsd=f6a96cc5269caf148e7fb925cd21fdbd03c3dfc463edfe96363442e24b9612c0
x64v1openbsd=baba8dd36ace87ae8175cec62c744c7df0af7a942df03d72d7388dadfd406da9
x64v1netbsd=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
x64v1musl=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
x64v1glibc=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
x64v1linux=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
x64v1elf=3222f55880f22622b06db7d901828bdbfe7aba63c983c53424073951cae52831
arm64mac=7768e93766549dd60de539dd98c41f39215127df4a1b542a54e9499d1dc6db8d
arm64win=2d2b820f2f880e199c0e9dd7f05486ce2f1e405dbfab13297922662fb7488365
arm64mingw=2d2b820f2f880e199c0e9dd7f05486ce2f1e405dbfab13297922662fb7488365
arm64linux=3c7a62255a10b6fee692577c71d30caa7779f6c1461b172c1736a8ede6d639b3
arm64musl=3c7a62255a10b6fee692577c71d30caa7779f6c1461b172c1736a8ede6d639b3
arm64glibc=3c7a62255a10b6fee692577c71d30caa7779f6c1461b172c1736a8ede6d639b3
arm64v1win=2d2b820f2f880e199c0e9dd7f05486ce2f1e405dbfab13297922662fb7488365
arm64v1mingw=2d2b820f2f880e199c0e9dd7f05486ce2f1e405dbfab13297922662fb7488365
arm64v1linux=3c7a62255a10b6fee692577c71d30caa7779f6c1461b172c1736a8ede6d639b3
arm64v1musl=3c7a62255a10b6fee692577c71d30caa7779f6c1461b172c1736a8ede6d639b3
arm64v1glibc=3c7a62255a10b6fee692577c71d30caa7779f6c1461b172c1736a8ede6d639b3
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
