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
x64mac=373932ed3796b5c7f746d337bd45e67991370d630440643a75bf2d9dde768743
x64win=05c356de85d9c4e63a76b5bf79873752cf46d40c6b0dc1a933d468856c76b103
x64mingw=05c356de85d9c4e63a76b5bf79873752cf46d40c6b0dc1a933d468856c76b103
x64freebsd=e47266a1f42199d6020b3dcb1a940f85219c96c37db7a65e647f4db31b5cf953
x64openbsd=e067a2a6eb39ebeac25196d8dad707fe9e6d7ac47828f2dfdab6aca452a44b25
x64netbsd=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
x64musl=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
x64glibc=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
x64linux=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
x64elf=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
x64v1mac=373932ed3796b5c7f746d337bd45e67991370d630440643a75bf2d9dde768743
x64v1win=05c356de85d9c4e63a76b5bf79873752cf46d40c6b0dc1a933d468856c76b103
x64v1mingw=05c356de85d9c4e63a76b5bf79873752cf46d40c6b0dc1a933d468856c76b103
x64v1freebsd=e47266a1f42199d6020b3dcb1a940f85219c96c37db7a65e647f4db31b5cf953
x64v1openbsd=e067a2a6eb39ebeac25196d8dad707fe9e6d7ac47828f2dfdab6aca452a44b25
x64v1netbsd=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
x64v1musl=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
x64v1glibc=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
x64v1linux=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
x64v1elf=4ba4e467bd613425c66c529a81cbd164bbbca54c4a28b7f122181b0ad0793835
arm64mac=7333394c4d8104b14e9338b02926748a1525b7db189e801588612c66f0df773b
arm64win=18d02d4ab90f6c5cfae96df9b403d51dd5b264bc89e7cd7db1aabb73f5fffd54
arm64mingw=18d02d4ab90f6c5cfae96df9b403d51dd5b264bc89e7cd7db1aabb73f5fffd54
arm64linux=0468dcb0b7f9939cd0619777cddcea5b322dc5a84d34edffb73f7bbf54891d64
arm64musl=0468dcb0b7f9939cd0619777cddcea5b322dc5a84d34edffb73f7bbf54891d64
arm64glibc=0468dcb0b7f9939cd0619777cddcea5b322dc5a84d34edffb73f7bbf54891d64
arm64v1win=18d02d4ab90f6c5cfae96df9b403d51dd5b264bc89e7cd7db1aabb73f5fffd54
arm64v1mingw=18d02d4ab90f6c5cfae96df9b403d51dd5b264bc89e7cd7db1aabb73f5fffd54
arm64v1linux=0468dcb0b7f9939cd0619777cddcea5b322dc5a84d34edffb73f7bbf54891d64
arm64v1musl=0468dcb0b7f9939cd0619777cddcea5b322dc5a84d34edffb73f7bbf54891d64
arm64v1glibc=0468dcb0b7f9939cd0619777cddcea5b322dc5a84d34edffb73f7bbf54891d64
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
