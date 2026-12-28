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
x64mac=8b92dad5c421494a32e98fbd5620824d5691cb25fcafd0b81d38f0f98aabec83
x64win=5e97d9da1f3e341e048057601e84908458a931fca81fef2beed750b6cb1252fc
x64mingw=5e97d9da1f3e341e048057601e84908458a931fca81fef2beed750b6cb1252fc
x64freebsd=e5a4d5e72d946aa2cf68d2d73a22354c77a454ef6b09f86253bbe9e41f14c465
x64openbsd=6d1b1fcd383680c0cb0408e167a1536d131ce2c0204bd57a0a9887b7f29c90f6
x64netbsd=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
x64musl=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
x64glibc=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
x64linux=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
x64elf=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
x64v1mac=8b92dad5c421494a32e98fbd5620824d5691cb25fcafd0b81d38f0f98aabec83
x64v1win=5e97d9da1f3e341e048057601e84908458a931fca81fef2beed750b6cb1252fc
x64v1mingw=5e97d9da1f3e341e048057601e84908458a931fca81fef2beed750b6cb1252fc
x64v1freebsd=e5a4d5e72d946aa2cf68d2d73a22354c77a454ef6b09f86253bbe9e41f14c465
x64v1openbsd=6d1b1fcd383680c0cb0408e167a1536d131ce2c0204bd57a0a9887b7f29c90f6
x64v1netbsd=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
x64v1musl=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
x64v1glibc=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
x64v1linux=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
x64v1elf=726158441e45003b4e9666ce31092c49a9e37a837868d7075011a1b99e92f4cd
arm64mac=8bd0e8b420031d42a0d454e92a7e6a6e0be6b2fde7cda8b8fd57a39a08150b18
arm64win=f3eb06b4c8853835252977fadfe7fb13a4338d131387530ba4e9cbd919ec2dbf
arm64mingw=f3eb06b4c8853835252977fadfe7fb13a4338d131387530ba4e9cbd919ec2dbf
arm64linux=aca32e9a7b00aaeb455a117c302ee5f2c4186e98093505e96e1597477e7382f5
arm64musl=aca32e9a7b00aaeb455a117c302ee5f2c4186e98093505e96e1597477e7382f5
arm64glibc=aca32e9a7b00aaeb455a117c302ee5f2c4186e98093505e96e1597477e7382f5
arm64v1win=f3eb06b4c8853835252977fadfe7fb13a4338d131387530ba4e9cbd919ec2dbf
arm64v1mingw=f3eb06b4c8853835252977fadfe7fb13a4338d131387530ba4e9cbd919ec2dbf
arm64v1linux=aca32e9a7b00aaeb455a117c302ee5f2c4186e98093505e96e1597477e7382f5
arm64v1musl=aca32e9a7b00aaeb455a117c302ee5f2c4186e98093505e96e1597477e7382f5
arm64v1glibc=aca32e9a7b00aaeb455a117c302ee5f2c4186e98093505e96e1597477e7382f5
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
