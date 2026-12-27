# META
~~~ini
description=platform header targets section with isolated substitutions and a whole isolated link
type=file
~~~
# SOURCE
~~~roc
platform "foo"
    requires {}
    exposes []
    packages {}
    provides {}
    targets: {
        inputs_dir: "targets/",
        isolated: {
            "libhost.a": "libhost_isolated.a",
            "host.lib": "host_isolated.lib",
        },
        x64musl: { inputs: ["crt1.o", "libhost.a", app] },
        x64win: { inputs: ["host.lib", app] },
        arm64mac: { inputs: ["libhost.a", app], isolated_inputs: ["libtest_host.a", app] },
    }
~~~
# EXPECTED
NIL
# PROBLEMS
NIL
# TOKENS
~~~zig
KwPlatform,StringStart,StringPart,StringEnd,
KwRequires,OpenCurly,CloseCurly,
KwExposes,OpenSquare,CloseSquare,
KwPackages,OpenCurly,CloseCurly,
KwProvides,OpenCurly,CloseCurly,
KwTargets,OpColon,OpenCurly,
LowerIdent,OpColon,StringStart,StringPart,StringEnd,Comma,
LowerIdent,OpColon,OpenCurly,
StringStart,StringPart,StringEnd,OpColon,StringStart,StringPart,StringEnd,Comma,
StringStart,StringPart,StringEnd,OpColon,StringStart,StringPart,StringEnd,Comma,
CloseCurly,Comma,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,OpenSquare,StringStart,StringPart,StringEnd,Comma,StringStart,StringPart,StringEnd,Comma,LowerIdent,CloseSquare,CloseCurly,Comma,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,OpenSquare,StringStart,StringPart,StringEnd,Comma,LowerIdent,CloseSquare,CloseCurly,Comma,
LowerIdent,OpColon,OpenCurly,LowerIdent,OpColon,OpenSquare,StringStart,StringPart,StringEnd,Comma,LowerIdent,CloseSquare,Comma,LowerIdent,OpColon,OpenSquare,StringStart,StringPart,StringEnd,Comma,LowerIdent,CloseSquare,CloseCurly,Comma,
CloseCurly,
EndOfFile,
~~~
# PARSE
~~~clojure
(file
	(platform (name "foo")
		(requires)
		(exposes)
		(packages)
		(provides))
	(statements))
~~~
# FORMATTED
~~~roc
platform "foo"
	requires {}
	exposes []
	packages {}
	provides {}
	targets: {
		inputs_dir: "targets/",
		isolated: {
			"libhost.a": "libhost_isolated.a",
			"host.lib": "host_isolated.lib",
		},
		x64musl: { inputs: ["crt1.o", "libhost.a", app] },
		x64win: { inputs: ["host.lib", app] },
		arm64mac: {
			inputs: ["libhost.a", app],
			isolated_inputs: ["libtest_host.a", app],
		},
	}
~~~
# CANONICALIZE
~~~clojure
(can-ir (empty true))
~~~
# TYPES
~~~clojure
(inferred-types
	(defs)
	(expressions))
~~~
