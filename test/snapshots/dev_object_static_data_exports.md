# META
~~~ini
description=Provided non-function constants become readonly object data symbols
type=dev_object
~~~
# SOURCE
## app.roc
~~~roc
app [answer, table, names, tree] { pf: platform "./platform.roc" }

Tree : [Leaf(I64), Node(Box(Branch), Box(Branch))]
Branch : [BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]

answer : I64
answer = 42

table : {
    user: {
        name: Str,
        tags: List(Str),
    },
    counts: (I64, I64),
    status: [Ok(Str), Err(Str)],
}
table = {
    user: {
        name: "Alice",
        tags: ["admin", "ops"],
    },
    counts: (3, 5),
    status: Ok("ready"),
}

names : List(List(Str))
names = [["Alice", "Bob"], [], ["Eve"]]

tree : Tree
tree =
    Node(
        Box.box(BranchLeaf(5)),
        Box.box(BranchPair(
            Box.box(7),
            Box.box(11),
        )),
    )
~~~
## platform.roc
~~~roc
platform ""
    requires {} {
        answer : I64,
        table : {
            user: {
                name: Str,
                tags: List(Str),
            },
            counts: (I64, I64),
            status: [Ok(Str), Err(Str)],
        },
        names : List(List(Str)),
        tree : [
            Leaf(I64),
            Node(
                Box([BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]),
                Box([BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]),
            ),
        ],
    }
    exposes []
    packages {}
    provides {
        "roc_answer": answer_for_host,
        "roc_table": table_for_host,
        "roc_names": names_for_host,
        "roc_tree": tree_for_host,
    }
    targets: {
        inputs_dir: "targets/",
        x64glibc: { inputs: [app] },
    }

answer_for_host : I64
answer_for_host = answer

table_for_host : {
    user: {
        name: Str,
        tags: List(Str),
    },
    counts: (I64, I64),
    status: [Ok(Str), Err(Str)],
}
table_for_host = table

names_for_host : List(List(Str))
names_for_host = names

tree_for_host : [
    Leaf(I64),
    Node(
        Box([BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]),
        Box([BranchLeaf(I64), BranchPair(Box(I64), Box(I64))]),
    ),
]
tree_for_host = tree
~~~
# MONO
~~~roc
# platform
answer_for_host = <required>
table_for_host = <required>
names_for_host = <required>
tree_for_host = <required>

# app
answer = 42
table = { user: { name: "Alice", tags: ["admin", "ops"] }, counts: (3, 5), status: Ok("ready") }
names = [["Alice", "Bob"], [], ["Eve"]]
tree = Node(box(BranchLeaf(5)), box(BranchPair(box(7), box(11))))

~~~
# DEV OUTPUT
~~~ini
x64mac=874c04e6e6dcbfaa1912afc9410583dcaa5f74d32fe4a3d921dd5446ff5038f3
x64win=a15201c5e1fc1c082bfc694da408f9272e78972fb5bf05fdabbc35a38fe66cb7
x64mingw=a15201c5e1fc1c082bfc694da408f9272e78972fb5bf05fdabbc35a38fe66cb7
x64freebsd=02b40d97f0fe2458c0fcbc7cf154e193b44b1773e7bb101cd71ffd8cecd26c1c
x64openbsd=d042c59c4350abff2b18d252fb700d9acdd9822aa98679fcd5778f58406da5d4
x64netbsd=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
x64musl=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
x64glibc=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
x64linux=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
x64elf=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
x64v1mac=874c04e6e6dcbfaa1912afc9410583dcaa5f74d32fe4a3d921dd5446ff5038f3
x64v1win=a15201c5e1fc1c082bfc694da408f9272e78972fb5bf05fdabbc35a38fe66cb7
x64v1mingw=a15201c5e1fc1c082bfc694da408f9272e78972fb5bf05fdabbc35a38fe66cb7
x64v1freebsd=02b40d97f0fe2458c0fcbc7cf154e193b44b1773e7bb101cd71ffd8cecd26c1c
x64v1openbsd=d042c59c4350abff2b18d252fb700d9acdd9822aa98679fcd5778f58406da5d4
x64v1netbsd=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
x64v1musl=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
x64v1glibc=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
x64v1linux=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
x64v1elf=ba3bd9e3672662638c6f178b674f124928a0307b54f39498048e275a4dcdb3fd
arm64mac=9700d5320b0dfd6626c710d787ccc88fc51890a0d91d0c59dc2af55562989e17
arm64win=7dfd705bd3b05590974c270067c9576bb5f1fb93f71e3e50d73d6ab93c2e301e
arm64mingw=7dfd705bd3b05590974c270067c9576bb5f1fb93f71e3e50d73d6ab93c2e301e
arm64linux=733207721e28fb9e777495c2779cbb3fae5cbb1aceb5ce0a61210f9143fe7594
arm64musl=733207721e28fb9e777495c2779cbb3fae5cbb1aceb5ce0a61210f9143fe7594
arm64glibc=733207721e28fb9e777495c2779cbb3fae5cbb1aceb5ce0a61210f9143fe7594
arm64v1win=7dfd705bd3b05590974c270067c9576bb5f1fb93f71e3e50d73d6ab93c2e301e
arm64v1mingw=7dfd705bd3b05590974c270067c9576bb5f1fb93f71e3e50d73d6ab93c2e301e
arm64v1linux=733207721e28fb9e777495c2779cbb3fae5cbb1aceb5ce0a61210f9143fe7594
arm64v1musl=733207721e28fb9e777495c2779cbb3fae5cbb1aceb5ce0a61210f9143fe7594
arm64v1glibc=733207721e28fb9e777495c2779cbb3fae5cbb1aceb5ce0a61210f9143fe7594
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
