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
x64mac=082c94254fe6ead19e3f934a3f711fc991836a3ee3f725d7357ad250fb5c94d0
x64win=83d5f8d51d00cb617e55c24787c4782b8e2063f6bcc74ac36f6f80af6b677c49
x64mingw=83d5f8d51d00cb617e55c24787c4782b8e2063f6bcc74ac36f6f80af6b677c49
x64freebsd=0785053cc9e7ba0ff54d986c4c1a0f35774e436038ffd369fb38d4e4a9ac14be
x64openbsd=72b367a34d92db904e6c83fd2f7376d75ac8c49b5a1f11d08c78b81f50e989ae
x64netbsd=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
x64musl=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
x64glibc=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
x64linux=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
x64elf=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
x64v1mac=082c94254fe6ead19e3f934a3f711fc991836a3ee3f725d7357ad250fb5c94d0
x64v1win=83d5f8d51d00cb617e55c24787c4782b8e2063f6bcc74ac36f6f80af6b677c49
x64v1mingw=83d5f8d51d00cb617e55c24787c4782b8e2063f6bcc74ac36f6f80af6b677c49
x64v1freebsd=0785053cc9e7ba0ff54d986c4c1a0f35774e436038ffd369fb38d4e4a9ac14be
x64v1openbsd=72b367a34d92db904e6c83fd2f7376d75ac8c49b5a1f11d08c78b81f50e989ae
x64v1netbsd=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
x64v1musl=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
x64v1glibc=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
x64v1linux=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
x64v1elf=6a7894182fda4dedef15047319b88a7050d3879aee292874d4a540531abf7969
arm64mac=951a35b68c581e6f7e82f0389d50cca28e98a25cfdc29d469dd8499294e179ff
arm64win=42c359424a6f93ec1750e65d54cf2d7fad8bff4c7fae3002153b2be4485a5d86
arm64mingw=42c359424a6f93ec1750e65d54cf2d7fad8bff4c7fae3002153b2be4485a5d86
arm64linux=fbd52bb422c579f779bd3e22513e3fefc7705039e8455d7615f37406bd088a62
arm64musl=fbd52bb422c579f779bd3e22513e3fefc7705039e8455d7615f37406bd088a62
arm64glibc=fbd52bb422c579f779bd3e22513e3fefc7705039e8455d7615f37406bd088a62
arm64v1win=42c359424a6f93ec1750e65d54cf2d7fad8bff4c7fae3002153b2be4485a5d86
arm64v1mingw=42c359424a6f93ec1750e65d54cf2d7fad8bff4c7fae3002153b2be4485a5d86
arm64v1linux=fbd52bb422c579f779bd3e22513e3fefc7705039e8455d7615f37406bd088a62
arm64v1musl=fbd52bb422c579f779bd3e22513e3fefc7705039e8455d7615f37406bd088a62
arm64v1glibc=fbd52bb422c579f779bd3e22513e3fefc7705039e8455d7615f37406bd088a62
arm32linux=NOT_IMPLEMENTED
arm32musl=NOT_IMPLEMENTED
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
