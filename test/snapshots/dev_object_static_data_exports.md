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
x64mac=19cd6a33e4f41cea9e5ada7ab91bed998239c060c7cd3adae5b8c6facba5cdef
x64win=2742a5d1d838e3079681839350bd5ad8fb73771aecfa0d90b611636c7100d055
x64mingw=2742a5d1d838e3079681839350bd5ad8fb73771aecfa0d90b611636c7100d055
x64freebsd=9a767b64d139c5fda409c5e51db7295eeb76549c0bef1d9dc209efaa00814039
x64openbsd=1159cf6abc1111ca20684729f82bb73da40c660efc85bf66beba46b996be191e
x64netbsd=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
x64musl=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
x64glibc=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
x64linux=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
x64elf=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
x64v1mac=19cd6a33e4f41cea9e5ada7ab91bed998239c060c7cd3adae5b8c6facba5cdef
x64v1win=2742a5d1d838e3079681839350bd5ad8fb73771aecfa0d90b611636c7100d055
x64v1mingw=2742a5d1d838e3079681839350bd5ad8fb73771aecfa0d90b611636c7100d055
x64v1freebsd=9a767b64d139c5fda409c5e51db7295eeb76549c0bef1d9dc209efaa00814039
x64v1openbsd=1159cf6abc1111ca20684729f82bb73da40c660efc85bf66beba46b996be191e
x64v1netbsd=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
x64v1musl=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
x64v1glibc=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
x64v1linux=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
x64v1elf=0d2552b11255912bdffc85b3bef07adce09d70f6b6187fdf03e77756230f25ad
arm64mac=752e1e53fb9c664c4eeef8838fa955d3d89f4570c9b088a21a4eaa43edb357b9
arm64win=95428c503b8f282c9a931e51f11bf8426d4818e4c5c1c2661afabc907fa63685
arm64mingw=95428c503b8f282c9a931e51f11bf8426d4818e4c5c1c2661afabc907fa63685
arm64linux=3faf29d30357b2644bf85aac9c88de4b6db770e6cbc5b26f342fb2d56d380aae
arm64musl=3faf29d30357b2644bf85aac9c88de4b6db770e6cbc5b26f342fb2d56d380aae
arm64glibc=3faf29d30357b2644bf85aac9c88de4b6db770e6cbc5b26f342fb2d56d380aae
arm64v1win=95428c503b8f282c9a931e51f11bf8426d4818e4c5c1c2661afabc907fa63685
arm64v1mingw=95428c503b8f282c9a931e51f11bf8426d4818e4c5c1c2661afabc907fa63685
arm64v1linux=3faf29d30357b2644bf85aac9c88de4b6db770e6cbc5b26f342fb2d56d380aae
arm64v1musl=3faf29d30357b2644bf85aac9c88de4b6db770e6cbc5b26f342fb2d56d380aae
arm64v1glibc=3faf29d30357b2644bf85aac9c88de4b6db770e6cbc5b26f342fb2d56d380aae
arm32linux=b0368af8a385144a8babb070764d5c1c93b99bfce9696e8c6eb7e495a0825732
arm32musl=b0368af8a385144a8babb070764d5c1c93b99bfce9696e8c6eb7e495a0825732
wasm32=NOT_IMPLEMENTED
wasm32v1=NOT_IMPLEMENTED
~~~
