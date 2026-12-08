platform ""
    requires {} { fixture_seed : {} -> {} }
    exposes [A, B, Catalog, CatalogHost]
    packages {}
    provides {
        "roc_point": point_for_host,
        "roc_structural": structural_for_host,
        "roc_tree": tree_for_host,
        "roc_catalog_union": catalog_union_for_host,
        "roc_box_payload": box_payload_for_host,
        "roc_boxed_union": boxed_union_for_host,
        "roc_bang_record": bang_record_for_host,
        "roc_dec": dec_for_host,
        "roc_i128": i128_for_host,
        "roc_u128": u128_for_host,
        "roc_wide_list": wide_list_for_host,
        "roc_wide_box": wide_box_for_host,
        "roc_wide_record": wide_record_for_host,
        "roc_single_payload": single_payload_for_host,
        "roc_single_no_payload": single_no_payload_for_host,
        "roc_multi_payload": multi_payload_for_host!,
        "roc_zero_sized_wrapper": zero_sized_wrapper_for_host,
        "roc_result_a": result_a_for_host,
        "roc_result_b": result_b_for_host,
    }
    hosted {
        "roc_catalog_roundtrip": CatalogHost.roundtrip!,
        "roc_catalog_single_payload_roundtrip": CatalogHost.single_payload_roundtrip!,
        "roc_catalog_single_no_payload": CatalogHost.single_no_payload!,
        "roc_catalog_multi_payload_roundtrip": CatalogHost.multi_payload_roundtrip!,
    }
    targets: {
        inputs_dir: "targets/",
        x64musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"], output: Exe },
        x64v1musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"], output: Exe },
        arm64musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"], output: Exe },
        arm64v1musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a"], output: Exe },
        arm32musl: { inputs: ["rcrt1.o", "libhost.a", app, "libc.a", "libzigc.a"], output: Exe },
        wasm32: {
            inputs: ["host.wasm", app],
            output: Shared,
            exports: ["wasm_main", "wasm_result_len", "wasm_alloc_count", "wasm_dealloc_count"],
        },
    }

import A
import B
import Catalog
import CatalogHost

point_for_host : {} -> Catalog.Point
point_for_host = |_| {
    { x: -17, y: 42 }
}

structural_for_host : {} -> { name : Str, count : U64, nested : { flag : Bool, byte : U8 } }
structural_for_host = |_| {
    { name: "catalog", count: 19, nested: { flag: True, byte: 7 } }
}

tree_for_host : {} -> Catalog.Tree
tree_for_host = |_| {
    Node(Box.box(Leaf("left")), Box.box(Leaf("right")))
}

catalog_union_for_host : {} -> Catalog.CatalogUnion
catalog_union_for_host = |_| {
    Payload({ id: 9, name: "payload", flags: [True, False, True] })
}

# 128-bit values are 16-aligned on every target: a list's header and a box's
# allocation are sized for that, and a single-variant wrapper, which the glue
# renders as its payload, keeps the alignment as a record field. The list and
# the box are built from the argument, so they are allocated, not constants.
wide_list_for_host : I128 -> List(I128)
wide_list_for_host = |first| [first, 2, -3]

wide_box_for_host : I128 -> Box(I128)
wide_box_for_host = |value| Box.box(value)

wide_record_for_host : {} -> { byte : U8, wide : [Wide(I128)], count : U128 }
wide_record_for_host = |_| { byte: 7, wide: Wide(-5), count: 9 }

box_payload_for_host : {} -> Box(Catalog.PayloadAlias)
box_payload_for_host = |_| {
    Box.box({ id: 11, name: "boxed", flags: [False, True] })
}

boxed_union_for_host : {} -> Box(Catalog.CatalogUnion)
boxed_union_for_host = |_| {
    Box.box(Pair({ x: 1, y: 2 }, { x: 3, y: 4 }))
}

bang_record_for_host : {} -> { init! : Box(Catalog.PayloadAlias), render! : Str }
bang_record_for_host = |_| {
    { init!: Box.box({ id: 13, name: "bang", flags: [] }), render!: "rendered" }
}

dec_for_host : Dec -> Dec
dec_for_host = |value| {
    value
}

i128_for_host : I128 -> I128
i128_for_host = |value| {
    value
}

u128_for_host : U128 -> U128
u128_for_host = |value| {
    value
}

single_payload_for_host : {} -> Catalog.SinglePayload
single_payload_for_host = |_| {
    Only({ id: 15, name: "single", flags: [True] })
}

single_no_payload_for_host : {} -> Catalog.SingleNoPayload
single_no_payload_for_host = |_| {
    Ready
}

multi_payload_for_host! : {} => Catalog.MultiPayload
multi_payload_for_host! = |_| {
    CatalogHost.multi_payload_roundtrip!(Stepped(21, [3, 5, 8]))
}

zero_sized_wrapper_for_host : [Marker], Catalog.ZeroSizedWrapper -> Catalog.ZeroSizedWrapper
zero_sized_wrapper_for_host = |_, wrapper| {
    { empty: {}, only: wrapper.only + 1.0 }
}

result_a_for_host : {} -> A.Result
result_a_for_host = |_| {
    Ok("alpha")
}

result_b_for_host : {} -> B.Result
result_b_for_host = |_| {
    Err({ code: 5, message: "bravo" })
}
