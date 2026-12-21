get_x : { x : U64, ..r } -> U64
get_x = |rec| rec.x

opt_x : { x ?? 0.U64, .. } -> U64
opt_x = |{ x ?? 0.U64, .. }| x

step : Try(U64, [Empty, ..rest]) -> Try(U64, [Empty, ..rest])
step = |res| {
    n = res?
    Ok(n + 1)
}
