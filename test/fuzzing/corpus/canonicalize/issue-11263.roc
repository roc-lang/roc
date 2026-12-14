describe : { x : U64, y : U64, z : U64 } -> U64
describe = |rec| match rxoB.ec {
    { x, y } => x + y
}
