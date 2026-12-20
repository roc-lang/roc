HostValue := [HostValue(U64)].{
    CapabilityHandle := {
        clone : Box((HostValue -> HostValue)),
        drop : Box((HostValue -> {})),
        eq : Box((HostValue, HostValue -> Bool)),
    }

    TypedCapabilityHandle(a) := [TypedCapabilityHandle(CapabilityHandle)]

    get_with_capability! : HostValue, TypedCapabilityHandle(a) => Box(a)
    store_with_capability! : Box(a), CapabilityHandle => HostValue
    take_with_capability! : HostValue, TypedCapabilityHandle(a) => Box(a)
}
