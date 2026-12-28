import ChatStore
focus_chat! : U64, U64 => Try(U64, _)
focus_chat! = |_state, entry|
    match open_stored!(entry) {
        _ => entry
    }
open_stored! = |_id| {
    history = ChatStore.load!()?
    Ok(1)
}
