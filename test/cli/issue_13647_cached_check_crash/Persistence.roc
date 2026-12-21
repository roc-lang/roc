Persistence :: [].{
    ChatTranscript := U64
    decode : ChatTranscript -> Try(U64, [Bad])
    decode = |_saved| Ok(1)
}
