import Transcript

# A generic function whose body names Transcript, which neither its
# signature nor any value it references reaches.
Store :: [].{
    count = |entry| {
        transcripts : List(Transcript)
        transcripts = []
        pairs = [(transcripts, entry)]
        List.len(pairs)
    }
}
