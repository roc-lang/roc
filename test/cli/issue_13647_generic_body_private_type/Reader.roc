import Store

# Calls Store.count at a concrete type, so Reader's own unit fills
# Store.count's type table without importing Transcript.
Reader :: [].{
    read : U64 -> U64
    read = |n| Store.count(n)
}
