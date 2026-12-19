import Persistence
ChatStore :: [].{
    load! = || {
        saved = Json.parse("")?
        Persistence.decode(saved)
    }
}
