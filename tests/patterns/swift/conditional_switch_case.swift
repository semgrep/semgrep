func choose(_ n: Int) {
    // ERROR: match
    switch n {
    #if DEBUG
    case 1: handle(n, 1)
    #else
    case 1: fallback(n)
    #endif
    case 2:
        #if DEBUG
        print("a")
        #else
        print("b")
        #endif
        done()
    default:
        break
    }
}
