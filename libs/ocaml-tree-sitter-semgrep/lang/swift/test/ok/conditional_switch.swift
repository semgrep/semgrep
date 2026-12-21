func choose(_ n: Int) -> Int {
    switch n {
    #if DEBUG
    case 1: return 10
    #else
    case 1: return 11
    #endif
    case 2:
        #if DEBUG
        print("debug")
        #else
        print("release")
        #endif
        return 20
    default: return 0
    }
}

#if hasFeature(StrictConcurrency) && canImport(Foundation, _version: 1.0)
func conditionalHelper() {}
#endif
