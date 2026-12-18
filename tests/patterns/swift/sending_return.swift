// ERROR: match
func makeSending() -> sending Int {
    return 1
}

// OK: non-sending return
func makePlain() -> Int {
    return 1
}
