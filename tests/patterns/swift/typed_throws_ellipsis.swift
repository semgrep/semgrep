// ERROR: match
func load() throws(MyError) {
    work()
}

// OK: untyped throws
func plain() throws {
    work()
}
