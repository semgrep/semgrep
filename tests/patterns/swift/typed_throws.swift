enum MyErr: Error { case bad }

// ERROR: match
func failTyped() throws(MyErr) {
    throw MyErr.bad
}

// ERROR: match
func failTypedWithRet() throws(MyErr) -> Int {
    return 1
}

// ERROR: match
func failTypedAsync() async throws(MyErr) -> Int {
    return 1
}

// OK: untyped throws
func failUntyped() throws {}
