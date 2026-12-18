actor Worker {
    // ERROR: match
    nonisolated(nonsending) func runCaller() {}

    // OK: plain nonisolated is semantically different from nonisolated(nonsending)
    nonisolated func runDetached() {}
}
