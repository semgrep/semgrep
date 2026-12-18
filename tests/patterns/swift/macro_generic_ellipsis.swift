func test() {
    // ERROR: match
    #myMacro<Int>(1)
    // OK: non-generic macro invocation
    #myMacro(1)
}
