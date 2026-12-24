func check(_ x: Int) {
    // ERROR: match
    #expect(x > 0)
    // OK: ordinary call, not macro
    expect(x > 0)
}
