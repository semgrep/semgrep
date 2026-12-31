func test(_ a: Int) {
    // ERROR: match
    #expect(a)
    // ERROR: match
    #if_custom(a)
    // ERROR: match
    #elsewhere(a)
    // OK: ordinary function call
    expect(a)
}
