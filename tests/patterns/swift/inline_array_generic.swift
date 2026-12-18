func test() {
    // ERROR: match
    var inlineRef: InlineArray<4, Int>
    // OK: single-parameter generic
    var arr: Array<Int>
    _ = (inlineRef, arr)
}
