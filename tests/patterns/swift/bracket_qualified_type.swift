func test() {
    // ERROR: match
    var idx: [Int].Index
    // OK: regular array type
    var arr: [Int]
    _ = (idx, arr)
}
