func arrays() {
    // ERROR: match
    var fixed: [3 of Int]
    // ERROR: match
    var sized: [rows of Int]
    // OK: regular array, not inline array
    var regular: [Int]
}
