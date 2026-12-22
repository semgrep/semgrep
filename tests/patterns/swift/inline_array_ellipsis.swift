struct Holder<let rows: Int> {
    // ERROR: match
    var a: [4 of Int]
    // ERROR: match
    var b: [rows of String]
    // OK: dynamic array
    var c: [Int]
}
