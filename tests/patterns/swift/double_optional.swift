func test() {
    // ERROR: match
    var nested: Int??
    // OK: single optional
    var single: Int?
    _ = (nested, single)
}
