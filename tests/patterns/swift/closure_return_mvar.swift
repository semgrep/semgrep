func test() {
    // ERROR: match
    let a = { (x: Int) -> Int in return x }
    // ERROR: match
    let b = { (x: Int) async -> Int in return x }
    // OK: omitted return type must not match $RET
    let c = { (x: Int) async in print(x) }
    // OK: attribute without return type must not match $RET
    let d = { @MainActor (x: Int) in print(x) }
    // OK: plain closure without return type
    let e = { (x: Int) in print(x) }
    _ = (a, b, c, d, e)
}
