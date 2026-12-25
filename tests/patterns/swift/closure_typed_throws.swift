func test() {
    // ERROR: match
    let a = { (x: Int) throws(MyErr) -> Int in return x }
    // ERROR: match
    let b = { (x: Int) async throws(MyErr) -> Int in return x }
    // OK: closure without typed throws
    let c = { (x: Int) -> Int in return x }
    // OK: plain closure
    let d = { (x: Int) in print(x) }
    _ = (a, b, c, d)
}
