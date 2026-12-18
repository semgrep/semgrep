func readPtr(_ p: UnsafePointer<Int>) {
    // ERROR: match
    let _ = unsafe p.pointee
    // ERROR: match
    unsafe { print(p) }
    // OK: escaped identifier, not unsafe expression
    let _ = `unsafe`.pointee
}
