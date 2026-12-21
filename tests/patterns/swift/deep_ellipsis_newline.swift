func test(_ a: Int, _ c: Int) {
    // ERROR: match
    setup()
    if a < c {
        sink(a)
    }

    let cmp = a
      < c
    // OK: no deep target follows
    sink(cmp)
}
