func run(_ items: [Int]) {
    // ERROR: match
    for unsafe item in items {
        sink(item)
    }
    // OK: non-unsafe loop
    for item in items {
        sink(item)
    }
    // OK: different variable passed to sink
    for unsafe item in items {
        sink(0)
    }
}
