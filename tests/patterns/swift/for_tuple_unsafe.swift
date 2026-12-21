func run(_ pairs: [(Int, Int)]) {
    // ERROR: match
    for unsafe (a, b) in pairs {
        sink(a)
    }
    // OK: non-unsafe loop
    for (a, b) in pairs {
        sink(a)
    }
    // OK: sinks second element instead of first
    for unsafe (a, b) in pairs {
        sink(b)
    }
}
