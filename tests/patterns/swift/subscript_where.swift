// ERROR: match
struct Constrained {
    subscript<T>(_ i: Int) -> T where T: ~Copyable {
        fatalError()
    }
}

// OK: no where constraint
struct Unconstrained {
    subscript<T>(_ i: Int) -> T {
        fatalError()
    }
}
