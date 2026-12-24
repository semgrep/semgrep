// ERROR: match
struct Grid<let rows: Int> {
    var x: Int
}

// OK: regular type parameter
struct Box<T> {
    var x: T
}
