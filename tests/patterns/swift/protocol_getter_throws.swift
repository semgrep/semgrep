// ERROR: match
protocol ThrowingSource {
    var value: Int { get throws(MyErr) }
}

// OK: non-throwing protocol property requirement
protocol PlainSource {
    var value: Int { get }
}
