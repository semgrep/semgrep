// ERROR: match
var typedGetter: Int {
    get throws(MyErr) {
        return 1
    }
}

// OK: untyped throwing getter
var untypedGetter: Int {
    get throws {
        return 1
    }
}

// OK: non-throwing getter
var plainGetter: Int {
    get {
        return 1
    }
}
