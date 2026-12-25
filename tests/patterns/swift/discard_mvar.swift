struct Handle: ~Copyable {
    consuming func close() {
        // ERROR: match
        discard self
    }
}
