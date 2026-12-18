struct Resource: ~Copyable {
    consuming func finish() {
        // ERROR: match
        discard self
    }
}
