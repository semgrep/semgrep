func check() {
    if #available(iOS 16, *) {
        modern()
    }
    // ERROR: match
    if #unavailable(iOS 16) {
        fallback()
    }
}
