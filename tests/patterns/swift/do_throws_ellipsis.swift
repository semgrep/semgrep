func run() {
    // ERROR: match
    do throws(MyError) {
        try step()
    } catch {
    }

    // OK: untyped do
    do {
        try step()
    } catch {
    }
}
