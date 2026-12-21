func run() {
    // ERROR: match
    do throws(MyErr) {
        work()
    } catch {
        handle(error)
    }

    // OK: plain do-catch without typed throws
    do {
        work()
    } catch {
        handle(error)
    }
}
