func test(_ consume: Handler, _ x: Int) {
    // ERROR: match
    consume.run(x, 1)
    let _ = consume x
}
