func test(_ a: Int, _ b: Int) {
    // ERROR: match
    let _ = a
      <+- b
}
