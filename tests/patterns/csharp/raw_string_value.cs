class C {
  void M() {
    // ERROR:
    Use("""hello""");
    // The closing delimiter's indentation and the first and last line
    // breaks are not part of the value.
    // ERROR:
    Use("""
        hello
        """);
    // Another value: no match.
    Use("""
        hello!
        """);
  }
}
