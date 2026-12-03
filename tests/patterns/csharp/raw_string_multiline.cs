class C {
  void M() {
    // Same value as the pattern, with deeper indentation.
    // ERROR:
    Use("""
            hello
              world
            """);
    // `world` not indented beyond the closing delimiter: no match.
    Use("""
        hello
        world
        """);
  }
}
