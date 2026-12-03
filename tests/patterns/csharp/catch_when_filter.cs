class C {
  void M() {
    // ERROR:
    try { Run(); } catch (Exception e) { Log(e); }
    // A pattern without `when` also matches a filtered catch.
    // ERROR:
    try { Run(); } catch (Exception e) when (e.Message != null) { Log(e); }
    // Another exception type: no match.
    try { Run(); } catch (IOException e) when (e.Message != null) { Log(e); }
  }
}
