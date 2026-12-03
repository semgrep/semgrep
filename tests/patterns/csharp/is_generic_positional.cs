class C {
  void M(object o) {
    // ERROR:
    if (o is KeyValuePair<string, int>(var k, var v)) { }
    // Another generic type: no match.
    if (o is Tuple<string, int>(var k2, var v2)) { }
  }
}
