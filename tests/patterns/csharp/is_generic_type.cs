class C {
  void M(object o) {
    // ERROR:
    if (o is List<int>) { }
    // ERROR:
    var b = o is List<string>;
    // Another generic type: no match.
    if (o is Dictionary<int, int>) { }
  }
}
