class C {
  void M(object o) {
    // ERROR:
    if (o is Foo.Bar) { }
    // ERROR:
    var b = o is Foo.Bar;
    // Another type: no match.
    if (o is Foo.Baz) { }
  }
}
