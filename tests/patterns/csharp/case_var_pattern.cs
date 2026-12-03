class C {
  void M(object o) {
    // ERROR:
    switch (o) {
      case var x:
        break;
    }
    // A constant label is not a `var` pattern: no match.
    switch (o) {
      case 1:
        break;
    }
  }
}
