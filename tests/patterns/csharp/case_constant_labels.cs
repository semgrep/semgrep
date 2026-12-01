class C {
  void M(Color c, int n, Point p) {
    // ERROR:
    switch (c) {
      case Color.Red:
        break;
    }
    // ERROR:
    switch (n) {
      case -1:
        break;
    }
    // ERROR:
    switch (n) {
      case 1 + 2:
        break;
    }
    // A positional pattern is a pattern, not a constant: no match.
    switch (p) {
      case Point(1, 2):
        break;
    }
  }
}
