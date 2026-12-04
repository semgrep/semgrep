record Point(int X, int Y);

class C {
  void M(Point p) {
    // As in other languages, `_` in a pattern matches a discard only.
    // ERROR:
    switch (p) {
      case Point(1, _):
        break;
    }
    // Not a discard: no match (use `$Y` to match any subpattern).
    switch (p) {
      case Point(1, 2):
        break;
    }
  }
}
