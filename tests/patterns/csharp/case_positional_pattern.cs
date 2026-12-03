record Point(int X, int Y);

class C {
  void M(Point p) {
    // ERROR:
    switch (p) {
      case Point(1, 2):
        break;
    }
    // ERROR:
    switch (p) {
      case Point(1, var y):
        break;
    }
    // ERROR:
    switch (p) {
      case Point(1, _):
        break;
    }
    // Wrong first element: no match.
    switch (p) {
      case Point(2, 2):
        break;
    }
  }
}
