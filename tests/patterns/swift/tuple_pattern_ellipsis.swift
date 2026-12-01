func f(a: (Int, Int, Int, Int)) {
  // ERROR:
  switch a {
  case (1, 5, 7, 9):
    print(1)
  }
  // ERROR:
  switch b {
  case (1, 9):
    print(1)
  }
  // Wrong last element: no match.
  switch a {
  case (1, 5, 7, 8):
    print(1)
  }
}
