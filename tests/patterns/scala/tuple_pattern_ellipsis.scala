object O {
  def f(a: Any) = {
    // ERROR:
    a match {
      case (1, 9) => true
    }
    // ERROR:
    a match {
      case (1, 5, 7, 9) => true
    }
    // Wrong last element: no match.
    a match {
      case (1, 5, 8) => true
    }
  }
}
