class Foo[A] {
  // MATCH:
  private var reserve = List.empty[A]
  private val immutable = List.empty[A]
  var publicVar = List.empty[A]
}
