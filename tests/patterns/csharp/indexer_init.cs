// An `init` accessor on an indexer must not crash the parser.
// ERROR:
class C {
  public int this[int i] { get => 0; init { } }
}
