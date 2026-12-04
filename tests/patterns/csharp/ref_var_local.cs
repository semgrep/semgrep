class C {
  void M(int[] arr, System.Span<int> span) {
    // ERROR:
    ref var x = ref arr[0];
    // ERROR:
    ref readonly var y = ref arr[1];
    foreach (ref var w in span) { }
    // An explicit type is not `var`: no match.
    ref int z = ref arr[2];
  }
}
