class C {
  private static n = 1;
  static {
    this.n = 2;
  }
  static {}
  static = 1;
  static() {}
  static;
}

class Store {
  static {
    this.startPeriodicCleanup();
  }
  static startPeriodicCleanup() {}
}
