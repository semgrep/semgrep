class Store {
  private static count = 0;
  static {
    // ERROR: match
    this.startPeriodicCleanup();
  }
  static {}
  static = 1;
  static() {}
  static startPeriodicCleanup() {
    this.count = 1;
  }
}
