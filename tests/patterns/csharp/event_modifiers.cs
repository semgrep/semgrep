// ERROR:
class A {
  private event EventHandler E { add { } remove { } }
}

// `public`, not `private`: no match.
class B {
  public event EventHandler E { add { } remove { } }
}
