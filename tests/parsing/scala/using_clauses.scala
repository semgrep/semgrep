
def foo()(using foo: Int)(using String) = 2

class AnonymousUsing(using Ordering[Int], String => String)
